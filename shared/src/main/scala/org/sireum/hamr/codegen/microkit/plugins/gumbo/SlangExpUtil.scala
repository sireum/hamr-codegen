// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, Store, StringValue, TypeIdPath}
import org.sireum.hamr.codegen.common.StringUtil
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols.{AadlComponent, GclSymbolTable, SymTableKey}
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.lang.ast.{Exp, Id}
import org.sireum.lang.{ast => SAST}
import org.sireum.message.{Position, Reporter}

object SlangExpUtil {

  object BinaryOpCust {

    val CondImplLeft: String = "<=="

    val BiImplication: String = "<==>"
  }

  @enum object TargetLanguage {
    "rust"
    "verus"
    "C"
    "C2PO"
    // Add your new target here!
  }

  @enum object Context {
    "integration_constraint"
    "initialize_clause"
    "compute_clause"
    "monitor_clause"
    "datatype_invariant"
    "subclause_function"
    "library_function"
  }

  @strictpure def toKey(e: SAST.Exp): SymTableKey = SymTableKey(e, e.fullPosOpt)

  // ---- Triggers of quantifiers in data invariants (plan steps 9d and 25) ----

  // whether the variable `v` occurs in what it scans, by name: an array field called v counts too
  // (TriggerScan keeps that since plan step 9d; D5's check is by resolution, see indexedBy)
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
  // quantifier, so an index inside a nested quantifier doesn't count here; such a quantifier may
  // get a root trigger instead, see nestedTriggerOpt)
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

  @pure def ownLevelTrigger(v: String, body: SAST.Exp): B = {
    val scan = TriggerScan(v)
    scan.transform_langastExp(body)
    return scan.found
  }

  // whether `o` indexes an array (rather than constructing one)
  @pure def isArrayIndex(o: SAST.Exp.Invoke): B = {
    o.attr.resOpt match {
      case Some(m: SAST.ResolvedInfo.Method) =>
        return m.owner == ISZ[String]("org", "sireum") && m.id == "IS" && o.ident.id.value != "IS"
      case _ => return F
    }
  }

  // an index's argument without the indexing type's fingerprint call the resolver puts around it
  @pure def unwrapIndex(e: SAST.Exp, store: Store): SAST.Exp = {
    e match {
      case inv: SAST.Exp.Invoke if inv.args.size == 1 && GclResolver.getIndexingTypeFingerprints(store).get(inv.ident.id.value).nonEmpty =>
        return inv.args(0)
      case _ => return e
    }
  }

  // Whether an index's (unwrapped) argument `e` may appear in a root trigger's path (plan step
  // 25, D1): an integer literal, the quantifier's variable `v`, or an enclosing quantifier's
  // variable: a local named in `enclosing`, or the cast `(x as int)` of such an x that
  // GumboRustLibraryExec.AsInt leaves in data_inv_exec's helper contracts.  Not a variable of a
  // quantifier nested in the body (`inner`), whose instances are not ground where the trigger is.
  // With `arith` (a nested quantifier's inline trigger, D5), also arithmetic over such arguments:
  // Verus takes arithmetic in a manual trigger, though its automatic choice skips a term with it
  @pure def pathIndexArg(e: SAST.Exp, v: String, enclosing: ISZ[String], inner: ISZ[String], arith: B): B = {
    e match {
      case b: SAST.Exp.Binary if arith && isArithOp(b.op) =>
        return pathIndexArg(e = b.left, v = v, enclosing = enclosing, inner = inner, arith = arith) &&
          pathIndexArg(e = b.right, v = v, enclosing = enclosing, inner = inner, arith = arith)
      case u: SAST.Exp.Unary if arith && u.op == SAST.Exp.UnaryOp.Minus =>
        return pathIndexArg(e = u.exp, v = v, enclosing = enclosing, inner = inner, arith = arith)
      case _: SAST.Exp.LitZ => return T
      case id: SAST.Exp.Ident =>
        val n = id.id.value
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) =>
            return !ops.ISZOps(inner).contains(n) && (n == v || ops.ISZOps(enclosing).contains(n))
          case None() =>
            for (x <- enclosing) {
              if (n == s"($x as int)") {
                return T
              }
            }
            return F
          case _ => return F
        }
      case _ => return F
    }
  }

  // Whether `e` is a path (plan step 25, D1/R3): `this` or a field of the invariant's value,
  // then field selections and array indices whose arguments pathIndexArg accepts (with `arith`, as
  // for an inline trigger).  No calls (a library function's result) and no other operators
  @pure def isTriggerPath(e: SAST.Exp, v: String, enclosing: ISZ[String], inner: ISZ[String], arith: B, store: Store): B = {
    e match {
      case _: SAST.Exp.This => return T
      case id: SAST.Exp.Ident =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.Var) => return T
          case _ => return F
        }
      case sel: SAST.Exp.Select =>
        sel.resOpt match {
          case Some(_: SAST.ResolvedInfo.Var) =>
          case _ => return F
        }
        sel.receiverOpt match {
          case Some(r) => return isTriggerPath(e = r, v = v, enclosing = enclosing, inner = inner, arith = arith, store = store)
          case _ => return T
        }
      case inv: SAST.Exp.Invoke if isArrayIndex(inv) =>
        if (inv.args.size != 1 || !pathIndexArg(e = unwrapIndex(inv.args(0), store), v = v, enclosing = enclosing, inner = inner, arith = arith)) {
          return F
        }
        if (inv.ident.id.value == "apply") {
          inv.receiverOpt match {
            case Some(r) => return isTriggerPath(e = r, v = v, enclosing = enclosing, inner = inner, arith = arith, store = store)
            case _ => return F
          }
        }
        inv.ident.resOpt match {
          case Some(_: SAST.ResolvedInfo.Var) =>
          case _ => return F
        }
        inv.receiverOpt match {
          case Some(r) => return isTriggerPath(e = r, v = v, enclosing = enclosing, inner = inner, arith = arith, store = store)
          case _ => return T
        }
      case _ => return F
    }
  }

  // whether `inv` is a root trigger candidate for `v`: a path whose last index is by v itself
  @pure def isTriggerCandidate(inv: SAST.Exp.Invoke, v: String, enclosing: ISZ[String], inner: ISZ[String], store: Store): B = {
    if (!isArrayIndex(inv) || inv.args.size != 1 || ops.ISZOps(inner).contains(v)) {
      return F
    }
    unwrapIndex(inv.args(0), store) match {
      case id: SAST.Exp.Ident if id.id.value == v =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) =>
          case _ => return F
        }
      case _ => return F
    }
    return isTriggerPath(e = inv, v = v, enclosing = enclosing, inner = inner, arith = F, store = store)
  }

  // whether the index argument `e` uses the quantified variable `x`, resolved as a local (not a
  // field or an array that only shares x's name), itself or in arithmetic
  @pure def usesBinder(e: SAST.Exp, x: String): B = {
    e match {
      case id: SAST.Exp.Ident =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) => return id.id.value == x
          case _ => return F
        }
      case b: SAST.Exp.Binary => return usesBinder(b.left, x) || usesBinder(b.right, x)
      case u: SAST.Exp.Unary => return usesBinder(u.exp, x)
      case _ => return F
    }
  }

  // whether one of the path `e`'s indices uses the quantified variable `x` (usesBinder)
  @pure def indexedBy(e: SAST.Exp, x: String, store: Store): B = {
    e match {
      case sel: SAST.Exp.Select =>
        sel.receiverOpt match {
          case Some(r) => return indexedBy(r, x, store)
          case _ => return F
        }
      case inv: SAST.Exp.Invoke if isArrayIndex(inv) =>
        if (inv.args.size == 1 && usesBinder(unwrapIndex(inv.args(0), store), x)) {
          return T
        }
        inv.receiverOpt match {
          case Some(r) => return indexedBy(r, x, store)
          case _ => return F
        }
      case _ => return F
    }
  }

  // Whether the inline trigger of a quantifier over `x` may go on the operand `e` inside the body
  // of a quantifier with a root trigger (plan step 25, D5; implementation reviews): a path
  // (isTriggerPath, its indices literals, x, the variables in scope, `enclosing`, and arithmetic
  // over them) with an index that uses x.  The annotated term is then a valid trigger that names
  // x: not a bare variable, a comparison or a `size`, and not a term with only the outer
  // variables, which Verus would give to the outer binder, leaving none for x's quantifier.  An
  // index like `j + 1` needs the manual trigger: Verus's automatic choice skips arithmetic
  @pure def isInlineTriggerTerm(e: SAST.Exp, x: String, enclosing: ISZ[String], store: Store): B = {
    return isTriggerPath(e = e, v = x, enclosing = enclosing, inner = ISZ(), arith = T, store = store) && indexedBy(e, x, store)
  }

  // the arithmetic operators an inline trigger's index may contain
  @pure def isArithOp(op: String): B = {
    return op == SAST.Exp.BinaryOp.Add || op == SAST.Exp.BinaryOp.Sub || op == SAST.Exp.BinaryOp.Mul ||
      op == SAST.Exp.BinaryOp.Div || op == SAST.Exp.BinaryOp.Rem
  }

  // the operators a leaf's term search goes through: comparisons and arithmetic
  @pure def isTermOp(op: String): B = {
    return op == SAST.Exp.BinaryOp.Eq || op == SAST.Exp.BinaryOp.Ne || op == SAST.Exp.BinaryOp.Lt ||
      op == SAST.Exp.BinaryOp.Le || op == SAST.Exp.BinaryOp.Gt || op == SAST.Exp.BinaryOp.Ge ||
      op == SAST.Exp.BinaryOp.Add || op == SAST.Exp.BinaryOp.Sub || op == SAST.Exp.BinaryOp.Mul ||
      op == SAST.Exp.BinaryOp.Div || op == SAST.Exp.BinaryOp.Rem
  }

  // A leaf's term search (plan step 25, D6'): the first candidate in evaluation order, through
  // comparisons, arithmetic, unary minus, field selections (`size` too) and array indices
  // (receivers, then arguments), but not into a quantifier, a logical operator, `!`, an `if` or a
  // call
  @pure def searchTriggerTerm(e: SAST.Exp, v: String, enclosing: ISZ[String], inner: ISZ[String], store: Store): Option[SAST.Exp] = {
    e match {
      case inv: SAST.Exp.Invoke if isArrayIndex(inv) =>
        if (isTriggerCandidate(inv, v, enclosing, inner, store)) {
          return Some(inv)
        }
        inv.receiverOpt match {
          case Some(r) =>
            val c = searchTriggerTerm(r, v, enclosing, inner, store)
            if (c.nonEmpty) {
              return c
            }
          case _ =>
        }
        for (a <- inv.args) {
          val c = searchTriggerTerm(unwrapIndex(a, store), v, enclosing, inner, store)
          if (c.nonEmpty) {
            return c
          }
        }
        return None()
      case sel: SAST.Exp.Select =>
        sel.receiverOpt match {
          case Some(r) => return searchTriggerTerm(r, v, enclosing, inner, store)
          case _ => return None()
        }
      case b: SAST.Exp.Binary if isTermOp(b.op) =>
        val c = searchTriggerTerm(b.left, v, enclosing, inner, store)
        if (c.nonEmpty) {
          return c
        }
        return searchTriggerTerm(b.right, v, enclosing, inner, store)
      case u: SAST.Exp.Unary if u.op == SAST.Exp.UnaryOp.Minus =>
        return searchTriggerTerm(u.exp, v, enclosing, inner, store)
      case _ => return None()
    }
  }

  // The walk over boolean positions (plan step 25, D6'), for a quantifier of kind `isForall`
  // over `v`: only positions where every refuting (forall) or witnessing (exists) branch of the
  // quantifier at an index evaluates the position, so its candidate becomes ground there.  A
  // quantifier of the same kind (its variable is skolemized along with v): its bounds, then its
  // body; forall: the right operand of `implies` and `|`; exists: both operands of `&`; an `if`
  // whose branches give the same candidate; anything else that is not logical is a leaf
  @pure def walkTrigger(e: SAST.Exp, isForall: B, v: String, enclosing: ISZ[String], inner: ISZ[String], store: Store): Option[SAST.Exp] = {
    e match {
      case q: SAST.Exp.QuantRange =>
        if (q.isForall != isForall || q.fun.params.size != 1 || q.fun.params(0).idOpt.isEmpty) {
          return None()
        }
        val b = q.fun.params(0).idOpt.get.value
        if (b == v) {
          return None()
        }
        // its bounds are outside its binder
        val lo = searchTriggerTerm(q.lo, v, enclosing, inner, store)
        if (lo.nonEmpty) {
          return lo
        }
        val hi = searchTriggerTerm(q.hi, v, enclosing, inner, store)
        if (hi.nonEmpty) {
          return hi
        }
        q.fun.exp match {
          case se: SAST.Stmt.Expr => return walkTrigger(se.exp, isForall, v, enclosing, inner :+ b, store)
          case _ => return None()
        }
      case _: SAST.Exp.Quant => return None()
      case b: SAST.Exp.Binary =>
        val op = b.op
        val isAnd: B = op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd
        val isOr: B = op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr
        val isImply: B = op == SAST.Exp.BinaryOp.Imply || op == SAST.Exp.BinaryOp.CondImply
        if (isForall && (isImply || isOr)) {
          return walkTrigger(b.right, isForall, v, enclosing, inner, store)
        }
        if (!isForall && isAnd) {
          val l = walkTrigger(b.left, isForall, v, enclosing, inner, store)
          if (l.nonEmpty) {
            return l
          }
          return walkTrigger(b.right, isForall, v, enclosing, inner, store)
        }
        if (isAnd || isOr || isImply) {
          return None()
        }
        return searchTriggerTerm(b, v, enclosing, inner, store)
      case u: SAST.Exp.Unary if u.op == SAST.Exp.UnaryOp.Not => return None()
      case i: SAST.Exp.If =>
        val t = walkTrigger(i.thenExp, isForall, v, enclosing, inner, store)
        val f = walkTrigger(i.elseExp, isForall, v, enclosing, inner, store)
        if (t.nonEmpty && f.nonEmpty && t.get.prettyST.render == f.get.prettyST.render) {
          return t
        }
        return None()
      case _ => return searchTriggerTerm(e, v, enclosing, inner, store)
    }
  }

  // The root trigger of a data invariant's quantifier `q` whose variable gives no trigger at its
  // own level (plan step 25, D1/D6'): the first path, indexed last by q's variable, that the walk
  // over q's body reaches; `enclosing` names the variables of the quantifiers around q
  @pure def nestedTriggerOpt(q: SAST.Exp.QuantRange, enclosing: ISZ[String], store: Store): Option[SAST.Exp] = {
    if (q.fun.params.size != 1 || q.fun.params(0).idOpt.isEmpty) {
      return None()
    }
    val v = q.fun.params(0).idOpt.get.value
    q.fun.exp match {
      case se: SAST.Stmt.Expr => return walkTrigger(se.exp, q.isForall, v, enclosing, ISZ(), store)
      case _ => return None()
    }
  }

  // ---- A call as a quantifier's trigger (plan step 28, option Z) ----
  //
  // A quantified variable (a Z, `int` in Verus) reaches a GUMBO function only through a conversion
  // (`j.toS32`, `(j + 1).toS32`), which renders as a cast; Verus's automatic trigger choice skips a
  // term with a cast or arithmetic, so such a quantifier had no trigger.  It gets the first such call
  // as its root trigger when it has no manual trigger yet (Z1, rewriteExpHL), no term of its own level
  // that Verus would choose (Z2, exposesBinder) and a call whose arguments may be in a trigger (Z3)

  // the resolved locals that `e` mentions (Z1: the quantifiers an inline trigger's term names)
  @record class LocalVarScan() extends org.sireum.hamr.ir.MTransformer {
    var names: ISZ[String] = ISZ()

    override def pre_langastExpIdent(o: SAST.Exp.Ident): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      o.resOpt match {
        case Some(_: SAST.ResolvedInfo.LocalVar) => names = names :+ o.id.value
        case _ =>
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
    }
  }

  @pure def localVarsOf(e: SAST.Exp): ISZ[String] = {
    val scan = LocalVarScan()
    scan.transform_langastExp(e)
    return scan.names
  }

  // whether `e` uses the quantified variable `x`, resolved as a local: itself, in arithmetic, or in a
  // conversion (Z3).  Unlike usesBinder (an index's argument), it looks through conversions
  @pure def usesBinderZ(e: SAST.Exp, x: String): B = {
    e match {
      case id: SAST.Exp.Ident =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) => return id.id.value == x
          case _ => return F
        }
      case b: SAST.Exp.Binary => return usesBinderZ(b.left, x) || usesBinderZ(b.right, x)
      case u: SAST.Exp.Unary => return usesBinderZ(u.exp, x)
      case inv: SAST.Exp.Invoke if isUnitConversionOperation(inv) => return inv.args.size == 1 && usesBinderZ(inv.args(0), x)
      case _ => return F
    }
  }

  // Whether the quantified variable `v` occurs at its quantifier's own level in a term Verus's
  // automatic choice would take (Z2): inside an argument of a call or an index (`inArg`) with no
  // arithmetic operator or conversion between the innermost such argument's root and it.  A
  // conversion is not a call here: it renders as a cast, which Verus's choice skips, as it skips
  // arithmetic.  Own level: the bodies of the quantifiers nested in `e` are skipped, their bounds are
  // not.  A node the scan doesn't know counts as such an occurrence if it mentions v at all
  @pure def exposesBinder(e: SAST.Exp, v: String, inArg: B): B = {
    e match {
      case id: SAST.Exp.Ident =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) => return inArg && id.id.value == v
          case _ => return F
        }
      case b: SAST.Exp.Binary =>
        val inOperand: B = inArg && !isArithOp(b.op)
        return exposesBinder(b.left, v, inOperand) || exposesBinder(b.right, v, inOperand)
      case u: SAST.Exp.Unary => return exposesBinder(u.exp, v, inArg && u.op != SAST.Exp.UnaryOp.Minus)
      case inv: SAST.Exp.Invoke if isUnitConversionOperation(inv) =>
        for (a <- inv.args) {
          if (exposesBinder(a, v, F)) {
            return T
          }
        }
        return F
      case inv: SAST.Exp.Invoke =>
        inv.receiverOpt match {
          case Some(r) =>
            if (exposesBinder(r, v, inArg)) {
              return T
            }
          case _ =>
        }
        for (a <- inv.args) {
          if (exposesBinder(a, v, T)) {
            return T
          }
        }
        return F
      case sel: SAST.Exp.Select =>
        sel.receiverOpt match {
          case Some(r) => return exposesBinder(r, v, inArg)
          case _ => return F
        }
      case i: SAST.Exp.If =>
        return exposesBinder(i.cond, v, inArg) || exposesBinder(i.thenExp, v, inArg) || exposesBinder(i.elseExp, v, inArg)
      case q: SAST.Exp.QuantRange => return exposesBinder(q.lo, v, inArg) || exposesBinder(q.hi, v, inArg)
      case _: SAST.Exp.LitZ => return F
      case _: SAST.Exp.LitB => return F
      case si: SAST.Exp.StringInterpolate if si.args.isEmpty => return F
      case _ =>
        val ms = MentionScan(v)
        ms.transform_langastExp(e)
        return ms.found
    }
  }

  // whether a call of `inv` is a GUMBO function's (a library's, or the subclause's of the component
  // `ownerOpt`): Verus renders it as a spec function call, which may be a trigger
  @pure def isGumboFunctionCall(inv: SAST.Exp.Invoke, ownerOpt: Option[IdPath]): B = {
    inv.attr.resOpt match {
      case Some(m: SAST.ResolvedInfo.Method) =>
        if (m.owner.size == 2 && m.owner(1) == "GUMBO__Library") {
          return T
        }
        ownerOpt match {
          case Some(owner) => return m.owner == owner
          case _ => return F
        }
      case _ => return F
    }
  }

  // Whether the argument `e` of a call may be in its trigger (Z3): integer literals, `v`, the
  // variables of the enclosing quantifiers (`enclosing`, also as the `(x as int)` casts in a
  // data_inv_exec helper's contract), a function's own parameters (`allowParams`, in a library or
  // subclause function), arithmetic and conversions to a machine type over these, and, in a data
  // invariant (`inDataInv`), paths from the value (isTriggerPath).  Elsewhere a path renders as
  // `self.x`, `old(self).x` or a port's substitution, so it is not taken
  @pure def isCallTriggerArg(e: SAST.Exp, v: String, enclosing: ISZ[String], allowParams: B, inDataInv: B, store: Store): B = {
    e match {
      case _: SAST.Exp.LitZ => return T
      case si: SAST.Exp.StringInterpolate => return si.args.isEmpty
      case id: SAST.Exp.Ident =>
        id.resOpt match {
          case Some(_: SAST.ResolvedInfo.LocalVar) =>
            return id.id.value == v || ops.ISZOps(enclosing).contains(id.id.value) || allowParams
          case None() =>
            for (x <- enclosing) {
              if (id.id.value == s"($x as int)") {
                return T
              }
            }
            return F
          case _ => return inDataInv && isTriggerPath(e = e, v = v, enclosing = enclosing, inner = ISZ(), arith = T, store = store)
        }
      case b: SAST.Exp.Binary if isArithOp(b.op) =>
        return isCallTriggerArg(e = b.left, v = v, enclosing = enclosing, allowParams = allowParams, inDataInv = inDataInv, store = store) &&
          isCallTriggerArg(e = b.right, v = v, enclosing = enclosing, allowParams = allowParams, inDataInv = inDataInv, store = store)
      case u: SAST.Exp.Unary if u.op == SAST.Exp.UnaryOp.Minus =>
        return isCallTriggerArg(e = u.exp, v = v, enclosing = enclosing, allowParams = allowParams, inDataInv = inDataInv, store = store)
      case inv: SAST.Exp.Invoke if isUnitConversionOperation(inv) =>
        if (inv.args.size != 1) {
          return F
        }
        inv.typedOpt match {
          case Some(t: SAST.Typed.Name) if t.ids == ISZ[String]("org", "sireum", "Z") => return F
          case _ =>
        }
        return isCallTriggerArg(e = inv.args(0), v = v, enclosing = enclosing, allowParams = allowParams, inDataInv = inDataInv, store = store)
      case _ => return inDataInv && isTriggerPath(e = e, v = v, enclosing = enclosing, inner = ISZ(), arith = T, store = store)
    }
  }

  // The first call at a quantifier's own level, in source order (receivers before arguments), that
  // Z3 takes as the trigger of `v`: a GUMBO function call with an argument that uses v (usesBinderZ)
  // and only arguments isCallTriggerArg accepts.  Own level as in exposesBinder
  @pure def callTriggerSearch(e: SAST.Exp, v: String, enclosing: ISZ[String], ownerOpt: Option[IdPath], allowParams: B,
                              inDataInv: B, store: Store): Option[SAST.Exp.Invoke] = {
    @pure def search(x: SAST.Exp): Option[SAST.Exp.Invoke] = {
      return callTriggerSearch(e = x, v = v, enclosing = enclosing, ownerOpt = ownerOpt, allowParams = allowParams,
        inDataInv = inDataInv, store = store)
    }
    @pure def first(xs: ISZ[SAST.Exp]): Option[SAST.Exp.Invoke] = {
      for (x <- xs) {
        val c = search(x)
        if (c.nonEmpty) {
          return c
        }
      }
      return None()
    }
    e match {
      case inv: SAST.Exp.Invoke =>
        if (isGumboFunctionCall(inv, ownerOpt)) {
          var usesV: B = F
          var safe: B = T
          for (a <- inv.args) {
            if (usesBinderZ(a, v)) {
              usesV = T
            }
            if (!isCallTriggerArg(e = a, v = v, enclosing = enclosing, allowParams = allowParams, inDataInv = inDataInv, store = store)) {
              safe = F
            }
          }
          if (usesV && safe) {
            return Some(inv)
          }
        }
        val receivers: ISZ[SAST.Exp] = inv.receiverOpt match {
          case Some(r) => ISZ(r)
          case _ => ISZ()
        }
        return first(receivers ++ inv.args)
      case b: SAST.Exp.Binary => return first(ISZ(b.left, b.right))
      case u: SAST.Exp.Unary => return search(u.exp)
      case sel: SAST.Exp.Select =>
        sel.receiverOpt match {
          case Some(r) => return search(r)
          case _ => return None()
        }
      case i: SAST.Exp.If => return first(ISZ(i.cond, i.thenExp, i.elseExp))
      case q: SAST.Exp.QuantRange => return first(ISZ(q.lo, q.hi))
      case _ => return None()
    }
  }

  // The call that becomes the root trigger of a quantifier over `v` with body `body` (Z2 and Z3), if
  // any; rewriteExpHL checks Z1 (no manual trigger for v yet) before it asks
  @pure def callTriggerOpt(v: String, body: SAST.Exp, enclosing: ISZ[String], ownerOpt: Option[IdPath], allowParams: B,
                           inDataInv: B, store: Store): Option[SAST.Exp.Invoke] = {
    if (exposesBinder(body, v, F)) {
      return None()
    }
    return callTriggerSearch(e = body, v = v, enclosing = enclosing, ownerOpt = ownerOpt, allowParams = allowParams,
      inDataInv = inDataInv, store = store)
  }

  // How a Rust or Verus call of another GUMBO library's function is written (plan step 8,
  // GumboVerusInvariants-design.md O10).  A generator that renders inside `data_inv` or a system
  // proof puts its style into the store it passes (withLibraryPaths); everyone else gets
  // `externLibraryPaths`:
  // - externLibraryPaths: `::<Lib>::f` (exec) / `::<Lib>::f_spec` (Verus), the library crate,
  //   whose Verus build re-exports the specs from data_inv.  The leading `::` names the extern
  //   crate even where `use data::*;` brings in a data module of the same name (a package that
  //   holds both data types and a library).
  // - dataInvLibraryPaths: `crate::libraries::<Lib>::f_spec`, inside the data_inv crate.
  // - sysProofLibraryPaths: `data_inv::libraries::<Lib>::f_spec`, in the system-proof crates,
  //   which depend on data_inv but not on the library crates.
  // A call of a function of the library being rendered stays unqualified.
  val KEY_LibraryPaths: String = "KEY_SlangExpUtil_LibraryPaths"
  val externLibraryPaths: String = "extern"
  val dataInvLibraryPaths: String = "dataInv"
  val sysProofLibraryPaths: String = "sysProof"

  @strictpure def withLibraryPaths(style: String, store: Store): Store = store + KEY_LibraryPaths ~> StringValue(style)

  @pure def libraryPathStyle(store: Store): String = {
    store.get(KEY_LibraryPaths) match {
      case Some(StringValue(style)) => return style
      case _ => return externLibraryPaths
    }
  }

  // the path prefix of a call of a function of library `lib` from another library or crate
  @pure def libraryCallPrefix(lib: String, target: TargetLanguage.Type, store: Store): String = {
    if (target != TargetLanguage.rust && target != TargetLanguage.verus) {
      return s"$lib::"
    }
    val style = libraryPathStyle(store)
    if (style == dataInvLibraryPaths) {
      return s"crate::libraries::$lib::"
    } else if (style == sysProofLibraryPaths) {
      return s"data_inv::libraries::$lib::"
    } else {
      return s"::$lib::"
    }
  }

  // `inRequires` and `inEnsures` say which half of a Verus contract the expression
  // is being rendered into, and are mutually exclusive (both F when it is neither --
  // e.g. a spec fn body, a datatype invariant, or a GUMBOX exec expression). They
  // select how a reference to a `&mut` parameter of the enclosing entrypoint is
  // disambiguated: `old(self)`/`old(api)` in a precondition, `final(self)`/`final(api)`
  // in a postcondition. Verus rejects a bare `self`/`api` deref in either.
  @pure def rewriteExp(rexp: Exp,

                       owner: IdPath,
                       optComponent: Option[AadlComponent],
                       context: Context.Type,

                       inRequires: B,
                       inEnsures: B,
                       target: TargetLanguage.Type,

                       tp: CRustTypeProvider,
                       aadlTypes: AadlTypes,
                       store: Store,
                       reporter: Reporter): ST = {
    return rewriteExpH(rexp, owner, optComponent, context, Map.empty, inRequires, inEnsures, target, tp, aadlTypes, store, reporter)
  }

  @pure def rewriteExpH(rexp: Exp,

                        owner: IdPath,
                        optComponent: Option[AadlComponent],
                        context: Context.Type,

                        substitutions: Map[String, String],

                        inRequires: B,
                        inEnsures: B,
                        target: TargetLanguage.Type,

                        tp: CRustTypeProvider,
                        aadlTypes: AadlTypes,
                        store: Store,
                        reporter: Reporter): ST = {
    return rewriteExpHL(rexp = rexp, owner = owner, optComponent = optComponent, context = context,
      substitutions = substitutions, inRequires = inRequires, inEnsures = inEnsures, target = target,
      alwaysOneLine = F, isTesting = F, coerceToTypeOpt = None(), enclosingQuantVars = ISZ(), inRootTriggeredBody = F,
      tp = tp, aadlTypes = aadlTypes, store = store, reporter = reporter)
  }

  // Like rewriteExp, but coerces the top-level result back to `coerceToType` when Verus would
  // otherwise leave it as `int` (widened arithmetic) -- e.g. a spec-function return expression
  // whose declared return type is a fixed-width machine type. Handled identically to call
  // arguments (both funnel through castExpToType), including the if-branch push-down.
  @pure def rewriteExpCoerce(rexp: Exp,
                             coerceToType: SAST.Typed,

                             owner: IdPath,
                             optComponent: Option[AadlComponent],
                             context: Context.Type,

                             inRequires: B,
                             inEnsures: B,
                             target: TargetLanguage.Type,

                             tp: CRustTypeProvider,
                             aadlTypes: AadlTypes,
                             store: Store,
                             reporter: Reporter): ST = {
    return rewriteExpHL(rexp = rexp, owner = owner, optComponent = optComponent, context = context,
      substitutions = Map.empty, inRequires = inRequires, inEnsures = inEnsures, target = target,
      alwaysOneLine = F, isTesting = F, coerceToTypeOpt = Some(coerceToType), enclosingQuantVars = ISZ(), inRootTriggeredBody = F,
      tp = tp, aadlTypes = aadlTypes, store = store, reporter = reporter)
  }

  @pure def rewriteExpHL(rexp: Exp,

                         owner: IdPath,
                         optComponent: Option[AadlComponent],
                         context: Context.Type,

                         substitutions: Map[String, String],

                         inRequires: B,
                         inEnsures: B,
                         target: TargetLanguage.Type,

                         alwaysOneLine: B, // don't add newlines, useful when testing
                         isTesting: B, // true when invoking from testing context

                         // when non-empty, coerce the top-level result back to this declared
                         // machine type (return-expression coercion); see castExpToType
                         coerceToTypeOpt: Option[SAST.Typed],

                         // the variables of the quantifiers around `rexp` that are not quantified in
                         // it, e.g. a data_inv_exec helper's parameters, which its contracts name as
                         // `(x as int)`: a root trigger's path may index by them (plan step 25)
                         enclosingQuantVars: ISZ[String],
                         // whether `rexp` is (part of) the body of a quantifier with a root trigger
                         // that is rendered separately, e.g. in a data_inv_exec helper's contract:
                         // its quantifiers then infer inline triggers as they do there (D5)
                         inRootTriggeredBody: B,

                         tp: CRustTypeProvider,
                         aadlTypes: AadlTypes,
                         store: Store,
                         reporter: Reporter): ST = {

    var quantifiers: Stack[String] = Stack.empty
    var expressionContainsQuantifier: B = F
    var quantifierUsedInIndexingExpr: B = F
    var appliedTrigger: B = F
    // inside the body of a quantifier with a root trigger (plan step 25, D5): a nested
    // quantifier's inline trigger then goes only on a path indexed by that quantifier's own
    // variable (isInlineTriggerTerm), else Verus may give it to the outer binder and find none for
    // the nested one
    var underRootTrigger: B = inRootTriggeredBody
    // the quantified variables that each inline trigger placed so far names (plan step 28, Z1): Verus
    // gives an inline trigger to the innermost quantifier whose variable it mentions, so a quantifier
    // over v has a manual trigger if one placed while its body was rendered mentions v
    var annotatedVars: ISZ[String] = ISZ()
    // Tracks concrete binder values while expanding C2PO quantifiers.
    var c2poQuantifierValues: Map[String, Z] = Map.empty
    var c2poQuantifierCount: Z = 0

    // How to name a `&mut` entrypoint parameter (`self`, `api`) in a Verus
    // postcondition: a bare deref is ambiguous there, so it must be wrapped in
    // `final(..)`. Preconditions are wrapped in `old(..)` at the individual use
    // sites, which have their own substitution ordering to preserve.
    @strictpure def postState(id: String): ST =
      if (target == TargetLanguage.verus && inEnsures) st"final($id)" else st"$id"

    // whether the operand `e` may carry the innermost quantifier's inline trigger in a body with a
    // root trigger (plan step 25, D5): a path indexed by that quantifier's own variable
    @pure def isInnermostTriggerTerm(e: Exp): B = {
      quantifiers.peek match {
        case Some(x) => return isInlineTriggerTerm(e, x, quantifiers.elements ++ enclosingQuantVars, store)
        case _ => return F
      }
    }

    // In a body with a root trigger (D5) the operand alone decides, not the flags its rendering set:
    // those also count the outer variables, and an earlier operand's index; a data_inv_exec
    // helper's contract names its enclosing variables as casts, which set no flags, and must still
    // get the same triggers as data_inv.  An annotation records the quantified variables its operand
    // names (annotatedVars, plan step 28)
    @pure def applyTrigger(rewrittenExp: ST, operand: Exp, posOpt: Option[Position]): ST = {
      val annotate: B =
        if (target != TargetLanguage.verus || appliedTrigger) F
        else if (underRootTrigger) isInnermostTriggerTerm(operand)
        else expressionContainsQuantifier && quantifierUsedInIndexingExpr
      if (annotate) {
        expressionContainsQuantifier = F
        quantifierUsedInIndexingExpr = F
        appliedTrigger = T
        for (x <- localVarsOf(operand)) {
          if (ops.ISZOps(quantifiers.elements).contains(x)) {
            annotatedVars = annotatedVars :+ x
          }
        }

        reporter.info(posOpt = posOpt, kind = MicrokitCodegen.toolName, message = s"Inferred trigger for '${rewrittenExp.render}'")

        return st"#[trigger] $rewrittenExp"
      } else {
        return rewrittenExp
      }
    }

    // Verus evaluates fixed-width arithmetic (binary + - * / %, and unary negation) in the
    // mathematical integer type `int` and does not auto-coerce the result back to the machine
    // type. Detect expressions whose Verus type is therefore `int`, so a cast can be inserted
    // where a machine type is required (function bodies already do this; call args need it too).
    @pure def yieldsVerusInt(e: Exp): B = {
      e match {
        case b: Exp.Binary =>
          return b.op == SAST.Exp.BinaryOp.Add || b.op == SAST.Exp.BinaryOp.Sub ||
            b.op == SAST.Exp.BinaryOp.Mul || b.op == SAST.Exp.BinaryOp.Div ||
            b.op == SAST.Exp.BinaryOp.Rem
        // Unary negation (`-x`) also widens to `int`, as do the other arithmetic/bitwise unary
        // ops; only boolean `!` (Not) stays non-`int` (and never appears in a numeric position).
        case u: Exp.Unary => return u.op != SAST.Exp.UnaryOp.Not
        // An if-expression unifies to `int` if EITHER branch is `int`: Verus widens the
        // machine-typed branch to `int` to match (widening is automatic; narrowing is not).
        // Recursing on elseExp also covers else-if chains.
        case i: Exp.If => return yieldsVerusInt(i.thenExp) || yieldsVerusInt(i.elseExp)
        case _ => return F
      }
    }

    // A fixed-width machine numeric type -- one that Verus arithmetic widens away from
    // and so must be cast back to. Recognized in BOTH the Base_Types alias form and the
    // resolved org.sireum form (a resolved param type is the latter). Unbounded
    // Integer/Real (org.sireum.Z/R) map to Verus int/real and need no cast, so excluded.
    @pure def isFixedWidthNumeric(t: SAST.Typed): B = {
      t match {
        case tn: SAST.Typed.Name =>
          tn.ids match {
            case ISZ("Base_Types", "Integer_8") => return T
            case ISZ("Base_Types", "Integer_16") => return T
            case ISZ("Base_Types", "Integer_32") => return T
            case ISZ("Base_Types", "Integer_64") => return T
            case ISZ("Base_Types", "Unsigned_8") => return T
            case ISZ("Base_Types", "Unsigned_16") => return T
            case ISZ("Base_Types", "Unsigned_32") => return T
            case ISZ("Base_Types", "Unsigned_64") => return T
            case ISZ("Base_Types", "Float_32") => return T
            case ISZ("Base_Types", "Float_64") => return T
            case ISZ("org", "sireum", "S8") => return T
            case ISZ("org", "sireum", "S16") => return T
            case ISZ("org", "sireum", "S32") => return T
            case ISZ("org", "sireum", "S64") => return T
            case ISZ("org", "sireum", "U8") => return T
            case ISZ("org", "sireum", "U16") => return T
            case ISZ("org", "sireum", "U32") => return T
            case ISZ("org", "sireum", "U64") => return T
            case ISZ("org", "sireum", "F32") => return T
            case ISZ("org", "sireum", "F64") => return T
            case _ => return F
          }
        case _ => return F
      }
    }

    // Coerces a rendered expression back to a declared machine type only when a cast is
    // actually needed: emitting Verus, the declared type is a fixed-width numeric machine
    // type, and the expression's Verus type is `int` (widened arithmetic). Used for BOTH
    // spec-function CALL ARGUMENTS (declaredType = parameter type) and function RETURN
    // EXPRESSIONS (declaredType = return type) so the two are handled identically. Otherwise
    // returns the expression unchanged (no redundant `as`).
    @pure def castExpToType(e: Exp, rendered: ST, declaredType: SAST.Typed): ST = {
      declaredType match {
        case pt: SAST.Typed.Name if target == TargetLanguage.verus && isFixedWidthNumeric(pt) && yieldsVerusInt(e) =>
          val aadlType = MicrokitTypeUtil.getAadlTypeFromSlangTypeH(pt, aadlTypes)
          val np = tp.getTypeNameProvider(aadlType)
          return castToMachine(e, rendered, np.qualifiedRustNameS)
        case _ => return rendered
      }
    }

    // Emits `argExp` at the given fixed-width machine type. For an if-expression the cast is
    // pushed into EACH branch (a branch already at the machine type is left unchanged) rather
    // than wrapping the whole `if`: Verus does not widen a machine-typed branch to `int` to
    // match an `int`-typed sibling, so an if whose branches disagree (one `int`, one machine)
    // is itself ill-typed and an outer `as` cannot repair it. Casting each branch instead makes
    // both branches the machine type so the `if` unifies. Non-if `int` expressions are wrapped
    // directly.
    @pure def castToMachine(e: Exp, rendered: ST, machineName: ISZ[String]): ST = {
      e match {
        case i: Exp.If =>
          return st"""if (${nestedRewriteExp(i.cond, None())}) {
                     |  ${castToMachine(i.thenExp, nestedRewriteExp(i.thenExp, None()), machineName)}
                     |} else {
                     |  ${castToMachine(i.elseExp, nestedRewriteExp(i.elseExp, None()), machineName)}
                     |}"""
        case _ => return if (yieldsVerusInt(e)) st"(${rendered}) as ${(machineName, "::")}" else rendered
      }
    }

    @pure def nestedRewriteExp(d: Exp, sep: Option[String]): ST = {
      val dd: Exp = d
      dd match {
        case exp: Exp.StringInterpolate =>
          if (target == TargetLanguage.C || target == TargetLanguage.C2PO) {
            exp.prefix match {
              // Native C and C2PO do not use Rust's fixed-width literal suffixes.
              case "u8" =>
                return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}"
              case "u16" =>
                return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}"
              case "s8" =>
                return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}"
              case "s16" =>
                return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}"
              case "s32" =>
                return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}"
              case x =>
                reporter.error(d.posOpt, MicrokitCodegen.toolName,
                  s"The Slang interpolate $x is not supported by R2U2 monitors (integers are signed 32-bit)")
                return st"TODO"
            }
          } else {
               exp.prefix match {
               case "u8" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}u8"
               case "u16" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}u16"
               case "u32" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}u32"
               case "u64" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}u64"

               case "s8" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}i8"
               case "s16" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}i16"
               case "s32" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}i32"
               case "s64" => return st"${(unquoteLits(exp.lits), "_INFEASIBLE")}i64"

               // TODO: verus also has u128 and s128 which slang doesn't

               // TODO: how to handle Slang's finer grained s1"0", s2"0", etc.

               case x => reporter.error(d.posOpt, MicrokitCodegen.toolName,
                    s"There is not a direct translation of the Slang interpolate $x for Rust/Verus")
               return st"TODO"
               }
          }

        case exp: Exp.Tuple => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Select =>
          exp.typedOpt match {
            case Some(m: SAST.Typed.Method) if m.owner == ISZ[String]("org", "sireum", "IS") && m.name != "size" =>
              // e.g. `nonEmpty` on an array, which the resolver accepts (Codex's review of plan step 9)
              reporter.error(exp.posOpt, MicrokitCodegen.toolName,
                s"The array operation ${m.name} is not supported for Microkit (only size is)")
              return st"TODO"
            case _ =>
          }
          val sepS: String = exp.typedOpt match {
            case Some(s: SAST.Typed.Name) =>
              exp.resOpt match {
                case Some(e: SAST.ResolvedInfo.EnumElement) =>
                  if (target == TargetLanguage.C || target == TargetLanguage.C2PO) {
                    return st"${e.name}"
                  }
                  return st"${(e.owner, "::")}::${e.name}"
                case _ => "."
              }
            case Some(s: SAST.Typed.Enum) => "::"
            case Some(m: SAST.Typed.Method) =>
              m.owner match {
                case IS("org", "sireum", "IS") =>
                  assert (m.name == "size", s"Not expecting '${m.name}' being applied to an org.sireum.IS")
                  "."
                case IS("org", "sireum", "Option") =>
                  assert (m.name == "get" || m.name == "isEmpty" || m.name == "nonEmpty", m.name)
                  "."
                case x => halt(x.string)
              }
            case Some(o: SAST.Typed.Object) =>
              o.owner match {
                case ISZ("org", "sireum", "conversions") =>
                  "NA"
                case x if o.id == "GUMBO__Library" =>
                  halt(s"Need to handle calls to GUMBO library annex functions: ${exp.prettyST.render}")
                case x =>
                  halt(s"Need to handle ${exp.prettyST.render}")
              }

            case Some(x) =>
              halt(s"Only expecting Typed.Name, Typed.Enum but found: $x")
            case _ if sep.nonEmpty => sep.get
            case _ =>
              halt(s"Infeasible: this should have been typed by now $exp")
          }

          return convertSlangMethodsToRust(exp.receiverOpt, exp.id, exp.attr, sepS)

        case exp: Exp.Binary =>
          val (leftOpOpt, leftPosOpt): (Option[String], Option[Position]) = exp.left match {
            case left: Exp.Binary => (Some(left.op), left.posOpt)
            case _ => (None(), None())
          }
          val (rightOpOpt, rightPosOpt): (Option[String], Option[Position]) = exp.right match {
            case right: Exp.Binary => (Some(right.op), right.posOpt)
            case _ => (None(), None())
          }

          return BinaryPrettyST(
            slangParentOp = exp.op, parentPos = exp.posOpt,
            left = applyTrigger(nestedRewriteExp(exp.left, sep), exp.left, exp.left.posOpt), leftSlangOp = leftOpOpt, isLeftIf = exp.left.isInstanceOf[Exp.If],
            leftEndsWithQuant = endsWithVerusQuant(exp.left), leftPos = leftPosOpt,
            right = applyTrigger(nestedRewriteExp(exp.right, sep), exp.right, exp.right.posOpt), rightSlangOp = rightOpOpt, isRightIf = exp.right.isInstanceOf[Exp.If], rightPos = rightPosOpt)

        case exp: Exp.Invoke =>
          if (target == TargetLanguage.C && exp.ident.id.value == "get" &&
            exp.args.size == 1 && exp.receiverOpt.nonEmpty) {
            exp.receiverOpt.get.typedOpt match {
              case Some(SAST.Typed.Name(SAST.Typed.optionName, _, _)) =>
                return st"${nestedRewriteExp(exp.receiverOpt.get, None())}[${nestedRewriteExp(exp.args(0), None())}]"
              case _ =>
            }
          }
          GclResolver.getIndexingTypeFingerprints(store).get(exp.ident.id.value) match {
            case Some(indexingType) =>
              // bounded array index. The Z literals are wrapped in calls to the indexing type's fingerprint method
              // for Slang.  For Rust, use the raw Z literal to index into the array
              assert (exp.args.size == 1 && exp.args(0).typedOpt.get == SAST.Typed.Name(ISZ("org", "sireum", "Z"), SAST.Typed.noRType, ISZ()))
              return nestedRewriteExp(exp.args(0), None())
            case _ =>
              val args: ISZ[ST] = for(arg <- exp.args) yield nestedRewriteExp(arg, None())

              if (isUnitConversionOperation(exp)) {
                assert(args.size == 1)

                // unit type conversion (e.g. conversions.U8.toU16(v))

                val toType: SAST.Typed.Name = getUnitConversionToType(exp).get

                if (toType.ids == ISZ("org", "sireum", "Z")) {
                  reporter.error(exp.posOpt, MicrokitCodegen.toolName, "Unbounded integer string interpolates are not supported for Microkit")
                  return st"INVALID"
                } else {
                  val aadlType = MicrokitTypeUtil.getAadlTypeFromSlangTypeH(toType, aadlTypes)

                  val np = tp.getTypeNameProvider(aadlType)

                  if (target == TargetLanguage.C) {
                    return st"((${(np.qualifiedRustNameS, "::")}) (${args(0)}))"
                  } else {
                    return st"((${args(0)}) as ${(np.qualifiedRustNameS, "::")})"
                  }
                }
              } else {

                @pure def genMethodCall(): ST = {
                  exp.attr match {
                    case SAST.ResolvedAttr(Some(m: SAST.ResolvedInfo.Method), Some(t)) =>
                      // Cast each argument back to the callee's declared machine type where
                      // Verus would have widened it to `int` (see castExpToType).
                      val paramTypes: ISZ[SAST.Typed] = m.tpeOpt match {
                        case Some(f) => f.args
                        case _ => ISZ()
                      }
                      val cargs: ISZ[ST] = for (k <- z"0" until args.size) yield
                        (if (k < paramTypes.size) castExpToType(exp.args(k), args(k), paramTypes(k)) else args(k))
                      m.owner match {
                        case ISZ(aadlPackageName, "GUMBO__Library") =>
                          // making a call to a gumbo library annex function

                          val id: String = s"${exp.ident.id.value}${if (target == TargetLanguage.verus) "_spec" else ""}"

                          if (m.owner == owner) {
                            return st"$id(${(cargs, ", ")})"
                          } else {
                            val crate = libraryCallPrefix(aadlPackageName, target, store)
                            return st"$crate$id(${(cargs, ", ")})"
                          }
                        case _ =>
                          val id = exp.ident.id.value

                          optComponent match {
                            case Some(component) =>
                              if (component.classifier == m.owner) {
                                if(target == TargetLanguage.rust || target == TargetLanguage.C) {
                                  // Call a local executable function.
                                  return st"$id(${(cargs, ", ")})"
                                } else {
                                  // emitting Verus
                                  context match {
                                    case Context.integration_constraint =>
                                      // emitting Verus in bridge/api so use fully qualified name to components crate
                                      return st"crate::component::${CRustComponentPlugin.appModuleName(component)}::$id(${(cargs, ", ")})"
                                    case Context.datatype_invariant =>
                                      // datatype invariants should only be calling library functions
                                      halt("Probably infeasible: datatype invariant calling a subclause function")
                                    case _ =>
                                      return st"$id(${(cargs, ", ")})"
                                  }
                                }
                              } else {
                                halt(s"Diff: ${component.classifier} -- ${m.owner}")
                              }
                            case _ =>
                              if (m.owner == owner) {
                                // A system-level GUMBO function calling a sibling system-level function.
                                // Both are emitted side by side (runtime observer functions, or the
                                // system proof crate's spec fns), so the call is unqualified.
                                return st"$id(${(cargs, ", ")})"
                              } else {
                                halt(exp.string)
                              }
                          }
                      }
                    case _ =>
                      halt(s"invoke not resolved: $exp")
                  }
                }

                exp.attr.resOpt match {
                  case Some(m: SAST.ResolvedInfo.Method) if m.owner == ISZ("org", "sireum") && m.id == "IS" =>

                    @pure def isThreadSingleton(e: Exp): B = {
                      optComponent match {
                        case Some(component) =>
                          e match {
                            case Exp.Select(None(), id, _) =>
                              val classifier = StringUtil.sanitizeName(component.classifier(component.classifier.lastIndex))
                              val path = st"${(ops.ISZOps(component.path).drop(1), "_")}".render

                              return s"${classifier}_$path" == id.value
                            case _ => return F
                          }
                        case _ => return F
                      }
                    }

                    val receiverOpt: Option[Exp] =
                      exp.receiverOpt match {
                        case Some(ro) if isThreadSingleton(ro) =>
                          // drop the fully qualified reference to the Slang singleton object
                          None()
                        case Some(ro) => Some(ro)//Some(nestedRewriteExp(ro, None()))
                        case  _ => None()
                      }

                    val fname: ST =
                      if (exp.ident.id.value == "apply") {
                        assert(receiverOpt.nonEmpty, "What is being applied?")
                        nestedRewriteExp(receiverOpt.get, None())
                      } else {
                        exp.ident.attr.resOpt match {
                          case Some(v: SAST.ResolvedInfo.Var)
                            if target == TargetLanguage.verus && receiverOpt.isEmpty &&
                              context != Context.library_function && context != Context.subclause_function =>
                            // state var or port being used in GUMBOX context

                            substitutions.get(exp.ident.id.value) match {
                              case Some(s) => st"${s}"
                              case _ =>
                                st"${postState("self")}.${exp.ident.id.value}"
                            }
                          case Some(v: SAST.ResolvedInfo.LocalVar)
                            if context == Context.library_function || context == Context.subclause_function =>
                            // param
                            st"${exp.ident.id.value}"
                          case x =>
                            convertSlangMethodsToRust(receiverOpt = exp.receiverOpt, id = exp.ident.id, attr = exp.attr, separator = ".")
                        }

                      }
                    if (exp.ident.id.value == "IS") {
                      // array construction
                      if (target == TargetLanguage.C) {
                        halt("Array construction is not supported in C R2U2 helper functions")
                      }
                      m.tpeOpt.get.ret.asInstanceOf[SAST.Typed.Name].args(0).asInstanceOf[SAST.Typed.Name].ids match {
                        case ISZ("org", "sireum", "Z") =>
                          // unbounded array construction
                          halt("Need to handle unbounded array constructions")
                        case ids =>
                          // bounded array construction

                          return st"[${(args, ", ")}]"
                      }
                    } else {
                      // array indexing expression
                      if (!appliedTrigger && expressionContainsQuantifier) {
                        quantifierUsedInIndexingExpr = T
                      }
                      // C2PO array indices must be static numerals within the fixed array bounds.
                      if (target == TargetLanguage.C2PO) {
                        var indices: ISZ[ST] = ISZ()
                        for (arg <- exp.args) {
                          val value: Z = GumboC2POUtil.getStaticValue(arg, c2poQuantifierValues, aadlTypes, store) match {
                            case Some(value) =>
                              val array: SAST.Exp = if (exp.ident.id.value == "apply") receiverOpt.get else exp.ident
                              GumboC2POUtil.getArrayType(array, aadlTypes, store) match {
                                case Some(arrayType) if value < 0 || value >= arrayType.size =>
                                  halt(s"R2U2 monitor array index $value is outside 0..${arrayType.size - 1}")
                                case _ =>
                              }
                              value
                            case _ => halt("R2U2 monitors require statically resolvable array indices")
                          }
                          indices = indices :+ st"$value"
                        }
                        return st"$fname[${(indices, ", ")}]"
                      }
                      return st"$fname[${(args, ", ")}]"
                    }
                  case _ =>
                    // normal method invocation
                    return genMethodCall()
                }
              }
          }

        case exp: Exp.Ident =>
          exp.resOpt match {
            case Some(x: SAST.ResolvedInfo.Var) =>
              if (target == TargetLanguage.verus && inRequires) {
                return st"old(self).${exp.id.prettyST}"
              }
              // A substitution (e.g. a composition port/state-var alias mapped to an
              // api.get_*() call) applies in both Verus and exec/GUMBOX contexts --
              // the system-assertion monitor is exec (target == TargetLanguage.rust) yet still needs its
              // aliases resolved. Without a substitution, fall back to a bare
              // reference (exec/C2PO) or `self.<field>` (Verus state var).
              substitutions.get(exp.id.value) match {
                case Some(sub) => return st"$sub"
                case _ =>
              if (target == TargetLanguage.rust || target == TargetLanguage.C || target == TargetLanguage.C2PO) {
                    return st"${exp.id.prettyST}"
                  } else {
                    return st"${postState("self")}.${exp.id.prettyST}"
                  }
              }
            case Some(x: SAST.ResolvedInfo.LocalVar) =>
              if (target == TargetLanguage.verus && ops.ISZOps(quantifiers.elements).contains(x.id) && !appliedTrigger) {
                expressionContainsQuantifier = T
              } else if (target == TargetLanguage.C2PO) {
                // Substitute the current value during static quantifier expansion.
                c2poQuantifierValues.get(x.id) match {
                  case Some(value) => return st"$value"
                  case _ =>
                }
              }
              return exp.id.prettyST
            case _ =>
              if (exp.id.value == "api" && inRequires) {
                return st"old(${exp.id.prettyST})"
              } else if (exp.id.value == "api") {
                return postState(exp.id.value)
              } else {
                return exp.id.prettyST
              }
          }
        case exp: Exp.Input =>
          exp.exp match {
            case id: Exp.Ident =>
              if (target == TargetLanguage.C) {
                return nestedRewriteExp(id, None())
              } else {
                return st"old(self).${exp.exp.prettyST}"
              }
            case _ =>
              halt(s"Only expecting Ident to be wrapped in In(): ${exp.exp}")
          }
        case exp: Exp.If =>
          if (target == TargetLanguage.C2PO) {
            (exp.thenExp.typedOpt, exp.elseExp.typedOpt) match {
              case (Some(SAST.Typed.Name(ISZ("org", "sireum", "B"), _, _)),
                    Some(SAST.Typed.Name(ISZ("org", "sireum", "B"), _, _))) =>
                val cond = nestedRewriteExp(exp.cond, None())
                return st"((($cond) && (${nestedRewriteExp(exp.thenExp, sep)})) || (!($cond) && (${nestedRewriteExp(exp.elseExp, sep)})))"
              case _ => halt("R2U2 monitors only support conditional expressions with Boolean branches")
            }
          } else if (target == TargetLanguage.C) {
            return st"((${nestedRewriteExp(exp.cond, None())}) ? (${nestedRewriteExp(exp.thenExp, None())}) : (${nestedRewriteExp(exp.elseExp, None())}))"
          } else {
            // rust/verus requires curly braces
            return st"""if (${nestedRewriteExp(exp.cond, None())}) {
                       |  ${nestedRewriteExp(exp.thenExp, None())}
                       |} else {
                       |  ${nestedRewriteExp(exp.elseExp, None())}
                       |}"""
          }
        // the number itself: Slang's printer writes z"..." for a value outside Int, which no target reads
        case exp: Exp.LitZ => return st"${exp.value}"
        case exp: Exp.LitB => return if (exp.value) st"true" else st"false"

        case exp: Exp.Unary =>
          val paren: B = exp.exp match {
            case _: Exp.Ident => F
            // TODO rust primitives?
            case _ => T
          }
          val op = convertUnaryOp(exp.op)
          val rrexp = nestedRewriteExp(exp.exp, sep)
          return if (paren) st"$op($rrexp)" else st"$op$rrexp"

        case exp: Exp.UnaryTemporal =>
          val op = convertUnaryTemporalOp(exp.op)
          val rrexp = nestedRewriteExp(exp.exp, sep)
          return st"$op${exp.intvl}($rrexp)"

        case exp: Exp.BinaryTemporal =>
          val op = convertBinaryTemporalOp(exp.op)
          return st"((${nestedRewriteExp(exp.left, sep)}) $op${exp.intvl} (${nestedRewriteExp(exp.right, sep)}))"

        case exp: Exp.QuantRange =>
          assert (exp.fun.params.size == 1 && exp.fun.params(0).idOpt.nonEmpty, "only expecting a single named quantified variable")
          assert (exp.fun.exp.isInstanceOf[SAST.Stmt.Expr], s"Unexpected quantified expression: ${exp.fun.exp.prettyST.render}")

          val param = exp.fun.params(0).idOpt.get.value
          val bodyExp = exp.fun.exp.asInstanceOf[SAST.Stmt.Expr].exp

          if (target == TargetLanguage.C2PO) {
            val quantifierId: Z = c2poQuantifierCount
            c2poQuantifierCount = c2poQuantifierCount + 1
            val binder: String =
              if (ops.ISZOps(quantifiers.elements).contains(param)) s"${param}_${quantifierId}"
              else param
            val aggregate: String =
              if (exp.isForall) "foreach" else "forsome"

            val (lo, lastIndexOpt, rewrittenBody, directArrayOpt) = GumboC2POUtil.getQuantRange(
              exp, param, binder, bodyExp, c2poQuantifierValues, aadlTypes, store)

            // All/Exists(0 until example.size)(...) becomes foreach/forsome(i:api_example)(...) and
            // All/Exists(0 to example.size-1)(...) becomes foreach/forsome(i:api_example)(...)
            directArrayOpt match {
              case Some(array) =>
                val collection: ST = nestedRewriteExp(array, None())
                quantifiers = quantifiers.push(param)
                val body: ST = nestedRewriteExp(rewrittenBody, None())
                quantifiers = quantifiers.pop.get._2

                val range: ST = lastIndexOpt match {
                  case Some(last) => st"$collection[$lo..$last]"
                  case _ => collection
                }
                return st"$aggregate($binder:$range)($body)"
              case _ =>
            }

            // Expands indices if required as C2PO indices must be numerals (i.e., not variables).
            // For example, (examples(i) <= examples(i+1)) becomes (examples(0) <= examples(1)), etc.
            val oldValues: Map[String, Z] = c2poQuantifierValues
            quantifiers = quantifiers.push(param)
            var bodies: ISZ[ST] = ISZ()
            for (index <- lo to lastIndexOpt.get) {
              c2poQuantifierValues = c2poQuantifierValues + param ~> index
              bodies = bodies :+ nestedRewriteExp(bodyExp, None())
            }
            quantifiers = quantifiers.pop.get._2
            c2poQuantifierValues = oldValues
            val result: String = s"${param}_result_${quantifierId}"
            return st"$aggregate($result:{${(bodies, ",")}})($result)"
          }

          val lo = nestedRewriteExp(exp.lo, None())
          val hi = nestedRewriteExp(exp.hi, None())

          // A data invariant's quantifier whose variable gives no trigger at its own level gets a
          // root trigger, the path nestedTriggerOpt finds through the quantifiers nested in it
          // (plan step 25, D2/D3).  Any other quantifier may get a call as its root trigger after
          // its body is rendered (plan step 28, below).
          val rootTriggerOpt: Option[SAST.Exp] =
            if (target == TargetLanguage.verus && context == Context.datatype_invariant && !ownLevelTrigger(param, bodyExp))
              nestedTriggerOpt(exp, quantifiers.elements ++ enclosingQuantVars, store)
            else None()

          // Trigger inference is per quantifier: each quantifier's body gets its own
          // trigger, and the enclosing expression's inference state is restored after it.
          val (savedContainsQuantifier, savedUsedInIndexingExpr, savedAppliedTrigger) =
            (expressionContainsQuantifier, quantifierUsedInIndexingExpr, appliedTrigger)
          val savedUnderRootTrigger = underRootTrigger

          quantifiers = quantifiers.push(param)
          // With a root trigger, the binder gets no inline trigger (R2): its trigger and its body
          // are rendered with inference at this level off (applyTrigger and both flag setters
          // check appliedTrigger), also for the bounds of a quantifier nested in the body, which
          // are rendered in this state; a nested quantifier's body infers its own as before.
          var rootTriggerST: Option[ST] = None()
          rootTriggerOpt match {
            case Some(t) =>
              expressionContainsQuantifier = F
              quantifierUsedInIndexingExpr = F
              appliedTrigger = T
              rootTriggerST = Some(nestedRewriteExp(t, None()))
            case _ =>
          }
          expressionContainsQuantifier = F
          quantifierUsedInIndexingExpr = F
          appliedTrigger = rootTriggerOpt.nonEmpty
          if (rootTriggerOpt.nonEmpty) {
            underRootTrigger = T
          }
          val annotatedStart: Z = annotatedVars.size
          val body = nestedRewriteExp(bodyExp, None())
          // A call as the root trigger (plan step 28, option Z): when no trigger is the binder's yet
          // (Z1: no root trigger, and no inline one placed in its body, at any depth, names it), the
          // first call callTriggerOpt finds (Z2, Z3), rendered as the body renders it, inference off
          if (target == TargetLanguage.verus && rootTriggerOpt.isEmpty) {
            var named: B = F
            for (k <- annotatedStart until annotatedVars.size) {
              if (annotatedVars(k) == param) {
                named = T
              }
            }
            val ownerOpt: Option[IdPath] = optComponent match {
              case Some(c) => Some(c.classifier)
              case _ => None()
            }
            val callOpt: Option[SAST.Exp.Invoke] =
              if (named) None()
              else callTriggerOpt(v = param, body = bodyExp, enclosing = quantifiers.elements ++ enclosingQuantVars,
                ownerOpt = ownerOpt, allowParams = context == Context.library_function || context == Context.subclause_function,
                inDataInv = context == Context.datatype_invariant, store = store)
            callOpt match {
              case Some(call) =>
                expressionContainsQuantifier = F
                quantifierUsedInIndexingExpr = F
                appliedTrigger = T
                val callST = nestedRewriteExp(call, None())
                reporter.info(posOpt = call.posOpt, kind = MicrokitCodegen.toolName, message = s"Inferred trigger for '${callST.render}'")
                // parenthesized: Verus reads `#![trigger ::Lib::f(..)]` as the path `trigger::Lib::f`
                rootTriggerST = Some(st"($callST)")
              case _ =>
            }
          }
          quantifiers = quantifiers.pop.get._2
          underRootTrigger = savedUnderRootTrigger

          expressionContainsQuantifier = savedContainsQuantifier
          quantifierUsedInIndexingExpr = savedUsedInIndexingExpr
          appliedTrigger = savedAppliedTrigger

          if (target == TargetLanguage.verus) {
            val quantType: String = if (exp.isForall) "forall" else "exists"

            // the range guard is joined to the body by `==>` (forall) or `&&` (exists)
            val guardOp: String = if (exp.isForall) Exp.BinaryOp.CondImply else Exp.BinaryOp.CondAnd
            val op: String = convertBinaryOp(guardOp)

            val range = st"$lo <= $param ${if (exp.hiExact) "<=" else "<"} $hi"

            // The body is the guard op's right operand, so it needs parens when its top-level
            // op binds looser than the guard op -- e.g. an `exists` body `A || B` must be
            // emitted as `range && (A || B)`, not `range && A || B`, which Verus parses as
            // `(range && A) || B`.  A body op at the guard op's own level needs none: `==>`
            // is right-associative, and `range && A && B` means the same either way.
            val parenBody: B = bodyExp match {
              case b: Exp.Binary => targetPrecedenceLevel(b.op) > targetPrecedenceLevel(guardOp)
              case _ => F
            }

            val rootTrigger: ST = rootTriggerST match {
              case Some(t) => st" #![trigger $t]"
              case _ => st""
            }
            return st"$quantType|$param:int|$rootTrigger $range $op ${if (parenBody) st"($body)" else body}"
          } else if (target == TargetLanguage.rust) {
            return st"""($lo..${if (exp.hiExact) "=" else ""}$hi).${if(exp.isForall) "all" else "any"}(|${param}| $body)"""
          } else {
            halt("Quantified expressions are not supported in C R2U2 helper functions")
          }

        case exp: Exp.LitC => 
          if (target == TargetLanguage.C || target == TargetLanguage.C2PO) {
               return st"${exp.value.toZ}" // Native C and C2PO represent chars numerically here.
          } else {
               return exp.prettyST
          }

        case exp: Exp.InvokeNamed => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Old => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Result => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.LitF32 =>
          if (target == TargetLanguage.C) {
            return st"${exp.value}f"
          } else {
            halt(s"$exp : ${exp.posOpt}")
          }
        case exp: Exp.LitF64 =>
          if (target == TargetLanguage.C) {
            return st"${exp.value}"
          } else {
            halt(s"$exp : ${exp.posOpt}")
          }
        case exp: Exp.LitR => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.LitString => halt(s"$exp : ${exp.posOpt}")


        // currently not expecting the following expressions in gumbo
        case exp: Exp.At => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.ForYield => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Super => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Quant => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.AssumeAgree => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.LoopIndex => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Labeled => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.InfoFlowInvariant => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.StateSeq => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.This =>
          // a data invariant's receiver: its predicate's parameter (GumboRustDataInv)
          substitutions.get("this") match {
            case Some(recv) if context == Context.datatype_invariant => return st"$recv"
            case _ => halt(s"$exp : ${exp.posOpt}")
          }
        case exp: Exp.Eta => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Sym => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.StrictPureBlock => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.RS => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.Fun => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.AssertAgree => halt(s"$exp : ${exp.posOpt}")
        case exp: SAST.ProofAst.StepId => halt(s"$exp : ${exp.posOpt}")
        case exp: Exp.TypeCond => halt(s"$exp : ${exp.posOpt}")
      }
    } // end nestedRewriteExp


    @pure def convertSlangMethodsToRust(receiverOpt: Option[SAST.Exp], id: SAST.Id, attr: SAST.ResolvedAttr, separator: String): ST = {
      attr.resOpt match {
        case Some(_: SAST.ResolvedInfo.Var) =>
          // a record field, even one named like a collection or Option method (`size`, `get`,
          // `isEmpty`, `nonEmpty`): a selection, not a method call (Codex step 1 review)
          return st"${receiverOptST(receiverOpt = receiverOpt, sep = separator)}${id.value}"
        case _ =>
      }
      // TOOD: should be using the resolved attr info of the expression rather than string matching
      id.value match {
        case "get" =>
          return st"${receiverOptST(receiverOpt, separator)}unwrap()"
        case "isEmpty" =>
          return st"${receiverOptST(receiverOpt, separator)}is_none()"
        case "nonEmpty" =>
          return st"${receiverOptST(receiverOpt, separator)}is_some()"
        case "size" =>
          return st"${receiverOptST(receiverOpt, separator)}len()"
        case _ =>
          val fq: ST = attr match {
            case SAST.ResolvedAttr(Some(m: SAST.ResolvedInfo.Method), Some(t)) =>
              optComponent match {
                case Some(component) =>
                  if (component.classifier == m.owner) {
                    if(target == TargetLanguage.rust) {
                      // emitting GUMBOX, call local GUMBOX function
                      st""
                    } else {
                      // emitting Verus
                      context match {
                        case Context.integration_constraint =>
                          // emitting Verus in bridge/api so use fully qualified name to components crate
                          st"crate::component::${CRustComponentPlugin.appModuleName(component)}::"
                        case Context.datatype_invariant =>
                          // datatype invariants should only be calling library functions
                          halt("Probably infeasible: datatype invariant calling a subclause function")
                        case _ => st""
                      }
                    }
                  } else {
                    st"${receiverOptST(receiverOpt = receiverOpt, sep = separator)}"
                  }
                case _ =>
                  st"${receiverOptST(receiverOpt = receiverOpt, sep = separator)}"
              }
            case _ =>
              st"${receiverOptST(receiverOpt = receiverOpt, sep = separator)}"
          }
          return st"${fq}${id.value}"
      }
    }

    @pure def receiverOptST(receiverOpt: Option[Exp], sep: String): Option[ST] = {
      if (receiverOpt.isEmpty) {
        return None()
      }
      receiverOpt.get match {
        case exp: Exp.This =>
          // a data invariant's receiver, e.g. the SysML frontend's indexed `(this).a(i)`
          substitutions.get("this") match {
            case Some(recv) if context == Context.datatype_invariant => return Some(st"$recv$sep")
            case _ => halt("Not expecting 'this' in a gumbo contract")
          }
        case exp =>
          return (
            if (Exp.shouldParenthesize(exp)) Some(st"(${nestedRewriteExp(exp, Some(sep))})$sep")
            else Some(st"${nestedRewriteExp(exp, Some(sep))}$sep"))
      }
    }

    @pure def unquoteLit(lit: Exp.LitString): String = {
      return ops.StringOps(lit.value).replaceAllLiterally("\"", "")
    }

    @pure def unquoteLits(lits: ISZ[Exp.LitString]): ISZ[String] = {
      return for(l <- lits) yield unquoteLit(l)
    }

    @pure def convertUnaryOp(op: Exp.UnaryOp.Type): String = {
      op match {
        case Exp.UnaryOp.Not => return "!"
        case Exp.UnaryOp.Minus => 
          if (target == TargetLanguage.C2PO){
               halt("Unary op '-' is not supported by R2U2 monitors")
          } else {
               return "-"
          }
        case Exp.UnaryOp.Plus =>
          if (target == TargetLanguage.C) {
            return "+"
          } else {
            halt(s"what is the rust equiv of $op")
          }
        case Exp.UnaryOp.Complement => 
          if (target == TargetLanguage.C || target == TargetLanguage.C2PO){
               return "~"
          } else {
               halt(s"what is the rust equiv of $op")
          }
      }
    }

    @pure def convertUnaryTemporalOp(op: Exp.UnaryTemporalOp.Type): String = {
      if (target != TargetLanguage.C2PO){
          halt(s"Temporal Operator $op is only supported in R2U2 monitors.")
      }
      op match {
        case Exp.UnaryTemporalOp.Future => return "F"
        case Exp.UnaryTemporalOp.Globally => return "G"
        case Exp.UnaryTemporalOp.Once => return "O"
        case Exp.UnaryTemporalOp.Historically => return "H"
      }
    }

    @pure def convertBinaryTemporalOp(op: Exp.BinaryTemporalOp.Type): String = {
      if (target != TargetLanguage.C2PO) {
        halt(s"Temporal Operator $op is only supported in R2U2 monitors.")
      }
      op match {
        case Exp.BinaryTemporalOp.Until => return "U"
        case Exp.BinaryTemporalOp.Release => return "R"
        case Exp.BinaryTemporalOp.Since => return "S"
        case Exp.BinaryTemporalOp.Trigger => return "T"
      }
    }

    @pure def shouldParenthesize(slangParentOp: String,
                                 slangChildOp: String, isRightChild: B): B = {
      // The decision depends only on the target language's precedence: the child is an
      // operand of the parent in the Slang AST, so it needs parens exactly when the target
      // would otherwise group it differently.  Slang's precedence must not be consulted --
      // Slang orders operators by their first character, so e.g. && binds tighter than |
      // in Slang but looser than | in Rust, and `(a && b) | c` would be emitted as
      // `a && b | c`, which Rust parses as `a && (b | c)`.
      val targetParentPrecedence: Z = targetPrecedenceLevel(slangParentOp)
      val targetChildPrecedence: Z = targetPrecedenceLevel(slangChildOp)

      // rust requires comparison expressions to be explicitly parenthesized
      slangChildOp match {
        case Exp.BinaryOp.Eq => return T
        case Exp.BinaryOp.Ne => return T
        case Exp.BinaryOp.Le => return T
        case Exp.BinaryOp.Lt => return T
        case Exp.BinaryOp.Ge => return T
        case Exp.BinaryOp.Gt => return T
        case BinaryOpCust.BiImplication => return T
        case "!==" => return T
        case _ =>
      }

      // Verus doesn't support & and | so those are converted to && and ||. The non-short
      // circuit version have higher precedence than their short circuit counter-parts in
      // rust so we need to parenthesize the child
      if (target == TargetLanguage.verus){
          if (slangChildOp == Exp.BinaryOp.And || slangChildOp == Exp.BinaryOp.Or){
               return T
          }
      }

      if (targetChildPrecedence > targetParentPrecedence) {
        // the child's target op binds looser than the parent's target op
        return T
      } else if (targetChildPrecedence == targetParentPrecedence) {
        // same precedence in the target so may need parens due to
        // associativity
        // C2PO declares all of its binary precedence levels left-associative, including ->.
        var isParentRightAssoc: B = F
        if (target != TargetLanguage.C2PO) {
          slangParentOp match {
            case Exp.BinaryOp.Imply => isParentRightAssoc = T
            case Exp.BinaryOp.CondImply => isParentRightAssoc = T
            case _ =>
          }
        }
        return isRightChild != isParentRightAssoc
      } else {
        // the child's target op binds tighter than the parent's target op
        return F
      }
    }

    // The precedence level of the target op that convertBinaryOp emits for a Slang op
    // (Verus emits & and | as && and ||)
    @pure def targetPrecedenceLevel(slangOp: String): Z = {
      if (target == TargetLanguage.C2PO) {
        return c2poPrecedenceLevel(slangOp)
      } else if (target == TargetLanguage.verus && slangOp == Exp.BinaryOp.And) {
        return rustPrecedenceLevel(Exp.BinaryOp.CondAnd)
      } else if (target == TargetLanguage.verus && slangOp == Exp.BinaryOp.Or) {
        return rustPrecedenceLevel(Exp.BinaryOp.CondOr)
      } else {
        return rustPrecedenceLevel(slangOp)
      }
    }

    @pure def convertBinaryOp(op: String): String = {
      op match {
        case Exp.BinaryOp.Add => return "+"
        case Exp.BinaryOp.Sub => return "-"
        case Exp.BinaryOp.Mul => return "*"
        case Exp.BinaryOp.Div => return "/"
        case Exp.BinaryOp.Rem => return "%"
        case Exp.BinaryOp.Eq => return "=="
        case Exp.BinaryOp.Ne => return "!="
        case Exp.BinaryOp.Shl => 
          if(target == TargetLanguage.C2PO){
               halt("Binary op '<<' is not supported by R2U2 monitors")
          } else {
               return "<<"
          }
        case Exp.BinaryOp.Shr => 
          if(target == TargetLanguage.C2PO){
               halt("Binary op '>>' is not supported by R2U2 monitors")
          } else {
               return ">>"
          }
        case Exp.BinaryOp.Lt => return "<"
        case Exp.BinaryOp.Le => return "<="
        case Exp.BinaryOp.Gt => return ">"
        case Exp.BinaryOp.Ge => return ">="
        case Exp.BinaryOp.Xor => return "^"
        case Exp.BinaryOp.CondAnd => return "&&"
        case Exp.BinaryOp.CondOr => return "||"
        case Exp.BinaryOp.And =>
          if (target == TargetLanguage.verus){
               return "&&"
          } else {
               return "&"
          }
        case Exp.BinaryOp.Or => // |
          if (target == TargetLanguage.verus){
               return "||"
          } else {
               return "|"
          }
        case Exp.BinaryOp.Imply => // __>:
          if (target == TargetLanguage.C2PO){
               return "->"
          } else {
               return "==>"
          }
        case Exp.BinaryOp.CondImply =>
          if (target == TargetLanguage.C2PO){
               return "->"
          } else {
               return "==>"
          }
        case "->:" => halt(s"Not expecting '->:', it should have been converted to ${Exp.BinaryOp.Imply} at the AIR level")
        case "-->:" => halt(s"Not expecting '-->:', it should have been converted to ${Exp.BinaryOp.CondImply} at the AIR level")

        // will the following ever appear in a gumbo expression?
        case Exp.BinaryOp.Equiv => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.EquivUni => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.Inequiv => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.InequivUni => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.FpEq => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.FpNe => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.Ushr => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.Append => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.Prepend => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.AppendAll => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.RemoveAll => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.MapsTo => halt(s"what is the rust equiv of $op")
        case Exp.BinaryOp.Arrow => halt(s"what is the rust equiv of $op")

        case _ => halt(s"Wasn't expecting $op")
      }
    }

    // https://doc.rust-lang.org/reference/expressions.html#r-expr.precedence
    // https://verus-lang.github.io/verus/guide/spec-operator-precedence.html
    def rustPrecedenceLevel(op: String): Z = {
      op match {
        //                                               Verus Op | Associativity
        case Exp.BinaryOp.Mul => return 3 //             *          left
        case Exp.BinaryOp.Div => return 3 //             /          left
        case Exp.BinaryOp.Rem => return 3 //             %          left

        case Exp.BinaryOp.Add => return 4 //             +          left
        case Exp.BinaryOp.Sub => return 4 //             -          left

        case Exp.BinaryOp.Shl => return 5 //             <<         left
        case Exp.BinaryOp.Shr => return 5 //             >>         left

        case Exp.BinaryOp.And => return 6 //             &          left

        case Exp.BinaryOp.Xor => return 7 //             ^          left

        case Exp.BinaryOp.Or => return 8 //              |          left

        case Exp.BinaryOp.Eq => return 9 //              ==         requires parens
        case Exp.BinaryOp.Ne => return 9 //              !=         requires parens
        case Exp.BinaryOp.Lt => return 9 //              <          requires parens
        case Exp.BinaryOp.Le => return 9 //              <=         requires parens
        case Exp.BinaryOp.Gt => return 9 //              >          requires parens
        case Exp.BinaryOp.Ge => return 9 //              >=         requires parens

        case Exp.BinaryOp.CondAnd => return 10 //        &&         left

        case Exp.BinaryOp.CondOr => return 11 //         ||         left

        case Exp.BinaryOp.CondImply => return 12 //      ==>        right
        case Exp.BinaryOp.Imply => return 12 //          NA         right

        case BinaryOpCust.CondImplLeft => return 13 //   <==        left

        case BinaryOpCust.BiImplication => return 14 //  <==>       requires parens

        case _ => halt(s"Infeasible binary operator for Rust: $op")
      }
    }

    // C2PO binary precedence from https://github.com/R2U2/r2u2/blob/develop/compiler/c2po/parse_c2po.py.
    def c2poPrecedenceLevel(op: String): Z = {
      op match {
        case Exp.BinaryOp.Mul => return 3 //             *          left
        case Exp.BinaryOp.Div => return 3 //             /          left
        case Exp.BinaryOp.Rem => return 3 //             %          left

        case Exp.BinaryOp.Add => return 4 //             +          left
        case Exp.BinaryOp.Sub => return 4 //             -          left

        case Exp.BinaryOp.Shl => return 5 //             <<         left
        case Exp.BinaryOp.Shr => return 5 //             >>         left

        case Exp.BinaryOp.Lt => return 6 //              <          left
        case Exp.BinaryOp.Le => return 6 //              <=         left
        case Exp.BinaryOp.Gt => return 6 //              >          left
        case Exp.BinaryOp.Ge => return 6 //              >=         left

        case Exp.BinaryOp.Eq => return 7 //              ==         left
        case Exp.BinaryOp.Ne => return 7 //              !=         left

        case Exp.BinaryOp.And => return 8 //             &          left

        case Exp.BinaryOp.Xor => return 9 //             ^          left

        case Exp.BinaryOp.Or => return 10 //             |          left

        case Exp.BinaryOp.CondAnd => return 12 //        &&         left

        case Exp.BinaryOp.CondOr => return 13 //         ||         left

        case Exp.BinaryOp.Imply => return 14 //          ->         left
        case Exp.BinaryOp.CondImply => return 14 //      ->         left

        case _ => halt(s"Infeasible binary operator for R2U2 monitors: $op")
      }
    }

    // A Verus quantifier's body extends as far right as possible, so a left operand whose
    // rendering ends in a quantifier (the quantifier itself, or a binary whose right operand
    // ends in one) would otherwise capture the parent op and its right operand -- e.g.
    // `(forall|i| A) ==> B` must not be emitted as `forall|i| A ==> B`.  A right operand
    // ending in a quantifier is safe: nothing follows it.
    @pure def endsWithVerusQuant(e: Exp): B = {
      if (target != TargetLanguage.verus) {
        return F
      }
      e match {
        case _: Exp.QuantRange => return T
        case b: Exp.Binary => return endsWithVerusQuant(b.right)
        case _ => return F
      }
    }

    @pure def BinaryPrettyST(slangParentOp: String, parentPos: Option[Position],
                             left: ST, leftSlangOp: Option[String], isLeftIf: B,
                             leftEndsWithQuant: B, leftPos: Option[Position],
                             right: ST, rightSlangOp: Option[String], isRightIf: B, rightPos: Option[Position]): ST = {
      // Parenthesize native C expressions so Slang and C precedence differences cannot alter their meaning.
      if (target == TargetLanguage.C) {
        if (slangParentOp == Exp.BinaryOp.Imply || slangParentOp == Exp.BinaryOp.CondImply) {
          return st"(!($left) || ($right))"
        } else {
          return st"(($left) ${convertBinaryOp(slangParentOp)} ($right))"
        }
      }

      val slangParentPrecedence = Exp.BinaryOp.precendenceLevel(slangParentOp)

      var singleLine = T
      val leftST: ST = leftSlangOp match {
        case Some(leftOp) =>

          if (slangParentPrecedence > 6 || slangParentOp == Exp.BinaryOp.CondImply) {
            singleLine = F
          }

          if (leftEndsWithQuant || shouldParenthesize(slangParentOp, leftOp, F)) st"($left)"
          else left
        case _ if leftEndsWithQuant =>
          st"($left)"
        case _ if isLeftIf =>
          singleLine = F
          st"($left)"
        case _ =>
          left
      }
      val rightST: ST = rightSlangOp match {
        case Some(rightOp) =>
          if (slangParentPrecedence > 6 || slangParentOp == Exp.BinaryOp.CondImply) {
            singleLine = F
          }

          if (shouldParenthesize(slangParentOp, rightOp, T)) st"($right)"
          else right
        case _ if isRightIf =>
          singleLine = F
          st"($right)"
        case _ =>
          right
      }

      if ((target == TargetLanguage.rust || isTesting) &&
        (slangParentOp == Exp.BinaryOp.Imply || slangParentOp == Exp.BinaryOp.CondImply)) {
        val functionName: String =
          if (slangParentOp == Exp.BinaryOp.CondImply) "implies!"
          else "impliesL!"
        return (
          st"""$functionName(
              |  $leftST,
              |  $rightST)""")
      } else {
        val targetParentOp: String = convertBinaryOp(slangParentOp)
        return (
          if (alwaysOneLine || singleLine) st"$leftST $targetParentOp $rightST"
          else st"""$leftST $targetParentOp
                   |  $rightST""")
      }
    }

    val topLevel = nestedRewriteExp(rexp, None())
    coerceToTypeOpt match {
      case Some(t) => return castExpToType(rexp, topLevel, t)
      case _ => return topLevel
    }
  }

  @pure def isUnitConversionOperation(e: Exp.Invoke): B = {
    return getUnitConversionFromType(e).nonEmpty
  }

  @pure def getUnitConversionToType(e: Exp.Invoke): Option[SAST.Typed.Name] = {
    assert(isUnitConversionOperation(e))
    e.typedOpt match {
      case Some(t: SAST.Typed.Name) => return Some(t)
      case x => halt(s"Unexpected: $x")
    }
  }

  @pure def getUnitConversionFromType(e: Exp.Invoke): Option[SAST.Typed.Name] = {
    e.receiverOpt match {
      case Some(Exp.Select(Some(Exp.Select(None(), SAST.Id("conversions"), _)), fromType, _)) =>
        assert(e.args.size == 1)
        e.args(0).typedOpt match {
          case Some(t: SAST.Typed.Name) => return Some(t)
          case x => halt(s"Unexpected: $x")
        }
      case  _ => return None()
    }
  }
}
