// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.symbols.{AadlThread, GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.AadlType
import org.sireum.hamr.ir
import org.sireum.lang.{ast => AST}

/** Sound interval narrowing for the C GUMBOX property tests' generators (milestone 3, piece 3f): the numeric bounds a
  * vector must meet to satisfy CEP-Pre, read from the conjuncts the C GUMBOX evaluates there -- a thread's integration
  * assumes on its incoming ports, its top-level compute assumes, and the datatype invariants of the types it reads.
  * A bound is a comparison (<, <=, >, >=, ==) between a value path (a port, a state variable's pre-state, a record
  * field, a field of those) and a literal, or a GUMBO function without parameters whose body is a literal; anything
  * else is ignored. Each bound is a conjunct of CEP-Pre, so a value outside it fails CEP-Pre: generating only values
  * within the bounds excludes no vector that could pass (and no NaN, which fails every comparison). */
object Ros2GumboxNarrowing {

  /** a bound: a literal's C++ text and whether it is strict (< or >) */
  @datatype class Bound(val text: String, val strict: B)

  /** the bounds on one value path: every lower and every upper bound (the C++ takes the tightest) */
  @datatype class Interval(val los: ISZ[Bound], val his: ISZ[Bound]) {
    @strictpure def isEmpty: B = los.isEmpty && his.isEmpty
  }

  val noInterval: Interval = Interval(los = ISZ(), his = ISZ())

  /** how an expression's identifiers name value paths: a datatype invariant's fields (.f), or a thread's incoming ports
    * (api_p) and state variables (their pre-state, In_x) */
  @datatype class Naming(val ports: ISZ[String], val states: ISZ[String], val fields: B) {
    @strictpure def name(n: String): Option[String] =
      if (fields) Some(s".$n")
      else if (ops.ISZOps(states).contains(n)) Some(s"In_$n")
      else if (ops.ISZOps(ports).contains(n)) Some(s"api_$n")
      else None()

    @strictpure def pre(n: String): Option[String] =
      if (!fields && ops.ISZOps(states).contains(n)) Some(s"In_$n") else None()
  }

  @pure def conjuncts(e: AST.Exp): ISZ[AST.Exp] = {
    e match {
      case b: AST.Exp.Binary if b.op == AST.Exp.BinaryOp.And || b.op == AST.Exp.BinaryOp.CondAnd =>
        return conjuncts(b.left) ++ conjuncts(b.right)
      case _ => return ISZ(e)
    }
  }

  /** a decimal integer's text, with its sign if any (`-010`, `+7`), without leading zeros (a C++ literal 010 is octal
    * 8, the GUMBO one decimal 10; `-08` would not compile) and without a `+`; other text (a float's: C++ reads 010.5
    * as decimal) as it is */
  @pure def decimal(text: String): String = {
    val cs = conversions.String.toCis(text)
    val start: Z = if (cs.size > 1 && (cs(0) == '-' || cs(0) == '+')) 1 else 0
    if (start == cs.size) {
      return text
    }
    for (k <- start until cs.size) {
      if (cs(k) < '0' || cs(k) > '9') {
        return text
      }
    }
    var i: Z = start
    while (i < cs.size - 1 && cs(i) == '0') {
      i = i + 1
    }
    val digits = ops.StringOps(text).substring(i, text.size)
    return if (start == 1 && cs(0) == '-') st"-$digits".render else digits
  }

  /** a literal's C++ text, or a parameterless function's literal body (`functions`: by name) */
  @pure def literal(e: AST.Exp, functions: Map[String, AST.Exp]): Option[String] = {
    e match {
      case l: AST.Exp.LitZ => return Some(l.value.string)
      case l: AST.Exp.LitF32 => return Some(l.value.string)
      case l: AST.Exp.LitF64 => return Some(l.value.string)
      case l: AST.Exp.LitR => return Some(l.value.string)
      case si: AST.Exp.StringInterpolate if si.args.isEmpty && si.lits.size == 1 =>
        si.prefix match {
          case "z" =>
          case "s8" =>
          case "s16" =>
          case "s32" =>
          case "s64" =>
          case "u8" =>
          case "u16" =>
          case "u32" =>
          case "u64" =>
          case "i8" =>
          case "i16" =>
          case "i32" =>
          case "i64" =>
          case "f32" =>
          case "f64" =>
          case "r" =>
          case _ => return None()
        }
        val text = ops.StringOps(ops.StringOps(si.lits(0).value).replaceAllLiterally("\"", "")).trim
        if (text.size == 0 || ops.StringOps(text).contains("x") || ops.StringOps(text).contains("X") ||
          ops.StringOps(text).contains("_")) {
          return None()
        }
        return Some(decimal(text))
      case u: AST.Exp.Unary if u.op == AST.Exp.UnaryOp.Minus =>
        literal(u.exp, functions) match {
          case Some(t) =>
            if (ops.StringOps(t).startsWith("-")) {
              return Some(ops.StringOps(t).substring(1, t.size))
            }
            return Some(s"-$t")
          case _ => return None()
        }
      case i: AST.Exp.Invoke if i.args.isEmpty =>
        // by its resolution (owner::id, as GumboCEmit.findFunction), else, unqualified, by its name
        val key: String = i.attr.resOpt match {
          case Some(m: AST.ResolvedInfo.Method) => st"${(m.owner :+ m.id, "::")}".render
          case _ => if (i.receiverOpt.isEmpty) i.ident.id.value else ""
        }
        functions.get(key) match {
          case Some(body) => return literal(body, Map.empty[String, AST.Exp])
          case _ => return None()
        }
      case _ => return None()
    }
  }

  /** a value path: an identifier the naming maps, and field selections on it */
  @pure def path(e: AST.Exp, naming: Naming, inPre: B): Option[String] = {
    e match {
      case id: AST.Exp.Ident => return if (inPre) naming.pre(id.id.value) else naming.name(id.id.value)
      case in: AST.Exp.Input => return path(in.exp, naming, T)
      case sel: AST.Exp.Select =>
        sel.receiverOpt match {
          case Some(r) =>
            path(r, naming, inPre) match {
              case Some(p) => return Some(s"$p.${sel.id.value}")
              case _ => return None()
            }
          case _ => return None()
        }
      case _ => return None()
    }
  }

  @pure def add(ivs: Map[String, Interval], key: String, lo: Option[Bound], hi: Option[Bound]): Map[String, Interval] = {
    val cur: Interval = ivs.get(key).getOrElse(noInterval)
    return ivs + key ~> Interval(los = cur.los ++ lo.toIS, his = cur.his ++ hi.toIS)
  }

  /** the bounds of an expression's conjuncts, by value path */
  @pure def refine(ivs0: Map[String, Interval], e: AST.Exp, naming: Naming, functions: Map[String, AST.Exp]): Map[String, Interval] = {
    var ivs = ivs0
    for (c <- conjuncts(e)) {
      c match {
        case b: AST.Exp.Binary =>
          val op = b.op
          (path(b.left, naming, F), literal(b.right, functions), literal(b.left, functions), path(b.right, naming, F)) match {
            case (Some(p), Some(v), _, _) =>
              // p op v
              if (op == AST.Exp.BinaryOp.Le) {
                ivs = add(ivs, p, None(), Some(Bound(v, F)))
              } else if (op == AST.Exp.BinaryOp.Lt) {
                ivs = add(ivs, p, None(), Some(Bound(v, T)))
              } else if (op == AST.Exp.BinaryOp.Ge) {
                ivs = add(ivs, p, Some(Bound(v, F)), None())
              } else if (op == AST.Exp.BinaryOp.Gt) {
                ivs = add(ivs, p, Some(Bound(v, T)), None())
              } else if (op == AST.Exp.BinaryOp.Eq) {
                ivs = add(ivs, p, Some(Bound(v, F)), Some(Bound(v, F)))
              }
            case (_, _, Some(v), Some(p)) =>
              // v op p
              if (op == AST.Exp.BinaryOp.Le) {
                ivs = add(ivs, p, Some(Bound(v, F)), None())
              } else if (op == AST.Exp.BinaryOp.Lt) {
                ivs = add(ivs, p, Some(Bound(v, T)), None())
              } else if (op == AST.Exp.BinaryOp.Ge) {
                ivs = add(ivs, p, None(), Some(Bound(v, F)))
              } else if (op == AST.Exp.BinaryOp.Gt) {
                ivs = add(ivs, p, None(), Some(Bound(v, T)))
              } else if (op == AST.Exp.BinaryOp.Eq) {
                ivs = add(ivs, p, Some(Bound(v, F)), Some(Bound(v, F)))
              }
            case _ =>
          }
        case _ =>
      }
    }
    return ivs
  }

  /** a body method's single returned expression */
  @pure def bodyExp(m: ir.GclMethod): Option[(String, AST.Exp)] = {
    m match {
      case bm: ir.GclBodyMethod if bm.method.sig.params.isEmpty =>
        bm.method.bodyOpt match {
          case Some(b) if b.stmts.size == 1 =>
            b.stmts(0) match {
              case AST.Stmt.Return(Some(x), _) => return Some((bm.method.sig.id.value, x))
              case AST.Stmt.Expr(x, _) => return Some((bm.method.sig.id.value, x))
              case _ => return None()
            }
          case _ => return None()
        }
      case _ => return None()
    }
  }

  /** the GUMBO libraries' parameterless functions with a single expression body, by <library>::<name> */
  @pure def libraryFunctions(symbolTable: SymbolTable): Map[String, AST.Exp] = {
    var r = Map.empty[String, AST.Exp]
    for (l <- symbolTable.annexLibInfos) {
      l match {
        case g: GclAnnexLibInfo =>
          for (m <- g.annex.methods; be <- bodyExp(m).toIS) {
            r = r + st"${(g.name :+ be._1, "::")}".render ~> be._2
          }
        case _ =>
      }
    }
    return r
  }

  /** a thread's bounds by container path (api_<port>[.f...], In_<state>[.f...]): its integration assumes on incoming
    * ports and its top-level compute assumes */
  @pure def threadIntervals(thread: AadlThread, symbolTable: SymbolTable): Map[String, Interval] = {
    var ivs = Map.empty[String, Interval]
    symbolTable.annexClauseInfos.get(thread.path) match {
      case Some(infos) =>
        for (info <- infos) {
          info match {
            case g: GclAnnexClauseInfo =>
              var functions = libraryFunctions(symbolTable)
              // the subclause's functions: by <thread classifier>::<name>, and unqualified by <name>
              for (m <- g.annex.methods; be <- bodyExp(m).toIS) {
                functions = functions + st"${(thread.classifier :+ be._1, "::")}".render ~> be._2 + be._1 ~> be._2
              }
              val inPorts: ISZ[String] = for (p <- thread.getPorts() if p.direction == ir.Direction.In) yield p.identifier
              val states: ISZ[String] = for (s <- g.annex.state) yield s.name
              for (port <- thread.getPorts() if port.direction == ir.Direction.In) {
                g.gclSymbolTable.integrationMap.get(port) match {
                  case Some(a: ir.GclAssume) =>
                    // an integration assume names only its own port
                    ivs = refine(ivs, a.exp, Naming(ports = ISZ(port.identifier), states = ISZ(), fields = F), functions)
                  case _ =>
                }
              }
              g.annex.compute match {
                case Some(c) =>
                  for (a <- c.assumes) {
                    ivs = refine(ivs, a.exp, Naming(ports = inPorts, states = states, fields = F), functions)
                  }
                case _ =>
              }
            case _ =>
          }
        }
      case _ =>
    }
    return ivs
  }

  /** a type's bounds by path relative to a value of it (.f[.g...]): its datatype invariants */
  @pure def typeIntervals(t: AadlType, symbolTable: SymbolTable): Map[String, Interval] = {
    var ivs = Map.empty[String, Interval]
    // a datatype's annex is keyed by its qualified name as one segment (as GumboCTypes.hasInvariant)
    symbolTable.annexClauseInfos.get(ISZ(t.name)) match {
      case Some(infos) =>
        val functions = libraryFunctions(symbolTable)
        for (info <- infos) {
          info match {
            case g: GclAnnexClauseInfo =>
              for (i <- g.annex.invariants) {
                ivs = refine(ivs, i.exp, Naming(ports = ISZ(), states = ISZ(), fields = T), functions)
              }
            case _ =>
          }
        }
      case _ =>
    }
    return ivs
  }
}
