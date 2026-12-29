// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{Store, StoreValue}
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeNameProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.lang.{ast => SAST}
import org.sireum.message.{Position, Reporter}

// Witness default values of the GUMBO data types (GumboVerusInvariants-design.md §4.2a, O8,
// plan step 2).
//
// Every type with a D-Inv (its own clauses, or a field's or element's type with one: the types
// that get D_Inv_<T>_spec in data_inv) gets one constant `<T>_WITNESS` in `data`.  `Default`,
// the ghost initializers and the test harnesses use it, and data_inv proves
// `lemma_<T>_witness_inv: D_Inv_<T>_spec(<T>_WITNESS)`.
//
// The derivation only proposes a value; the lemma is the check.  It reads the clauses' resolved
// AST and recognizes integer bounds, relations between two integer fields (`x <= y`, ...), enum
// and bool equalities, `&`/`&&` and `|`/`||` over field paths.  Relations are met after the
// bounds: the bounded values are moved, within their bounds, until every chosen relation holds
// (temp-control's `(low >= 50) & (high <= 110) & (low <= high)` gives low = high = 50).  A record field whose type has its own witness keeps that witness unless the type's own
// clauses constrain a path under the field, in which case the field type's clauses join the
// problem (recursively).  One disjunct per clause is chosen by a bounded backtracking search over
// all the clauses together.  A clause may be recognized in part: the recognized conjuncts of
// `a & b` still constrain the value.  Outcomes:
// - solved: every clause recognized, and a consistent choice exists;
// - candidate: some clause not recognized: the value satisfies the recognized ones, and goes to a
//   never-overwritten file the developer can edit (with a proof-hint lemma in data_inv);
// - infeasible: the recognized clauses alone admit no value: a codegen error.
object GumboRustWitness {

  val KEY_Witness: String = "KEY_GumboRustWitness"

  // the most alternatives a clause's disjunctive normal form may have, and the most search steps
  val maxAlternatives: Z = 64
  val maxSteps: Z = 10000
  // the most alternatives a test generator chooses between (plan step 5)
  val maxGenPlans: Z = 8

  @datatype class Witness(val aadlTypeName: String,
                          // the constant's simple name, e.g. Temp_WITNESS
                          val constName: String,
                          // its name qualified by its package's module, e.g. DataInvariants::Temp_WITNESS
                          val qualifiedConstName: String,
                          // the type's qualified Rust name, e.g. DataInvariants::Temp
                          val rustTypeName: String,
                          // the constant's value, a Rust constant expression
                          val literal: String,
                          // F: a candidate, kept in an editable file
                          val solved: B,
                          // for a candidate: the clauses the derivation did not recognize
                          val unrecognized: ISZ[String],
                          val posOpt: Option[Position],
                          // the types whose witness constants the literal uses, whose lemmas
                          // the type's lemma calls
                          val nestedWitnesses: ISZ[String],
                          // the types with a witness constant of their own that the literal writes
                          // out instead, somewhere, because a clause of this type constrains them
                          // (Parent's child.n <= 7 gives child: Child { n: 5, .. }): the type's
                          // lemma can't hide their D-Invs, which those values need
                          val inlinedWitnesses: ISZ[String],
                          // plan step 5, the test generator of the type: one entry per chosen
                          // combination of the recognized clauses' alternatives, mapping a field
                          // path (dot-separated) to its constraint, with integer bounds tightened
                          // through the recognized relations; empty when none was found
                          val genPlans: ISZ[ISZ[(String, Leaf)]],
                          // each plan's recognized relations, which the generator repairs a value
                          // through (an equality copies, a violated ordering swaps)
                          val genRels: ISZ[ISZ[RelAtom]],
                          // the plans cover only part of the invariant: a disjunct wasn't
                          // recognized, or the alternatives were cut at maxGenPlans
                          val genRestricted: B,
                          // whether every clause was recognized completely, so a generated value
                          // fails D-Inv only by a relation the bounds left open (then a filter is
                          // cheap); otherwise the generator repairs a failing value with the witness
                          val genComplete: B)

  @datatype class WitnessStore(val witnesses: HashSMap[String, Witness]) extends StoreValue

  @strictpure def getWitnesses(store: Store): Option[WitnessStore] =
    store.get(KEY_Witness).asInstanceOf[Option[WitnessStore]]

  @strictpure def putWitnesses(w: WitnessStore, store: Store): Store = store + KEY_Witness ~> w

  @strictpure def constNameOf(simpleRustName: String): String = s"${simpleRustName}_WITNESS"

  // The Rust types whose Default returns a witness rather than zeros
  @pure def witnessRustTypes(store: Store): ISZ[String] = {
    getWitnesses(store) match {
      case Some(ws) => return for (w <- ws.witnesses.values) yield w.rustTypeName
      case _ => return ISZ()
    }
  }

  // The qualified witness constant of t (by its representative type's name), if it has one
  @pure def witnessConstOpt(t: AadlType, substitutions: Map[String, AadlType], store: Store): Option[String] = {
    getWitnesses(store) match {
      case Some(ws) =>
        ws.witnesses.get(substitutions.getOrElse(t.name, t).name) match {
          case Some(w) => return Some(w.qualifiedConstName)
          case _ => return None()
        }
      case _ => return None()
    }
  }

  // constraints

  @datatype trait Atom {
    @strictpure def path: ISZ[String]
  }

  @datatype class IntAtom(val path: ISZ[String], val lo: Option[Z], val hi: Option[Z]) extends Atom

  @datatype class EnumAtom(val path: ISZ[String], val lit: String) extends Atom

  @datatype class BoolAtom(val path: ISZ[String], val value: B) extends Atom

  // path op right, both integer fields (op: <=, <, >=, >, ==)
  @datatype class RelAtom(val path: ISZ[String], val op: String, val right: ISZ[String]) extends Atom

  // the search's state: what the chosen atoms say about each leaf path, and the chosen relations
  @datatype class Env(val leaves: HashSMap[String, Leaf], val rels: ISZ[RelAtom])

  // what the chosen atoms say about one leaf path
  @datatype class Leaf(val lo: Option[Z], val hi: Option[Z], val lit: Option[String], val b: Option[B])

  // What was recognized of a clause, as a disjunction of conjunctions of atoms.
  // complete: every value that satisfies it satisfies the clause (nothing was dropped, or only
  //   disjuncts next to a complete one);
  // implied: the clause implies it (only conjuncts were dropped), so if it has no solution the
  //   clause has none either.
  @datatype class Dnf(val alts: ISZ[ISZ[Atom]], val complete: B, val implied: B)

  // a clause: its label and position, and what was recognized of it (None: nothing)
  @datatype class Clause(val label: String, val posOpt: Option[Position], val dnf: Option[Dnf]) {
    @strictpure def isComplete: B = dnf.nonEmpty && dnf.get.complete
  }

  // value trees
  @datatype trait WVal

  @datatype class WLit(val text: String) extends WVal

  @datatype class WRef(val aadlTypeName: String) extends WVal

  @datatype class WRecord(val rustName: String, val fields: ISZ[(String, WVal)]) extends WVal

  @datatype class WArray(val elems: ISZ[WVal]) extends WVal

  @strictpure def pathKey(path: ISZ[String]): String = st"${(path, ".")}".render

  @pure def intRange(baseTypeName: String): Option[(Z, Z)] = {
    baseTypeName match {
      case "Base_Types::Integer_8" => return Some((-128, 127))
      case "Base_Types::Integer_16" => return Some((-32768, 32767))
      case "Base_Types::Integer_32" => return Some((-2147483648, 2147483647))
      case "Base_Types::Integer_64" => return Some((z"-9223372036854775808", z"9223372036854775807"))
      case "Base_Types::Unsigned_8" => return Some((0, 255))
      case "Base_Types::Character" => return Some((0, 255))
      case "Base_Types::Unsigned_16" => return Some((0, 65535))
      case "Base_Types::Unsigned_32" => return Some((0, z"4294967295"))
      case "Base_Types::Unsigned_64" => return Some((0, z"18446744073709551615"))
      // Base_Types::Integer is usize (MicrokitTypeUtil.translateBaseTypeToRust), 64 bits on aarch64
      case "Base_Types::Integer" => return Some((0, z"18446744073709551615"))
      case _ => return None()
    }
  }

  // Derives the witnesses of the touched types that have a D-Inv.  substitutions: the type
  // substitutions (CRustTypeProvider's representative types).  Reports a positioned warning
  // per candidate and an error per infeasible type.
  @pure def derive(touchedTypes: ISZ[String],
                   types: AadlTypes,
                   symbolTable: SymbolTable,
                   substitutions: Map[String, AadlType],
                   nameProviders: Map[String, CRustTypeNameProvider],
                   reporter: Reporter): WitnessStore = {

    // per representative type: whether it has a D-Inv (memo), its own clauses (memo)
    var dInv: HashSMap[String, B] = HashSMap.empty
    var ownClauses: HashSMap[String, ISZ[Clause]] = HashSMap.empty
    var witnesses: HashSMap[String, Witness] = HashSMap.empty
    // the integer values that meet the relations of the type being derived (pathKey ~> value)
    var intOverrides: HashSMap[String, Z] = HashSMap.empty
    // the types with a witness of their own that build wrote out for the type being derived
    // (Witness.inlinedWitnesses)
    var inlined: ISZ[String] = ISZ()
    var infeasible: Set[String] = Set.empty

    @pure def rep(t: AadlType): AadlType = {
      return substitutions.getOrElse(t.name, t)
    }

    @pure def np(t: AadlType): CRustTypeNameProvider = {
      nameProviders.get(rep(t).name) match {
        case Some(n) => return n
        case _ => halt(s"Infeasible: no Rust name for ${t.name}")
      }
    }

    @pure def qualifiedConst(t: AadlType): String = {
      val n = np(t)
      return st"${(n.packageRustNames, "::")}::${constNameOf(n.simpleRustName)}".render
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

    @pure def isBoolPath(root: AadlType, p: ISZ[String]): B = {
      typeOfPath(root, p) match {
        case Some(t: BaseType) => return t.name == "Base_Types::Boolean"
        case _ => return F
      }
    }

    @pure def isIntPath(root: AadlType, p: ISZ[String]): B = {
      typeOfPath(root, p) match {
        case Some(t: BaseType) => return intRange(t.name).nonEmpty
        case _ => return F
      }
    }

    @pure def isEnumPath(root: AadlType, p: ISZ[String]): B = {
      typeOfPath(root, p) match {
        case Some(_: EnumType) => return T
        case _ => return F
      }
    }

    @pure def enumLit(e: SAST.Exp): Option[String] = {
      e match {
        case sel: SAST.Exp.Select =>
          sel.attr.resOpt match {
            case Some(ee: SAST.ResolvedInfo.EnumElement) => return Some(ee.name)
            case _ => return None()
          }
        case _ => return None()
      }
    }

    @pure def boolLit(e: SAST.Exp): Option[B] = {
      e match {
        case l: SAST.Exp.LitB => return Some(l.value)
        case _ => return None()
      }
    }

    // path op lit (or lit op path, flipped by the caller)
    @pure def intAtom(p: ISZ[String], op: String, v: Z): Option[Atom] = {
      if (op == SAST.Exp.BinaryOp.Le) {
        return Some(IntAtom(path = p, lo = None(), hi = Some(v)))
      } else if (op == SAST.Exp.BinaryOp.Lt) {
        return Some(IntAtom(path = p, lo = None(), hi = Some(v - 1)))
      } else if (op == SAST.Exp.BinaryOp.Ge) {
        return Some(IntAtom(path = p, lo = Some(v), hi = None()))
      } else if (op == SAST.Exp.BinaryOp.Gt) {
        return Some(IntAtom(path = p, lo = Some(v + 1), hi = None()))
      } else if (op == SAST.Exp.BinaryOp.Eq) {
        return Some(IntAtom(path = p, lo = Some(v), hi = Some(v)))
      }
      return None()
    }

    @pure def flip(op: String): String = {
      if (op == SAST.Exp.BinaryOp.Le) {
        return SAST.Exp.BinaryOp.Ge
      } else if (op == SAST.Exp.BinaryOp.Lt) {
        return SAST.Exp.BinaryOp.Gt
      } else if (op == SAST.Exp.BinaryOp.Ge) {
        return SAST.Exp.BinaryOp.Le
      } else if (op == SAST.Exp.BinaryOp.Gt) {
        return SAST.Exp.BinaryOp.Lt
      }
      return op
    }

    @pure def comparison(root: AadlType, b: SAST.Exp.Binary): Option[Atom] = {
      // a relation between two integer fields
      (pathOf(root, b.left), pathOf(root, b.right)) match {
        case (Some(l), Some(r)) =>
          if (isIntPath(root, l) && isIntPath(root, r) &&
            (b.op == SAST.Exp.BinaryOp.Le || b.op == SAST.Exp.BinaryOp.Lt || b.op == SAST.Exp.BinaryOp.Ge ||
              b.op == SAST.Exp.BinaryOp.Gt || b.op == SAST.Exp.BinaryOp.Eq)) {
            return Some(RelAtom(path = l, op = b.op, right = r))
          }
          return None()
        case _ =>
      }
      // path on the left, or on the right with the operator flipped
      val (pOpt, other, op): (Option[ISZ[String]], SAST.Exp, String) =
        pathOf(root, b.left) match {
          case Some(p) => (Some(p), b.right, b.op)
          case _ => (pathOf(root, b.right), b.left, flip(b.op))
        }
      pOpt match {
        case Some(p) =>
          if (isIntPath(root, p)) {
            GumboXRustUtil.evalIntLit(other) match {
              case Some(v) => return intAtom(p, op, v)
              case _ => return None()
            }
          } else if (isEnumPath(root, p) && op == SAST.Exp.BinaryOp.Eq) {
            enumLit(other) match {
              case Some(l) => return Some(EnumAtom(path = p, lit = l))
              case _ => return None()
            }
          } else if (isBoolPath(root, p) && op == SAST.Exp.BinaryOp.Eq) {
            boolLit(other) match {
              case Some(v) => return Some(BoolAtom(path = p, value = v))
              case _ => return None()
            }
          }
          return None()
        case _ => return None()
      }
    }

    @strictpure def exact(alts: ISZ[ISZ[Atom]]): Option[Dnf] = Some(Dnf(alts = alts, complete = T, implied = T))

    // what is recognized of a clause over root's field paths, in disjunctive normal form
    @pure def dnf(root: AadlType, e: SAST.Exp): Option[Dnf] = {
      e match {
        case b: SAST.Exp.Binary =>
          if (b.op == SAST.Exp.BinaryOp.And || b.op == SAST.Exp.BinaryOp.CondAnd) {
            (dnf(root, b.left), dnf(root, b.right)) match {
              case (Some(l), Some(r)) =>
                if (l.alts.size * r.alts.size > maxAlternatives) {
                  return None()
                }
                var prod: ISZ[ISZ[Atom]] = ISZ()
                for (x <- l.alts) {
                  for (y <- r.alts) {
                    prod = prod :+ (x ++ y)
                  }
                }
                return Some(Dnf(alts = prod, complete = l.complete && r.complete, implied = l.implied && r.implied))
              // a conjunct not recognized: the other still constrains the value
              case (Some(l), _) => return Some(l(complete = F))
              case (_, Some(r)) => return Some(r(complete = F))
              case _ => return None()
            }
          } else if (b.op == SAST.Exp.BinaryOp.Or || b.op == SAST.Exp.BinaryOp.CondOr) {
            (dnf(root, b.left), dnf(root, b.right)) match {
              case (Some(l), Some(r)) =>
                if (l.alts.size + r.alts.size > maxAlternatives) {
                  return None()
                }
                return Some(Dnf(alts = l.alts ++ r.alts, complete = l.complete && r.complete, implied = l.implied && r.implied))
              // a disjunct not recognized: a value of the other still satisfies the clause, if
              // that one is complete, but the clause no longer implies it
              case (Some(l), _) => return Some(l(implied = F))
              case (_, Some(r)) => return Some(r(implied = F))
              case _ => return None()
            }
          }
          comparison(root, b) match {
            case Some(a) => return exact(ISZ(ISZ(a)))
            case _ => return None()
          }
        case u: SAST.Exp.Unary if u.op == SAST.Exp.UnaryOp.Not =>
          pathOf(root, u.exp) match {
            case Some(p) if isBoolPath(root, p) => return exact(ISZ(ISZ(BoolAtom(path = p, value = F))))
            case _ => return None()
          }
        case l: SAST.Exp.LitB =>
          // true: one empty alternative; false: none
          if (l.value) {
            return exact(ISZ(ISZ()))
          }
          return exact(ISZ())
        case _ =>
          pathOf(root, e) match {
            case Some(p) if isBoolPath(root, p) => return exact(ISZ(ISZ(BoolAtom(path = p, value = T))))
            case _ => return None()
          }
      }
    }

    @pure def clausesOf(t: AadlType): ISZ[Clause] = {
      val r = rep(t)
      ownClauses.get(r.name) match {
        case Some(cs) => return cs
        case _ =>
      }
      var ret: ISZ[Clause] = ISZ()
      GumboRustDataInv.gclInfo(r, symbolTable) match {
        case Some(gcl) =>
          for (inv <- gcl.annex.invariants) {
            ret = ret :+ Clause(
              label = s"invariant ${inv.id} of ${r.name}",
              posOpt = inv.exp.fullPosOpt,
              dnf = dnf(r, inv.exp))
          }
        case _ =>
      }
      ownClauses = ownClauses + r.name ~> ret
      return ret
    }

    @pure def hasDInv(t: AadlType): B = {
      val r = rep(t)
      dInv.get(r.name) match {
        case Some(b) => return b
        case _ =>
      }
      var ret: B = F
      r match {
        case rt: RecordType =>
          ret = clausesOf(r).nonEmpty
          for (f <- rt.fields.values) {
            // every field, so each one's entry is memoized
            ret = hasDInv(f) || ret
          }
        case at: ArrayType =>
          ret = clausesOf(r).nonEmpty
          ret = hasDInv(at.baseType) || ret
        case _ =>
      }
      dInv = dInv + r.name ~> ret
      return ret
    }

    @pure def prefixed(c: Clause, prefix: ISZ[String]): Clause = {
      c.dnf match {
        case Some(d) =>
          val pAlts: ISZ[ISZ[Atom]] = for (alt <- d.alts) yield
            for (a <- alt) yield prefixAtom(a, prefix)
          return c(dnf = Some(d(alts = pAlts)))
        case _ => return c
      }
    }

    // The problem of type t: its own clauses, plus (recursively) the clauses of every record
    // field's type under which a path is constrained, by t's own clauses or (inherited) by the
    // clauses of the types above t.  Inherited paths go down every level, so a parent's clause on
    // child.grand.n brings in Grand's clauses too (Codex step 2 review).
    @pure def problemOf(t: AadlType, inherited: ISZ[ISZ[String]]): ISZ[Clause] = {
      val own = clausesOf(t)
      var ret = own
      rep(t) match {
        case rt: RecordType =>
          // the constrained paths, relative to t
          var paths: ISZ[ISZ[String]] = inherited
          for (c <- own) {
            c.dnf match {
              case Some(d) =>
                for (alt <- d.alts) {
                  for (a <- alt) {
                    paths = paths :+ a.path
                    a match {
                      case ra: RelAtom => paths = paths :+ ra.right
                      case _ =>
                    }
                  }
                }
              case _ =>
            }
          }
          for (f <- rt.fields.entries) {
            // the paths under f, relative to f's type
            var under: ISZ[ISZ[String]] = ISZ()
            for (q <- paths) {
              if (q.size >= 2 && q(0) == f._1) {
                under = under :+ ops.ISZOps(q).drop(1)
              }
            }
            if (under.nonEmpty) {
              for (c <- problemOf(f._2, under)) {
                ret = ret :+ prefixed(c, ISZ(f._1))
              }
            }
          }
        case _ =>
      }
      return ret
    }

    @pure def addAtom(env: Env, root: AadlType, a: Atom): Option[Env] = {
      a match {
        case ra: RelAtom =>
          // both sides get their type's range, and the relation is met after the search
          var e: Option[Env] = addAtom(env, root, IntAtom(path = ra.path, lo = None(), hi = None()))
          if (e.nonEmpty) {
            e = addAtom(e.get, root, IntAtom(path = ra.right, lo = None(), hi = None()))
          }
          e match {
            case Some(ee) => return Some(ee(rels = ee.rels :+ ra))
            case _ => return None()
          }
        case _ =>
      }
      val key = pathKey(a.path)
      val cur: Leaf = env.leaves.get(key) match {
        case Some(l) => l
        case _ => Leaf(lo = None(), hi = None(), lit = None(), b = None())
      }
      a match {
        case ia: IntAtom =>
          var lo = cur.lo
          var hi = cur.hi
          if (lo.isEmpty) {
            // the Rust type's range
            typeOfPath(root, a.path) match {
              case Some(bt: BaseType) =>
                intRange(bt.name) match {
                  case Some((l, h)) =>
                    lo = Some(l)
                    hi = Some(h)
                  case _ =>
                }
              case _ =>
            }
          }
          ia.lo match {
            case Some(l) if lo.isEmpty || l > lo.get => lo = Some(l)
            case _ =>
          }
          ia.hi match {
            case Some(h) if hi.isEmpty || h < hi.get => hi = Some(h)
            case _ =>
          }
          if (lo.nonEmpty && hi.nonEmpty && lo.get > hi.get) {
            return None()
          }
          return Some(env(leaves = env.leaves + key ~> cur(lo = lo, hi = hi)))
        case ea: EnumAtom =>
          cur.lit match {
            case Some(l) if l != ea.lit => return None()
            case _ => return Some(env(leaves = env.leaves + key ~> cur(lit = Some(ea.lit))))
          }
        case ba: BoolAtom =>
          cur.b match {
            case Some(v) if v != ba.value => return None()
            case _ => return Some(env(leaves = env.leaves + key ~> cur(b = Some(ba.value))))
          }
        case _: RelAtom => halt("Infeasible")
      }
    }

    // a consistent choice of one alternative per recognized clause, if one is found within
    // maxSteps; the second component is F when the search gave up
    @pure def solve(root: AadlType, clauses: ISZ[Clause]): (Option[Env], B) = {
      val recognized: ISZ[ISZ[ISZ[Atom]]] = for (c <- clauses if c.dnf.nonEmpty) yield c.dnf.get.alts
      var steps: Z = 0
      var gaveUp: B = F

      @pure def search(i: Z, env: Env): Option[Env] = {
        if (i == recognized.size) {
          return Some(env)
        }
        for (alt <- recognized(i)) {
          steps = steps + 1
          if (steps > maxSteps) {
            gaveUp = T
          }
          if (!gaveUp) {
            var e: Option[Env] = Some(env)
            for (a <- alt) {
              if (e.nonEmpty) {
                e = addAtom(e.get, root, a)
              }
            }
            e match {
              case Some(ee) =>
                search(i + 1, ee) match {
                  case Some(r) => return Some(r)
                  case _ =>
                }
              case _ =>
            }
          }
        }
        return None()
      }

      val r = search(0, Env(leaves = HashSMap.empty, rels = ISZ()))
      return (r, !gaveUp)
    }

    // 0 if allowed, else the bound nearest 0
    @strictpure def pick(lo: Option[Z], hi: Option[Z]): Z =
      if ((lo.isEmpty || lo.get <= 0) && (hi.isEmpty || hi.get >= 0)) 0
      else if (lo.nonEmpty && lo.get > 0) lo.get
      else hi.get

    // Values of the related integer paths that meet every chosen relation within the paths'
    // bounds, by moving one side of a violated relation onto the other, a bounded number of
    // rounds; the second component is F if some relation still fails
    @pure def meetRelations(env: Env): (HashSMap[String, Z], B) = {
      var vals: HashSMap[String, Z] = HashSMap.empty

      @pure def inRange(k: String, v: Z): B = {
        env.leaves.get(k) match {
          case Some(l) => return (l.lo.isEmpty || l.lo.get <= v) && (l.hi.isEmpty || v <= l.hi.get)
          case _ => return T
        }
      }

      for (ra <- env.rels) {
        for (k <- ISZ(pathKey(ra.path), pathKey(ra.right))) {
          if (!vals.contains(k)) {
            val v: Z = env.leaves.get(k) match {
              case Some(l) => pick(l.lo, l.hi)
              case _ => 0
            }
            vals = vals + k ~> v
          }
        }
      }
      var allHold: B = F
      var rounds: Z = 0
      while (!allHold && rounds <= env.rels.size * 2 + 2) {
        allHold = T
        for (ra <- env.rels) {
          val xk = pathKey(ra.path)
          val yk = pathKey(ra.right)
          val x = vals.get(xk).get
          val y = vals.get(yk).get
          val holds: B =
            if (ra.op == SAST.Exp.BinaryOp.Le) x <= y
            else if (ra.op == SAST.Exp.BinaryOp.Lt) x < y
            else if (ra.op == SAST.Exp.BinaryOp.Ge) x >= y
            else if (ra.op == SAST.Exp.BinaryOp.Gt) x > y
            else x == y
          if (!holds) {
            allHold = F
            // the value y must take for the relation to hold given x, and x given y
            val yTarget: Z =
              if (ra.op == SAST.Exp.BinaryOp.Lt) x + 1
              else if (ra.op == SAST.Exp.BinaryOp.Gt) x - 1
              else x
            val xTarget: Z =
              if (ra.op == SAST.Exp.BinaryOp.Lt) y - 1
              else if (ra.op == SAST.Exp.BinaryOp.Gt) y + 1
              else y
            if (inRange(yk, yTarget)) {
              vals = vals + yk ~> yTarget
            } else if (inRange(xk, xTarget)) {
              vals = vals + xk ~> xTarget
            }
          }
        }
        rounds = rounds + 1
      }
      return (vals, allHold)
    }

    @pure def leafValue(t: AadlType, path: ISZ[String], env: Env): WVal = {
      val leaf: Option[Leaf] = env.leaves.get(pathKey(path))
      rep(t) match {
        case e: EnumType =>
          val lit: String = leaf match {
            case Some(Leaf(_, _, Some(l), _)) => l
            case _ => e.values(0)
          }
          return WLit(s"${np(e).qualifiedRustName}::$lit")
        case b: BaseType if b.name == "Base_Types::Boolean" =>
          leaf match {
            case Some(Leaf(_, _, _, Some(v))) => return WLit(if (v) "true" else "false")
            case _ => return WLit("false")
          }
        case b: BaseType =>
          intOverrides.get(pathKey(path)) match {
            case Some(v) => return WLit(v.string)
            case _ =>
          }
          leaf match {
            case Some(Leaf(lo, hi, _, _)) => return WLit(pick(lo, hi).string)
            case _ => return WLit(MicrokitTypeUtil.getRustPrimitiveDefaultValue(b.name))
          }
        case _ => halt(s"Infeasible: ${t.name} is not a leaf type")
      }
    }

    @pure def arrayValue(dims: ISZ[Z], elem: WVal): WVal = {
      if (dims.isEmpty) {
        return elem
      }
      val inner = arrayValue(ops.ISZOps(dims).drop(1), elem)
      return WArray(for (i <- 0 until dims(0)) yield inner)
    }

    // the value of t at path (empty for the type being derived) under env
    @pure def build(t: AadlType, path: ISZ[String], env: Env): WVal = {
      val r = rep(t)
      if (path.nonEmpty && witnesses.contains(r.name)) {
        val prefix = s"${pathKey(path)}."
        var constrained: B = F
        for (k <- env.leaves.keys) {
          constrained = constrained || ops.StringOps(k).startsWith(prefix)
        }
        if (!constrained) {
          return WRef(r.name)
        }
        if (!ops.ISZOps(inlined).contains(r.name)) {
          inlined = inlined :+ r.name
        }
      }
      r match {
        case rt: RecordType =>
          val fields: ISZ[(String, WVal)] = for (f <- rt.fields.entries) yield (f._1, build(f._2, path :+ f._1, env))
          return WRecord(np(rt).qualifiedRustName, fields)
        case at: ArrayType =>
          var elem: WVal = WRef(rep(at.baseType).name)
          if (!witnesses.contains(rep(at.baseType).name)) {
            // an element is its type's default: none of the enclosing type's values apply,
            // including those that met its relations, whose keys are paths of the enclosing
            // type (Codex step 2 review)
            val saved = intOverrides
            intOverrides = HashSMap.empty
            elem = build(at.baseType, ISZ(), Env(leaves = HashSMap.empty, rels = ISZ()))
            intOverrides = saved
          }
          return arrayValue(at.dimensions, elem)
        case _ => return leafValue(r, path, env)
      }
    }

    @pure def render(v: WVal): String = {
      v match {
        case l: WLit => return l.text
        case w: WRef => return witnesses.get(w.aadlTypeName).get.qualifiedConstName
        case rc: WRecord =>
          val fs: ISZ[ST] = for (f <- rc.fields) yield st"${f._1}: ${render(f._2)}"
          return st"${rc.rustName} { ${(fs, ", ")} }".render
        case a: WArray =>
          val es: ISZ[String] = for (e <- a.elems) yield render(e)
          return st"[${(es, ", ")}]".render
      }
    }

    @pure def refs(v: WVal): ISZ[String] = {
      v match {
        case w: WRef => return ISZ(w.aadlTypeName)
        case rc: WRecord =>
          var ret: ISZ[String] = ISZ()
          for (f <- rc.fields) {
            ret = ret ++ refs(f._2)
          }
          return ret
        case a: WArray =>
          // all elements are alike
          return if (a.elems.isEmpty) ISZ() else refs(a.elems(0))
        case _ => return ISZ()
      }
    }

    // Test-generator plans (plan step 5): up to maxGenPlans consistent combinations of one
    // alternative per recognized clause, each with the integer bounds of its related paths
    // tightened through the relations to a fixpoint, so that ranges alone rarely break them (a
    // relation like low <= high still holds only about half the time, which a filter absorbs)
    @pure def genPlansOf(root: AadlType, clauses: ISZ[Clause]): (ISZ[ISZ[(String, Leaf)]], ISZ[ISZ[RelAtom]]) = {
      val recognized: ISZ[ISZ[ISZ[Atom]]] = for (c <- clauses if c.dnf.nonEmpty) yield c.dnf.get.alts
      var found: ISZ[Env] = ISZ()
      var steps: Z = 0

      @pure def searchPlans(i: Z, env: Env): Unit = {
        if (found.size >= maxGenPlans || steps > maxSteps) {
          return
        }
        if (i == recognized.size) {
          found = found :+ env
          return
        }
        for (alt <- recognized(i)) {
          steps = steps + 1
          var e: Option[Env] = Some(env)
          for (a <- alt) {
            if (e.nonEmpty) {
              e = addAtom(e.get, root, a)
            }
          }
          e match {
            case Some(ee) => searchPlans(i + 1, ee)
            case _ =>
          }
        }
      }

      searchPlans(0, Env(leaves = HashSMap.empty, rels = ISZ()))
      var ret: ISZ[ISZ[(String, Leaf)]] = ISZ()
      var rels: ISZ[ISZ[RelAtom]] = ISZ()
      for (env <- found) {
        tightened(env) match {
          case Some(leaves) =>
            ret = ret :+ leaves.entries
            rels = rels :+ env.rels
          case _ =>
        }
      }
      return (ret, rels)
    }

    // the leaves' integer bounds narrowed by the relations (x <= y: hi(x) <= hi(y) and lo(y) >=
    // lo(x); < by one more; == both ways; >= and > mirrored), repeated until nothing changes;
    // None if a bound becomes empty
    @pure def tightened(env: Env): Option[HashSMap[String, Leaf]] = {
      var leaves = env.leaves
      var changed: B = T
      var rounds: Z = 0

      @pure def narrow(key: String, lo: Option[Z], hi: Option[Z]): Unit = {
        val cur = leaves.get(key).get
        var nlo = cur.lo
        var nhi = cur.hi
        lo match {
          case Some(l) if nlo.isEmpty || l > nlo.get =>
            nlo = Some(l)
            changed = T
          case _ =>
        }
        hi match {
          case Some(h) if nhi.isEmpty || h < nhi.get =>
            nhi = Some(h)
            changed = T
          case _ =>
        }
        leaves = leaves + key ~> cur(lo = nlo, hi = nhi)
      }

      @pure def plus(v: Option[Z], d: Z): Option[Z] = {
        v match {
          case Some(x) => return Some(x + d)
          case _ => return None()
        }
      }

      while (changed && rounds < 64) {
        changed = F
        rounds = rounds + 1
        for (ra <- env.rels) {
          val lk = pathKey(ra.path)
          val rk = pathKey(ra.right)
          val l = leaves.get(lk).get
          val r = leaves.get(rk).get
          if (ra.op == SAST.Exp.BinaryOp.Le) {
            narrow(lk, None(), r.hi)
            narrow(rk, l.lo, None())
          } else if (ra.op == SAST.Exp.BinaryOp.Lt) {
            narrow(lk, None(), plus(r.hi, -1))
            narrow(rk, plus(l.lo, 1), None())
          } else if (ra.op == SAST.Exp.BinaryOp.Ge) {
            narrow(lk, r.lo, None())
            narrow(rk, None(), l.hi)
          } else if (ra.op == SAST.Exp.BinaryOp.Gt) {
            narrow(lk, plus(r.lo, 1), None())
            narrow(rk, None(), plus(l.hi, -1))
          } else if (ra.op == SAST.Exp.BinaryOp.Eq) {
            narrow(lk, r.lo, r.hi)
            narrow(rk, l.lo, l.hi)
          }
        }
      }
      for (l <- leaves.values) {
        if (l.lo.nonEmpty && l.hi.nonEmpty && l.lo.get > l.hi.get) {
          return None()
        }
      }
      return Some(leaves)
    }

    @pure def process(t: AadlType): Unit = {
      val r = rep(t)
      if (witnesses.contains(r.name) || infeasible.contains(r.name) || !hasDInv(r)) {
        return
      }
      // nested types first
      r match {
        case rt: RecordType =>
          for (f <- rt.fields.values) {
            process(f)
          }
        case at: ArrayType => process(at.baseType)
        case _ =>
      }
      var nestedInfeasible: B = F
      r match {
        case rt: RecordType =>
          for (f <- rt.fields.values) {
            nestedInfeasible = nestedInfeasible || infeasible.contains(rep(f).name)
          }
        case at: ArrayType => nestedInfeasible = infeasible.contains(rep(at.baseType).name)
        case _ =>
      }
      if (nestedInfeasible) {
        infeasible = infeasible + r.name
        return
      }
      val problem = problemOf(r, ISZ())
      // the clauses not (completely) recognized, which make the witness a candidate
      val unrecognized: ISZ[Clause] = for (c <- problem if !c.isComplete) yield c
      // whether a failed search proves the invariant unsatisfiable
      var allImplied: B = T
      for (c <- problem) {
        c.dnf match {
          case Some(d) => allImplied = allImplied && d.implied
          case _ =>
        }
      }
      val (envOpt, complete) = solve(r, problem)
      val (plans, planRels): (ISZ[ISZ[(String, Leaf)]], ISZ[ISZ[RelAtom]]) = genPlansOf(r, problem)
      var restricted: B = plans.size >= maxGenPlans
      for (c <- problem) {
        c.dnf match {
          case Some(d) => restricted = restricted || !d.implied
          case _ =>
        }
      }
      val pos: Option[Position] = r.container match {
        case Some(c) => c.identifier.pos
        case _ => None()
      }
      envOpt match {
        case Some(env) =>
          val (vals, relsHold) = meetRelations(env)
          intOverrides = vals
          inlined = ISZ()
          val v = build(r, ISZ(), env)
          intOverrides = HashSMap.empty
          val solved = unrecognized.isEmpty && relsHold
          val reasons: ISZ[String] =
            (for (c <- unrecognized) yield c.label) ++
              (if (relsHold) ISZ[String]() else ISZ(s"the relations between fields of ${r.name}, which the bounds left unmet"))
          val n = np(r)
          witnesses = witnesses + r.name ~> Witness(
            aadlTypeName = r.name,
            constName = constNameOf(n.simpleRustName),
            qualifiedConstName = qualifiedConst(r),
            rustTypeName = n.qualifiedRustName,
            literal = render(v),
            solved = solved,
            unrecognized = reasons,
            posOpt = if (unrecognized.nonEmpty && unrecognized(0).posOpt.nonEmpty) unrecognized(0).posOpt else pos,
            nestedWitnesses = refs(v),
            inlinedWitnesses = inlined,
            genPlans = plans,
            genRels = planRels,
            genRestricted = restricted,
            genComplete = unrecognized.isEmpty)
          if (!solved) {
            reporter.warn(witnesses.get(r.name).get.posOpt, MicrokitCodegen.toolName,
              st"""The witness default of ${r.name} was not derived from all of its invariants (not recognized: ${(reasons, ", ")}).
                  |A candidate that satisfies the others was written to the editable ${n.simpleRustName}.witness.rs in the data crate;
                  |it may well be valid: lemma_${n.simpleRustName}_witness_inv in data_inv checks it when Verus runs""".render)
          }
        case _ =>
          if (complete && allImplied) {
            infeasible = infeasible + r.name
            reporter.error(pos, MicrokitCodegen.toolName,
              s"No value of ${r.name} satisfies its data invariants (and those of the field types they constrain)")
          } else {
            // the search gave up, or what was recognized of a disjunction has no solution: a
            // candidate from the type's defaults
            inlined = ISZ()
            val v = build(r, ISZ(), Env(leaves = HashSMap.empty, rels = ISZ()))
            val n = np(r)
            witnesses = witnesses + r.name ~> Witness(
              aadlTypeName = r.name,
              constName = constNameOf(n.simpleRustName),
              qualifiedConstName = qualifiedConst(r),
            rustTypeName = n.qualifiedRustName,
              literal = render(v),
              solved = F,
              unrecognized =
                if (complete) for (c <- problem if !c.isComplete || !c.dnf.get.implied) yield c.label
                else ISZ(s"the search for ${r.name}'s witness gave up after $maxSteps steps"),
              posOpt = pos,
              nestedWitnesses = refs(v),
              inlinedWitnesses = inlined,
              genPlans = plans,
              genRels = planRels,
              genRestricted = restricted,
              genComplete = F)
            reporter.warn(pos, MicrokitCodegen.toolName,
              s"The witness default of ${r.name} could not be derived; a candidate was written to the editable ${n.simpleRustName}.witness.rs in the data crate and lemma_${n.simpleRustName}_witness_inv in data_inv checks it")
          }
      }
    }

    for (typeName <- touchedTypes) {
      types.typeMap.get(typeName) match {
        case Some(t) => process(t)
        case _ =>
      }
    }

    return WitnessStore(witnesses)
  }

  @pure def prefixAtom(a: Atom, prefix: ISZ[String]): Atom = {
    a match {
      case i: IntAtom => return i(path = prefix ++ i.path)
      case e: EnumAtom => return e(path = prefix ++ e.path)
      case b: BoolAtom => return b(path = prefix ++ b.path)
      case ra: RelAtom => return ra(path = prefix ++ ra.path, right = prefix ++ ra.right)
    }
  }
}
