// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{Store, TypeIdPath}
import org.sireum.hamr.codegen.common.gumboc.GumboCTyping.CTy
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlEventPort, AadlThread, GclAnnexClauseInfo}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, BaseType, EnumType, RecordType}
import org.sireum.hamr.ir.Direction
import org.sireum.lang.{ast => AST}
import org.sireum.lang.tipe.TypeHierarchy
import org.sireum.message.{Position, Reporter}

/** Normalization of resolved GUMBO expressions into a closed semantic form (milestone 1, step 2b-2;
  * ~/devel/archive/ros2-unit-testing/m1/step2/PLAN.md, "2b, in pieces" and its revision): every node
  * carries its C representation (GumboCTyping), operators are chosen from the resolver's operation
  * kind and the operands' representations (never the spelling, except for resolver-generated nodes),
  * and anything outside the profile is a generation-time error with its position.  Emission (2b-3)
  * reads only these forms. */
object GumboCNorm {

  val toolName: String = "GUMBOX-C"

  @enum object Op {
    // arithmetic
    "Add"
    "Sub"
    "Mul"
    "Div"
    "Rem"
    "Neg"
    // bit-vector and Character bit operations
    "BitAnd"
    "BitOr"
    "BitXor"
    "BitNot"
    "Shl"
    "Shr"
    "Ushr"
    // comparisons
    "Lt"
    "Le"
    "Gt"
    "Ge"
    // equality: Eq/Ne are Slang's == (floats by bits, aggregates structurally); Ieq/Ine compare
    // float values (===, =!=, ~~, !~)
    "Eq"
    "Ne"
    "Ieq"
    "Ine"
    // Slang's === / =!= on an aggregate: a record compares its fields, and an array its elements,
    // with ===; a record or array inside compares with its own === (so its floats by value), a
    // float field of a record by value, and a float element of an array by bits (`IS.===` compares
    // scalar elements with ==)
    "Equiv"
    "Inequiv"
    // Boolean: eager (both operands evaluated, left to right) and conditional
    "Not"
    "And"
    "Or"
    "Xor"
    "Imply"
    "CondAnd"
    "CondOr"
    "CondImply"
  }

  /** The kind of expression normalized: decides pre/post-state and what may be read. */
  @enum object Clause {
    // an integration constraint: its port, no state
    "Integration"
    // an initialize guarantee: post-state and out ports only
    "Initialize"
    // a compute, handler or case assume: bare state is the pre-state
    "Assume"
    // a compute, handler or case guarantee: bare state is the post-state, In(x) the pre-state
    "Guarantee"
    // a datatype invariant: the value's fields
    "Invariant"
    // a function body: its parameters
    "Function"
  }

  @enum object PortRead {
    // a data port's value (the resolver's `api.p`, typed Option[T], used as T)
    "Value"
    // an event-data port's payload (`api.p.get`): absent is an error
    "Payload"
    // presence (`api.p.nonEmpty`, HasEvent, MustSend(p))
    "Present"
  }

  @datatype trait NExp {
    def ty: CTy

    def posOpt: Option[Position]
  }

  @datatype class NLitInt(val value: Z, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NLitBool(val value: B, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NLitF32(val value: F32, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NLitF64(val value: F64, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NLitChar(val value: C, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NLitString(val value: String, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NPort(val port: String, val read: PortRead.Type, val isIn: B, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** a GUMBO state variable: the post-state, or the pre-state (`In(x)`; a bare one in a case's assume) */
  @datatype class NState(val name: String, val pre: B, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** a function parameter or a quantifier variable */
  @datatype class NLocal(val name: String, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** a datatype invariant's value (the implicit receiver of its fields) */
  @datatype class NValue(val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NField(val base: NExp, val field: String, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** the resolver's index helper: the Z index converted to `array`'s index type (range checked) */
  @datatype class NIndexConv(val z: NExp, val array: TypeIdPath, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** an element read: `array` is evaluated first, then `idx` (an NIndexConv for that array) */
  @datatype class NIndex(val array: NExp, val idx: NExp, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** A site that observes float bits (PLAN.md, "NaN observation"): `computed` if an operand may be
    * computed (a NaN there has unspecified bits: any NaN is recorded), else only a signalling NaN
    * (from an input, state or literal) is recorded. */
  @datatype class NanSite(val id: Z, val computed: B)

  /** an operation; `nanSite` for one that observes float bits */
  @datatype class NOp(val op: Op.Type, val args: ISZ[NExp], val ty: CTy, val nanSite: Option[NanSite], val posOpt: Option[Position]) extends NExp

  /** a conversion of the runtime's table: `conversions.<from>.<method>` */
  @datatype class NConv(val from: String, val method: String, val arg: NExp, val ty: CTy, val nanSite: Option[NanSite], val posOpt: Option[Position]) extends NExp

  @datatype class NIte(val cond: NExp, val thenExp: NExp, val elseExp: NExp, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** `(lo .. hi) -> forAll/exists {in v; body}`: ascending, stopping at the first decisive body */
  @datatype class NQuant(val isForall: B, val v: String, val vTy: CTy, val lo: NExp, val hi: NExp, val hiInclusive: B,
                         val body: NExp, val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NCall(val function: ISZ[String], val args: ISZ[NExp], val ty: CTy, val posOpt: Option[Position]) extends NExp

  @datatype class NEnumLit(val enumName: ISZ[String], val ordinal: Z, val ty: CTy, val posOpt: Option[Position]) extends NExp

  /** v reduced modulo 2^width into the wrapped type's range. */
  @pure def wrap(v: Z, width: Z, signed: B): Z = {
    var m: Z = 1
    for (_ <- 0 until width) {
      m = m * 2
    }
    var r = v % m
    if (r < 0) {
      r = r + m
    }
    if (signed && r >= m / 2) {
      r = r - m
    }
    return r
  }

  /** The types whose conversions the C core implements (hamr_gumbox_rt.h, "Conversions"). */
  val conversionTypes: Set[String] = Set.empty[String] ++ ISZ[String]("B", "C", "Z", "Z8", "Z16", "Z32", "Z64", "N", "N8",
    "N16", "N32", "N64", "S8", "S16", "S32", "S64", "F32", "F64") ++ (for (i <- 1 to 64) yield s"U$i")

  /** The conversion methods `conversions.<from>` has towards conversion types (`to<T>`, `toRaw<T>`),
    * as the runtime (conversions.scala) defines them: every integer type and B convert to B, Z, the
    * Z<n>, N, the N<n>, S<n> and U8..U64; B also to F32 and F64; a signed S<n> raw to U<n> and U<n>
    * raw to S<n>; U8, U16, U32 and U64 narrow to the U<k> below them down to the previous one; U32
    * converts to C and F32 (and raw), U64 to F64 (and raw); C only to S32 and U32; a float to B,
    * the wider float and its raw bits; a U<k> other than U8/16/32/64 only widens to those above it. */
  @pure def conversionMethods(from: String): ISZ[String] = {
    val ints: ISZ[String] = ISZ("toB", "toZ", "toZ8", "toZ16", "toZ32", "toZ64", "toN", "toN8", "toN16", "toN32", "toN64",
      "toS8", "toS16", "toS32", "toS64", "toU8", "toU16", "toU32", "toU64")
    @strictpure def us(lo: Z, hi: Z): ISZ[String] = for (i <- lo to hi) yield s"toU$i"
    from match {
      case "B" => return ints ++ ISZ[String]("toF32", "toF64")
      case "C" => return ISZ("toS32", "toU32")
      case "F32" => return ISZ("toB", "toF32", "toF64", "toRawU32")
      case "F64" => return ISZ("toB", "toF64", "toRawU64")
      case "S8" => return ints :+ "toRawU8"
      case "S16" => return ints :+ "toRawU16"
      case "S32" => return ints :+ "toRawU32"
      case "S64" => return ints :+ "toRawU64"
      case "U8" => return ints ++ (ISZ[String]("toRawS8") ++ us(1, 7))
      case "U16" => return ints ++ (ISZ[String]("toRawS16") ++ us(9, 15))
      case "U32" => return ints ++ (ISZ[String]("toRawS32", "toC", "toF32", "toRawF32") ++ us(17, 31))
      case "U64" => return ints ++ (ISZ[String]("toRawS64", "toF64", "toRawF64") ++ us(33, 63))
      case _ =>
    }
    if ((ops.StringOps(from).startsWith("Z") || ops.StringOps(from).startsWith("N")) && conversionTypes.contains(from)) {
      return ints
    }
    if (ops.StringOps(from).startsWith("U") && conversionTypes.contains(from)) {
      Z(ops.StringOps(from).substring(1, from.size)) match {
        case Some(w) if w < 8 => return ISZ("toU8", "toU16", "toU32", "toU64")
        case Some(w) if w < 16 => return ISZ("toU16", "toU32", "toU64")
        case Some(w) if w < 32 => return ISZ("toU32", "toU64")
        case Some(_) => return ISZ("toU64")
        case _ =>
      }
    }
    return ISZ()
  }

  /** Whether `conversions.<from>.<method>` is one the C core implements: exactly the runtime's
    * conversions between two conversion types (`conversionMethods`), which step 1's conformance test
    * checks against the JVM (555 of them; GumboCNormTest checks this predicate against the runtime by
    * reflection, both ways). */
  @pure def isSupportedConversion(from: String, method: String): B = {
    return ops.ISZOps(conversionMethods(from)).contains(method)
  }

  /** The C representation of a model type (a port payload): the same CTy GumboCTyping gives the
    * resolved Slang type. */
  @pure def aadlCTy(t: AadlType): CTy = {
    t match {
      case e: EnumType => return CTy.EnumT(e.classifier, e.values)
      case r: RecordType => return CTy.Aggregate(r)
      case a: ArrayType => return CTy.Aggregate(a)
      case b: BaseType => return GumboCTyping.baseCTy(b.name)
      case x => return CTy.Unsupported(s"the type ${x.name} is outside the profile")
    }
  }

  /** The context of a thread's clauses of one kind. */
  @pure def threadCtx(thread: AadlThread, g: GclAnnexClauseInfo, aadlTypes: AadlTypes, store: Store, clause: Clause.Type): Ctx = {
    var ports: Map[String, PortInfo] = Map.empty
    for (p <- thread.getPorts()) {
      val isIn = p.direction == Direction.In
      val info: PortInfo = p match {
        case d: AadlDataPort => PortInfo(p.identifier, isIn, F, aadlCTy(d.aadlType))
        case d: AadlEventDataPort => PortInfo(p.identifier, isIn, T, aadlCTy(d.aadlType))
        case _: AadlEventPort => PortInfo(p.identifier, isIn, T, CTy.Empty())
        case _ => PortInfo(p.identifier, isIn, T, CTy.Unsupported(s"the port ${p.identifier}"))
      }
      ports = ports + p.identifier ~> info
    }
    return Ctx(
      valueTy = CTy.Unsupported("a thread's clause has no datatype value"),
      ports = ports,
      stateVars = Set.empty[String] ++ (for (v <- g.annex.state) yield v.name),
      threadOwner = thread.classifier,
      invariantOwner = None(),
      clause = clause,
      th = g.gclSymbolTable.slangTypeHierarchy,
      aadlTypes = aadlTypes,
      indexHelpers = GclResolver.getIndexingTypeFingerprints(store))
  }

  /** The context of a datatype's invariants: its fields are bare identifiers of the value. */
  @pure def invariantCtx(datatype: ISZ[String], g: GclAnnexClauseInfo, aadlTypes: AadlTypes, store: Store): Ctx = {
    val valueTy: CTy = aadlTypes.typeMap.get(st"${(datatype, "::")}".render) match {
      case Some(t) => aadlCTy(t)
      case _ => CTy.Unsupported(s"the datatype ${st"${(datatype, "::")}".render} is not a model type")
    }
    return Ctx(
      valueTy = valueTy,
      ports = Map.empty,
      stateVars = Set.empty,
      threadOwner = ISZ(),
      invariantOwner = Some(datatype),
      clause = Clause.Invariant,
      th = g.gclSymbolTable.slangTypeHierarchy,
      aadlTypes = aadlTypes,
      indexHelpers = GclResolver.getIndexingTypeFingerprints(store))
  }

  /** The context of a GUMBO library function's body: its parameters only. */
  @pure def functionCtx(th: TypeHierarchy, aadlTypes: AadlTypes, store: Store): Ctx = {
    return Ctx(
      valueTy = CTy.Unsupported("a function has no datatype value"),
      ports = Map.empty,
      stateVars = Set.empty,
      threadOwner = ISZ(),
      invariantOwner = None(),
      clause = Clause.Function,
      th = th,
      aadlTypes = aadlTypes,
      indexHelpers = GclResolver.getIndexingTypeFingerprints(store))
  }

  /** A port of the thread whose clauses are normalized. */
  @datatype class PortInfo(val name: String, val isIn: B, val isEvent: B, val payload: CTy)

  /** Where an expression comes from.
    * - `ports`, `stateVars`: the thread's (empty for a datatype invariant);
    * - `threadOwner`: the owner path the resolver gives the thread's state variables and ports;
    * - `invariantOwner`: for a datatype invariant, the datatype's path (its fields are bare idents),
    *   and `valueTy` the value's representation;
    * - `clause`: the kind of clause (an assume reads a bare state variable as its pre-state; the
    *   resolver wraps most such reads in In(...) itself, but not those inside an array index). */
  @datatype class Ctx(val valueTy: CTy,
                      val ports: Map[String, PortInfo],
                      val stateVars: Set[String],
                      val threadOwner: ISZ[String],
                      val invariantOwner: Option[ISZ[String]],
                      val clause: Clause.Type,
                      val th: TypeHierarchy,
                      val aadlTypes: AadlTypes,
                      val indexHelpers: Map[String, TypeIdPath])
}

import GumboCNorm._

/** One normalization run: numbers NaN observation sites across everything it normalizes. */
@record class GumboCNormalizer(val reporter: Reporter) {

  var nextNanSite: Z = 0

  def err(posOpt: Option[Position], msg: String): Option[NExp] = {
    reporter.error(posOpt, toolName, msg)
    return None()
  }

  def cty(e: AST.Exp, ctx: Ctx): CTy = {
    e.typedOpt match {
      case Some(t) => return GumboCTyping.classify(t, ctx.th, ctx.aadlTypes)
      case _ => return CTy.Unsupported(s"the expression ${e.prettyST.render} has no resolved type")
    }
  }

  @pure def isNumeric(t: CTy): B = {
    t match {
      case _: CTy.Wrapped => return T
      case _: CTy.BigZ => return T
      case _: CTy.NonWrapped => return T
      case _: CTy.Float => return T
      case _ => return F
    }
  }

  @pure def isBits(t: CTy): B = {
    t match {
      case _: CTy.Wrapped => return T
      case _: CTy.Char => return T
      case _ => return F
    }
  }

  /** Whether the bits of a float-bearing operand are given (an input, state, a literal, or read from
    * one of them) rather than possibly computed (and so with unspecified NaN bits). */
  @pure def isDirect(e: NExp): B = {
    e match {
      case _: NPort => return T
      case _: NState => return T
      case _: NLitF32 => return T
      case _: NLitF64 => return T
      case _: NValue => return T
      case f: NField => return isDirect(f.base)
      case i: NIndex => return isDirect(i.array)
      case _ => return F
    }
  }

  @pure def hasFloat(t: CTy, aadlTypes: AadlTypes): B = {
    t match {
      case _: CTy.Float => return T
      case a: CTy.Aggregate => return GumboCTypes.containsFloat(a.aadlType)
      case o: CTy.Opt => return hasFloat(o.elem, aadlTypes)
      case _ => return F
    }
  }

  /** A site for an operation that observes its operands' float bits, if any operand holds a float. */
  def nanSiteFor(args: ISZ[NExp], observesBits: B, ctx: Ctx): Option[NanSite] = {
    if (!observesBits) {
      return None()
    }
    var floats = F
    var computed = F
    for (a <- args if hasFloat(a.ty, ctx.aadlTypes)) {
      floats = T
      computed = computed || !isDirect(a)
    }
    if (!floats) {
      return None()
    }
    val s = nextNanSite
    nextNanSite = nextNanSite + 1
    return Some(NanSite(s, computed))
  }

  @pure def unsupported(t: CTy): Option[String] = {
    t match {
      case u: CTy.Unsupported => return Some(u.why)
      case o: CTy.Opt => return unsupported(o.elem)
      case _ => return None()
    }
  }

  /** e normalized, or None after an error: also when e (or a part of it) has a type outside the
    * profile, whichever operation uses it. */
  def normalize(e: AST.Exp, ctx: Ctx): Option[NExp] = {
    normalizeNode(e, ctx) match {
      case Some(n) =>
        unsupported(n.ty) match {
          case Some(why) => return err(e.posOpt, s"${e.prettyST.render} has a type outside the C GUMBOX profile: $why")
          case _ => return Some(n)
        }
      case _ => return None()
    }
  }

  def normalizeNode(e: AST.Exp, ctx: Ctx): Option[NExp] = {
    e match {
      case l: AST.Exp.LitB => return Some(NLitBool(l.value, CTy.Bool(), l.posOpt))
      case l: AST.Exp.LitZ => return Some(NLitInt(l.value, CTy.BigZ(), l.posOpt))
      case l: AST.Exp.LitF32 => return Some(NLitF32(l.value, CTy.Float(32), l.posOpt))
      case l: AST.Exp.LitF64 => return Some(NLitF64(l.value, CTy.Float(64), l.posOpt))
      case l: AST.Exp.LitC => return Some(NLitChar(l.value, CTy.Char(), l.posOpt))
      case l: AST.Exp.LitString => return Some(NLitString(l.value, CTy.Str(), l.posOpt))
      case l: AST.Exp.StringInterpolate => return normalizeTypedLiteral(l, ctx)
      case i: AST.Exp.Ident => return normalizeIdent(i, ctx)
      case s: AST.Exp.Select => return normalizeSelect(s, ctx)
      case i: AST.Exp.Invoke => return normalizeInvoke(i, ctx)
      case b: AST.Exp.Binary => return normalizeBinary(b, ctx)
      case u: AST.Exp.Unary => return normalizeUnary(u, ctx)
      case i: AST.Exp.If =>
        val c = normalize(i.cond, ctx)
        val t = normalize(i.thenExp, ctx)
        val el = normalize(i.elseExp, ctx)
        if (c.isEmpty || t.isEmpty || el.isEmpty) {
          return None()
        }
        return Some(NIte(c.get, t.get, el.get, t.get.ty, i.posOpt))
      case i: AST.Exp.Input =>
        // In(x): the pre-state of a state variable
        i.exp match {
          case id: AST.Exp.Ident =>
            id.attr.resOpt match {
              case Some(v: AST.ResolvedInfo.Var) if ctx.stateVars.contains(v.id) =>
                if (ctx.clause == Clause.Initialize || ctx.clause == Clause.Integration) {
                  return err(i.posOpt, s"${i.prettyST.render}: there is no pre-state in an ${if (ctx.clause == Clause.Initialize) "initialize" else "integration"} clause")
                }
                return Some(NState(v.id, T, cty(id, ctx), i.posOpt))
              case _ =>
            }
          case _ =>
        }
        return err(i.posOpt, s"In(...) is supported on a GUMBO state variable only: ${i.prettyST.render}")
      case q: AST.Exp.QuantRange => return normalizeQuant(q, ctx)
      // a datatype invariant's value, explicit (the resolver writes an indexed field as `(this).a(...)`)
      case t: AST.Exp.This if ctx.invariantOwner.nonEmpty => return Some(NValue(ctx.valueTy, t.posOpt))
      case _ => return err(e.posOpt, s"the construct ${e.prettyST.render} is not supported by the C GUMBOX")
    }
  }

  def normalizeTypedLiteral(l: AST.Exp.StringInterpolate, ctx: Ctx): Option[NExp] = {
    val t: CTy = l.attr.typedOpt match {
      case Some(tt) => GumboCTyping.classify(tt, ctx.th, ctx.aadlTypes)
      case _ => CTy.Unsupported("an untyped literal")
    }
    if (l.args.nonEmpty || l.lits.size != 1) {
      return err(l.posOpt, s"the literal ${l.prettyST.render} is not supported by the C GUMBOX")
    }
    t match {
      case _: CTy.Wrapped =>
      case _: CTy.NonWrapped =>
      case _: CTy.BigZ =>
      case _ => return err(l.posOpt, s"the literal ${l.prettyST.render} is not an integer literal of a supported type")
    }
    // (a literal outside int64, e.g. a large z"..." or n64"...", is kept: emission makes it a Z_LIMIT
    // evaluation error, as it is a value the C core cannot represent)
    Z(l.lits(0).value) match {
      case Some(v) =>
        t match {
          // the type checker does not range-check wrapped types' literals: the JVM reduces them
          // modulo 2^width (s8"200" is -56, u8"-1" is 255)
          case w: CTy.Wrapped => return Some(NLitInt(GumboCNorm.wrap(v, w.width, w.signed), t, l.posOpt))
          case _ => return Some(NLitInt(v, t, l.posOpt))
        }
      case _ => return err(l.posOpt, s"the literal ${l.prettyST.render} is not an integer literal")
    }
  }

  def portRead(p: PortInfo, read: PortRead.Type, posOpt: Option[Position], ctx: Ctx): Option[NExp] = {
    if (p.isIn && ctx.clause == Clause.Initialize) {
      return err(posOpt, s"an initialize clause may not read the in port ${p.name}")
    }
    read match {
      case PortRead.Present => return Some(NPort(p.name, read, p.isIn, CTy.Bool(), posOpt))
      case PortRead.Payload =>
        if (!p.isEvent) {
          return err(posOpt, s"${p.name} is a data port: its value is read directly, not with .get")
        }
        p.payload match {
          case _: CTy.Empty => return err(posOpt, s"${p.name} is a pure event port: it has no payload")
          case _ => return Some(NPort(p.name, read, p.isIn, p.payload, posOpt))
        }
      case PortRead.Value =>
        if (p.isEvent) {
          return err(posOpt, s"${p.name} is an event port: its payload is read with .get, its presence with HasEvent")
        }
        return Some(NPort(p.name, read, p.isIn, p.payload, posOpt))
    }
  }

  def normalizeIdent(i: AST.Exp.Ident, ctx: Ctx): Option[NExp] = {
    i.attr.resOpt match {
      case Some(l: AST.ResolvedInfo.LocalVar) => return Some(NLocal(l.id, cty(i, ctx), i.posOpt))
      case Some(v: AST.ResolvedInfo.Var) =>
        ctx.invariantOwner match {
          case Some(owner) if v.owner == owner => return Some(NField(NValue(ctx.valueTy, i.posOpt), v.id, cty(i, ctx), i.posOpt))
          case _ =>
        }
        if (ctx.stateVars.contains(v.id) && v.owner == ctx.threadOwner) {
          if (ctx.clause == Clause.Integration) {
            return err(i.posOpt, s"an integration constraint may not read the state variable ${v.id}")
          }
          return Some(NState(v.id, ctx.clause == Clause.Assume, cty(i, ctx), i.posOpt))
        }
        ctx.ports.get(v.id) match {
          // an integration clause names its port with a bare identifier: a data port's value, or an
          // event-data port's payload (the constraint applies to a value that arrives)
          case Some(p) if v.owner == ctx.threadOwner =>
            return portRead(p, if (p.isEvent) PortRead.Payload else PortRead.Value, i.posOpt, ctx)
          case _ =>
        }
        return err(i.posOpt, s"the variable ${i.prettyST.render} is not a port, state variable or parameter of this clause")
      case _ => return err(i.posOpt, s"the identifier ${i.prettyST.render} is not supported by the C GUMBOX")
    }
  }

  /** `api.<port>` (the resolver's port access), or None */
  @pure def apiPort(e: AST.Exp, ctx: Ctx): Option[PortInfo] = {
    e match {
      case s: AST.Exp.Select =>
        s.receiverOpt match {
          // the resolver's synthetic `api` is unresolved; a parameter or variable named api is not it
          case Some(r: AST.Exp.Ident) if r.id.value == "api" && r.attr.resOpt.isEmpty => return ctx.ports.get(s.id.value)
          case _ => return None()
        }
      case _ => return None()
    }
  }

  def normalizeSelect(s: AST.Exp.Select, ctx: Ctx): Option[NExp] = {
    // api.p (a data port's value)
    apiPort(s, ctx) match {
      case Some(p) => return portRead(p, PortRead.Value, s.posOpt, ctx)
      case _ =>
    }
    // api.p.get / .nonEmpty / .isEmpty, resolved to Option's methods; any other selection on a port,
    // including a field named get, nonEmpty or isEmpty, is a field of its value
    val isOptionMethod: B = s.attr.resOpt match {
      case Some(_: AST.ResolvedInfo.Var) => F
      case _ => T
    }
    s.receiverOpt match {
      case Some(r) if isOptionMethod && (s.id.value == "get" || s.id.value == "nonEmpty" || s.id.value == "isEmpty") =>
        apiPort(r, ctx) match {
          case Some(p) =>
            s.id.value match {
              case "get" => return portRead(p, PortRead.Payload, s.posOpt, ctx)
              case "nonEmpty" => return portRead(p, PortRead.Present, s.posOpt, ctx)
              case "isEmpty" =>
                portRead(p, PortRead.Present, s.posOpt, ctx) match {
                  case Some(pr) => return Some(NOp(Op.Not, ISZ(pr), CTy.Bool(), None(), s.posOpt))
                  case _ => return None()
                }
              case x => return err(s.posOpt, s"the port selection .$x is not supported by the C GUMBOX")
            }
          case _ =>
        }
      case _ =>
    }
    s.attr.resOpt match {
      case Some(e: AST.ResolvedInfo.EnumElement) => return Some(NEnumLit(e.owner, e.ordinal, cty(s, ctx), s.posOpt))
      case Some(v: AST.ResolvedInfo.Var) if s.receiverOpt.nonEmpty =>
        // a record field
        normalize(s.receiverOpt.get, ctx) match {
          case Some(base) => return Some(NField(base, v.id, cty(s, ctx), s.posOpt))
          case _ => return None()
        }
      // `<exp>.toZ`, ZLike's own method (the resolver rewrites `x.toZ` on a variable to
      // conversions.<T>.toZ(x), but leaves it on other receivers, e.g. an indexed element): the same
      // value as conversions.<T>.toZ
      case Some(m: AST.ResolvedInfo.Method) if s.receiverOpt.nonEmpty && m.id == "toZ" =>
        val from: String = s.receiverOpt.get.typedOpt match {
          case Some(t: AST.Typed.Name) if t.ids.size == 3 && t.ids(0) == "org" && t.ids(1) == "sireum" => t.ids(2)
          case _ => return err(s.posOpt, s"the selection ${s.prettyST.render} is not supported by the C GUMBOX")
        }
        if (!GumboCNorm.isSupportedConversion(from, "toZ")) {
          return err(s.posOpt, s"the conversion conversions.$from.toZ is not in the C GUMBOX's conversion table")
        }
        normalize(s.receiverOpt.get, ctx) match {
          case Some(a) => return Some(NConv(from, "toZ", a, cty(s, ctx), nanSiteFor(ISZ(a), F, ctx), s.posOpt))
          case _ => return None()
        }
      case _ => return err(s.posOpt, s"the selection ${s.prettyST.render} is not supported by the C GUMBOX")
    }
  }

  def normalizeArgs(args: ISZ[AST.Exp], ctx: Ctx): Option[ISZ[NExp]] = {
    var ret = ISZ[NExp]()
    var ok = T
    for (a <- args) {
      normalize(a, ctx) match {
        case Some(n) => ret = ret :+ n
        case _ => ok = F
      }
    }
    return if (ok) Some(ret) else None()
  }

  def normalizeInvoke(i: AST.Exp.Invoke, ctx: Ctx): Option[NExp] = {
    i.attr.resOpt match {
      // conversions.<From>.<method>(x)
      case Some(m: AST.ResolvedInfo.Method) if m.owner.size == 4 && m.owner(0) == "org" && m.owner(1) == "sireum" &&
        m.owner(2) == "conversions" && i.args.size == 1 =>
        val from = m.owner(3)
        if (!GumboCNorm.isSupportedConversion(from, m.id)) {
          return err(i.posOpt, s"the conversion conversions.$from.${m.id} is not in the C GUMBOX's conversion table")
        }
        normalize(i.args(0), ctx) match {
          case Some(a) =>
            val raw = ops.StringOps(m.id).startsWith("toRaw")
            return Some(NConv(from, m.id, a, cty(i, ctx), nanSiteFor(ISZ(a), raw, ctx), i.posOpt))
          case _ => return None()
        }
      // the resolver's index helper: <Array>.<fingerprint>(z)
      case Some(m: AST.ResolvedInfo.Method) if ctx.indexHelpers.contains(m.id) && i.args.size == 1 =>
        // the registry maps a helper to the index type it produces, <Array>.I; the helper's owner is
        // the array
        val indexType = ctx.indexHelpers.get(m.id).get
        val array = m.owner
        if (indexType != (array :+ "I")) {
          return err(i.posOpt, s"the index helper ${m.id} produces ${st"${(indexType, ".")}".render}, not the index type of ${st"${(array, ".")}".render}")
        }
        normalize(i.args(0), ctx) match {
          case Some(z) => return Some(NIndexConv(z, array, cty(i, ctx), i.posOpt))
          case _ => return None()
        }
      // an array element: <array>(<index helper>(z)); the array is the receiver itself for
      // `<exp>.apply(...)` (e.g. In(sa)(i)), else the invoke's identifier, selected from the receiver
      // if there is one (a field, a port `api.p`, a payload `api.p.get`) or else a variable
      case Some(m: AST.ResolvedInfo.Method) if m.mode == AST.MethodMode.Select && m.owner == ISZ[String]("org", "sireum") &&
        m.id == "IS" && i.args.size == 1 =>
        val isApply: B = i.ident.attr.resOpt match {
          case Some(_: AST.ResolvedInfo.Var) => F
          case _ => i.ident.id.value == "apply"
        }
        val arrayOpt: Option[NExp] = i.receiverOpt match {
          case Some(r) if isApply => normalize(r, ctx)
          case Some(_) => normalizeSelect(AST.Exp.Select(i.receiverOpt, i.ident.id, ISZ(), i.ident.attr), ctx)
          case _ => normalize(i.ident, ctx)
        }
        if (arrayOpt.isEmpty) {
          return None()
        }
        normalize(i.args(0), ctx) match {
          case Some(idx: NIndexConv) => return Some(NIndex(arrayOpt.get, idx, cty(i, ctx), i.posOpt))
          case Some(_) => return err(i.posOpt, s"the index of ${i.prettyST.render} does not go through the resolver's index helper")
          case _ => return None()
        }
      // a GUMBO function (the thread's or a library's; the resolver rejects functions in datatype annexes)
      case Some(m: AST.ResolvedInfo.Method) if m.mode == AST.MethodMode.Method && (i.receiverOpt.isEmpty || m.isInObject) =>
        normalizeArgs(i.args, ctx) match {
          case Some(args) => return Some(NCall(m.owner :+ m.id, args, cty(i, ctx), i.posOpt))
          case _ => return None()
        }
      case _ => return err(i.posOpt, s"the call ${i.prettyST.render} is not supported by the C GUMBOX")
    }
  }

  def normalizeBinary(b: AST.Exp.Binary, ctx: Ctx): Option[NExp] = {
    val lOpt = normalize(b.left, ctx)
    val rOpt = normalize(b.right, ctx)
    if (lOpt.isEmpty || rOpt.isEmpty) {
      return None()
    }
    val l = lOpt.get
    val r = rOpt.get
    val lt = l.ty
    val kindOpt: Option[AST.ResolvedInfo.BuiltIn.Kind.Type] = b.attr.resOpt match {
      case Some(bi: AST.ResolvedInfo.BuiltIn) => Some(bi.kind)
      // resolver-generated nodes (MustSend's expansion) carry the invocation's attributes: by spelling
      case Some(m: AST.ResolvedInfo.Method) if ops.StringOps(m.id).startsWith("uif__") =>
        if (b.op == AST.Exp.BinaryOp.CondAnd) Some(AST.ResolvedInfo.BuiltIn.Kind.BinaryCondAnd)
        else if (b.op == AST.Exp.BinaryOp.Eq) Some(AST.ResolvedInfo.BuiltIn.Kind.BinaryEq)
        else None()
      case _ => None()
    }
    if (kindOpt.isEmpty) {
      return err(b.posOpt, s"the operation ${b.prettyST.render} is not supported by the C GUMBOX")
    }
    val boolT: CTy = CTy.Bool()
    val args = ISZ(l, r)
    def mk(op: Op.Type, t: CTy): Option[NExp] = {
      return Some(NOp(op, args, t, None(), b.posOpt))
    }
    def bad(): Option[NExp] = {
      return err(b.posOpt, s"the operation ${b.prettyST.render} is not supported on these types by the C GUMBOX")
    }
    val isBool: B = lt == boolT
    val isFloat: B = lt.isInstanceOf[CTy.Float]
    val isAggregate: B = lt.isInstanceOf[CTy.Aggregate]
    kindOpt.get match {
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryAdd => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Add, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinarySub => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Sub, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryMul => return if (isNumeric(lt)) mk(Op.Mul, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryDiv => return if (isNumeric(lt)) mk(Op.Div, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryRem => return if (isNumeric(lt)) mk(Op.Rem, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryShl => return if (isBits(lt)) mk(Op.Shl, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryShr => return if (isBits(lt)) mk(Op.Shr, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryUshr => return if (isBits(lt)) mk(Op.Ushr, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryLt => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Lt, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryLe => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Le, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryGt => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Gt, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryGe => return if (isNumeric(lt) || lt == CTy.Char()) mk(Op.Ge, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryEq =>
        return Some(NOp(Op.Eq, args, boolT, nanSiteFor(args, T, ctx), b.posOpt))
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryNe =>
        return Some(NOp(Op.Ne, args, boolT, nanSiteFor(args, T, ctx), b.posOpt))
      // ≡ and ≢ resolve to the same kinds as === and =!=, but F32/F64 have no ≡: on floats the JVM
      // compares bits.  Neither front end produces them; rejected rather than guessed.
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryEquiv if b.op == AST.Exp.BinaryOp.EquivUni => return bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryInequiv if b.op == AST.Exp.BinaryOp.InequivUni => return bad()
      // ===, =!=: IEEE on floats, Slang's == on other scalars; on an aggregate, its === (which may
      // still compare floats by bits, in an array: a site, conservatively)
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryEquiv =>
        return if (isFloat) mk(Op.Ieq, boolT)
        else if (isAggregate) Some(NOp(Op.Equiv, args, boolT, nanSiteFor(args, T, ctx), b.posOpt))
        else mk(Op.Eq, boolT)
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryInequiv =>
        return if (isFloat) mk(Op.Ine, boolT)
        else if (isAggregate) Some(NOp(Op.Inequiv, args, boolT, nanSiteFor(args, T, ctx), b.posOpt))
        else mk(Op.Ne, boolT)
      // ~~, !~: floats only
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryFpEq => return if (isFloat) mk(Op.Ieq, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryFpNe => return if (isFloat) mk(Op.Ine, boolT) else bad()
      // &, |, |^: eager on Booleans, bitwise on bit vectors and Characters
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryAnd => return if (isBool) mk(Op.And, boolT) else if (isBits(lt)) mk(Op.BitAnd, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryOr => return if (isBool) mk(Op.Or, boolT) else if (isBits(lt)) mk(Op.BitOr, lt) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryXor => return if (isBool) mk(Op.Xor, boolT) else if (isBits(lt)) mk(Op.BitXor, lt) else bad()
      // ->: / __>: (eager) and -->: / ___>: / implies (conditional)
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryImply => return if (isBool) mk(Op.Imply, boolT) else bad()
      // =>: on B is ->: (B.scala)
      case AST.ResolvedInfo.BuiltIn.Kind.Arrow => return if (isBool) mk(Op.Imply, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryCondAnd => return if (isBool) mk(Op.CondAnd, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryCondOr => return if (isBool) mk(Op.CondOr, boolT) else bad()
      case AST.ResolvedInfo.BuiltIn.Kind.BinaryCondImply => return if (isBool) mk(Op.CondImply, boolT) else bad()
      case _ => return bad()
    }
  }

  def normalizeUnary(u: AST.Exp.Unary, ctx: Ctx): Option[NExp] = {
    normalize(u.exp, ctx) match {
      case Some(x) =>
        val t = x.ty
        u.op match {
          case AST.Exp.UnaryOp.Not =>
            return if (t == CTy.Bool()) Some(NOp(Op.Not, ISZ(x), t, None(), u.posOpt))
            else err(u.posOpt, s"! on a non-Boolean: ${u.prettyST.render}")
          // unary + is the identity
          case AST.Exp.UnaryOp.Plus =>
            return if (isNumeric(t)) Some(x) else err(u.posOpt, s"unary + on ${u.prettyST.render} is not supported")
          case AST.Exp.UnaryOp.Minus =>
            return if (isNumeric(t)) Some(NOp(Op.Neg, ISZ(x), t, None(), u.posOpt))
            else err(u.posOpt, s"unary - on ${u.prettyST.render} is not supported")
          // ~ is logical negation on a Boolean, complement on a bit vector or Character
          case AST.Exp.UnaryOp.Complement =>
            return if (t == CTy.Bool()) Some(NOp(Op.Not, ISZ(x), t, None(), u.posOpt))
            else if (isBits(t)) Some(NOp(Op.BitNot, ISZ(x), t, None(), u.posOpt))
            else err(u.posOpt, s"~ on ${u.prettyST.render} is not supported (bit operations on non-wrapped types are outside the profile)")
        }
      case _ => return None()
    }
  }

  def normalizeQuant(q: AST.Exp.QuantRange, ctx: Ctx): Option[NExp] = {
    if (q.fun.params.size != 1 || q.fun.params(0).idOpt.isEmpty) {
      return err(q.posOpt, s"a quantifier must bind exactly one variable: ${q.prettyST.render}")
    }
    val v = q.fun.params(0).idOpt.get.value
    // the binder's type is the domain's (so is the QuantRange's typedOpt)
    val vTy: CTy = q.fun.params(0).typedOpt match {
      case Some(t) => GumboCTyping.classify(t, ctx.th, ctx.aadlTypes)
      case _ => cty(q.lo, ctx)
    }
    val lo = normalize(q.lo, ctx)
    val hi = normalize(q.hi, ctx)
    val bodyExp: Option[AST.Exp] = q.fun.exp match {
      case AST.Stmt.Expr(x, _) => Some(x)
      case _ => None()
    }
    if (bodyExp.isEmpty) {
      return err(q.posOpt, s"a quantifier's body must be an expression: ${q.prettyST.render}")
    }
    val body = normalize(bodyExp.get, ctx)
    if (lo.isEmpty || hi.isEmpty || body.isEmpty) {
      return None()
    }
    return Some(NQuant(q.isForall, v, vTy, lo.get, hi.get, q.hiExact, body.get, CTy.Bool(), q.posOpt))
  }
}
