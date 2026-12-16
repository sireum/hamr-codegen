// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.gumboc.GumboCNorm._
import org.sireum.hamr.codegen.common.gumboc.GumboCTyping.CTy
import org.sireum.hamr.codegen.common.symbols.{GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, BaseType, EnumType, RecordType}
import org.sireum.hamr.ir
import org.sireum.lang.{ast => AST}
import org.sireum.message.{Position, Reporter}

/** Emission of GumboCNorm forms to C (milestone 1, step 2b-3; ~/devel/archive/ros2-unit-testing/m1/step2/PLAN.md,
  * "2b-3 design").  A-normal form: every operation into a fresh temporary, operands left to right;
  * a failing operation returns at once through hamr_gx_fail (no goto), so declarations with
  * initializers anywhere are valid C11 and C++17.  Every emitted function has the protocol
  * `static bool f(hamr_gx_ctx *cx, <params>, <T> *out)`; it marks `cx` and every parameter used (a
  * body that cannot fail does not use `cx`, and a clause or function need not read every
  * parameter: a presence-only clause on an event-data port, a GUMBO function's unused parameter). */
object GumboCEmit {

  /** Where expressions read their inputs: a port's value `<inPort|outPort><port>`, its presence
    * `<inPort|outPort><port><present>`, a state variable `<preState|postState><name>`, a datatype
    * invariant's value `value` (port, state and field names as GumboCTypes.fieldName gives them).
    * Prefixes must keep these apart from the emitted code's own names: `cx`, `out`, temporaries
    * `t<N>` and locals `l_<name>` (an empty prefix could collide with them).
    * `aggByPtr`: ports and state variables of a record, array or String type are pointers to their
    * values (`(*<name>)`), as a predicate's parameters are. `payloadPresent`: an event-data port's
    * payload is known to be present (an integration constraint, called by its guard only when it
    * is), so reading it is not checked. */
  @datatype class Env(val inPort: String,
                      val outPort: String,
                      val present: String,
                      val preState: String,
                      val postState: String,
                      val value: String,
                      val aggByPtr: B,
                      val payloadPresent: B) {
    /** a port's or state variable's value of type t, by its C name */
    @strictpure def read(name: String, t: CTy): ST =
      if (aggByPtr && byPtr(t)) st"(*$name)" else st"$name"
  }

  /** Whether a value of type t is passed by pointer: a record, array or String. */
  @strictpure def byPtr(t: CTy): B = t match {
    case _: CTy.Aggregate => T
    case _: CTy.Str => T
    case _ => F
  }

  /** An emitted expression: its statements, then a side-effect-free C expression for its value
    * (a temporary, a literal, or an lvalue of the environment). */
  @datatype class Em(val stmts: ISZ[ST], val value: ST)

  /** A conversion type (conversions/extension.scala) as step 1's conformance test describes it:
    * kind b, c, z (Z and @range types), bits (S and U types), f32, f64; `beyond64` if its values
    * reach above INT64_MAX (Z, N, N64). */
  @datatype class CT(val name: String, val kind: String, val width: Z, val signed: B, val min: Z, val max: Z,
                     val beyond64: B) {
    @strictpure def wrapped: B = kind == "bits" && (signed || width == 8 || width == 16 || width == 32 || width == 64)

    @strictpure def cType: String = kind match {
      case "b" => "bool"
      case "c" => "uint32_t"
      case "f32" => "float"
      case "f64" => "double"
      case "bits" if wrapped => s"${if (signed) "" else "u"}int${width}_t"
      case _ => "int64_t"
    }
  }

  /** A failure site: its number (`cx->site`), error kind, position and what fails there. */
  @datatype class SiteInfo(val id: Z, val kind: String, val posOpt: Option[Position], val what: String)

  /** A GUMBO function called, and where it is first called. */
  @datatype class Called(val path: ISZ[String], val posOpt: Option[Position])

  /** An emitted clause or function: its prototype and definition, the GUMBO functions it calls
    * directly, and the aggregate types its NaN observations test (`nanHelpers` of the surviving ones
    * only: a helper only a dropped clause or pruned function needed would be an unused function). */
  @datatype class CFun(val proto: ST, val defn: ST, val callees: ISZ[ISZ[String]], val nanTypes: ISZ[AadlType])

  /** The GUMBO functions emitted: those that emitted (with everything they call), by path in order,
    * with their prototypes, definitions, direct callees and NaN-tested types, and those that did not
    * -- a clause that calls one of `failed` must be dropped. `reachable` keeps only what the surviving
    * clauses call. */
  @datatype class Functions(val paths: ISZ[ISZ[String]],
                            val protos: ISZ[ST],
                            val defs: ISZ[ST],
                            val callees: ISZ[ISZ[ISZ[String]]],
                            val nanTypes: ISZ[ISZ[AadlType]],
                            val failed: ISZ[ISZ[String]]) {

    /** The functions `roots` (the GUMBO functions the surviving clauses call) reach: a function only
      * a dropped clause or function called would be an unused static function in the C file. */
    @pure def reachable(roots: ISZ[ISZ[String]]): Functions = {
      var seen = ISZ[ISZ[String]]()
      var work = roots
      while (work.nonEmpty) {
        val p = work(0)
        work = ops.ISZOps(work).drop(1)
        val i = ops.ISZOps(paths).indexOf(p)
        if (i < paths.size && !ops.ISZOps(seen).contains(p)) {
          seen = seen :+ p
          work = work ++ callees(i)
        }
      }
      val keep: ISZ[Z] = for (i <- paths.indices if ops.ISZOps(seen).contains(paths(i))) yield i
      return Functions(
        paths = for (i <- keep) yield paths(i),
        protos = for (i <- keep) yield protos(i),
        defs = for (i <- keep) yield defs(i),
        callees = for (i <- keep) yield callees(i),
        nanTypes = for (i <- keep) yield nanTypes(i),
        failed = failed)
    }
  }

  @pure def describe(t: CTy): String = {
    t match {
      case u: CTy.Unsupported => return u.why
      case _ => return t.string
    }
  }

  @pure def pow2(n: Z): Z = {
    var r: Z = 1
    for (_ <- 0 until n) {
      r = r * 2
    }
    return r
  }

  @pure def conversionType(name: String): Option[CT] = {
    val i64min = GumboCTyping.int64Min
    val i64max = GumboCTyping.int64Max
    name match {
      case "B" => return Some(CT(name, "b", 1, F, 0, 1, F))
      case "C" => return Some(CT(name, "c", 32, F, 0, pow2(32) - 1, F))
      case "Z" => return Some(CT(name, "z", 64, T, i64min, i64max, T))
      case "Z8" => return Some(CT(name, "z", 8, T, -128, 127, F))
      case "Z16" => return Some(CT(name, "z", 16, T, -32768, 32767, F))
      case "Z32" => return Some(CT(name, "z", 32, T, -pow2(31), pow2(31) - 1, F))
      case "Z64" => return Some(CT(name, "z", 64, T, i64min, i64max, F))
      case "N" => return Some(CT(name, "z", 64, F, 0, i64max, T))
      case "N8" => return Some(CT(name, "z", 8, F, 0, 255, F))
      case "N16" => return Some(CT(name, "z", 16, F, 0, 65535, F))
      case "N32" => return Some(CT(name, "z", 32, F, 0, pow2(32) - 1, F))
      case "N64" => return Some(CT(name, "z", 64, F, 0, i64max, T))
      case "F32" => return Some(CT(name, "f32", 32, T, 0, 0, F))
      case "F64" => return Some(CT(name, "f64", 64, T, 0, 0, F))
      case _ =>
    }
    val ops = org.sireum.ops.StringOps(name)
    if (name.size >= 2 && (ops.startsWith("S") || ops.startsWith("U"))) {
      Z(ops.substring(1, name.size)) match {
        case Some(w) if 1 <= w && w <= 64 =>
          if (ops.startsWith("S")) {
            if (w == 8 || w == 16 || w == 32 || w == 64) {
              return Some(CT(name, "bits", w, T, -pow2(w - 1), pow2(w - 1) - 1, F))
            }
          } else {
            return Some(CT(name, "bits", w, F, 0, pow2(w) - 1, F))
          }
        case _ =>
      }
    }
    return None()
  }

  /** an int64_t literal */
  val uint64Max: Z = z"18446744073709551615"

  @pure def i64Lit(v: Z): String = {
    return if (v == GumboCTyping.int64Min) "INT64_MIN" else s"INT64_C($v)"
  }

  /** a C parameter declaration's name: what follows its last space or `*` */
  @pure def paramName(decl: ST): String = {
    val cis = conversions.String.toCis(decl.render)
    var i = cis.size
    while (i > 0 && cis(i - 1) != ' ' && cis(i - 1) != '*') {
      i = i - 1
    }
    return conversions.String.fromCis(ops.ISZOps(cis).slice(i, cis.size))
  }

  /** an operation's Slang symbol, for a site's description */
  @pure def opSymbol(op: Op.Type): String = {
    op match {
      case Op.Add => return "+"
      case Op.Sub => return "-"
      case Op.Mul => return "*"
      case Op.Div => return "/"
      case Op.Rem => return "%"
      case Op.Neg => return "unary -"
      case Op.BitAnd => return "&"
      case Op.BitOr => return "|"
      case Op.BitXor => return "|^"
      case Op.BitNot => return "~"
      case Op.Shl => return "<<"
      case Op.Shr => return ">>"
      case Op.Ushr => return ">>>"
      case Op.Lt => return "<"
      case Op.Le => return "<="
      case Op.Gt => return ">"
      case Op.Ge => return ">="
      case Op.Eq => return "=="
      case Op.Ne => return "!="
      case Op.Ieq => return "==="
      case Op.Ine => return "=!="
      case Op.Equiv => return "==="
      case Op.Inequiv => return "=!="
      case Op.Not => return "!"
      case Op.And => return "&"
      case Op.Or => return "|"
      case Op.Xor => return "|^"
      case Op.Imply => return "->:"
      case Op.CondAnd => return "&&"
      case Op.CondOr => return "||"
      case Op.CondImply => return "-->:"
    }
  }

  @pure def localName(n: String): String = {
    return s"l_${GumboCTypes.mangle(ISZ(n))}"
  }

  @pure def functionName(path: ISZ[String]): String = {
    return s"gx_fn_${GumboCTypes.mangle(path)}"
  }

  @pure def aadlTypeOf(name: ISZ[String], aadlTypes: AadlTypes): Option[AadlType] = {
    return aadlTypes.typeMap.get(st"${(name, "::")}".render)
  }
}

import GumboCEmit._

/** One emission run over the expressions of a model: numbers temporaries and failure sites, and
  * collects the GUMBO functions called, the aggregate types whose NaN observations need a helper,
  * and the model types its C names (`exprTypes`, `usesString`), which the portable header must
  * define (`GumboCTypes.generate`'s `exprTypes`/`exprString`: a String or enum literal can name a
  * type no port, state variable or signature uses).
  * Order of use: every clause (`function`), then `functions` (the closure of the GUMBO functions
  * called), dropping each clause that `callsFailed`, then `Functions.reachable` from the surviving
  * clauses' callees, then `nanHelpers` of the surviving clauses' and reachable functions' `nanTypes`
  * (they precede the functions and clauses in the C file), and the portable header with
  * `exprTypes`/`usesString`. A clause that fails to emit leaves no trace (no functions or types
  * requested). */
@record class GumboCEmitter(val aadlTypes: AadlTypes, val stringCapacity: Z, val nz: GumboCNormalizer, val reporter: Reporter) {

  var nextTemp: Z = 0
  var nextSite: Z = 0
  var called: ISZ[Called] = ISZ()
  // the aggregate types the NaN observations of the clause or function being emitted test
  var nanTypes: ISZ[AadlType] = ISZ()
  var sites: ISZ[SiteInfo] = ISZ()
  // the NaN observation sites (kind NAN): a site's id, and the comparison or conversion it observes
  var nanSites: ISZ[SiteInfo] = ISZ()
  // the enum, record and array types the emitted C names, and whether it names hamr_String
  var exprTypes: ISZ[AadlType] = ISZ()
  var usesString: B = F
  // the functions called by the clause or function being emitted
  var callees: ISZ[ISZ[String]] = ISZ()

  def err(posOpt: Option[Position], msg: String): Option[Em] = {
    reporter.error(posOpt, toolName, msg)
    return None()
  }

  def fresh(): String = {
    val n = s"t$nextTemp"
    nextTemp = nextTemp + 1
    return n
  }

  /** a numbered failure site (recorded in `sites`), with its source position as a comment */
  def site(kind: String, posOpt: Option[Position], what: String): (Z, ST) = {
    val s = nextSite
    nextSite = nextSite + 1
    sites = sites :+ SiteInfo(s, kind, posOpt, what)
    val where: String = posOpt match {
      case Some(p) => s" (line ${p.beginLine}, column ${p.beginColumn})"
      case _ => ""
    }
    return (s, st"/* site $s: $what$where */")
  }

  /** `if (!(cond)) return hamr_gx_fail(...)` */
  def check(cond: ST, kind: String, posOpt: Option[Position], what: String): ST = {
    val (s, comment) = site(kind, posOpt, what)
    return (
      st"""$comment
          |if (!($cond)) {
          |  return hamr_gx_fail(cx, HAMR_GX_ERR_$kind, ${s}u);
          |}""")
  }

  def needType(t: AadlType): Unit = {
    if (!ops.ISZOps(exprTypes).contains(t)) {
      exprTypes = exprTypes :+ t
    }
  }

  /** the C type of t; records the model type it names (`exprTypes`, `usesString`) */
  def cType(t: CTy, posOpt: Option[Position]): Option[String] = {
    t match {
      case _: CTy.Bool => return Some("bool")
      case w: CTy.Wrapped => return Some(w.cType)
      case _: CTy.BigZ => return Some("int64_t")
      case _: CTy.NonWrapped => return Some("int64_t")
      case _: CTy.Char => return Some("uint32_t")
      case f: CTy.Float => return Some(if (f.width == 32) "float" else "double")
      case _: CTy.Str =>
        usesString = T
        return Some("hamr_String")
      case e: CTy.EnumT =>
        aadlTypeOf(e.name, aadlTypes) match {
          case Some(a) =>
            needType(a)
            return Some(GumboCTypes.cName(a))
          case _ =>
            reporter.error(posOpt, toolName, s"the enum ${st"${(e.name, "::")}".render} is not a model type")
            return None()
        }
      case a: CTy.Aggregate =>
        needType(a.aadlType)
        return Some(GumboCTypes.cName(a.aadlType))
      case _ =>
        reporter.error(posOpt, toolName, s"no C representation: ${describe(t)}")
        return None()
    }
  }

  /** the runtime helper family of a scalar type (hamr_<prefix>_<op>) */
  @pure def prefix(t: CTy): String = {
    t match {
      case w: CTy.Wrapped => return w.helperPrefix
      case _: CTy.Char => return "c"
      case f: CTy.Float => return if (f.width == 32) "f32" else "f64"
      case _ => return "z"
    }
  }

  @pure def isZLike(t: CTy): B = {
    t match {
      case _: CTy.BigZ => return T
      case _: CTy.NonWrapped => return T
      case _ => return F
    }
  }

  /** `T t = <exp>;` */
  def bind(t: CTy, exp: ST, posOpt: Option[Position]): Option[(ST, String)] = {
    cType(t, posOpt) match {
      case Some(ct) =>
        val n = fresh()
        return Some((st"$ct $n = $exp;", n))
      case _ => return None()
    }
  }

  def emitAll(es: ISZ[NExp], env: Env): Option[ISZ[Em]] = {
    var r = ISZ[Em]()
    for (e <- es) {
      emit(e, env) match {
        case Some(m) => r = r :+ m
        case _ => return None()
      }
    }
    return Some(r)
  }

  @pure def stmtsOf(ems: ISZ[Em]): ISZ[ST] = {
    var r = ISZ[ST]()
    for (m <- ems) {
      r = r ++ m.stmts
    }
    return r
  }

  def emit(e: NExp, env: Env): Option[Em] = {
    e match {
      case l: NLitBool => return Some(Em(ISZ(), st"${if (l.value) "true" else "false"}"))
      case l: NLitInt => return emitIntLit(l)
      case l: NLitF32 => return Some(Em(ISZ(), st"hamr_f32_of_bits(UINT32_C(${conversions.U32.toZ(conversions.F32.toRawU32(l.value))}))"))
      case l: NLitF64 => return Some(Em(ISZ(), st"hamr_f64_of_bits(UINT64_C(${conversions.U64.toZ(conversions.F64.toRawU64(l.value))}))"))
      case l: NLitChar => return Some(Em(ISZ(), st"UINT32_C(${l.value.toZ})"))
      case l: NLitString =>
        val bytes = conversions.String.toU8is(l.value)
        if (conversions.String.fromU8is(bytes) != l.value) {
          // e.g. a lone surrogate, which UTF-8 encoding replaces: the JVM's value is not these bytes
          return err(l.posOpt, "the String literal is not valid Unicode")
        }
        if (bytes.size > stringCapacity) {
          return err(l.posOpt, s"the String literal needs ${bytes.size} bytes, over the String capacity $stringCapacity")
        }
        usesString = T
        val n = fresh()
        val bs: ISZ[ST] = for (b <- bytes) yield st"${conversions.U8.toZ(b)}"
        val init: ST = if (bytes.isEmpty) st"{ 0u, { 0 } }" else st"{ ${bytes.size}u, { ${(bs, ", ")} } }"
        return Some(Em(ISZ(st"hamr_String $n = $init;"), st"$n"))
      case p: NPort =>
        val base: String = s"${if (p.isIn) env.inPort else env.outPort}${GumboCTypes.fieldName(p.port)}"
        p.read match {
          case PortRead.Value => return Some(Em(ISZ(), env.read(base, p.ty)))
          case PortRead.Present => return Some(Em(ISZ(), st"$base${env.present}"))
          case PortRead.Payload if env.payloadPresent => return Some(Em(ISZ(), env.read(base, p.ty)))
          case PortRead.Payload =>
            return Some(Em(ISZ(check(st"$base${env.present}", "ABSENT_EVENT", p.posOpt, s"the payload of ${p.port}")), env.read(base, p.ty)))
        }
      case s: NState =>
        return Some(Em(ISZ(), env.read(s"${if (s.pre) env.preState else env.postState}${GumboCTypes.fieldName(s.name)}", s.ty)))
      case l: NLocal => return Some(Em(ISZ(), st"${localName(l.name)}"))
      case v: NValue =>
        // the datatype of an invariant's value: recorded like any type the C names
        cType(v.ty, v.posOpt) match {
          case Some(_) => return Some(Em(ISZ(), st"${env.value}"))
          case _ => return None()
        }
      case f: NField =>
        emit(f.base, env) match {
          case Some(b) => return Some(Em(b.stmts, st"(${b.value}).${GumboCTypes.fieldName(f.field)}"))
          case _ => return None()
        }
      case i: NIndexConv =>
        val (lo, hi): (Z, Z) = i.ty match {
          case n: CTy.NonWrapped => (n.lo, n.hi)
          case _ => return err(i.posOpt, s"the index type of ${st"${(i.array, ".")}".render} is not a range type")
        }
        emit(i.z, env) match {
          case Some(z) =>
            return Some(Em(z.stmts :+ check(st"hamr_in_range_i64(${z.value}, ${i64Lit(lo)}, ${i64Lit(hi)})", "INDEX_RANGE",
              i.posOpt, s"an index of ${st"${(i.array, ".")}".render}"), z.value))
          case _ => return None()
        }
      case i: NIndex =>
        val lo: Z = i.idx.ty match {
          case n: CTy.NonWrapped => n.lo
          case _ => 0
        }
        emitAll(ISZ(i.array, i.idx), env) match {
          case Some(ems) =>
            val offset: ST = if (lo == 0) ems(1).value else st"(${ems(1).value} - ${i64Lit(lo)})"
            return Some(Em(stmtsOf(ems), st"(${ems(0).value}).elems[(size_t) $offset]"))
          case _ => return None()
        }
      case o: NOp => return emitOp(o, env)
      case c: NConv => return emitConv(c, env)
      case i: NIte =>
        val c = emit(i.cond, env)
        val t = emit(i.thenExp, env)
        val el = emit(i.elseExp, env)
        if (c.isEmpty || t.isEmpty || el.isEmpty) {
          return None()
        }
        cType(i.ty, i.posOpt) match {
          case Some(ct) =>
            val n = fresh()
            return Some(Em(c.get.stmts :+
              st"""$ct $n;
                  |if (${c.get.value}) {
                  |  ${(t.get.stmts, "\n")}
                  |  $n = ${t.get.value};
                  |} else {
                  |  ${(el.get.stmts, "\n")}
                  |  $n = ${el.get.value};
                  |}""", st"$n"))
          case _ => return None()
        }
      case q: NQuant => return emitQuant(q, env)
      case c: NCall =>
        val ct = cType(c.ty, c.posOpt)
        emitAll(c.args, env) match {
          case Some(args) if ct.nonEmpty =>
            if (!ops.ISZOps(called).exists((x: Called) => x.path == c.function)) {
              called = called :+ Called(c.function, c.posOpt)
            }
            if (!ops.ISZOps(callees).contains(c.function)) {
              callees = callees :+ c.function
            }
            val n = fresh()
            val actuals: ISZ[ST] = for (a <- args) yield a.value
            val comma: String = if (actuals.isEmpty) "" else ", "
            return Some(Em(stmtsOf(args) :+
              st"""${ct.get} $n;
                  |if (!${functionName(c.function)}(cx$comma${(actuals, ", ")}, &$n)) {
                  |  return false;
                  |}""", st"$n"))
          case _ => return None()
        }
      case l: NEnumLit =>
        aadlTypeOf(l.enumName, aadlTypes) match {
          case Some(en: EnumType) =>
            if (l.ordinal < 0 || l.ordinal >= en.values.size) {
              return err(l.posOpt, s"the enum ${st"${(l.enumName, "::")}".render} has no literal ${l.ordinal}")
            }
            needType(en)
            return Some(Em(ISZ(), st"${GumboCTypes.cName(en)}_${GumboCTypes.mangle(ISZ(en.values(l.ordinal)))}"))
          case _ => return err(l.posOpt, s"the enum ${st"${(l.enumName, "::")}".render} is not a model type")
        }
    }
  }

  def emitIntLit(l: NLitInt): Option[Em] = {
    val v = l.value
    l.ty match {
      case w: CTy.Wrapped =>
        if (w.signed) {
          return Some(Em(ISZ(), if (w.width == 64) st"${i64Lit(v)}" else st"((${w.cType}) INT64_C($v))"))
        } else {
          return Some(Em(ISZ(), if (w.width == 64) st"UINT64_C($v)" else st"((${w.cType}) UINT32_C($v))"))
        }
      case _: CTy.BigZ =>
      case _: CTy.NonWrapped =>
      case t => return err(l.posOpt, s"an integer literal of type $t")
    }
    if (v < GumboCTyping.int64Min || v > GumboCTyping.int64Max) {
      // Slang has the value; the C core cannot hold it
      val (s, comment) = site("Z_LIMIT", l.posOpt, s"the literal $v")
      return Some(Em(ISZ(
        st"""$comment
            |return hamr_gx_fail(cx, HAMR_GX_ERR_Z_LIMIT, ${s}u);"""), st"INT64_C(0)"))
    }
    return Some(Em(ISZ(), st"${i64Lit(v)}"))
  }

  /** The NaN observation of a site, `hamr_gx_nan(cx, <site>, <tests>)`: whether one of the
    * float-bearing operands is a NaN (a signalling one for an operand that is given). Records the
    * site's position (`nanSites`). */
  def nanObservation(siteOpt: Option[NanSite], args: ISZ[NExp], values: ISZ[ST], posOpt: Option[Position], what: String): ISZ[ST] = {
    siteOpt match {
      case Some(ns) =>
        var tests = ISZ[ST]()
        for (i <- args.indices) {
          // a given operand (an input, state, a literal) can only diverge as a signalling NaN; a
          // computed one as any NaN
          val signalling = nz.isDirect(args(i))
          args(i).ty match {
            case f: CTy.Float =>
              tests = tests :+ st"hamr_f${f.width}_is_${if (signalling) "snan" else "nan"}(${values(i)})"
            case a: CTy.Aggregate if GumboCTypes.containsFloat(a.aadlType) =>
              needNan(a.aadlType)
              tests = tests :+ st"${GumboCTypes.cName(a.aadlType)}_has_nan(&${values(i)}, ${if (signalling) "true" else "false"})"
            case _ =>
          }
        }
        if (tests.isEmpty) {
          return ISZ()
        }
        if (!ops.ISZOps(nanSites).exists((x: SiteInfo) => x.id == ns.id)) {
          nanSites = nanSites :+ SiteInfo(ns.id, "NAN", posOpt, what)
        }
        return ISZ(st"hamr_gx_nan(cx, ${ns.id}, ${(tests, " || ")});")
      case _ => return ISZ()
    }
  }

  def needNan(t: AadlType): Unit = {
    if (!ops.ISZOps(nanTypes).contains(t)) {
      nanTypes = nanTypes :+ t
    }
  }

  /** `bool <T>_has_nan(const T *v, bool signalling)` for each of `roots` (the surviving clauses' and
    * reachable functions' `nanTypes`) and the aggregate parts they test, parts first */
  def nanHelpers(roots: ISZ[AadlType]): ISZ[ST] = {
    var ordered = ISZ[AadlType]()
    def visit(t: AadlType): Unit = {
      if (ops.ISZOps(ordered).contains(t)) {
        return
      }
      t match {
        case r: RecordType =>
          for (f <- r.fields.values if GumboCTypes.containsFloat(f)) {
            f match {
              case _: BaseType =>
              case _ => visit(f)
            }
          }
        case a: ArrayType =>
          a.baseType match {
            case _: BaseType =>
            case b => visit(b)
          }
        case _ =>
      }
      // after its parts, so that the helpers are defined in dependency order
      ordered = ordered :+ t
    }
    for (t <- roots) {
      visit(t)
    }
    @pure def test(t: AadlType, lv: String): ST = {
      t.name match {
        case "Base_Types::Float_32" => return st"(signalling ? hamr_f32_is_snan($lv) : hamr_f32_is_nan($lv))"
        case "Base_Types::Float_64" => return st"(signalling ? hamr_f64_is_snan($lv) : hamr_f64_is_nan($lv))"
        case _ => return st"${GumboCTypes.cName(t)}_has_nan(&$lv, signalling)"
      }
    }
    var r = ISZ[ST]()
    for (t <- ordered) {
      val n = GumboCTypes.cName(t)
      t match {
        case rec: RecordType =>
          val tests: ISZ[ST] = for (f <- rec.fields.entries if GumboCTypes.containsFloat(f._2)) yield
            test(f._2, s"v->${GumboCTypes.fieldName(f._1)}")
          r = r :+
            st"""static inline bool ${n}_has_nan(const $n *v, bool signalling) {
                |  return ${(tests, " ||\n         ")};
                |}"""
        case a: ArrayType =>
          r = r :+
            st"""static inline bool ${n}_has_nan(const $n *v, bool signalling) {
                |  for (uint32_t i = 0; i < ${a.dimensions(0)}u; i++) {
                |    if (${test(a.baseType, "v->elems[i]")}) {
                |      return true;
                |    }
                |  }
                |  return false;
                |}"""
        case _ =>
      }
    }
    return r
  }

  def emitOp(o: NOp, env: Env): Option[Em] = {
    o.op match {
      case Op.CondAnd => return emitCond(o, env, "false", F)
      case Op.CondOr => return emitCond(o, env, "true", T)
      case Op.CondImply => return emitCond(o, env, "true", F)
      case _ =>
    }
    val args: ISZ[Em] = emitAll(o.args, env) match {
      case Some(a) => a
      case _ => return None()
    }
    val values: ISZ[ST] = for (a <- args) yield a.value
    val stmts: ISZ[ST] = stmtsOf(args) ++ nanObservation(o.nanSite, o.args, values, o.posOpt, s"${opSymbol(o.op)} reads a float's bits")
    val t0: CTy = o.args(0).ty
    val p = prefix(t0)
    val a: ST = values(0)
    val b: ST = if (values.size > 1) values(1) else st""
    def done(exp: ST): Option[Em] = {
      bind(o.ty, exp, o.posOpt) match {
        case Some((s, n)) => return Some(Em(stmts :+ s, st"$n"))
        case _ => return None()
      }
    }
    // Z and the non-wrapped types: Z arithmetic (Z_LIMIT), then the type's range (TYPE_RANGE)
    def zArith(name: String, args2: ST, divisor: Option[ST]): Option[Em] = {
      val n = fresh()
      var ss = stmts :+ st"int64_t $n;"
      divisor match {
        case Some(d) => ss = ss :+ check(st"$d != 0", "DIV_BY_ZERO", o.posOpt, s"${opSymbol(o.op)} by zero")
        case _ =>
      }
      // leaving int64_t: a value Slang has (Z_LIMIT) unless the type's own bounds both lie within
      // int64_t, where Slang throws (Z64, U63, ...).  A type whose maximum lies between INT64_MAX and
      // 2^64 - 1 (N64): a sum or product of non-negative operands past that maximum is first
      // reported as Slang's TYPE_RANGE (decided without overflow, in uint64_t); only one that Slang
      // holds but int64_t cannot is Z_LIMIT. (Its other operations on non-negative operands cannot
      // leave int64_t upwards; their results below the type's minimum are TYPE_RANGE below.)
      val overflow: String = o.ty match {
        case nw: CTy.NonWrapped if nw.typeLo.nonEmpty && nw.typeLo.get >= GumboCTyping.int64Min &&
          nw.typeHi.nonEmpty && nw.typeHi.get <= GumboCTyping.int64Max => "TYPE_RANGE"
        case _ => "Z_LIMIT"
      }
      o.ty match {
        case nw: CTy.NonWrapped if nw.typeHi.nonEmpty && nw.typeHi.get > GumboCTyping.int64Max &&
          nw.typeHi.get <= uint64Max && (name == "add" || name == "mul") =>
          val hi = st"UINT64_C(${nw.typeHi.get})"
          val past: ST =
            if (name == "add") st"(uint64_t) ${values(0)} > $hi - (uint64_t) ${values(1)}"
            else st"(uint64_t) ${values(0)} > $hi / (uint64_t) ${values(1)}"
          ss = ss :+ check(st"!(${values(0)} > 0 && ${values(1)} > 0 && $past)", "TYPE_RANGE", o.posOpt,
            s"${opSymbol(o.op)} past the maximum of ${st"${(nw.name, ".")}".render}")
        case _ =>
      }
      ss = ss :+ check(st"hamr_z_$name($args2, &$n)", overflow, o.posOpt, s"${opSymbol(o.op)} beyond int64_t")
      o.ty match {
        case nw: CTy.NonWrapped =>
          ss = ss :+ check(st"hamr_in_range_i64($n, ${i64Lit(nw.lo)}, ${i64Lit(nw.hi)})", "TYPE_RANGE", o.posOpt,
            s"${opSymbol(o.op)} outside ${st"${(nw.name, ".")}".render}")
        case _ =>
      }
      return Some(Em(ss, st"$n"))
    }
    def arith(name: String): Option[Em] = {
      if (isZLike(t0)) {
        return zArith(name, st"$a, $b", None())
      }
      return done(st"hamr_${p}_$name($a, $b)")
    }
    def divRem(name: String): Option[Em] = {
      t0 match {
        case _: CTy.Float => return done(st"hamr_${p}_$name($a, $b)")
        case _: CTy.Wrapped =>
          cType(t0, o.posOpt) match {
            case Some(ct) =>
              val n = fresh()
              return Some(Em(stmts ++ ISZ(st"$ct $n;",
                check(st"hamr_${p}_$name($a, $b, &$n)", "DIV_BY_ZERO", o.posOpt, s"${opSymbol(o.op)} by zero")), st"$n"))
            case _ => return None()
          }
        case _ => return zArith(name, st"$a, $b", Some(b))
      }
    }
    def eq(negate: B): Option[Em] = {
      val e: ST = t0 match {
        case _: CTy.Bool => st"($a == $b)"
        case _: CTy.EnumT => st"($a == $b)"
        case _: CTy.Str => st"hamr_String_eq(&$a, &$b)"
        case ag: CTy.Aggregate => st"${GumboCTypes.cName(ag.aadlType)}_eq(&$a, &$b)"
        case _ => st"hamr_${p}_eq($a, $b)"
      }
      return done(if (negate) st"!$e" else e)
    }
    o.op match {
      case Op.Add => return arith("add")
      case Op.Sub => return arith("sub")
      case Op.Mul => return arith("mul")
      case Op.Div => return divRem("div")
      case Op.Rem => return divRem("rem")
      case Op.Neg =>
        if (isZLike(t0)) {
          return zArith("neg", a, None())
        }
        return done(st"hamr_${p}_neg($a)")
      case Op.BitAnd => return done(st"hamr_${p}_and($a, $b)")
      case Op.BitOr => return done(st"hamr_${p}_or($a, $b)")
      case Op.BitXor => return done(st"hamr_${p}_xor($a, $b)")
      case Op.BitNot => return done(st"hamr_${p}_not($a)")
      case Op.Shl => return done(st"hamr_${p}_shl($a, $b)")
      case Op.Shr => return done(st"hamr_${p}_shr($a, $b)")
      case Op.Ushr => return done(st"hamr_${p}_ushr($a, $b)")
      case Op.Lt => return done(st"hamr_${p}_lt($a, $b)")
      case Op.Le => return done(st"hamr_${p}_le($a, $b)")
      case Op.Gt => return done(st"hamr_${p}_gt($a, $b)")
      case Op.Ge => return done(st"hamr_${p}_ge($a, $b)")
      case Op.Eq => return eq(F)
      case Op.Ne => return eq(T)
      case Op.Ieq => return done(st"hamr_${p}_ieee_eq($a, $b)")
      case Op.Ine => return done(st"hamr_${p}_ieee_ne($a, $b)")
      case Op.Equiv => return err(o.posOpt, "=== on a record or array is not emitted by the C GUMBOX yet")
      case Op.Inequiv => return err(o.posOpt, "=!= on a record or array is not emitted by the C GUMBOX yet")
      case Op.Not => return done(st"!$a")
      // eager Boolean operators: both operands are already evaluated, left to right
      case Op.And => return done(st"($a && $b)")
      case Op.Or => return done(st"($a || $b)")
      case Op.Xor => return done(st"($a != $b)")
      case Op.Imply => return done(st"(!$a || $b)")
      case _ => return err(o.posOpt, s"the operation ${o.op} is not emitted")
    }
  }

  /** a conditional Boolean operator: the right operand only when the left does not decide; `shortOn`
    * is the left value that decides, `decided` the result then */
  def emitCond(o: NOp, env: Env, decided: String, shortOn: B): Option[Em] = {
    val l = emit(o.args(0), env)
    val r = emit(o.args(1), env)
    if (l.isEmpty || r.isEmpty) {
      return None()
    }
    val n = fresh()
    val guard: ST = if (shortOn) l.get.value else st"!${l.get.value}"
    return Some(Em(l.get.stmts :+
      st"""bool $n;
          |if ($guard) {
          |  $n = $decided;
          |} else {
          |  ${(r.get.stmts, "\n")}
          |  $n = ${r.get.value};
          |}""", st"$n"))
  }

  def emitQuant(q: NQuant, env: Env): Option[Em] = {
    q.vTy match {
      case _: CTy.Wrapped =>
      case _: CTy.BigZ =>
      case _: CTy.NonWrapped =>
      case t => return err(q.posOpt, s"a quantifier over $t is not emitted")
    }
    val ct: String = cType(q.vTy, q.posOpt) match {
      case Some(c) => c
      case _ => return None()
    }
    val bounds: ISZ[Em] = emitAll(ISZ(q.lo, q.hi), env) match {
      case Some(b) => b
      case _ => return None()
    }
    val body: Em = emit(q.body, env) match {
      case Some(b) => b
      case _ => return None()
    }
    val n = fresh()
    val v = localName(q.v)
    // the bounds into temporaries before the binder exists: a bound may name a variable the binder
    // shadows
    val lo = fresh()
    val hi = fresh()
    // forAll stops at the first false body, exists at the first true
    val stop: ST = if (q.isForall) st"!${body.value}" else body.value
    val decided: String = if (q.isForall) "false" else "true"
    val loop: ST =
      if (q.hiInclusive)
        st"""if ($lo <= $hi) {
            |  $ct $v = $lo;
            |  for (;;) {
            |    ${(body.stmts, "\n")}
            |    if ($stop) {
            |      $n = $decided;
            |      break;
            |    }
            |    if ($v == $hi) {
            |      break;
            |    }
            |    $v = ($ct) ($v + 1);
            |  }
            |}"""
      else
        st"""for ($ct $v = $lo; $v < $hi; $v = ($ct) ($v + 1)) {
            |  ${(body.stmts, "\n")}
            |  if ($stop) {
            |    $n = $decided;
            |    break;
            |  }
            |}"""
    return Some(Em(stmtsOf(bounds) ++ ISZ(st"$ct $lo = ${bounds(0).value};", st"$ct $hi = ${bounds(1).value};",
      st"bool $n = ${if (q.isForall) "true" else "false"};", loop), st"$n"))
  }

  /** A conversion, as step 1's conformance test maps each of the runtime's 555 to C. */
  def emitConv(c: NConv, env: Env): Option[Em] = {
    val argEm: Em = emit(c.arg, env) match {
      case Some(a) => a
      case _ => return None()
    }
    val raw = ops.StringOps(c.method).startsWith("toRaw")
    val tgtName: String = if (raw) ops.StringOps(c.method).substring(5, c.method.size) else ops.StringOps(c.method).substring(2, c.method.size)
    val (src, tgt): (CT, CT) = (conversionType(c.from), conversionType(tgtName)) match {
      case (Some(s), Some(t)) => (s, t)
      case _ => return err(c.posOpt, s"conversions.${c.from}.${c.method} is not in the C GUMBOX's conversion table")
    }
    val a = argEm.value
    val stmts = argEm.stmts ++ nanObservation(c.nanSite, ISZ(c.arg), ISZ(a), c.posOpt, s"${c.from}.${c.method} reads a float's bits")
    def total(exp: ST): Option[Em] = {
      val n = fresh()
      return Some(Em(stmts :+ st"${tgt.cType} $n = $exp;", st"$n"))
    }
    if (raw) {
      (src.kind, tgt.kind) match {
        case (string"f32", _) =>
          return total(if (tgt.signed) st"hamr_s32_of_bits(hamr_f32_bits($a))" else st"hamr_f32_bits($a)")
        case (string"f64", _) =>
          return total(if (tgt.signed) st"hamr_s64_of_bits(hamr_f64_bits($a))" else st"hamr_f64_bits($a)")
        case (_, string"f32") => return total(st"hamr_f32_of_bits((uint32_t) $a)")
        case (_, string"f64") => return total(st"hamr_f64_of_bits((uint64_t) $a)")
        case _ =>
          return total(
            if (tgt.signed) st"hamr_s${tgt.width}_of_bits((uint${tgt.width}_t) $a)"
            else st"((${tgt.cType}) $a)")
      }
    }
    if (tgt.kind == "b") {
      val e: ST = src.kind match {
        case string"f32" => st"hamr_f32_to_b($a)"
        case string"f64" => st"hamr_f64_to_b($a)"
        case _ => st"(($a) != 0)"
      }
      return total(e)
    }
    if (src.kind == "b") {
      val e: ST = tgt.kind match {
        case string"f32" => st"(($a) ? 1.0f : 0.0f)"
        case string"f64" => st"(($a) ? 1.0 : 0.0)"
        case _ => st"((${tgt.cType}) (($a) ? 1 : 0))"
      }
      return total(e)
    }
    if (src.kind == "c") {
      return total(if (tgt.signed) st"((${tgt.cType}) hamr_s32_of_bits($a))" else st"((${tgt.cType}) $a)")
    }
    if (tgt.kind == "c") {
      return total(st"((uint32_t) $a)")
    }
    if (tgt.kind == "f32") {
      return total(if (src.kind == "f32") a else st"hamr_u32_to_f32($a)")
    }
    if (tgt.kind == "f64") {
      val e: ST = src.kind match {
        case string"f64" => a
        case string"f32" => st"hamr_f32_to_f64($a)"
        case _ => st"hamr_u64_to_f64($a)"
      }
      return total(e)
    }
    // integral to integral: range checked from the source's mathematical value
    val fromU64 = src.cType == "uint64_t"
    val arg: ST = if (fromU64) a else st"(int64_t) $a"
    val from: String = if (fromU64) "u64" else "i64"
    val n = fresh()
    val call: ST =
      if (tgt.kind == "bits" && tgt.wrapped) st"hamr_to_${if (tgt.signed) "s" else "u"}${tgt.width}_from_$from($arg, &$n)"
      else st"hamr_to_nw_from_$from($arg, ${i64Lit(if (tgt.min < GumboCTyping.int64Min) GumboCTyping.int64Min else tgt.min)}, ${i64Lit(if (tgt.max > GumboCTyping.int64Max) GumboCTyping.int64Max else tgt.max)}, &$n)"
    // a U64 above INT64_MAX converted to Z, N or N64 is a value the C core cannot hold
    val kind: String = if (fromU64 && tgt.beyond64) "Z_LIMIT" else "CONVERSION_RANGE"
    return Some(Em(stmts ++ ISZ(st"${tgt.cType} $n;", check(call, kind, c.posOpt, s"${c.from}.${c.method}")), st"$n"))
  }

  /** A clause or function body as a C function: true with its value in *out, or false with cx's
    * error. The result is the body's type, or `declared` (a function's declared result type), which
    * must have the same C type. On failure nothing it requested remains. */
  def function(name: String, params: ISZ[ST], body: NExp, env: Env, isStatic: B, declared: Option[CTy]): Option[CFun] = {
    val (called0, sites0, nanSites0, exprTypes0, usesString0) = (called, sites, nanSites, exprTypes, usesString)
    callees = ISZ()
    nanTypes = ISZ()
    val r = functionH(name, params, body, env, isStatic, declared)
    if (r.isEmpty) {
      called = called0
      sites = sites0
      nanSites = nanSites0
      exprTypes = exprTypes0
      usesString = usesString0
    }
    return r
  }

  def functionH(name: String, params: ISZ[ST], body: NExp, env: Env, isStatic: B, declared: Option[CTy]): Option[CFun] = {
    val ret: String = cType(body.ty, body.posOpt) match {
      case Some(r) => r
      case _ => return None()
    }
    declared match {
      case Some(d) =>
        cType(d, body.posOpt) match {
          case Some(dc) if dc == ret =>
          case Some(dc) =>
            reporter.error(body.posOpt, toolName, s"$name: the body's C type $ret differs from the declared $dc")
            return None()
          case _ => return None()
        }
      case _ =>
    }
    emit(body, env) match {
      case Some(em) =>
        val sig = st"${if (isStatic) "static " else ""}bool $name(hamr_gx_ctx *cx${if (params.isEmpty) "" else ", "}${(params, ", ")}, $ret *out)"
        return Some(CFun(
          st"$sig;",
          st"""$sig {
              |  ${(for (n <- "cx" +: (for (p <- params) yield paramName(p))) yield st"(void) $n;", "\n")}
              |  ${(em.stmts, "\n")}
              |  *out = ${em.value};
              |  return true;
              |}""", callees, nanTypes))
      case _ => return None()
    }
  }

  /** The GUMBO functions called by what was emitted, and those they call, each emitted once. A
    * function fails on its own (a parameter, result or body outside the profile, no body, recursion,
    * a C name shared with another function) or through a function it calls; the others are emitted.
    * Some of those may be called only by a clause dropped for calling a failed one: keep
    * `reachable` from the surviving clauses. */
  def functions(symbolTable: SymbolTable, store: Store): Functions = {
    var done = 0
    var protos = HashSMap.empty[ISZ[String], ST]
    var defs = HashSMap.empty[ISZ[String], ST]
    var graph = HashSMap.empty[ISZ[String], ISZ[ISZ[String]]]
    var nans = HashSMap.empty[ISZ[String], ISZ[AadlType]]
    var failed = ISZ[ISZ[String]]()
    var cNames = HashSMap.empty[String, ISZ[String]]
    while (done < called.size) {
      val c = called(done)
      done = done + 1
      val path = c.path
      val fname = functionName(path)
      cNames.get(fname) match {
        case Some(other) if other != path =>
          reporter.error(c.posOpt, toolName,
            s"the GUMBO functions ${st"${(path, "::")}".render} and ${st"${(other, "::")}".render} would both be the C function $fname")
          failed = failed :+ path
        case _ =>
          cNames = cNames + fname ~> path
          emitFunction(c, symbolTable, store) match {
            case Some(f) =>
              protos = protos + path ~> f.proto
              defs = defs + path ~> f.defn
              graph = graph + path ~> f.callees
              nans = nans + path ~> f.nanTypes
            case _ => failed = failed :+ path
          }
      }
    }
    // recursion: a function that reaches itself (its C stack would be unbounded)
    for (p <- graph.keys) {
      var seen = ISZ[ISZ[String]]()
      var work: ISZ[ISZ[String]] = graph.get(p).get
      var recursive = F
      while (work.nonEmpty && !recursive) {
        val q = work(0)
        work = ops.ISZOps(work).drop(1)
        if (q == p) {
          recursive = T
        } else if (!ops.ISZOps(seen).contains(q)) {
          seen = seen :+ q
          graph.get(q) match {
            case Some(qs) => work = work ++ qs
            case _ =>
          }
        }
      }
      if (recursive) {
        var posOpt: Option[Position] = None()
        for (x <- called if x.path == p && posOpt.isEmpty) {
          posOpt = x.posOpt
        }
        reporter.error(posOpt, toolName, s"the GUMBO function ${st"${(p, "::")}".render} is recursive, which the C GUMBOX does not support")
        failed = failed :+ p
      }
    }
    // a function that calls a failed one fails too
    var changed = T
    while (changed) {
      changed = F
      for (p <- graph.keys if !ops.ISZOps(failed).contains(p)) {
        if (ops.ISZOps(graph.get(p).get).exists((q: ISZ[String]) => ops.ISZOps(failed).contains(q))) {
          failed = failed :+ p
          changed = T
        }
      }
    }
    val ok: ISZ[ISZ[String]] = for (p <- protos.keys if !ops.ISZOps(failed).contains(p)) yield p
    return Functions(
      paths = ok,
      protos = for (p <- ok) yield protos.get(p).get,
      defs = for (p <- ok) yield defs.get(p).get,
      callees = for (p <- ok) yield graph.get(p).get,
      nanTypes = for (p <- ok) yield nans.get(p).get,
      failed = failed)
  }

  /** Whether a clause calling `callees` must be dropped because one of them failed. */
  @pure def callsFailed(callees: ISZ[ISZ[String]], fs: Functions): B = {
    return ops.ISZOps(callees).exists((q: ISZ[String]) => ops.ISZOps(fs.failed).contains(q))
  }

  def emitFunction(c: Called, symbolTable: SymbolTable, store: Store): Option[CFun] = {
    val path = c.path
    val (m, ctx): (AST.Stmt.Method, Ctx) = findFunction(path, symbolTable, store) match {
      case Some((m0, c0)) => (m0, c0)
      case _ =>
        reporter.error(c.posOpt, toolName, s"the GUMBO function ${st"${(path, "::")}".render} was not found")
        return None()
    }
    val bodyExp: AST.Exp = m.bodyOpt match {
      case Some(b) if b.stmts.size == 1 =>
        b.stmts(0) match {
          case AST.Stmt.Return(Some(x), _) => x
          case _ =>
            reporter.error(c.posOpt, toolName, s"the GUMBO function ${m.sig.id.value} is not a single expression")
            return None()
        }
      case Some(_) =>
        reporter.error(c.posOpt, toolName, s"the GUMBO function ${m.sig.id.value} is not a single expression")
        return None()
      case _ =>
        reporter.error(c.posOpt, toolName, s"the GUMBO function ${m.sig.id.value} has no body (a specification function)")
        return None()
    }
    var params = ISZ[ST]()
    for (p <- m.sig.params) {
      p.tipe.typedOpt match {
        case Some(t) =>
          cType(GumboCTyping.classify(t, ctx.th, aadlTypes), p.id.attr.posOpt) match {
            case Some(ct) => params = params :+ st"$ct ${localName(p.id.value)}"
            case _ => return None()
          }
        case _ =>
          reporter.error(p.id.attr.posOpt, toolName, s"the parameter ${p.id.value} has no resolved type")
          return None()
      }
    }
    val declared: Option[CTy] = m.sig.returnType.typedOpt match {
      case Some(t) => Some(GumboCTyping.classify(t, ctx.th, aadlTypes))
      case _ => None()
    }
    nz.normalize(bodyExp, ctx) match {
      case Some(n) => return function(functionName(path), params, n, Env(inPort = "", outPort = "", present = "", preState = "", postState = "", value = "", aggByPtr = F, payloadPresent = F), T, declared)
      case _ => return None()
    }
  }

  /** a GUMBO function by its path: a thread's (the thread classifier, then its name) or a library's */
  def findFunction(path: ISZ[String], symbolTable: SymbolTable, store: Store): Option[(AST.Stmt.Method, Ctx)] = {
    val owner = ops.ISZOps(path).dropRight(1)
    val id = path(path.size - 1)
    for (t <- symbolTable.getThreads() if t.classifier == owner) {
      symbolTable.annexClauseInfos.get(t.path) match {
        case Some(infos) =>
          for (info <- infos) {
            info match {
              case g: GclAnnexClauseInfo =>
                for (m <- g.annex.methods) {
                  m match {
                    case bm: ir.GclBodyMethod if bm.method.sig.id.value == id =>
                      return Some((bm.method, GumboCNorm.threadCtx(t, g, aadlTypes, store, Clause.Function)))
                    case _ =>
                  }
                }
              case _ =>
            }
          }
        case _ =>
      }
    }
    for (l <- symbolTable.annexLibInfos) {
      l match {
        case g: GclAnnexLibInfo if g.name == owner =>
          for (m <- g.annex.methods) {
            m match {
              case bm: ir.GclBodyMethod if bm.method.sig.id.value == id =>
                return Some((bm.method, GumboCNorm.functionCtx(g.gclSymbolTable.slangTypeHierarchy, aadlTypes, store)))
              case _ =>
            }
          }
        case _ =>
      }
    }
    return None()
  }
}
