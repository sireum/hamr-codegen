// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.IdPath
import org.sireum.hamr.codegen.common.symbols.{AadlFeatureData, AadlThread, GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.ir.{GclBodyMethod, GclMethod, GclSpecMethod}
import org.sireum.message.{Position, Reporter}

/** The portable C types of the C GUMBOX (CppPythonTestingAndMonitoring-design.md, section 1,
  * "Supported type profile"): one C type per model type, shared by every platform's adapters.
  *
  * Base types map to the fixed-width C types, Character to a `uint32_t` code point, and every
  * String to `hamr_String`, a length and bytes with one model-wide capacity.  Enums, records and
  * one-dimension fixed arrays get generated types named after the model's (prefixed `hamr_`), each
  * with `<T>_eq` (structural; floats by bits, as Slang's `==`) and `<T>_valid` (enums in range,
  * Strings within capacity and valid UTF-8).  An enum is a `uint32_t` with its literals as
  * constants, so validating an out-of-range value is defined in C and C++.  A record field named
  * like a C or C++ keyword gets a trailing `_`.  A thread whose ports, GUMBO state variables or
  * GUMBO functions use a type outside the profile gets no C GUMBOX and a warning saying why; a
  * thread without a GUMBO annex is accepted too, for its ports' datatype invariants. */
object GumboCTypes {

  val toolName: String = "GUMBOX-C"

  val stringTypeName: String = "Base_Types::String"

  /** The portable header, the String capacity, the types in dependency order, and the threads
    * whose contracts can be generated. */
  @datatype class PortableTypes(val header: ST,
                                val stringCapacity: Z,
                                val types: ISZ[AadlType],
                                val acceptedThreads: ISZ[IdPath])

  @strictpure def baseCName(name: String): Option[String] = name match {
    case "Base_Types::Boolean" => Some("bool")
    case "Base_Types::Integer_8" => Some("int8_t")
    case "Base_Types::Integer_16" => Some("int16_t")
    case "Base_Types::Integer_32" => Some("int32_t")
    case "Base_Types::Integer_64" => Some("int64_t")
    case "Base_Types::Unsigned_8" => Some("uint8_t")
    case "Base_Types::Unsigned_16" => Some("uint16_t")
    case "Base_Types::Unsigned_32" => Some("uint32_t")
    case "Base_Types::Unsigned_64" => Some("uint64_t")
    case "Base_Types::Float_32" => Some("float")
    case "Base_Types::Float_64" => Some("double")
    case "Base_Types::Character" => Some("uint32_t")
    case "Base_Types::String" => Some("hamr_String")
    case _ => None()
  }

  /** A C identifier from a classifier: its segments joined by `_`, anything else replaced. */
  @pure def mangle(classifier: ISZ[String]): String = {
    var cs: ISZ[C] = ISZ()
    for (seg <- classifier) {
      if (cs.nonEmpty) {
        cs = cs :+ '_'
      }
      for (c <- conversions.String.toCis(seg)) {
        cs = cs :+ (if (('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_') c else '_')
      }
    }
    return conversions.String.fromCis(cs)
  }

  /** C11 and C++17 keywords (and alternative tokens), which a generated field name must not be. */
  val keywords: Set[String] = Set.empty[String] ++ ISZ[String](
    "auto", "break", "case", "char", "const", "continue", "default", "do", "double", "else", "enum",
    "extern", "float", "for", "goto", "if", "inline", "int", "long", "register", "restrict", "return",
    "short", "signed", "sizeof", "static", "struct", "switch", "typedef", "union", "unsigned", "void",
    "volatile", "while", "_Alignas", "_Alignof", "_Atomic", "_Bool", "_Complex", "_Generic", "_Imaginary",
    "_Noreturn", "_Static_assert", "_Thread_local",
    "alignas", "alignof", "and", "and_eq", "asm", "bitand", "bitor", "bool", "catch", "char16_t",
    "char32_t", "class", "compl", "constexpr", "const_cast", "decltype", "delete", "dynamic_cast",
    "explicit", "export", "false", "friend", "mutable", "namespace", "new", "noexcept", "not", "not_eq",
    "nullptr", "operator", "or", "or_eq", "private", "protected", "public", "reinterpret_cast",
    "static_assert", "static_cast", "template", "this", "thread_local", "throw", "true", "try",
    "typeid", "typename", "using", "virtual", "wchar_t", "xor", "xor_eq")

  /** A record field's C name: the model's, with a trailing `_` if it is a C or C++ keyword. */
  @pure def fieldName(name: String): String = {
    val m = mangle(ISZ(name))
    return if (keywords.contains(m)) s"${m}_" else m
  }

  /** Families of the runtime's `hamr_<family>_...` helpers (hamr_gumbox_rt.h): a generated type
    * name `hamr_<family>_...` could collide with one of them. */
  val runtimeFamilies: ISZ[String] = ISZ("s8", "s16", "s32", "s64", "u8", "u16", "u32", "u64", "c", "z",
    "nw", "f32", "f64", "to", "in", "asr32", "asr64", "utf8", "String", "gx",
    // the codec runtime's, the descriptors', the sidecar's and the envelope's (hamr_desc.h, hamr_codec*.h,
    // hamr_gumbox_desc.h, hamr_rawbits.h, hamr_replay.h; GumboCCodecTest checks every header's names)
    "desc", "field", "codec", "writer", "buffer", "sergen", "rawbits", "replay", "envelope", "cbor", "fmt", "parse",
    "gumbox")

  /** The portable C name of a model type (in the profile). */
  @pure def cName(t: AadlType): String = {
    baseCName(t.name) match {
      case Some(n) => return n
      case _ => return s"hamr_${mangle(t.classifier)}"
    }
  }

  /** Whether t is a float or holds one (records and arrays, recursively): `==` on it observes float bits. */
  @pure def containsFloat(t: AadlType): B = {
    t match {
      case b: BaseType => return b.name == "Base_Types::Float_32" || b.name == "Base_Types::Float_64"
      case a: ArrayType => return containsFloat(a.baseType)
      case r: RecordType =>
        for (f <- r.fields.values) {
          if (containsFloat(f)) {
            return T
          }
        }
        return F
      case _ => return F
    }
  }

  /** What makes `t` fall outside the profile, if anything (the first problem found). */
  @pure def outsideProfile(t: AadlType): Option[String] = {
    t match {
      case b: BaseType =>
        if (b.name == "Base_Types::Integer") {
          return Some("the unbounded Base_Types::Integer")
        } else if (b.name == "Base_Types::Float") {
          return Some("the unbounded Base_Types::Float")
        } else if (b.name == stringTypeName) {
          b.container match {
            case Some(c) if TypeUtil.getArrayDimensions(c).size > 1 =>
              return Some("a String with more than one dimension")
            case _ => return None()
          }
        } else if (baseCName(b.name).isEmpty) {
          return Some(s"the base type ${b.name}")
        } else {
          return None()
        }
      case _: EnumType => return None()
      case a: ArrayType =>
        if (a.kind != ArraySizeKind.Fixed) {
          return Some(s"the array ${a.name}, which is not fixed-size")
        }
        if (a.dimensions.size != 1 || a.dimensions(0) <= 0) {
          return Some(s"the array ${a.name}, which does not have exactly one positive dimension")
        }
        return outsideProfile(a.baseType)
      case r: RecordType =>
        for (f <- r.fields.values) {
          val p = outsideProfile(f)
          if (p.nonEmpty) {
            return p
          }
        }
        return None()
      case x => return Some(s"the type ${x.name}")
    }
  }

  /** The model-wide String capacity in bytes: the largest positive `Data_Model::Dimension` over
    * every String occurrence in `uses` (each occurrence's own container, through records and arrays,
    * not deduplicated), otherwise `maxStringSize`. */
  @pure def stringCapacity(uses: ISZ[AadlType], maxStringSize: Z): Z = {
    var max: Z = 0
    def walk(t: AadlType): Unit = {
      t match {
        case b: BaseType if b.name == stringTypeName =>
          b.container match {
            case Some(c) =>
              TypeUtil.getArrayDimensions(c) match {
                case ISZ(d) if d > max => max = d
                case _ =>
              }
            case _ =>
          }
        case a: ArrayType => walk(a.baseType)
        case r: RecordType =>
          for (f <- r.fields.values) {
            walk(f)
          }
        case _ =>
      }
    }
    for (t <- uses) {
      walk(t)
    }
    return if (max > 0) max else maxStringSize
  }

  /** The C identifiers a generated type defines: its typedef name, its `_eq` and `_valid` helpers
    * (and `_has_nan`, the NaN observation helper of a record or array holding a float), and an
    * enum's literal constants. (Its typed codec wrappers are `hamr_codec_<mangled>_encode`/`_decode`,
    * in the reserved `codec` family.) */
  @pure def definedNames(t: AadlType): ISZ[String] = {
    val n = cName(t)
    val lits: ISZ[String] = t match {
      case e: EnumType => for (v <- e.values) yield s"${n}_${mangle(ISZ(v))}"
      case _ => ISZ()
    }
    // a record or array holding a float may get a NaN observation helper (GumboCEmitter.nanHelpers)
    val nan: ISZ[String] = t match {
      case _: RecordType if containsFloat(t) => ISZ(s"${n}_has_nan")
      case _: ArrayType if containsFloat(t) => ISZ(s"${n}_has_nan")
      case _ => ISZ()
    }
    return ISZ(n, s"${n}_eq", s"${n}_valid") ++ lits ++ nan
  }

  /** Generation-time errors for generated C names that would collide: any two identifiers the
    * generated types define (type names, `_eq`/`_valid`/`_has_nan` helpers, enum literals), a type name in a
    * family of the runtime's helpers, and two fields of one record with the same C name. */
  def checkNames(types: ISZ[AadlType], reporter: Reporter): Unit = {
    var owner: Map[String, String] = Map.empty
    for (t <- types if baseCName(t.name).isEmpty) {
      val pos = t.container.flatMap((c: org.sireum.hamr.ir.Component) => c.identifier.pos)
      for (id <- definedNames(t)) {
        owner.get(id) match {
          case Some(other) =>
            reporter.error(pos, toolName,
              s"The C name $id is generated for both ${other} and ${t.name}; rename a type or an enum value")
          case _ => owner = owner + id ~> t.name
        }
      }
      val m = mangle(t.classifier)
      for (f <- runtimeFamilies if m == f || ops.StringOps(m).startsWith(s"${f}_")) {
        reporter.error(pos, toolName,
          s"The type ${t.name} maps to the C name ${cName(t)}, which may collide with the runtime's hamr_${f}_ helpers; rename it")
      }
      t match {
        case r: RecordType =>
          var fields: Map[String, String] = Map.empty
          for (f <- r.fields.keys) {
            val cn = fieldName(f)
            fields.get(cn) match {
              case Some(other) =>
                reporter.error(pos, toolName,
                  s"The fields $other and $f of ${t.name} both map to the C field name $cn; rename one")
              case _ => fields = fields + cn ~> f
            }
          }
        case _ =>
      }
    }
  }

  @pure def methodTypes(m: GclMethod, aadlTypes: AadlTypes): ISZ[(Option[Position], AadlType)] = {
    val sig: org.sireum.lang.ast.MethodSig = m match {
      case b: GclBodyMethod => b.method.sig
      case s: GclSpecMethod => s.method.sig
    }
    var ret: ISZ[(Option[Position], AadlType)] = ISZ()
    def add(typedOpt: Option[org.sireum.lang.ast.Typed], posOpt: Option[Position]): Unit = {
      typedOpt match {
        case Some(n: org.sireum.lang.ast.Typed.Name) =>
          aadlTypes.typeMap.get(TypeUtil.getAadlTypeFromSlangType(n.ids)) match {
            case Some(t) => ret = ret :+ ((posOpt, t))
            case _ =>
          }
        case _ =>
      }
    }
    add(sig.returnType.typedOpt, sig.id.attr.posOpt)
    for (p <- sig.params) {
      add(p.tipe.typedOpt, p.id.attr.posOpt)
    }
    return ret
  }

  /** A thread's data ports' payload types (event-data ports included). */
  @pure def threadPortTypes(thread: AadlThread): ISZ[(Option[Position], String, AadlType)] = {
    var ret: ISZ[(Option[Position], String, AadlType)] = ISZ()
    for (port <- thread.getPorts()) {
      port match {
        case d: AadlFeatureData =>
          ret = ret :+ ((port.feature.identifier.pos, s"port ${port.identifier}", d.aadlType))
        case _ =>
      }
    }
    return ret
  }

  /** Whether t, or a type inside it, has a GUMBO datatype invariant. */
  @pure def hasInvariant(t: AadlType, symbolTable: SymbolTable): B = {
    // a datatype's annex is keyed by its qualified name as one segment (SymbolResolver)
    symbolTable.annexClauseInfos.get(ISZ(t.name)) match {
      case Some(infos) =>
        for (info <- infos) {
          info match {
            case g: GclAnnexClauseInfo if g.annex.invariants.nonEmpty => return T
            case _ =>
          }
        }
      case _ =>
    }
    t match {
      case a: ArrayType => return hasInvariant(a.baseType, symbolTable)
      case r: RecordType =>
        for (f <- r.fields.values) {
          if (hasInvariant(f, symbolTable)) {
            return T
          }
        }
        return F
      case _ => return F
    }
  }

  /** The types a thread's GUMBO annex can touch beyond its ports: its state variables and its
    * functions' signatures. */
  @pure def threadAnnexTypes(g: GclAnnexClauseInfo, aadlTypes: AadlTypes): ISZ[(Option[Position], String, AadlType)] = {
    var ret: ISZ[(Option[Position], String, AadlType)] = ISZ()
    for (sv <- g.annex.state) {
      aadlTypes.typeMap.get(sv.classifier) match {
        case Some(t) => ret = ret :+ ((sv.posOpt, s"state variable ${sv.name}", t))
        case _ =>
      }
    }
    for (m <- g.annex.methods; pt <- methodTypes(m, aadlTypes)) {
      ret = ret :+ ((pt._1, s"function ${m.id}", pt._2))
    }
    return ret
  }

  /** `extraTypes`: types a platform always generates, which count towards the String capacity
    * (Microkit's force-touched types). `exprTypes` and `exprString`: the model types the emitted
    * expressions name and whether they name `hamr_String` (`GumboCEmitter.exprTypes`/`usesString`),
    * e.g. an enum or String literal whose type no port, state variable or signature uses; they are
    * defined but do not change the String capacity (a literal has no dimension, and every aggregate
    * an expression reaches is part of a port, state or signature type), so the capacity the emitter
    * needs can come from a call without them. */
  def generate(aadlTypes: AadlTypes, symbolTable: SymbolTable, maxStringSize: Z, extraTypes: ISZ[AadlType],
               exprTypes: ISZ[AadlType], exprString: B, reporter: Reporter): PortableTypes = {
    var used: ISZ[AadlType] = ISZ()
    var accepted: ISZ[IdPath] = ISZ()
    // every type the model uses, for the capacity: all threads' data ports, all GUMBO state and
    // function signatures, the platform's extra types
    var universe: ISZ[AadlType] = extraTypes

    for (thread <- symbolTable.getThreads()) {
      var gcls: ISZ[GclAnnexClauseInfo] = ISZ()
      symbolTable.annexClauseInfos.get(thread.path) match {
        case Some(infos) =>
          for (info <- infos) {
            info match {
              case g: GclAnnexClauseInfo => gcls = gcls :+ g
              case _ =>
            }
          }
        case _ =>
      }
      // a thread without a GUMBO annex still has its ports' datatype invariants to check
      val ts: ISZ[(Option[Position], String, AadlType)] =
        if (gcls.isEmpty) threadPortTypes(thread)
        else threadPortTypes(thread) ++ (for (g <- gcls; t <- threadAnnexTypes(g, aadlTypes)) yield t)
      universe = universe ++ (for (t <- ts) yield t._3)
      var problems: ISZ[(Option[Position], String)] = ISZ()
      for (t <- ts) {
        outsideProfile(t._3) match {
          case Some(why) => problems = problems :+ ((t._1, s"${t._2} uses $why"))
          case _ =>
        }
      }
      if (problems.isEmpty) {
        accepted = accepted :+ thread.path
        used = used ++ (for (t <- ts) yield t._3)
      } else if (gcls.nonEmpty || ops.ISZOps(ts).exists((t: (Option[Position], String, AadlType)) => hasInvariant(t._3, symbolTable))) {
        for (p <- problems) {
          reporter.warn(p._1, toolName,
            s"${thread.identifier}: ${p._2}, which the C GUMBOX profile does not support, so the thread gets no C GUMBOX contracts")
        }
      }
    }
    // functions declared in datatype annexes (any non-thread component's GUMBO annex)
    val threadPaths: Set[IdPath] = Set.empty[IdPath] ++ (for (t <- symbolTable.getThreads()) yield t.path)
    for (e <- symbolTable.annexClauseInfos.entries if !threadPaths.contains(e._1); info <- e._2) {
      info match {
        case g: GclAnnexClauseInfo =>
          for (m <- g.annex.methods; pt <- methodTypes(m, aadlTypes)) {
            universe = universe :+ pt._2
            outsideProfile(pt._2) match {
              case Some(why) =>
                reporter.warn(pt._1, toolName,
                  s"function ${m.id} uses $why, which the C GUMBOX profile does not support; a contract that calls it is rejected")
              case _ => used = used :+ pt._2
            }
          }
        case _ =>
      }
    }
    for (lib <- symbolTable.annexLibInfos) {
      lib match {
        case l: GclAnnexLibInfo =>
          for (m <- l.annex.methods; pt <- methodTypes(m, aadlTypes)) {
            universe = universe :+ pt._2
            outsideProfile(pt._2) match {
              case Some(why) =>
                reporter.warn(pt._1, toolName,
                  s"library function ${m.id} uses $why, which the C GUMBOX profile does not support; a contract that calls it is rejected")
              case _ => used = used :+ pt._2
            }
          }
        case _ =>
      }
    }

    // dependency order (fields and elements first), each type once
    var ordered: ISZ[AadlType] = ISZ()
    var seen: Set[String] = Set.empty
    def visit(t: AadlType): Unit = {
      if (seen.contains(t.name)) {
        return
      }
      seen = seen + t.name
      t match {
        case a: ArrayType => visit(a.baseType)
        case r: RecordType =>
          for (f <- r.fields.values) {
            visit(f)
          }
        case _ =>
      }
      ordered = ordered :+ t
    }
    for (t <- exprTypes) {
      // defensive: the emitter names only types the profile admits
      outsideProfile(t) match {
        case Some(why) => reporter.error(None(), toolName, s"an expression names ${t.name}, which uses $why, outside the C GUMBOX profile")
        case _ =>
      }
    }
    for (t <- used ++ (for (t <- exprTypes if outsideProfile(t).isEmpty) yield t)) {
      visit(t)
    }
    val capacity: Z = stringCapacity(universe, maxStringSize)
    val usesString: B = exprString || seen.contains(stringTypeName)
    checkNames(ordered, reporter)

    val defs: ISZ[ST] = for (t <- ordered if baseCName(t.name).isEmpty) yield typeDefinition(t)

    val stringDef: ST =
      if (usesString)
        st"""// Every String in the model has this capacity in bytes: the largest positive String dimension the
            |// contracts can touch, otherwise --max-string-size
            |#define HAMR_STRING_CAPACITY $capacity
            |
            |typedef struct hamr_String {
            |  uint32_t len;
            |  uint8_t bytes[HAMR_STRING_CAPACITY];
            |} hamr_String;
            |
            |static inline bool hamr_String_eq(const hamr_String *a, const hamr_String *b) {
            |  return a->len == b->len && memcmp(a->bytes, b->bytes, a->len) == 0;
            |}
            |
            |static inline bool hamr_String_valid(const hamr_String *v) {
            |  return v->len <= HAMR_STRING_CAPACITY && hamr_utf8_valid(v->bytes, v->len);
            |}
            |"""
      else st""

    val header =
      st"""// Generated by HAMR's C GUMBOX generator: the portable C types of the model's contracts
          |// (CppPythonTestingAndMonitoring-design.md, section 1).  Do not edit.
          |#ifndef HAMR_GUMBOX_TYPES_H
          |#define HAMR_GUMBOX_TYPES_H
          |
          |#include <stdbool.h>
          |#include <stdint.h>
          |#include <string.h>
          |
          |#include "hamr_gumbox_rt.h"
          |
          |$stringDef
          |${(defs, "\n\n")}
          |
          |#endif /* HAMR_GUMBOX_TYPES_H */
          |"""
    return PortableTypes(header = header, stringCapacity = capacity, types = ordered, acceptedThreads = accepted)
  }

  /** `a == b` for two lvalues of type t, by Slang's `==`: floats by bits, aggregates structurally. */
  @pure def eqExp(t: AadlType, a: String, b: String): ST = {
    t.name match {
      case "Base_Types::Float_32" => return st"hamr_f32_eq($a, $b)"
      case "Base_Types::Float_64" => return st"hamr_f64_eq($a, $b)"
      case "Base_Types::String" => return st"hamr_String_eq(&$a, &$b)"
      case _ =>
        t match {
          case _: BaseType => return st"($a == $b)"
          case _: EnumType => return st"($a == $b)"
          case _ => return st"${cName(t)}_eq(&$a, &$b)"
        }
    }
  }

  /** Whether an lvalue of type t is a value of t; None when every bit pattern is. */
  @pure def validExp(t: AadlType, v: String): Option[ST] = {
    t match {
      case e: EnumType => return Some(st"($v < ${e.values.size}u)")
      case b: BaseType if b.name == stringTypeName => return Some(st"hamr_String_valid(&$v)")
      case _: BaseType => return None()
      case _ => return Some(st"${cName(t)}_valid(&$v)")
    }
  }

  @pure def typeDefinition(t: AadlType): ST = {
    val n = cName(t)
    t match {
      case e: EnumType =>
        // a uint32_t, not a C enum: an enum without a fixed underlying type makes reading an
        // out-of-range value undefined in C++, so it could not even be validated
        val lits: ISZ[ST] = for (i <- e.values.indices) yield st"${n}_${mangle(ISZ(e.values(i)))} = ${i}u"
        return (
          st"""typedef uint32_t $n;
              |enum {
              |  ${(lits, ",\n")}
              |};
              |
              |static inline bool ${n}_eq(const $n *a, const $n *b) {
              |  return *a == *b;
              |}
              |
              |static inline bool ${n}_valid(const $n *v) {
              |  return *v < ${e.values.size}u;
              |}""")
      case a: ArrayType =>
        val dim = a.dimensions(0)
        val elemValid: ST = validExp(a.baseType, "v->elems[i]") match {
          case Some(c) =>
            st"""for (uint32_t i = 0; i < ${dim}u; i++) {
                |  if (!$c) {
                |    return false;
                |  }
                |}
                |return true;"""
          case _ =>
            st"""(void) v;
                |return true;"""
        }
        return (
          st"""typedef struct $n {
              |  ${cName(a.baseType)} elems[$dim];
              |} $n;
              |
              |static inline bool ${n}_eq(const $n *a, const $n *b) {
              |  for (uint32_t i = 0; i < ${dim}u; i++) {
              |    if (!${eqExp(a.baseType, "a->elems[i]", "b->elems[i]")}) {
              |      return false;
              |    }
              |  }
              |  return true;
              |}
              |
              |static inline bool ${n}_valid(const $n *v) {
              |  $elemValid
              |}""")
      case r: RecordType =>
        val fields: ISZ[ST] = for (f <- r.fields.entries) yield st"${cName(f._2)} ${fieldName(f._1)};"
        val eqs: ISZ[ST] = for (f <- r.fields.entries) yield eqExp(f._2, s"a->${fieldName(f._1)}", s"b->${fieldName(f._1)}")
        var valids: ISZ[ST] = ISZ()
        for (f <- r.fields.entries) {
          validExp(f._2, s"v->${fieldName(f._1)}") match {
            case Some(c) => valids = valids :+ c
            case _ =>
          }
        }
        val validBody: ST =
          if (valids.isEmpty)
            st"""(void) v;
                |return true;"""
          else st"return ${(valids, " &&\n       ")};"
        val eqBody: ST =
          if (eqs.isEmpty)
            st"""(void) a;
                |(void) b;
                |return true;"""
          else st"return ${(eqs, " &&\n       ")};"
        return (
          st"""typedef struct $n {
              |  ${(fields, "\n")}
              |} $n;
              |
              |static inline bool ${n}_eq(const $n *a, const $n *b) {
              |  $eqBody
              |}
              |
              |static inline bool ${n}_valid(const $n *v) {
              |  $validBody
              |}""")
      case _ => halt(s"Infeasible: ${t.name} has no generated definition")
    }
  }
}
