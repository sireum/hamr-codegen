// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, BaseType, EnumType, RecordType, TypeUtil}
import org.sireum.lang.{ast => AST}
import org.sireum.lang.symbol.TypeInfo
import org.sireum.lang.tipe.TypeHierarchy

/** The C representation of each resolved Slang type in a GUMBO expression (milestone 1, step 2b;
  * CppPythonTestingAndMonitoring-design.md, section 1, the semantics table): the lowering reads
  * these, never the spelling of a type.
  *
  * - `B` is `bool`; the wrapped bit-vector types (`S8`..`U64`, `isWrapped`) their C integer type;
  * - `Z` a checked `int64_t`; a non-wrapped `@range`/`@bits` type -- `Z8`..`N64`, `U1`..`U63`
  *   other than the full widths, and the resolver's array index types -- a checked `int64_t` with
  *   its resolved bounds, limited to `int64_t` by the `Z` rule;
  * - `C` the `uint32_t` code point, `F32`/`F64` `float`/`double`, `String` `hamr_String`;
  * - an enum its `uint32_t` (with its number of values), a record or array its portable type;
  * - `Option[T]` (a port read) the option of T's representation;
  * - anything else unsupported, with the reason. */
object GumboCTyping {

  @datatype trait CTy

  object CTy {
    @datatype class Bool() extends CTy

    /** `S8`..`U64`: wraps at its width */
    @datatype class Wrapped(val width: Z, val signed: B) extends CTy {
      @strictpure def cType: String = s"${if (signed) "" else "u"}int${width}_t"
      @strictpure def helperPrefix: String = s"${if (signed) "s" else "u"}$width"
    }

    /** `Z`: a checked `int64_t` */
    @datatype class BigZ() extends CTy

    /** a non-wrapped integer type: a checked `int64_t` within [lo, hi], the type's own bounds
      * [typeLo, typeHi] (None: unbounded) limited to `int64_t` by the `Z` rule -- a value inside the
      * type's bounds but outside [lo, hi] is a representation limit, not a range error */
    @datatype class NonWrapped(val name: ISZ[String], val lo: Z, val hi: Z,
                               val typeLo: Option[Z], val typeHi: Option[Z]) extends CTy

    @datatype class Char() extends CTy

    @datatype class Float(val width: Z) extends CTy

    @datatype class Str() extends CTy

    @datatype class EnumT(val name: ISZ[String], val values: ISZ[String]) extends CTy

    /** a record or a one-dimension array: its portable type */
    @datatype class Aggregate(val aadlType: AadlType) extends CTy

    /** `art.Empty`: a pure event port's (absent) payload -- only its presence can be observed */
    @datatype class Empty() extends CTy

    /** `Option[T]`: a port's presence and value */
    @datatype class Opt(val elem: CTy) extends CTy

    @datatype class Unsupported(val why: String) extends CTy
  }

  val int64Min: Z = z"-9223372036854775808"
  val int64Max: Z = z"9223372036854775807"

  /** The C representation of a Base_Types type, by its AADL name. */
  @pure def baseCTy(name: String): CTy = {
    name match {
      case "Base_Types::Boolean" => return CTy.Bool()
      case "Base_Types::Integer_8" => return CTy.Wrapped(8, T)
      case "Base_Types::Integer_16" => return CTy.Wrapped(16, T)
      case "Base_Types::Integer_32" => return CTy.Wrapped(32, T)
      case "Base_Types::Integer_64" => return CTy.Wrapped(64, T)
      case "Base_Types::Unsigned_8" => return CTy.Wrapped(8, F)
      case "Base_Types::Unsigned_16" => return CTy.Wrapped(16, F)
      case "Base_Types::Unsigned_32" => return CTy.Wrapped(32, F)
      case "Base_Types::Unsigned_64" => return CTy.Wrapped(64, F)
      case "Base_Types::Float_32" => return CTy.Float(32)
      case "Base_Types::Float_64" => return CTy.Float(64)
      case "Base_Types::Character" => return CTy.Char()
      case "Base_Types::String" => return CTy.Str()
      case x => return CTy.Unsupported(s"the base type $x is outside the profile")
    }
  }

  @strictpure def isBuiltin(ids: ISZ[String], simple: String): B = ids == ISZ[String]("org", "sireum", simple)

  @pure def classify(t: AST.Typed, th: TypeHierarchy, aadlTypes: AadlTypes): CTy = {
    t match {
      case n: AST.Typed.Name =>
        if (isBuiltin(n.ids, "B")) {
          return CTy.Bool()
        } else if (isBuiltin(n.ids, "Z")) {
          return CTy.BigZ()
        } else if (isBuiltin(n.ids, "C")) {
          return CTy.Char()
        } else if (isBuiltin(n.ids, "F32")) {
          return CTy.Float(32)
        } else if (isBuiltin(n.ids, "F64")) {
          return CTy.Float(64)
        } else if (isBuiltin(n.ids, "String")) {
          return CTy.Str()
        } else if (isBuiltin(n.ids, "R")) {
          return CTy.Unsupported("R (an unbounded real) is outside the profile")
        } else if (n.ids == ISZ[String]("art", "Empty")) {
          return CTy.Empty()
        } else if ((isBuiltin(n.ids, "IS") || isBuiltin(n.ids, "MS")) && n.args.size == 2) {
          // the resolver writes a bounded AADL array as IS[<Array>.I, T]: the array whose index type it is
          n.args(0) match {
            case idx: AST.Typed.Name if idx.ids.size >= 2 && idx.ids(idx.ids.size - 1) == "I" && isBuiltin(n.ids, "IS") =>
              val owner = ops.ISZOps(idx.ids).dropRight(1)
              aadlTypes.typeMap.get(st"${(owner, "::")}".render) match {
                case Some(a: ArrayType) => return CTy.Aggregate(a)
                case _ =>
              }
            case _ =>
          }
          return CTy.Unsupported(s"the sequence type ${t.string} is outside the profile (only a model array's own type is)")
        } else if (isBuiltin(n.ids, "Option") && n.args.size == 1) {
          classify(n.args(0), th, aadlTypes) match {
            case u: CTy.Unsupported => return u
            case e => return CTy.Opt(e)
          }
        }
        th.typeMap.get(n.ids) match {
          case Some(s: TypeInfo.SubZ) =>
            val a = s.ast
            if (a.isWrapped && (a.bitWidth == 8 || a.bitWidth == 16 || a.bitWidth == 32 || a.bitWidth == 64)) {
              return CTy.Wrapped(a.bitWidth, a.isSigned)
            } else if (a.isWrapped) {
              return CTy.Unsupported(s"${st"${(n.ids, ".")}".render}, a wrapped ${a.bitWidth}-bit type, is outside the profile")
            } else {
              val lo: Z = if (a.hasMin && a.min > int64Min) a.min else int64Min
              val hi: Z = if (a.hasMax && a.max < int64Max) a.max else int64Max
              if (lo > hi) {
                return CTy.Unsupported(s"${st"${(n.ids, ".")}".render} has no values within int64_t")
              }
              return CTy.NonWrapped(n.ids, lo, hi,
                if (a.hasMin) Some(a.min) else None(), if (a.hasMax) Some(a.max) else None())
            }
          case _ =>
        }
        // an enum value's type is <Enum>.Type: the type map may hold it under either name, and the
        // name map holds the enum object
        if (n.ids.size >= 2 && n.ids(n.ids.size - 1) == "Type") {
          val enumName = ops.ISZOps(n.ids).dropRight(1)
          th.typeMap.get(n.ids) match {
            case Some(e: TypeInfo.Enum) => return CTy.EnumT(enumName, e.elements.keys)
            case _ =>
          }
          th.typeMap.get(enumName) match {
            case Some(e: TypeInfo.Enum) => return CTy.EnumT(enumName, e.elements.keys)
            case _ =>
          }
          th.nameMap.get(enumName) match {
            case Some(e: org.sireum.lang.symbol.Info.Enum) => return CTy.EnumT(enumName, e.elements.keys)
            case _ =>
          }
        }
        // a model type (TypeUtil.getAadlTypeFromSlangType halts on unfamiliar org.sireum names, so
        // the library's own types never reach it)
        if (!(n.ids.size >= 2 && n.ids(0) == "org" && n.ids(1) == "sireum")) {
          aadlTypes.typeMap.get(st"${(n.ids, "::")}".render) match {
            case Some(r: RecordType) => return CTy.Aggregate(r)
            case Some(a: ArrayType) => return CTy.Aggregate(a)
            case Some(e: EnumType) => return CTy.EnumT(e.classifier, e.values)
            // a declared Base_Types type (a GUMBO function's parameter or result)
            case Some(b: BaseType) => return baseCTy(b.name)
            case _ =>
          }
        }
        return CTy.Unsupported(s"the type ${st"${(n.ids, ".")}".render} is outside the profile")
      case _ => return CTy.Unsupported(s"the type ${t.string} is outside the profile")
    }
  }
}
