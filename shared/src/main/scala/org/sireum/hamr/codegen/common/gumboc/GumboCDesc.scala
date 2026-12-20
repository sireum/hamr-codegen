// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.IdPath
import org.sireum.hamr.codegen.common.types.{AadlType, ArrayType, BaseType, EnumType, RecordType}

/** The value descriptors of a model's C GUMBOX (milestone 1, step 4;
  * ~/devel/archive/ros2-unit-testing/m1/step4/PLAN.md, "1. Descriptors"): one format-neutral table
  * per model, `hamr_gumbox_desc.{h,c}` (runtime types in `hamr_desc.h`), describing every portable
  * type a container reaches and each thread's pre- and post-state container, which every codec
  * backend walks; and per thread, `<prefix>_codec.h`, its containers' typed codec wrappers.
  *
  * A descriptor holds its kind, its C layout (`sizeof`, `offsetof`) and its Slang names; an option
  * (an event port) is described on its container field, with both offsets. Descriptors are ordered
  * fields and elements first, then containers; a descriptor's id is its index.
  *
  * The schema is a canonical text over the logical description only (kinds, names, field order,
  * enum elements, array lengths, String capacity, option payloads), never C layout, so host and
  * embedded builds agree. Its SHA3-256 is the model's hash; each container's root hash is over its
  * own line (which names its thread) and the descriptors it reaches, so a replay record binds to
  * one thread's container. */
object GumboCDesc {

  @enum object Kind {
    "Bool"
    "Char"
    "S8"
    "S16"
    "S32"
    "S64"
    "U8"
    "U16"
    "U32"
    "U64"
    "F32"
    "F64"
    "String"
    "Enum"
    "Record"
    "Array"
    "Empty"
    "Container"
  }

  val emptyKey: String = "Empty"

  val schemaVersion: String = "hamr-schema 1 sha3-256"

  val headerName: String = "hamr_gumbox_desc.h"

  val sourceName: String = "hamr_gumbox_desc.c"

  val schemaName: String = "hamr_gumbox_schema.txt"

  /** A field of a record or container: its Slang name, its C member name, its value's descriptor key,
    * whether it is an option (an event port, with a `<cName>_present` flag), and whether its value
    * has storage (not a pure event). */
  @datatype class Field(val name: String, val cName: String, val tpe: String, val option: B, val storage: B)

  /** A container's thread: its instance path, its classifier (as the model names it) and its C prefix. */
  @datatype class Root(val path: IdPath, val classifier: String, val prefix: String, val isPre: B, val rootHash: String)

  /** A descriptor: its id, its key (the model's qualified type name, `Empty`, or the container's
    * `<path>.PreState`/`.PostState`), kind, C symbol and C type, and its kind's facts. */
  @datatype class Desc(val id: Z,
                       val key: String,
                       val kind: Kind.Type,
                       val symbol: String,
                       val cType: String,
                       val fields: ISZ[Field],
                       val length: Z,
                       val elem: String,
                       val names: ISZ[String],
                       val typeOpt: Option[AadlType],
                       val rootOpt: Option[Root])

  /** A thread's containers: its sorted pre- and post-state parameters (`GumboCGen.sortParams`). */
  @datatype class ThreadContainers(val path: IdPath, val classifier: String, val prefix: String,
                                   val pre: ISZ[GumboCGen.Param], val post: ISZ[GumboCGen.Param])

  /** A model's descriptors, its schema text and its hash. */
  @datatype class Model(val descs: ISZ[Desc], val capacity: Z, val schema: String, val schemaHash: String) {
    @pure def get(key: String): Desc = {
      for (d <- descs if d.key == key) {
        return d
      }
      halt(s"Infeasible: no descriptor $key")
    }

    @strictpure def roots: ISZ[Desc] = for (d <- descs if d.rootOpt.nonEmpty) yield d

    /** the keys a root reaches (fields, elements, payloads, transitively), the root's excluded,
      * sorted: independent of the other threads and of descriptor ids */
    @pure def closure(root: Desc): ISZ[String] = {
      var reach = Set.empty[String] + root.key
      var stack = ISZ[String](root.key)
      while (stack.nonEmpty) {
        val x = get(stack(stack.size - 1))
        stack = ops.ISZOps(stack).dropRight(1)
        val next: ISZ[String] = (for (f <- x.fields) yield f.tpe) ++ (if (x.kind == Kind.Array) ISZ(x.elem) else ISZ[String]())
        for (n <- next if !reach.contains(n)) {
          reach = reach + n
          stack = stack :+ n
        }
      }
      val keys: ISZ[String] = for (k <- reach.elements if k != root.key) yield k
      return ops.ISZOps(keys).sortWith((a: String, b: String) => a <= b)
    }
  }

  /** lines joined with \n, each ending with one: never ST.render, whose line breaks are the
    * platform's (a hash must not depend on the generating OS) */
  @pure def text(lines: ISZ[String]): String = {
    var cs = ISZ[C]()
    for (l <- lines) {
      cs = cs ++ conversions.String.toCis(l) :+ '\n'
    }
    return conversions.String.fromCis(cs)
  }

  @strictpure def kindWord(k: Kind.Type): String = k match {
    case Kind.Bool => "bool"
    case Kind.Char => "char"
    case Kind.S8 => "s8"
    case Kind.S16 => "s16"
    case Kind.S32 => "s32"
    case Kind.S64 => "s64"
    case Kind.U8 => "u8"
    case Kind.U16 => "u16"
    case Kind.U32 => "u32"
    case Kind.U64 => "u64"
    case Kind.F32 => "f32"
    case Kind.F64 => "f64"
    case Kind.String => "string"
    case Kind.Enum => "enum"
    case Kind.Record => "record"
    case Kind.Array => "array"
    case Kind.Empty => "empty"
    case Kind.Container => "container"
  }

  @strictpure def cKind(k: Kind.Type): String = k match {
    case Kind.Bool => "HAMR_K_BOOL"
    case Kind.Char => "HAMR_K_CHAR"
    case Kind.S8 => "HAMR_K_S8"
    case Kind.S16 => "HAMR_K_S16"
    case Kind.S32 => "HAMR_K_S32"
    case Kind.S64 => "HAMR_K_S64"
    case Kind.U8 => "HAMR_K_U8"
    case Kind.U16 => "HAMR_K_U16"
    case Kind.U32 => "HAMR_K_U32"
    case Kind.U64 => "HAMR_K_U64"
    case Kind.F32 => "HAMR_K_F32"
    case Kind.F64 => "HAMR_K_F64"
    case Kind.String => "HAMR_K_STRING"
    case Kind.Enum => "HAMR_K_ENUM"
    case Kind.Record => "HAMR_K_RECORD"
    case Kind.Array => "HAMR_K_ARRAY"
    case Kind.Empty => "HAMR_K_EMPTY"
    case Kind.Container => "HAMR_K_CONTAINER"
  }

  @strictpure def baseKind(name: String): Option[Kind.Type] = name match {
    case "Base_Types::Boolean" => Some(Kind.Bool)
    case "Base_Types::Character" => Some(Kind.Char)
    case "Base_Types::Integer_8" => Some(Kind.S8)
    case "Base_Types::Integer_16" => Some(Kind.S16)
    case "Base_Types::Integer_32" => Some(Kind.S32)
    case "Base_Types::Integer_64" => Some(Kind.S64)
    case "Base_Types::Unsigned_8" => Some(Kind.U8)
    case "Base_Types::Unsigned_16" => Some(Kind.U16)
    case "Base_Types::Unsigned_32" => Some(Kind.U32)
    case "Base_Types::Unsigned_64" => Some(Kind.U64)
    case "Base_Types::Float_32" => Some(Kind.F32)
    case "Base_Types::Float_64" => Some(Kind.F64)
    case "Base_Types::String" => Some(Kind.String)
    case _ => None()
  }

  /** a container's descriptor symbol and its typed wrappers' prefix */
  @strictpure def containerSymbol(prefix: String, isPre: B): String =
    s"${prefix}_${if (isPre) "Pre" else "Post"}State_desc"

  @strictpure def containerCType(prefix: String, isPre: B): String =
    s"${prefix}_${if (isPre) "Pre" else "Post"}State_Container_PS"

  /** the C names a thread's codec header defines */
  @strictpure def threadNames(prefix: String): ISZ[String] =
    for (s <- ISZ[String]("Pre", "Post"); w <- ISZ[String]("desc", "encode", "decode", "equal")) yield s"${prefix}_${s}State_$w"

  /** the lower-case hex SHA3-256 of a text's UTF-8 bytes */
  @pure def hashHex(text: String): String = {
    val hex = conversions.String.toCis("0123456789abcdef")
    var cs = ISZ[C]()
    for (b <- ops.StringOps(text).sha3(F, T)) {
      val z = conversions.U8.toZ(b)
      cs = cs :+ hex(z / 16) :+ hex(z % 16)
    }
    return conversions.String.fromCis(cs)
  }

  /** a descriptor's line in the schema: its logical description only */
  @pure def line(d: Desc, capacity: Z): ST = {
    d.kind match {
      case Kind.Record =>
        return st"type ${d.key} record {${(for (f <- d.fields) yield st"${f.name}: ${f.tpe}", ", ")}}"
      case Kind.Container =>
        val r = d.rootOpt.get
        return st"root ${(r.path, ".")} ${r.classifier} ${if (r.isPre) "pre" else "post"} {${(for (f <- d.fields) yield st"${f.name}: ${if (f.option) "option " else ""}${f.tpe}", ", ")}}"
      case Kind.Array => return st"type ${d.key} array ${d.length} ${d.elem}"
      case Kind.Enum => return st"type ${d.key} enum {${(d.names, ", ")}}"
      case Kind.String => return st"type ${d.key} string $capacity"
      case _ => return st"type ${d.key} ${kindWord(d.kind)}"
    }
  }

  /** The descriptors of the containers of `threads` and every type they reach; `capacity` is the
    * model's String capacity. */
  @pure def build(threads: ISZ[ThreadContainers], capacity: Z): Model = {
    var descs = ISZ[Desc]()
    var seen = Set.empty[String]
    @strictpure def mk(key: String, kind: Kind.Type, symbol: String, cType: String, fields: ISZ[Field], length: Z,
                       elem: String, names: ISZ[String], typeOpt: Option[AadlType], rootOpt: Option[Root]): Desc =
      Desc(id = 0, key = key, kind = kind, symbol = symbol, cType = cType, fields = fields, length = length, elem = elem,
        names = names, typeOpt = typeOpt, rootOpt = rootOpt)
    def add(d: Desc): Unit = {
      seen = seen + d.key
      descs = descs :+ d(id = descs.size)
    }
    def visit(t: AadlType): Unit = {
      if (seen.contains(t.name)) {
        return
      }
      val symbol = s"hamr_desc_${GumboCTypes.mangle(t.classifier)}"
      val cType = GumboCTypes.cName(t)
      t match {
        case b: BaseType =>
          add(mk(b.name, baseKind(b.name).get, symbol, cType, ISZ(), 0, "", ISZ(), Some(t), None()))
        case e: EnumType =>
          add(mk(e.name, Kind.Enum, symbol, cType, ISZ(), 0, "", e.values, Some(t), None()))
        case a: ArrayType =>
          // (the profile admits one positive dimension only; the writers assume a nonempty array)
          if (a.dimensions.size != 1 || a.dimensions(0) <= 0) {
            halt(s"Infeasible: ${a.name} is not an array of one positive dimension")
          }
          visit(a.baseType)
          add(mk(a.name, Kind.Array, symbol, cType, ISZ(), a.dimensions(0), a.baseType.name, ISZ(), Some(t), None()))
        case r: RecordType =>
          for (f <- r.fields.values) {
            visit(f)
          }
          val fs: ISZ[Field] = for (f <- r.fields.entries) yield
            Field(name = f._1, cName = GumboCTypes.fieldName(f._1), tpe = f._2.name, option = F, storage = T)
          add(mk(r.name, Kind.Record, symbol, cType, fs, 0, "", ISZ(), Some(t), None()))
        case _ => halt(s"Infeasible: ${t.name} is outside the C GUMBOX profile")
      }
    }
    var usesEmpty: B = F
    for (th <- threads; p <- th.pre ++ th.post) {
      p.valueType match {
        case Some(t) => visit(t)
        case _ => usesEmpty = T
      }
    }
    if (usesEmpty) {
      add(mk(emptyKey, Kind.Empty, "hamr_desc_Empty", "", ISZ(), 0, "", ISZ(), None(), None()))
    }
    for (th <- threads; isPre <- ISZ(T, F)) {
      val ps: ISZ[GumboCGen.Param] = if (isPre) th.pre else th.post
      val fs: ISZ[Field] = for (p <- ps) yield
        Field(name = p.arsitName, cName = p.cName, tpe = if (p.valueType.nonEmpty) p.valueType.get.name else emptyKey,
          option = p.presence, storage = p.valueType.nonEmpty)
      add(mk(s"${st"${(th.path, ".")}".render}.${if (isPre) "PreState" else "PostState"}", Kind.Container,
        containerSymbol(th.prefix, isPre), containerCType(th.prefix, isPre), fs, 0, "", ISZ(), None(),
        Some(Root(path = th.path, classifier = th.classifier, prefix = th.prefix, isPre = isPre, rootHash = ""))))
    }
    // the schema, and each root's hash over its own line and the lines of the descriptors it
    // reaches, sorted by key
    val lines: ISZ[String] = for (d <- descs) yield line(d, capacity).render
    val m0 = Model(descs = descs, capacity = capacity, schema = "", schemaHash = "")
    var done = ISZ[Desc]()
    for (d <- descs) {
      d.rootOpt match {
        case Some(r) =>
          val body: ISZ[String] = for (k <- m0.closure(d)) yield lines(m0.get(k).id)
          done = done :+ d(rootOpt = Some(r(rootHash = hashHex(text((schemaVersion +: lines(d.id) +: body))))))
        case _ => done = done :+ d
      }
    }
    val schema = text(schemaVersion +: lines)
    return Model(descs = done, capacity = capacity, schema = schema, schemaHash = hashHex(schema))
  }

  /** `hamr_gumbox_desc.h`: the descriptors' declarations, the table of all of them, the model hash,
    * and the typed codec wrappers of the model's generated types. Declarations only, so a C++17
    * build of a caller sees no initializer. */
  @pure def header(m: Model): ST = {
    val decls: ISZ[ST] = for (d <- m.descs) yield st"extern const hamr_desc ${d.symbol};"
    var wrappers = ISZ[ST]()
    for (d <- m.descs if d.kind == Kind.Record || d.kind == Kind.Array || d.kind == Kind.Enum) {
      wrappers = wrappers :+ codecWrappers(typeWrapperName(d), d.cType, d.symbol, F)
    }
    return (
      st"""/* The value descriptors of the model's C GUMBOX types and containers (hamr_desc.h), and the typed
          | * codec wrappers of its types. Do not edit: generated by HAMR codegen. */
          |#ifndef HAMR_GUMBOX_DESC_H
          |#define HAMR_GUMBOX_DESC_H
          |
          |#include "hamr_gumbox_types.h"
          |#include "hamr_desc.h"
          |#include "hamr_codec.h"
          |
          |#ifdef __cplusplus
          |extern "C" {
          |#endif
          |
          |/* the SHA3-256 of the model's logical schema ($schemaName) */
          |#define HAMR_GUMBOX_SCHEMA "${m.schemaHash}"
          |
          |#define HAMR_GUMBOX_DESC_COUNT ${m.descs.size}u
          |
          |/* every descriptor, by id */
          |extern const hamr_desc *const hamr_gumbox_descs[HAMR_GUMBOX_DESC_COUNT];
          |
          |${(decls, "\n")}
          |
          |${(wrappers, "\n\n")}
          |
          |#ifdef __cplusplus
          |}
          |#endif
          |
          |#endif /* HAMR_GUMBOX_DESC_H */
          |""")
  }

  /** `<name>_encode`, `<name>_decode` (and with `withEqual`, `<name>_equal`) over a value of C type
    * `cType` described by `symbol` */
  @pure def codecWrappers(name: String, cType: String, symbol: String, withEqual: B): ST = {
    val enc =
      st"""static inline hamr_codec_status ${name}_encode(const hamr_codec *c, const $cType *value, hamr_writer *out,
          |    hamr_codec_error *err) {
          |  return hamr_codec_encode(c, &$symbol, value, out, err);
          |}"""
    val dec =
      st"""static inline hamr_codec_status ${name}_decode(const hamr_codec *c, const uint8_t *in, size_t len,
          |    bool allow_trailing, size_t *consumed, $cType *value, hamr_codec_error *err) {
          |  return hamr_codec_decode(c, &$symbol, in, len, allow_trailing, consumed, value, err);
          |}"""
    val eq =
      st"""static inline bool ${name}_equal(const $cType *a, const $cType *b) {
          |  return hamr_desc_equal(&$symbol, a, b);
          |}"""
    return st"${(if (withEqual) ISZ(enc, dec, eq) else ISZ(enc, dec), "\n\n")}"
  }

  /** a generated type's wrappers' name: `hamr_codec_<mangled classifier>` (the `codec` family is
    * reserved, so no type, helper or enum literal can be named so) */
  @pure def typeWrapperName(d: Desc): String = {
    return s"hamr_codec_${ops.StringOps(d.symbol).substring("hamr_desc_".size, d.symbol.size)}"
  }

  /** `hamr_gumbox_desc.c`: the descriptors, positionally initialized (the file also builds as C++17,
    * which has no designated initializers); `threadHeaders`: the thread headers defining the
    * containers. */
  @pure def source(m: Model, threadHeaders: ISZ[String]): ST = {
    var symbols = Map.empty[String, String]
    for (d <- m.descs) {
      symbols = symbols + d.key ~> d.symbol
    }
    @strictpure def off(cType: String, member: String): ST = st"(uint32_t) offsetof($cType, $member)"
    var defs = ISZ[ST]()
    for (d <- m.descs) {
      var aux = ISZ[ST]()
      var fieldsRef: ST = st"NULL"
      if (d.fields.nonEmpty) {
        val es: ISZ[ST] = for (f <- d.fields) yield
          st"""{"${GumboCGen.cString(f.name)}", &${symbols.get(f.tpe).get}, ${if (f.storage) off(d.cType, f.cName) else st"HAMR_DESC_NO_STORAGE"}, ${if (f.option) off(d.cType, s"${f.cName}_present") else st"HAMR_DESC_NO_STORAGE"}}"""
        aux = aux :+
          st"""static const hamr_field hamr_desc_fields_${d.id}[${d.fields.size}] = {
              |  ${(es, ",\n")}
              |};"""
        fieldsRef = st"hamr_desc_fields_${d.id}"
      }
      var namesRef: ST = st"NULL"
      if (d.names.nonEmpty) {
        aux = aux :+ st"""static const char *const hamr_desc_names_${d.id}[${d.names.size}] = {${(for (n <- d.names) yield st""""${GumboCGen.cString(n)}"""", ", ")}};"""
        namesRef = st"hamr_desc_names_${d.id}"
      }
      val size: ST = if (d.kind == Kind.Empty) st"0" else st"(uint32_t) sizeof(${d.cType})"
      val (length, elem, elemsOff): (ST, ST, ST) =
        if (d.kind == Kind.Array) (st"${d.length}u", st"&${symbols.get(d.elem).get}", off(d.cType, "elems"))
        else (st"0", st"NULL", st"0")
      val (cap, bytesOff): (ST, ST) =
        if (d.kind == Kind.String) (st"HAMR_STRING_CAPACITY", off("hamr_String", "bytes")) else (st"0", st"0")
      val (schema, thread, role): (ST, ST, ST) = d.rootOpt match {
        case Some(r) => (st""""${r.rootHash}"""", st""""${GumboCGen.cString(st"${(r.path, ".")}".render)}"""",
          st"${if (r.isPre) "HAMR_ROLE_PRE" else "HAMR_ROLE_POST"}")
        case _ => (st"NULL", st"NULL", st"HAMR_ROLE_NONE")
      }
      if (d.kind != Kind.Empty) {
        // a descriptor's sizes and offsets are uint32_t: a larger C type is rejected at compile time
        aux = aux :+ st"""HAMR_DESC_STATIC_ASSERT(sizeof(${d.cType}) <= UINT32_MAX, "${d.cType} is too large for a value descriptor");"""
      }
      defs = defs :+
        st"""${(aux, "\n\n")}${if (aux.nonEmpty) "\n\n" else ""}const hamr_desc ${d.symbol} = {
            |  ${d.id}u, ${cKind(d.kind)}, "${GumboCGen.cString(d.key)}", $size,
            |  ${d.fields.size}u, $fieldsRef,
            |  $length, $elem, $elemsOff,
            |  ${d.names.size}u, $namesRef,
            |  $cap, $bytesOff,
            |  $schema, $thread, $role
            |};"""
    }
    return (
      st"""/* The value descriptors of the model's C GUMBOX types and containers. Do not edit: generated by HAMR
          | * codegen. Each is initialized positionally, in hamr_desc's member order: id, kind, name, size;
          | * n_fields, fields; length, elem, elems_offset; n_names, names; capacity, bytes_offset; schema,
          | * thread, role. Field and name tables are named by descriptor id. */
          |#include <stddef.h>
          |#include <stdint.h>
          |
          |#include "$headerName"
          |${(for (h <- threadHeaders) yield st"""#include "$h"""", "\n")}
          |
          |${(defs, "\n\n")}
          |
          |const hamr_desc *const hamr_gumbox_descs[HAMR_GUMBOX_DESC_COUNT] = {
          |  ${(for (d <- m.descs) yield st"&${d.symbol}", ",\n")}
          |};
          |""")
  }

  /** `<prefix>_codec.h`: the typed codec wrappers of a thread's containers. */
  @pure def threadHeader(owner: String, prefix: String): ST = {
    val guard = ops.StringOps(s"${prefix}_CODEC_H").toUpper
    return (
      st"""/* The codec wrappers of thread $owner's containers (hamr_codec.h). Do not edit: generated by HAMR
          | * codegen. */
          |#ifndef $guard
          |#define $guard
          |
          |#include "${prefix}_gumbox.h"
          |#include "$headerName"
          |
          |#ifdef __cplusplus
          |extern "C" {
          |#endif
          |
          |${codecWrappers(s"${prefix}_PreState", containerCType(prefix, T), containerSymbol(prefix, T), T)}
          |
          |${codecWrappers(s"${prefix}_PostState", containerCType(prefix, F), containerSymbol(prefix, F), T)}
          |
          |#ifdef __cplusplus
          |}
          |#endif
          |
          |#endif
          |""")
  }
}
