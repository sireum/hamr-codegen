// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.util.NameUtil

/** The generator side of a codec backend (milestone 1, step 4; ~/devel/archive/ros2-unit-testing/m1/
  * step4/PLAN.md, "1. Descriptors", "Per-backend annotations"): what a backend generates per model
  * beside the format-neutral descriptors (`GumboCDesc`). A backend that needs per-model facts (sergen
  * JSON's tags, MessagePack's ids, a ROS 2 type's names) emits them as an annotation table indexed
  * by descriptor id. For each container it gives the canonical text of the annotations that
  * container's value uses (keyed by descriptor key, never id, so other threads do not matter); that
  * text's hash goes into the replay envelope's codec entry, so a change of wire meaning without a
  * change of logical schema is caught. A backend may also emit other files (IDL, conversions, type
  * support) and name what the generated build must add. */
object GumboCCodecGen {

  /** What a backend's generated files need: runtime sources and headers (from the C GUMBOX runtime
    * resources), and the build's further include directories, libraries and build fragments. */
  @datatype class Deps(val runtimeSources: ISZ[String],
                       val runtimeHeaders: ISZ[String],
                       val includeDirs: ISZ[String],
                       val libraries: ISZ[String],
                       val buildFragments: ISZ[ST])

  /** the format-neutral runtime every backend's generated files build with: descriptors, the codec
    * interface and float seam, the rawBits sidecar, the replay envelope */
  @strictpure def neutralSources: ISZ[String] = ISZ("hamr_desc.c", "hamr_codec.c", "hamr_rawbits.c", "hamr_replay.c")
  @strictpure def neutralHeaders: ISZ[String] = ISZ("hamr_desc.h", "hamr_codec.h", "hamr_rawbits.h", "hamr_replay.h")

  /** A backend's output for a model. */
  @datatype class Output(val id: String,
                         val version: Z,
                         val annotationsHashes: ISZ[(String, String)],
                         val files: ISZ[(String, ST)],
                         val deps: Deps)

  /** Runs a backend over a model's descriptors: each container's annotation hash (root key, hash),
    * then the backend's files. */
  @pure def run(gen: GumboCCodecGen, m: GumboCDesc.Model): Output = {
    var hashes = ISZ[(String, String)]()
    for (r <- m.roots) {
      gen.annotationsText(m, r) match {
        case Some(t) => hashes = hashes :+ ((r.key, GumboCDesc.hashHex(t)))
        case _ =>
      }
    }
    return Output(id = gen.id, version = gen.version, annotationsHashes = hashes, files = gen.files(m, hashes), deps = gen.deps)
  }
}

@sig trait GumboCCodecGen {

  /** the backend's id, as its runtime codec's `id` */
  @pure def id: String

  /** its wire format's version, as its runtime codec's `version` */
  @pure def version: Z

  /** the canonical text of the annotations a container's value uses (which is hashed; lines joined
    * by `GumboCDesc.text`), None if the backend has none */
  @pure def annotationsText(m: GumboCDesc.Model, root: GumboCDesc.Desc): Option[String]

  /** the files it generates for a model (path, content), given each container's annotation hash */
  @pure def files(m: GumboCDesc.Model, annotationsHashes: ISZ[(String, String)]): ISZ[(String, ST)]

  /** what its files need */
  @pure def deps: GumboCCodecGen.Deps
}

/** sergen's container JSON (runtime `hamr_codec_sergen_json.{h,c}`): its annotations are the type tags
  * of sergen's JSON for arsit's generated Slang, relative to sergen's `-p` package (4a's format record):
  * a model type's Slang qualified name, `art.Empty`, and a container's
  * `<AADL package>.<thread type>_<instance path>_{Pre,Post}State_Container_PS`; built-in types have
  * none. Generated: `hamr_gumbox_sergen_json.{h,c}`. */
@datatype class SergenJsonCodecGen extends GumboCCodecGen {

  @strictpure def id: String = "sergen-json"

  @strictpure def version: Z = 1

  /** a descriptor's sergen tag, if it has one */
  @pure def tag(d: GumboCDesc.Desc): Option[String] = {
    d.kind match {
      case GumboCDesc.Kind.Record => return Some(d.typeOpt.get.nameProvider.qualifiedTypeName)
      case GumboCDesc.Kind.Array => return Some(d.typeOpt.get.nameProvider.qualifiedTypeName)
      case GumboCDesc.Kind.Enum => return Some(d.typeOpt.get.nameProvider.qualifiedTypeName)
      case GumboCDesc.Kind.Empty => return Some("art.Empty")
      case GumboCDesc.Kind.Container =>
        val r = d.rootOpt.get
        // arsit's names (GumboXGenUtil.genContainerName over NameProvider.componentSingletonType), in the
        // thread's package without sergen's -p package
        val np = NameUtil.getNameProvider(r.path, r.classifier, "p")
        return Some(s"${np.aadlPackage}.${np.componentSingletonType}_${if (r.isPre) "Pre" else "Post"}State_Container_PS")
      case _ => return None()
    }
  }

  /** the float seam's longest finite text (hamr_codec.h HAMR_FMT_F32_MAX / HAMR_FMT_F64_MAX) */
  @strictpure def fmtF32Max: Z = 15
  @strictpure def fmtF64Max: Z = 24

  @strictpure def bytes(s: String): Z = conversions.String.toU8is(s).size

  /** a code point's length as printString writes it (hamr_codec_sergen_json.c, sj_code_point) */
  @strictpure def cpLen(c: C): Z =
    if (c == '"' || c == '\\' || c == '/' || c == '\b' || c == '\f' || c == '\n' || c == '\r' || c == '\t') 2
    else if (c >= ' ' && c <= '~') 1
    else if (c >= '\u0080' && c <= 'þ') 2
    else if (c.toZ <= 0xFFFF) 6
    else 12

  @pure def stringLen(s: String): Z = {
    var n: Z = 2
    for (c <- conversions.String.toCis(s)) {
      n = n + cpLen(c)
    }
    return n
  }

  @strictpure def scalarMax(k: GumboCDesc.Kind.Type, capacity: Z): Z = k match {
    case GumboCDesc.Kind.Bool => 5
    case GumboCDesc.Kind.Char => 14
    case GumboCDesc.Kind.S8 => 4
    case GumboCDesc.Kind.S16 => 6
    case GumboCDesc.Kind.S32 => 11
    case GumboCDesc.Kind.S64 => 20
    case GumboCDesc.Kind.U8 => 3
    case GumboCDesc.Kind.U16 => 5
    case GumboCDesc.Kind.U32 => 10
    case GumboCDesc.Kind.U64 => 20
    case GumboCDesc.Kind.F32 => fmtF32Max
    case GumboCDesc.Kind.F64 => fmtF64Max
    case GumboCDesc.Kind.String => 2 + 6 * capacity
    case _ => 0
  }

  @strictpure def beginLen(tag: String, indent: Z, top: B, pretty: B): Z =
    (if (pretty) 2 + indent + 2 else if (top) 3 else 2) + 10 + bytes(tag) + 1

  @strictpure def keyLen(key: String, indent: Z, pretty: B): Z =
    (if (pretty) 2 + indent + 2 else 1) + bytes(key) + 5

  @strictpure def endLen(indent: Z, pretty: B): Z = if (pretty) 2 + indent else 1

  @strictpure def isSimple(k: GumboCDesc.Kind.Type): B = k.ordinal <= GumboCDesc.Kind.String.ordinal

  /** the longest text of a value of d starting on a line at `indent` (hamr_codec_sergen_json.c, max_size) */
  @pure def maxLen(m: GumboCDesc.Model, d: GumboCDesc.Desc, indent: Z, top: B, pretty: B): Z = {
    if (isSimple(d.kind)) {
      return scalarMax(d.kind, m.capacity)
    }
    val tg = tag(d).get
    d.kind match {
      case GumboCDesc.Kind.Enum =>
        var best: Z = 0
        for (n <- d.names) {
          val l = stringLen(n)
          if (l > best) {
            best = l
          }
        }
        return beginLen(tg, indent, top, pretty) + keyLen("value", indent, pretty) + best + endLen(indent, pretty)
      case GumboCDesc.Kind.Empty => return beginLen(tg, indent, top, pretty) + endLen(indent, pretty)
      case GumboCDesc.Kind.Array =>
        val e = m.get(d.elem)
        val line = indent + 2
        val elems: Z =
          if (isSimple(e.kind)) 2 + d.length * maxLen(m, e, line + 2, F, pretty) + 2 * (d.length - 1)
          else 2 + (d.length - 1) * (if (pretty) 2 else 1) +
            d.length * ((if (pretty) line + 2 else 0) + maxLen(m, e, line + 2, F, pretty)) +
            (if (pretty) 2 + line else 1)
        return beginLen(tg, indent, top, pretty) + keyLen("value", indent, pretty) + elems + endLen(indent, pretty)
      case _ =>
        var n = beginLen(tg, indent, top, pretty)
        for (f <- d.fields) {
          n = n + keyLen(f.name, indent, pretty)
          val v = m.get(f.tpe)
          if (f.option) {
            n = n + beginLen("Some", indent + 2, F, pretty) + keyLen("value", indent + 2, pretty) +
              maxLen(m, v, indent + 4, F, pretty) + endLen(indent + 2, pretty)
          } else {
            n = n + maxLen(m, v, indent + 2, F, pretty)
          }
        }
        return n + endLen(indent, pretty)
    }
  }

  /** a maximum size as a C constant: 0 beyond 64 bits (and, through the macro, beyond size_t) */
  @strictpure def sizeLit(n: Z): ST =
    if (n > z"18446744073709551615") st"((size_t) 0)" else st"HAMR_SERGEN_JSON_SIZE(${n}ull)"

  @strictpure def tagEntry(d: GumboCDesc.Desc): ST = tag(d) match {
    case Some(t) => st"""/* ${d.id} */ "${GumboCGen.cString(t)}""""
    case _ => st"/* ${d.id} */ NULL"
  }

  @pure def annotationsText(m: GumboCDesc.Model, root: GumboCDesc.Desc): Option[String] = {
    val lines: ISZ[String] = for (k <- root.key +: m.closure(root)) yield s"$k ${tag(m.get(k)).getOrElse("-")}"
    return Some(GumboCDesc.text("sergen-json 1 tags" +: lines))
  }

  @pure def files(m: GumboCDesc.Model, annotationsHashes: ISZ[(String, String)]): ISZ[(String, ST)] = {
    var hashOf = Map.empty[String, String]
    for (h <- annotationsHashes) {
      hashOf = hashOf + h._1 ~> h._2
    }
    val maxCompact: ISZ[ST] = for (d <- m.descs) yield st"/* ${d.id} */ ${sizeLit(maxLen(m, d, 0, T, F))}"
    val maxPretty: ISZ[ST] = for (d <- m.descs) yield st"/* ${d.id} */ ${sizeLit(maxLen(m, d, 0, T, T))}"
    val rootMax: ISZ[ST] = for (d <- m.roots) yield
      st"""#define ${ops.StringOps(s"${d.rootOpt.get.prefix}_${if (d.rootOpt.get.isPre) "Pre" else "Post"}State").toUpper}_SERGEN_JSON_MAX_COMPACT ${sizeLit(maxLen(m, d, 0, T, F))}
          |#define ${ops.StringOps(s"${d.rootOpt.get.prefix}_${if (d.rootOpt.get.isPre) "Pre" else "Post"}State").toUpper}_SERGEN_JSON_MAX_PRETTY ${sizeLit(maxLen(m, d, 0, T, T))}"""
    val rootHashes: ISZ[ST] = for (d <- m.descs) yield
      if (hashOf.contains(d.key)) st"""/* ${d.id} */ "${hashOf.get(d.key).get}"""" else st"/* ${d.id} */ NULL"
    val tags: ISZ[ST] = for (d <- m.descs) yield tagEntry(d)
    val header =
      st"""/* The model's sergen JSON tags (hamr_codec_sergen_json.h). Do not edit: generated by HAMR codegen. */
          |#ifndef HAMR_GUMBOX_SERGEN_JSON_H
          |#define HAMR_GUMBOX_SERGEN_JSON_H
          |
          |#include "hamr_codec_sergen_json.h"
          |#include "${GumboCDesc.headerName}"
          |
          |#if HAMR_SERGEN_JSON_VERSION != ${version}u
          |#error "the sergen JSON runtime's version is not the generator's (${version})"
          |#endif
          |
          |#ifdef __cplusplus
          |extern "C" {
          |#endif
          |
          |extern const hamr_sergen_json_annotations hamr_gumbox_sergen_json_annotations;
          |
          |/* a size as size_t, or 0 where it does not fit (as the codec's max_size on a 32-bit target) */
          |#define HAMR_SERGEN_JSON_SIZE(n) ((n) <= (unsigned long long) SIZE_MAX ? (size_t) (n) : (size_t) 0)
          |
          |/* the exact worst-case text of each container (the codec's max_size), compact and pretty */
          |${(rootMax, "\n")}
          |
          |/* the same for every descriptor, by id */
          |extern const size_t hamr_gumbox_sergen_json_max_compact[HAMR_GUMBOX_DESC_COUNT];
          |extern const size_t hamr_gumbox_sergen_json_max_pretty[HAMR_GUMBOX_DESC_COUNT];
          |
          |#ifdef __cplusplus
          |}
          |#endif
          |
          |#endif
          |"""
    val source =
      st"""/* The model's sergen JSON tags, by descriptor id. Do not edit: generated by HAMR codegen. */
          |#include "hamr_gumbox_sergen_json.h"
          |
          |static const char *const hamr_gumbox_sergen_json_tags[HAMR_GUMBOX_DESC_COUNT] = {
          |  ${(tags, ",\n")}
          |};
          |
          |static const char *const hamr_gumbox_sergen_json_root_hashes[HAMR_GUMBOX_DESC_COUNT] = {
          |  ${(rootHashes, ",\n")}
          |};
          |
          |const size_t hamr_gumbox_sergen_json_max_compact[HAMR_GUMBOX_DESC_COUNT] = {
          |  ${(maxCompact, ",\n")}
          |};
          |
          |const size_t hamr_gumbox_sergen_json_max_pretty[HAMR_GUMBOX_DESC_COUNT] = {
          |  ${(maxPretty, ",\n")}
          |};
          |
          |const hamr_sergen_json_annotations hamr_gumbox_sergen_json_annotations = {
          |  HAMR_GUMBOX_DESC_COUNT, hamr_gumbox_sergen_json_tags, hamr_gumbox_sergen_json_root_hashes
          |};
          |"""
    return ISZ(("hamr_gumbox_sergen_json.h", header), ("hamr_gumbox_sergen_json.c", source))
  }

  @strictpure def deps: GumboCCodecGen.Deps =
    GumboCCodecGen.Deps(
      runtimeSources = GumboCCodecGen.neutralSources :+ "hamr_codec_sergen_json.c",
      runtimeHeaders = GumboCCodecGen.neutralHeaders :+ "hamr_codec_sergen_json.h",
      includeDirs = ISZ(),
      libraries = ISZ("pthread"), // the float reader's C locale is made once (pthread_once)
      buildFragments = ISZ())
}
