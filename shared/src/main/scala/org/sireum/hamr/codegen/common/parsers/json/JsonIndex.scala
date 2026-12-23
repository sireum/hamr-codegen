// #Sireum
package org.sireum.hamr.codegen.common.parsers.json

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span, StrIndex}

@enum object JsonValueKind {
  "Object"
  "Array"
  "Str"
  "Num"
  "True"
  "False"
  "Null"
  /** where a value was expected but none could be read (kept, recovered) */
  "Missing"
}

/** One JSON value, in document order (`id` is its index): its kind, the object or array it is in (`parent`, -1 at the
  * top), its span (an object or array from its bracket through its closing one, a string with its quotes), and, for an
  * object member's value, its key's span (quotes included). `uncertain` marks a container recovery closed (a missing
  * closer). Strings and keys are decoded on demand (`JsonIndex.string`, `key`). */
@datatype class JsonValue(val id: Z,
                          val kind: JsonValueKind.Type,
                          val parent: Z,
                          val span: Span,
                          val keySpanOpt: Option[Span],
                          val uncertain: B)

/** The index of one JSON document (§7.5): its values in document order, the tree as `firstChild`/`nextSibling` links
  * (-1: none), the top-level values (`roots`: one, unless recovery found more), the regions recovery skipped or left
  * uncertain, the comment-borne markers, placeholders, and edit-policy headers (in the modes with comments), and the
  * edit-policy header a top-level `"_comment"` member carries (§4). Duplicate keys are kept: lookups return candidates
  * in document order. */
@datatype class JsonIndex(val source: SourceText,
                          val tokens: JsonTokens,
                          val values: ISZ[JsonValue],
                          val firstChild: ISZ[Z],
                          val nextSibling: ISZ[Z],
                          val roots: ISZ[Z],
                          val regions: ISZ[Region],
                          val markers: ISZ[Marker],
                          val placeholders: ISZ[Placeholder],
                          val headers: ISZ[EditPolicyHeader],
                          val commentMemberOpt: Option[Z],
                          val lexErrors: Z,
                          val parseErrors: Z) {

  @strictpure def errorCount: Z = lexErrors + parseErrors

  /** the values in container `id` (-1: the top-level values), in order */
  @pure def children(id: Z): ISZ[Z] = {
    if (id < 0) {
      return roots
    }
    val r = Buffer.create[Z]()
    var c = firstChild(id)
    while (c >= 0) {
      r.append(c)
      c = nextSibling(c)
    }
    return r.toIS
  }

  /** the decoded text of the string token at `span` (quotes included) */
  @pure def decodeAt(span: Span): String = {
    return JsonIndex.decode(source, span)
  }

  /** the decoded value of string value `id` */
  @pure def string(id: Z): String = {
    return decodeAt(values(id).span)
  }

  /** the decoded key of member value `id` (empty if it is no member) */
  @pure def key(id: Z): String = {
    values(id).keySpanOpt match {
      case Some(k) => return decodeAt(k)
      case _ => return ""
    }
  }

  /** the members of object `id`: each key, decoded, and its value (duplicates included) */
  @pure def members(id: Z): ISZ[(String, JsonValue)] = {
    return for (c <- children(id)) yield (key(c), values(c))
  }

  /** the members by their object and decoded key (`<object id>:<key>`; built once, for repeated lookups) */
  @memoize def byMember: StrIndex = {
    return StrIndex.build(for (v <- values) yield if (v.keySpanOpt.nonEmpty) Some(st"${v.parent}:${key(v.id)}".render) else None[String]())
  }

  /** the values of object `id` under key `k`, in order (duplicates included) */
  @pure def member(id: Z, k: String): ISZ[JsonValue] = {
    return for (c <- byMember.lookup(st"$id:$k".render)) yield values(c)
  }

  /** The values a JSON Pointer (RFC 6901) selects: `""` the top-level value; `/a/0/b` steps through object members by
    * key (`~1` is `/`, `~0` is `~`; every member with that key, duplicates included) and array elements by index
    * (`0` or a decimal without a leading zero; `-`, past the last element, selects nothing). A pointer it cannot read
    * (not starting with `/`, or a `~` not followed by `0` or `1`) selects nothing. */
  @pure def pointer(p: String): ISZ[JsonValue] = {
    var cur: ISZ[Z] = roots
    if (p == "") {
      return for (c <- cur) yield values(c)
    }
    val cs = conversions.String.toCis(p)
    if (cs(0) != '/') {
      return ISZ()
    }
    var i: Z = 1
    var more = T
    while (more) {
      val b = i
      while (i < cs.size && cs(i) != '/') {
        i = i + 1
      }
      val tokOpt = JsonIndex.unescapePointer(conversions.String.fromCis(ops.ISZOps(cs).slice(b, i)))
      if (tokOpt.isEmpty) {
        return ISZ()
      }
      val tok = tokOpt.get
      val index: Z = JsonIndex.arrayIndex(tok)
      val next = Buffer.create[Z]()
      for (c <- cur) {
        val v = values(c)
        if (v.kind == JsonValueKind.Object) {
          // (through the member index: a step does not scan the object's members)
          for (m <- byMember.lookup(st"$c:$tok".render)) {
            next.append(m)
          }
        } else if (v.kind == JsonValueKind.Array && index >= 0) {
          // (stepping through siblings: no list of all elements)
          var e = firstChild(c)
          var k: Z = 0
          while (e >= 0 && k < index) {
            e = nextSibling(e)
            k = k + 1
          }
          if (e >= 0) {
            next.append(e)
          }
        }
      }
      cur = next.toIS
      if (i < cs.size) {
        i = i + 1
      } else {
        more = F
      }
    }
    return for (c <- cur) yield values(c)
  }
}

object JsonIndex {

  /** a JSON Pointer reference token unescaped (`~0` is `~`, `~1` is `/`); none if a `~` is followed by neither */
  @pure def unescapePointer(s: String): Option[String] = {
    val cs = conversions.String.toCis(s)
    val out = Buffer.create[C]()
    var i: Z = 0
    while (i < cs.size) {
      if (cs(i) == '~') {
        if (i + 1 < cs.size && (cs(i + 1) == '0' || cs(i + 1) == '1')) {
          out.append(if (cs(i + 1) == '0') '~' else '/')
          i = i + 2
        } else {
          return None()
        }
      } else {
        out.append(cs(i))
        i = i + 1
      }
    }
    return Some(conversions.String.fromCis(out.toIS))
  }

  /** the array index a reference token names (RFC 6901: `0`, or a decimal without a leading zero), or -1 */
  @pure def arrayIndex(tok: String): Z = {
    val cs = conversions.String.toCis(tok)
    if (cs.isEmpty || (cs(0) == '0' && cs.size > 1)) {
      return -1
    }
    var v: Z = 0
    for (c <- cs) {
      if (c < '0' || c > '9') {
        return -1
      }
      v = v * 10 + (c.toZ - '0'.toZ)
    }
    return v
  }

  @strictpure def hexValue(c: C): Z =
    if ('0' <= c && c <= '9') c.toZ - '0'.toZ else if ('a' <= c && c <= 'f') c.toZ - 'a'.toZ + 10 else c.toZ - 'A'.toZ + 10

  /** the decoded text of the string token at `span` of `source` (its quotes, when there, left out; a token without
    * a quote, which recovery took as a key, as written; an invalid escape
    * kept as written; a `\uXXXX` surrogate pair joined, a lone surrogate kept as written) */
  @pure def decode(source: SourceText, span: Span): String = {
    val cs = source.cis
    if (span.length == 0 || cs(span.offset) != '"') {
      // (a key recovery took as written: a word or a number)
      return source.text(span)
    }
    val b = span.offset + 1
    val e: Z = if (span.length >= 2 && cs(span.end - 1) == '"') span.end - 1 else span.end
    val out = Buffer.create[C]()
    var i = b

    @pure def hex4(at: Z): Z = {
      if (at + 3 >= e) {
        return -1
      }
      var v: Z = 0
      var k = at
      while (k < at + 4) {
        if (!JsonLexer.isHex(cs(k))) {
          return -1
        }
        v = v * 16 + hexValue(cs(k))
        k = k + 1
      }
      return v
    }

    while (i < e) {
      val c = cs(i)
      if (c == '\\' && i + 1 < e) {
        val x = cs(i + 1)
        if (x == 'u') {
          val v = hex4(i + 2)
          if (v < 0) {
            out.append(c)
            i = i + 1
          } else if (0xD800 <= v && v <= 0xDBFF && i + 11 < e && cs(i + 6) == '\\' && cs(i + 7) == 'u' &&
            hex4(i + 8) >= 0xDC00 && hex4(i + 8) <= 0xDFFF) {
            val lo = hex4(i + 8)
            out.append(conversions.U32.toC(conversions.Z.toU32(0x10000 + (v - 0xD800) * 0x400 + (lo - 0xDC00))))
            i = i + 12
          } else if (0xD800 <= v && v <= 0xDFFF) {
            var k = i
            while (k < i + 6) {
              out.append(cs(k))
              k = k + 1
            }
            i = i + 6
          } else {
            out.append(conversions.U32.toC(conversions.Z.toU32(v)))
            i = i + 6
          }
        } else {
          val known = x == '"' || x == '\\' || x == '/' || x == 'b' || x == 'f' || x == 'n' || x == 'r' || x == 't'
          if (known) {
            out.append(
              if (x == 'b') '\b' else if (x == 'f') '\f' else if (x == 'n') '\n' else if (x == 'r') '\r'
              else if (x == 't') '\t' else x)
          } else {
            out.append(c)
            out.append(x)
          }
          i = i + 2
        }
      } else {
        out.append(c)
        i = i + 1
      }
    }
    return conversions.String.fromCis(out.toIS)
  }
}
