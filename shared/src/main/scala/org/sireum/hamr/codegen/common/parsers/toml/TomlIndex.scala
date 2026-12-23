// #Sireum
package org.sireum.hamr.codegen.common.parsers.toml

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span, StrIndex,
  StrTable, Trivia}

@enum object TomlTokenKind {
  "LBracket"
  "RBracket"
  /** `[[` opening an array-of-tables header */
  "LLBracket"
  /** `]]` closing one */
  "RRBracket"
  "LBrace"
  "RBrace"
  "Dot"
  "Eq"
  "Comma"
  /** a bare key */
  "Bare"
  /** `"…"` */
  "BasicString"
  /** `'…'` */
  "LiteralString"
  /** `"""…"""` */
  "MlBasicString"
  /** `'''…'''` */
  "MlLiteralString"
  /** an integer, float, boolean, or date-time word (`TomlValue.kind` says which) */
  "Word"
  "Newline"
  /** what cannot stand where it is (reported; recovery skips to the end of the line) */
  "Bad"
  "Eof"
}

@datatype class TomlToken(val kind: TomlTokenKind.Type, val span: Span)

@enum object TomlValueKind {
  "Str"
  "Integer"
  "Float"
  "Boolean"
  "OffsetDateTime"
  "LocalDateTime"
  "LocalDate"
  "LocalTime"
  "Array"
  "InlineTable"
  /** a value that could not be read (reported) */
  "Invalid"
}

/** A TOML value (`id` is its index): its kind, the array or inline table it is in (`parent`, -1 for a value of a
  * key/value pair at table level), and its span (a string with its delimiters; an array or inline table from its
  * opener through its closer). `uncertain` marks a container recovery closed. Strings decode on demand
  * (`TomlIndex.string`). */
@datatype class TomlValue(val id: Z,
                          val kind: TomlValueKind.Type,
                          val parent: Z,
                          val span: Span,
                          val uncertain: B)

/** A key/value pair (`id` is its index): its full key path from the document's root (segments decoded; an element
  * of an array of tables is the segment `[n]`, its index), the path as written (`keySpan`, the dotted key, and
  * `segmentSpans`), its value, the header that opened its table (`header`, -1 for the root table), and the inline
  * table it is in (`inline`, -1 if none). */
@datatype class TomlKey(val id: Z,
                        val path: ISZ[String],
                        val keySpan: Span,
                        val segmentSpans: ISZ[Span],
                        val value: Z,
                        val header: Z,
                        val inline: Z)

/** A table header `[a.b]` or array-of-tables header `[[a.b]]` (`isArray`; `id` is its index): the table's full path
  * (for an array element, with its `[n]` segment last), the header's span, its key's span, and the spans of the key's
  * segments as written. */
@datatype class TomlHeader(val id: Z,
                           val isArray: B,
                           val path: ISZ[String],
                           val span: Span,
                           val keySpan: Span,
                           val segmentSpans: ISZ[Span])

/** A Cargo dependency (§7.6 helpers): the table it is in (`dependencies`, `dev-dependencies`, `build-dependencies`,
  * `target.<cfg>.dependencies`, `workspace.dependencies`, `patch.<source>`), its name and the name's span, its value
  * (a version string, an inline table, or a sub-table `[dependencies.name]`), and the spans of its `version`, `path`,
  * `git`, and `features` values. */
@datatype class CargoDependency(val table: String,
                                val name: String,
                                val nameSpan: Span,
                                val valueSpan: Span,
                                val versionOpt: Option[Span],
                                val pathOpt: Option[Span],
                                val gitOpt: Option[Span],
                                val featuresOpt: Option[Span])

/** The index of one TOML document (§7.6): its key/value pairs, values, and headers in document order, the regions
  * recovery skipped or left uncertain, and the `#` comments' markers, placeholders, and edit-policy headers. Semantic
  * errors (a key defined twice, a table redefined, a key below a non-table, an inline table extended) are reported
  * and every entry kept: lookups return candidates. */
@datatype class TomlIndex(val source: SourceText,
                          val tokens: ISZ[TomlToken],
                          val trivia: ISZ[Trivia],
                          val keys: ISZ[TomlKey],
                          val values: ISZ[TomlValue],
                          val headers: ISZ[TomlHeader],
                          val regions: ISZ[Region],
                          val markers: ISZ[Marker],
                          val placeholders: ISZ[Placeholder],
                          val policyHeaders: ISZ[EditPolicyHeader],
                          val lexErrors: Z,
                          val parseErrors: Z) {

  @strictpure def errorCount: Z = lexErrors + parseErrors

  /** the decoded value of string value `id` */
  @pure def string(id: Z): String = {
    return TomlIndex.decode(source, values(id).span)
  }

  /** the keys whose full path is `path` (dotted, as `TomlIndex.parsePath` reads it: `a.b`, `"a.b".c`; an array of
    * tables' element `[0]`) */
  @pure def value(path: String): ISZ[TomlKey] = {
    TomlIndex.parsePath(path) match {
      case Some(p) => return for (id <- byPath.lookup(TomlSyntax.pathKey(p))) yield keys(id)
      case _ => return ISZ()
    }
  }

  /** the keys by full path (built once, for repeated lookups) */
  @memoize def byPath: StrIndex = {
    return StrIndex.build(for (k <- keys) yield Some(TomlSyntax.pathKey(k.path)))
  }

  /** the keys by the path of the table they are in */
  @memoize def byTable: StrIndex = {
    return StrIndex.build(for (k <- keys) yield Some(TomlSyntax.pathKey(ops.ISZOps(k.path).dropRight(1))))
  }

  /** the keys directly in table `path` (its own key/value pairs; `""`: the root table) */
  @pure def table(path: String): ISZ[TomlKey] = {
    val pOpt: Option[ISZ[String]] = if (path == "") Some(ISZ()) else TomlIndex.parsePath(path)
    pOpt match {
      case Some(p) => return for (id <- byTable.lookup(TomlSyntax.pathKey(p))) yield keys(id)
      case _ => return ISZ()
    }
  }

  /** the headers whose table path is `path` */
  @pure def headersOf(path: String): ISZ[TomlHeader] = {
    TomlIndex.parsePath(path) match {
      case Some(p) =>
        val r = Buffer.create[TomlHeader]()
        for (h <- headers if h.path == p || (h.isArray && ops.ISZOps(h.path).dropRight(1) == p)) {
          r.append(h)
        }
        return r.toIS
      case _ => return ISZ()
    }
  }

  /** The Cargo dependencies (§7.6): the entries of `[dependencies]`, `[dev-dependencies]`, `[build-dependencies]`,
    * `[target.<cfg>.dependencies]` (and its dev and build forms), `[workspace.dependencies]`, and `[patch.<source>]`,
    * written as `name = "version"`, `name = { … }`, a sub-table `[dependencies.name]`, or dotted keys
    * (`name.version = …`), in the order their first key appears. The name's span is the name as written: the key's
    * last segment, the sub-table header's segment, or the dotted key's segment. One pass over the keys and one over
    * the headers, each dependency's parts kept by its path in a `StrTable`: linear in the entries. */
  @pure def cargoDependencies: ISZ[CargoDependency] = {
    val order = Buffer.create[ISZ[String]]()
    val tlOf = StrTable.create[Z](0)
    val firstOf = StrTable.create[Z](0)
    val nameKeyOf = StrTable.create[Z](0)
    val fieldOf = StrTable.create[Span](Span(0, 0))
    for (k <- keys) {
      val p = k.path
      val tl: Z = TomlIndex.dependencyTable(p)
      if (tl >= 0 && p.size > tl) {
        val depPath = ops.ISZOps(p).take(tl + 1)
        val dk = TomlSyntax.pathKey(depPath)
        if (!firstOf.contains(dk)) {
          order.append(depPath)
          tlOf.put(dk, tl)
          firstOf.put(dk, k.id)
        }
        if (p.size == tl + 1 && !nameKeyOf.contains(dk)) {
          nameKeyOf.put(dk, k.id)
        }
        if (p.size == tl + 2) {
          val fk = p(tl + 1)
          if (fk == "version" || fk == "path" || fk == "git" || fk == "features") {
            // (the last one written wins)
            fieldOf.put(TomlSyntax.pathKey(p), values(k.value).span)
          }
        }
      }
    }
    val headerOf = StrTable.create[Z](0)
    for (h <- headers) {
      val hk = TomlSyntax.pathKey(h.path)
      if (firstOf.contains(hk) && !headerOf.contains(hk)) {
        headerOf.put(hk, h.id)
      }
    }
    val r = Buffer.create[CargoDependency]()
    for (depPath <- order.toIS) {
      val dk = TomlSyntax.pathKey(depPath)
      val tl = tlOf.get(dk).get
      val name = depPath(tl)
      val tableName = st"${(ops.ISZOps(depPath).take(tl), ".")}".render
      var nameSpan = Span(-1, 0)
      var valueSpan = Span(-1, 0)
      var version: Option[Span] = None()
      // its name: the key holding it (`name = …`), else its sub-table's header, else the dotted key's segment
      nameKeyOf.get(dk) match {
        case Some(id) =>
          val d = keys(id)
          nameSpan = d.segmentSpans(d.segmentSpans.size - 1)
          valueSpan = values(d.value).span
          if (values(d.value).kind == TomlValueKind.Str) {
            version = Some(valueSpan)
          }
        case _ =>
          headerOf.get(dk) match {
            case Some(id) =>
              val h = headers(id)
              nameSpan = if (tl < h.segmentSpans.size) h.segmentSpans(tl) else h.keySpan
              valueSpan = h.span
            case _ =>
              val k = keys(firstOf.get(dk).get)
              val off = k.path.size - k.segmentSpans.size
              nameSpan = if (tl - off >= 0 && tl - off < k.segmentSpans.size) k.segmentSpans(tl - off) else k.keySpan
              valueSpan = nameSpan
          }
      }
      fieldOf.get(TomlSyntax.pathKey(depPath :+ "version")) match {
        case Some(v) => version = Some(v)
        case _ =>
      }
      r.append(CargoDependency(table = tableName, name = name, nameSpan = nameSpan, valueSpan = valueSpan,
        versionOpt = version, pathOpt = fieldOf.get(TomlSyntax.pathKey(depPath :+ "path")),
        gitOpt = fieldOf.get(TomlSyntax.pathKey(depPath :+ "git")),
        featuresOpt = fieldOf.get(TomlSyntax.pathKey(depPath :+ "features"))))
    }
    return r.toIS
  }
}

object TomlIndex {

  /** the number of segments of a Cargo dependency table at the start of `p` (`dependencies`: 1,
    * `target.<cfg>.dependencies`: 3, `workspace.dependencies` and `patch.<source>`: 2), or -1 */
  @pure def dependencyTable(p: ISZ[String]): Z = {
    val deps = ISZ[String]("dependencies", "dev-dependencies", "build-dependencies")
    if (p.size >= 1 && ops.ISZOps(deps).contains(p(0))) {
      return 1
    }
    if (p.size >= 3 && p(0) == "target" && ops.ISZOps(deps).contains(p(2))) {
      return 3
    }
    if (p.size >= 2 && p(0) == "workspace" && p(1) == "dependencies") {
      return 2
    }
    if (p.size >= 2 && p(0) == "patch") {
      return 2
    }
    return -1
  }

  /** a dotted path's segments: bare segments, `"…"` and `'…'` quoted ones (decoded), and `[n]` for an array of
    * tables' element; none if it cannot be read */
  @pure def parsePath(path: String): Option[ISZ[String]] = {
    val cs = conversions.String.toCis(path)
    val n = cs.size
    var segs = ISZ[String]()
    var i: Z = 0
    while (i < n) {
      while (i < n && (cs(i) == ' ' || cs(i) == '\t')) {
        i = i + 1
      }
      if (i >= n) {
        return None()
      }
      if (cs(i) == '"' || cs(i) == '\'') {
        val q = cs(i)
        var j = i + 1
        while (j < n && cs(j) != q) {
          j = j + (if (q == '"' && cs(j) == '\\') 2 else 1)
        }
        if (j >= n) {
          return None()
        }
        segs = segs :+ decodeChars(ops.ISZOps(cs).slice(i, j + 1))
        i = j + 1
      } else {
        val b = i
        while (i < n && cs(i) != '.' && cs(i) != ' ' && cs(i) != '\t') {
          i = i + 1
        }
        segs = segs :+ conversions.String.fromCis(ops.ISZOps(cs).slice(b, i))
      }
      while (i < n && (cs(i) == ' ' || cs(i) == '\t')) {
        i = i + 1
      }
      if (i < n) {
        if (cs(i) != '.') {
          return None()
        }
        i = i + 1
        if (i >= n) {
          return None()
        }
      }
    }
    return if (segs.isEmpty) None() else Some(segs)
  }

  @pure def decode(source: SourceText, span: Span): String = {
    return decodeChars(ops.ISZOps(source.cis).slice(span.offset, span.end))
  }

  @strictpure def hexValue(c: C): Z =
    if ('0' <= c && c <= '9') c.toZ - '0'.toZ else if ('a' <= c && c <= 'f') c.toZ - 'a'.toZ + 10 else c.toZ - 'A'.toZ + 10

  /** The decoded text of a string token `cs` (§7.6, TOML 1.0.0): a basic string's escapes (`\b \t \n \f \r \" \\`,
    * `\uXXXX`, `\UXXXXXXXX`); in a multi-line basic string also a leading newline dropped and a line-ending backslash
    * with the whitespace after it; a literal string as written, a multi-line one less its leading newline. A bare
    * token is itself. An invalid escape (which the parser reports) is kept as written. */
  @pure def decodeChars(cs: ISZ[C]): String = {
    val n = cs.size
    if (n == 0 || (cs(0) != '"' && cs(0) != '\'')) {
      return conversions.String.fromCis(cs)
    }
    val q = cs(0)
    val ml = n >= 6 && cs(1) == q && cs(2) == q
    val open: Z = if (ml) 3 else 1
    var e: Z = n
    // (its closing delimiter, when there)
    if (n - open >= open && cs(n - 1) == q && (!ml || (cs(n - 2) == q && cs(n - 3) == q))) {
      e = n - open
    }
    var i = open
    if (ml && i < e && cs(i) == '\n') {
      i = i + 1
    } else if (ml && i + 1 < e && cs(i) == '\r' && cs(i + 1) == '\n') {
      i = i + 2
    }
    val out = Buffer.create[C]()
    while (i < e) {
      val c = cs(i)
      if (q == '"' && c == '\\' && i + 1 < e) {
        val x = cs(i + 1)
        if (ml && (x == ' ' || x == '\t' || x == '\n' || x == '\r')) {
          // (a line-ending backslash: it and the whitespace and newlines after it go)
          var j = i + 1
          while (j < e && (cs(j) == ' ' || cs(j) == '\t')) {
            j = j + 1
          }
          if (j < e && (cs(j) == '\n' || cs(j) == '\r')) {
            while (j < e && (cs(j) == ' ' || cs(j) == '\t' || cs(j) == '\n' || cs(j) == '\r')) {
              j = j + 1
            }
            i = j
          } else {
            out.append(c)
            i = i + 1
          }
        } else if (x == 'u' || x == 'U') {
          val len: Z = if (x == 'u') 4 else 8
          var v: Z = 0
          var ok = i + 1 + len < e
          var k = i + 2
          while (ok && k < i + 2 + len) {
            if (('0' <= cs(k) && cs(k) <= '9') || ('a' <= cs(k) && cs(k) <= 'f') || ('A' <= cs(k) && cs(k) <= 'F')) {
              v = v * 16 + hexValue(cs(k))
            } else {
              ok = F
            }
            k = k + 1
          }
          if (ok && v <= 0x10FFFF && !(0xD800 <= v && v <= 0xDFFF)) {
            out.append(conversions.U32.toC(conversions.Z.toU32(v)))
            i = i + 2 + len
          } else {
            out.append(c)
            i = i + 1
          }
        } else {
          val known = x == 'b' || x == 't' || x == 'n' || x == 'f' || x == 'r' || x == '"' || x == '\\'
          if (known) {
            out.append(if (x == 'b') '\b' else if (x == 't') '\t' else if (x == 'n') '\n' else if (x == 'f') '\f'
              else if (x == 'r') '\r' else x)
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
