// #Sireum
package org.sireum.hamr.codegen.common.parsers.xml

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, LineComment, ParserLimits, Region, RegionKind, SourceText,
  Span, StrTable}

/** The XML parser (§7.4): the document as a tree of elements, attributes, text, CDATA sections, comments, processing
  * instructions, the XML declaration, and DOCTYPE (opaque), over `XmlLexer`'s tokens. Schema-agnostic: no DTD, entity
  * declaration, or XInclude processing, no vocabulary; a schema, when one is provided, is a separate layer over the
  * index. Logical values: references to the five predefined entities and character references decoded, line ends
  * normalized to `\n` (in CDATA sections, comments, and PIs too), and in an attribute value each whitespace character
  * made a space; another entity reference is kept as written (an error unless the document has a DOCTYPE, whose
  * declarations are not read); a bare `&` in an attribute value is an error. The XML declaration's `version`,
  * `encoding`, and `standalone` are checked, and a PI target is a name, not `xml` in any case. Namespace prefixes
  * are resolved against the `xmlns` and `xmlns:p` declarations in scope (`xml` predefined); an unbound prefix, a
  * name that is no QName, a reserved prefix or namespace bound otherwise, an undeclared prefix (`xmlns:p=""`), and
  * two attributes with one expanded name are errors. Comments go to `CommentMeta` (markers, placeholders, edit-policy headers).
  *
  * Recovery envelope (§4). An end tag that does not match the open element closes up to the nearest open element of
  * its name (searched at most `limits.maxSearch` deep), each element it skips reported as not closed and uncertain; one
  * that matches none is reported and kept as an `Error` node with a recovered region. Elements open at the end of the
  * input close there, reported and uncertain; the children of every element closed as not closed are uncertain too
  * (they may be its parent's). A start tag missing its `>` ends at its last attribute (reported, the
  * element uncertain); an attribute without `=` or a value, a duplicate attribute, a second root element, text or
  * CDATA outside the root, and a misplaced declaration or DOCTYPE are reported and kept. Lexical damage (an
  * unterminated comment, CDATA section, PI, DOCTYPE, or quoted value) runs to the end of the input, as the lexer
  * reports. An element nested deeper than `limits.maxDataNesting` (10,000 by default) is reported and uncertain, its
  * content skipped through its matching end tag as one recovered region. Never halts: no recursion; linear in the
  * tokens (times `maxSearch` for a mismatched end tag). */
object XmlSyntax {

  val kind: String = "XmlParser"

  val xmlNamespace: String = "http://www.w3.org/XML/1998/namespace"

  val xmlnsNamespace: String = "http://www.w3.org/2000/xmlns/"

  def parse(source: SourceText, reporter: Reporter): XmlIndex = {
    return parseWith(source = source, limits = ParserLimits.default, reporter = reporter)
  }

  def parseWith(source: SourceText, limits: ParserLimits, reporter: Reporter): XmlIndex = {
    val toks = XmlLexer.lex(source, reporter)
    val p = XmlParser(source = source, ts = toks.tokens, limits = limits, errs = Buffer.create[(Span, String)](),
      nodes = Buffer.create[XmlNode](), attrs = Buffer.create[XmlAttribute](), regions = Buffer.create[Region](),
      comments = Buffer.create[LineComment](), scope = Buffer.create[(String, String)](), open = Buffer.create[Z](),
      openScope = Buffer.create[Z](), lastKid = Buffer.create[Z](), prevKid = Buffer.create[Z](), pos = 0, rootElement = -1,
      sawDoctype = F)
    p.document()
    var reported: Z = 0
    for (e <- p.errs.toIS if reported < limits.maxReported) {
      reporter.error(Some(source.pos(e._1)), kind, e._2)
      reported = reported + 1
    }
    val nodes = p.nodes.toIS
    val n = nodes.size
    val first = MSZ.create(n, -1)
    val next = MSZ.create(n, -1)
    val last = MSZ.create(n, -1)
    val roots = Buffer.create[Z]()
    for (nd <- nodes) {
      val q = nd.parent
      if (q < 0) {
        roots.append(nd.id)
      } else {
        if (first(q) < 0) {
          first(q) = nd.id
        } else {
          next(last(q)) = nd.id
        }
        last(q) = nd.id
      }
    }
    val meta = CommentMeta.scanWith(source = source, comments = p.comments.toIS, openerLength = 4, limits = limits,
      reporter = reporter)
    return XmlIndex(source = source, tokens = toks, nodes = nodes, attributes = p.attrs.toIS, firstChild = first.toIS,
      nextSibling = next.toIS, roots = roots.toIS, rootElement = p.rootElement, regions = p.regions.toIS,
      markers = meta.markers, placeholders = meta.placeholders, headers = meta.headers, lexErrors = toks.errorCount,
      parseErrors = p.errs.size)
  }

  /** `qName`'s prefix and local part (no `:`: an empty prefix) */
  @pure def splitName(qName: String): (String, String) = {
    val cs = conversions.String.toCis(qName)
    var i: Z = 0
    while (i < cs.size && cs(i) != ':') {
      i = i + 1
    }
    if (i >= cs.size) {
      return ("", qName)
    }
    return (conversions.String.fromCis(ops.ISZOps(cs).slice(0, i)), conversions.String.fromCis(ops.ISZOps(cs).slice(i + 1, cs.size)))
  }

  /** whether code point `v` is a character XML allows */
  @strictpure def isXmlChar(v: Z): B = v == 0x9 || v == 0xA || v == 0xD || (0x20 <= v && v <= 0xD7FF) ||
    (0xE000 <= v && v <= 0xFFFD) || (0x10000 <= v && v <= 0x10FFFF)

  @strictpure def hexValue(c: C): Z =
    if ('0' <= c && c <= '9') c.toZ - '0'.toZ else if ('a' <= c && c <= 'f') c.toZ - 'a'.toZ + 10 else c.toZ - 'A'.toZ + 10

  /** The text of `span` with its line ends (`\r\n`, `\r`) normalized to `\n`, nothing else interpreted (a CDATA
    * section's, a comment's, or a PI's logical value) */
  @pure def lineEnds(source: SourceText, span: Span): String = {
    val cs = source.cis
    val e = span.end
    val out = Buffer.create[C]()
    var i = span.offset
    while (i < e) {
      if (cs(i) == '\r') {
        out.append('\n')
        i = if (i + 1 < e && cs(i + 1) == '\n') i + 2 else i + 1
      } else {
        out.append(cs(i))
        i = i + 1
      }
    }
    return conversions.String.fromCis(out.toIS)
  }

  /** The logical value of `span` (§7.4): predefined entity and character references decoded, line ends (`\r\n`, `\r`)
    * normalized to `\n`, and in an attribute value (`attr`) each whitespace character made a space. Also how many
    * character references are not XML characters, how many other entity references there are (both kept as
    * written), and how many `&` start no reference (`name;`, `#digits;`, `#xhex;`; kept as written). A reference
    * of any length decodes (a character reference's value saturates past U+10FFFF). Linear: an `&` looks ahead only
    * over the name characters after it. */
  @pure def decode(source: SourceText, span: Span, attr: B): (String, Z, Z, Z) = {
    val cs = source.cis
    val e = span.end
    val out = Buffer.create[C]()
    var bad: Z = 0
    var unknown: Z = 0
    var malformed: Z = 0
    var i = span.offset

    def raw(b: Z, until: Z): Unit = {
      var k = b
      while (k < until) {
        out.append(cs(k))
        k = k + 1
      }
    }

    while (i < e) {
      val c = cs(i)
      if (c == '\r') {
        out.append(if (attr) ' ' else '\n')
        i = if (i + 1 < e && cs(i + 1) == '\n') i + 2 else i + 1
      } else if (attr && (c == '\n' || c == '\t')) {
        out.append(' ')
        i = i + 1
      } else if (c == '&') {
        var j = i + 1
        if (j < e && cs(j) == '#') {
          j = j + 1
        }
        while (j < e && XmlLexer.isNameChar(cs(j))) {
          j = j + 1
        }
        if (j >= e || cs(j) != ';' || j == i + 1 || (cs(i + 1) != '#' && !XmlLexer.isNameStart(cs(i + 1)))) {
          malformed = malformed + 1
          out.append('&')
          i = i + 1
        } else if (cs(i + 1) == '#') {
          val hex = i + 2 < j && cs(i + 2) == 'x'
          var k: Z = if (hex) i + 3 else i + 2
          var v: Z = 0
          var ok = k < j
          while (ok && k < j) {
            val d = cs(k)
            if (hex && XmlLexer.isHexDigit(d)) {
              v = v * 16 + hexValue(d)
            } else if (!hex && XmlLexer.isDigit(d)) {
              v = v * 10 + (d.toZ - '0'.toZ)
            } else {
              ok = F
            }
            if (v > 0x110000) {
              // (saturated: past every code point)
              v = 0x110000
            }
            k = k + 1
          }
          if (!ok) {
            malformed = malformed + 1
            raw(i, j + 1)
          } else if (isXmlChar(v)) {
            out.append(conversions.U32.toC(conversions.Z.toU32(v)))
          } else {
            bad = bad + 1
            raw(i, j + 1)
          }
          i = j + 1
        } else {
          val name = conversions.String.fromCis(ops.ISZOps(cs).slice(i + 1, j))
          if (name == "lt") {
            out.append('<')
          } else if (name == "gt") {
            out.append('>')
          } else if (name == "amp") {
            out.append('&')
          } else if (name == "apos") {
            out.append('\'')
          } else if (name == "quot") {
            out.append('"')
          } else {
            unknown = unknown + 1
            raw(i, j + 1)
          }
          i = j + 1
        }
      } else {
        out.append(c)
        i = i + 1
      }
    }
    return (conversions.String.fromCis(out.toIS), bad, unknown, malformed)
  }

  /** whether the XML declaration's value `vs` is valid for pseudo-attribute `k` (0 `version`: `1.` and digits; 1
    * `encoding`: a letter, then letters, digits, `.`, `_`, `-`; 2 `standalone`: `yes` or `no`) */
  @pure def declValueOk(k: Z, vs: ISZ[C]): B = {
    if (k == 0) {
      if (vs.size < 3 || vs(0) != '1' || vs(1) != '.') {
        return F
      }
      for (j <- 2 until vs.size) {
        if (!XmlLexer.isDigit(vs(j))) {
          return F
        }
      }
      return T
    }
    if (k == 1) {
      if (vs.isEmpty || !(('a' <= vs(0) && vs(0) <= 'z') || ('A' <= vs(0) && vs(0) <= 'Z'))) {
        return F
      }
      for (c <- vs) {
        if (!(('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || XmlLexer.isDigit(c) || c == '.' || c == '_' ||
          c == '-')) {
          return F
        }
      }
      return T
    }
    val v = conversions.String.fromCis(vs)
    return v == "yes" || v == "no"
  }

  /** whether `s` is a name (NameStartChar NameChar*) */
  @pure def isName(s: String): B = {
    val cs = conversions.String.toCis(s)
    if (cs.isEmpty || !XmlLexer.isNameStart(cs(0))) {
      return F
    }
    for (c <- cs) {
      if (!XmlLexer.isNameChar(c)) {
        return F
      }
    }
    return T
  }

  /** whether `qName` is a QName (Namespaces 1.0): at most one `:`, with a name on each side */
  @pure def isQName(qName: String): B = {
    val cs = conversions.String.toCis(qName)
    var colons: Z = 0
    for (c <- cs if c == ':') {
      colons = colons + 1
    }
    if (colons == 0) {
      return T
    }
    val (p, l) = splitName(qName)
    return colons == 1 && p != "" && l != "" && isName(p) && isName(l)
  }
}

/** The parser's state (`XmlSyntax.parseWith`): the tokens, the errors found (reported after the parse, at most
  * `limits.maxReported`), the nodes and attributes built so far, the open elements
  * (`open`, with the namespace scope's size at each, `openScope`), and the in-scope namespace declarations (`scope`,
  * prefix and URI, innermost last). */
@record class XmlParser(val source: SourceText,
                        val ts: ISZ[XmlToken],
                        val limits: ParserLimits,
                        val errs: Buffer[(Span, String)],
                        val nodes: Buffer[XmlNode],
                        val attrs: Buffer[XmlAttribute],
                        val regions: Buffer[Region],
                        val comments: Buffer[LineComment],
                        val scope: Buffer[(String, String)],
                        val open: Buffer[Z],
                        val openScope: Buffer[Z],
                        val lastKid: Buffer[Z],
                        val prevKid: Buffer[Z],
                        var pos: Z,
                        var rootElement: Z,
                        var sawDoctype: B) {

  def cur: XmlToken = {
    return ts(pos)
  }

  def advance(): Unit = {
    if (pos < ts.size - 1) {
      pos = pos + 1
    }
  }

  def err(span: Span, msg: String): Unit = {
    errs.append((span, msg))
  }

  def parent: Z = {
    return if (open.size == 0) -1 else open.data(open.size - 1)
  }

  def set(id: Z, nd: XmlNode): Unit = {
    nodes.data(id) = nd
  }

  /** a node that is not an element, at `span` */
  def leaf(kind: XmlNodeKind.Type, name: String, nameSpan: Span, span: Span, contentOpt: Option[Span],
           value: String): Z = {
    val id = nodes.size
    link(id, parent)
    nodes.append(XmlNode(id = id, kind = kind, parent = parent, name = name, prefix = "", local = name, namespace = "",
      nameSpan = nameSpan, span = span, startTagSpan = span, endTagSpanOpt = None(), contentSpanOpt = contentOpt,
      value = value, attributes = ISZ(), uncertain = F))
    return id
  }

  /** the namespace URI bound to `prefix` in scope (`""` for an unprefixed name with no default namespace); an unbound
    * prefix is reported at `at` */
  def resolve(prefix: String, at: Span, isAttr: B): String = {
    if (prefix == "xml") {
      return XmlSyntax.xmlNamespace
    }
    if (prefix == "xmlns") {
      return XmlSyntax.xmlnsNamespace
    }
    if (isAttr && prefix == "") {
      return ""
    }
    var k = scope.size - 1
    while (k >= 0) {
      if (scope.data(k)._1 == prefix) {
        return scope.data(k)._2
      }
      k = k - 1
    }
    if (prefix != "") {
      err(at, s"The namespace prefix '$prefix' is not declared")
    }
    return ""
  }

  def document(): Unit = {
    while (cur.kind != XmlTokenKind.Eof) {
      val k = cur.kind
      if (k == XmlTokenKind.TagOpen) {
        startTag()
      } else if (k == XmlTokenKind.EndTagOpen) {
        endTag()
      } else if (k == XmlTokenKind.Text || k == XmlTokenKind.EntityRef || k == XmlTokenKind.CharRef ||
        k == XmlTokenKind.Bad) {
        textRun()
      } else if (k == XmlTokenKind.Comment) {
        comment()
      } else if (k == XmlTokenKind.CData) {
        cdata()
      } else if (k == XmlTokenKind.PI || k == XmlTokenKind.XmlDecl) {
        pi(k == XmlTokenKind.XmlDecl)
      } else if (k == XmlTokenKind.Doctype) {
        doctype()
      } else {
        // (a tag's token outside a tag: the lexer emits none, but skip it if it does)
        err(cur.span, "Unexpected markup")
        advance()
      }
    }
    while (open.size > 0) {
      closeUnclosed(source.size, "at the end of the input")
    }
    if (rootElement < 0) {
      err(Span(0, 0), "No root element")
    }
  }

  /** records node `id` as the last child of `p` (-1: top level), for `closeUnclosed` */
  def link(id: Z, p: Z): Unit = {
    prevKid.append(if (p >= 0) lastKid.data(p) else -1)
    lastKid.append(-1)
    if (p >= 0) {
      lastKid.data(p) = id
    }
  }

  /** Closes the innermost open element at `at` (where what closes it begins), as not closed. Its children are marked
    * uncertain too: where its missing end tag was, hence which of them are its own and which its parent's, is not
    * known (each child once, so linear). */
  def closeUnclosed(at: Z, where: String): Unit = {
    val id = open.data(open.size - 1)
    var k = lastKid.data(id)
    while (k >= 0) {
      nodes.data(k) = nodes.data(k)(uncertain = T)
      k = prevKid.data(k)
    }
    val nd = nodes.data(id)
    err(nd.startTagSpan, s"'${nd.name}' is not closed ($where)")
    val sp = Span(nd.span.offset, at - nd.span.offset)
    set(id, nd(span = sp, contentSpanOpt = Some(Span(nd.startTagSpan.end, at - nd.startTagSpan.end)), uncertain = T))
    regions.append(Region(RegionKind.Uncertain, sp, s"'${nd.name}' not closed"))
    scope.len = openScope.data(openScope.size - 1)
    open.len = open.size - 1
    openScope.len = openScope.size - 1
  }

  def startTag(): Unit = {
    val lt = cur.span.offset
    advance()
    val nameTok = cur
    advance()
    val qName = source.text(nameTok.span)
    val (prefix, local) = XmlSyntax.splitName(qName)
    // (the attributes as read: name, its span, value span, raw span, logical value, uncertain)
    val raw = Buffer.create[(String, Span, Option[Span], Option[Span], String, B)]()
    var tagEnd = nameTok.span.end
    var empty = F
    var closedOk = T
    var done = F
    while (!done) {
      val k = cur.kind
      if (k == XmlTokenKind.Name) {
        val an = cur
        advance()
        tagEnd = an.span.end
        if (cur.kind == XmlTokenKind.Eq) {
          tagEnd = cur.span.end
          advance()
          if (cur.kind == XmlTokenKind.Value) {
            val v = cur.span
            val terminated = v.length >= 2 && source.cis(v.end - 1) == source.cis(v.offset)
            val inner = Span(v.offset + 1, if (terminated) v.length - 2 else v.length - 1)
            raw.append((source.text(an.span), an.span, Some(inner), Some(v), valueOf(inner), !terminated))
            tagEnd = v.end
            advance()
          } else if (cur.kind == XmlTokenKind.UnquotedValue) {
            val v = cur.span
            raw.append((source.text(an.span), an.span, Some(v), Some(v), valueOf(v), T))
            tagEnd = v.end
            advance()
          } else {
            err(an.span, s"Expected a value for the attribute '${source.text(an.span)}'")
            raw.append((source.text(an.span), an.span, None(), None(), "", T))
          }
        } else {
          err(an.span, s"The attribute '${source.text(an.span)}' has no value")
          raw.append((source.text(an.span), an.span, None(), None(), "", T))
        }
      } else if (k == XmlTokenKind.TagClose) {
        tagEnd = cur.span.end
        advance()
        done = T
      } else if (k == XmlTokenKind.EmptyTagClose) {
        tagEnd = cur.span.end
        advance()
        done = T
        empty = T
      } else if (k == XmlTokenKind.Bad) {
        // (reported by the lexer)
        tagEnd = cur.span.end
        advance()
      } else if (k == XmlTokenKind.Eq || k == XmlTokenKind.Value || k == XmlTokenKind.UnquotedValue) {
        err(cur.span, "Expected an attribute name")
        tagEnd = cur.span.end
        advance()
      } else {
        err(Span(lt, tagEnd - lt), s"Expected '>' closing the start tag of '$qName'")
        closedOk = F
        done = T
      }
    }
    val id = nodes.size
    // the namespace declarations of this element come into scope before its names are resolved
    val scopeBefore = scope.size
    for (a <- raw.toIS) {
      if (a._1 == "xmlns") {
        if (a._5 == XmlSyntax.xmlNamespace || a._5 == XmlSyntax.xmlnsNamespace) {
          err(a._2, s"The default namespace cannot be '${a._5}'")
        }
        scope.append(("", a._5))
      } else if (ops.StringOps(a._1).startsWith("xmlns:")) {
        val p = XmlSyntax.splitName(a._1)._2
        if (p == "xmlns") {
          err(a._2, "The prefix 'xmlns' cannot be declared")
        } else if (p == "xml" && a._5 != XmlSyntax.xmlNamespace) {
          err(a._2, s"The prefix 'xml' can only be bound to '${XmlSyntax.xmlNamespace}'")
        } else if (p != "xml" && (a._5 == XmlSyntax.xmlNamespace || a._5 == XmlSyntax.xmlnsNamespace)) {
          err(a._2, s"The namespace '${a._5}' cannot be bound to the prefix '$p'")
        } else if (a._5 == "" && a._3.nonEmpty) {
          err(a._2, s"The prefix '$p' cannot be undeclared (an empty namespace name, Namespaces 1.0)")
        }
        scope.append((p, a._5))
      }
    }
    if (!XmlSyntax.isQName(qName)) {
      err(nameTok.span, s"'$qName' is not a qualified name (one ':' at most, with a name on each side)")
    } else if (prefix == "xmlns") {
      err(nameTok.span, s"An element cannot have the prefix 'xmlns' ('$qName')")
    }
    val ids = Buffer.create[Z]()
    val seen = StrTable.create[B](F)
    val seenExpanded = StrTable.create[B](F)
    for (a <- raw.toIS) {
      val dupName = seen.contains(a._1)
      if (dupName) {
        err(a._2, s"Duplicate attribute '${a._1}'")
      }
      seen.put(a._1, T)
      val (ap, al) = XmlSyntax.splitName(a._1)
      if (!XmlSyntax.isQName(a._1)) {
        err(a._2, s"'${a._1}' is not a qualified name (one ':' at most, with a name on each side)")
      }
      val ns: String = if (a._1 == "xmlns" || ap == "xmlns") XmlSyntax.xmlnsNamespace else resolve(ap, a._2, T)
      if (ap != "" && ns != "") {
        // (two attributes with one expanded name, such as `a:x` and `b:x` with `a` and `b` bound to one namespace)
        // (a newline cannot be in a namespace name: attribute values normalize it to a space)
        val expanded = st"$ns\n$al".render
        if (seenExpanded.contains(expanded) && !dupName) {
          err(a._2, s"Duplicate attribute '${a._1}' (its namespace and local name repeat another's)")
        }
        seenExpanded.put(expanded, T)
      }
      val aid = attrs.size
      attrs.append(XmlAttribute(id = aid, element = id, name = a._1, prefix = ap, local = al, namespace = ns,
        nameSpan = a._2, valueSpanOpt = a._3, rawSpanOpt = a._4, value = a._5, uncertain = a._6))
      ids.append(aid)
    }
    val ns = resolve(prefix, nameTok.span, F)
    if (open.size == 0) {
      if (rootElement >= 0) {
        err(nameTok.span, s"A second root element '$qName'")
      } else {
        rootElement = id
      }
    }
    val tag = Span(lt, tagEnd - lt)
    link(id, parent)
    nodes.append(XmlNode(id = id, kind = XmlNodeKind.Element, parent = parent, name = qName, prefix = prefix,
      local = local, namespace = ns, nameSpan = nameTok.span, span = tag, startTagSpan = tag, endTagSpanOpt = None(),
      contentSpanOpt = None(), value = "", attributes = ids.toIS, uncertain = !closedOk))
    if (empty) {
      scope.len = scopeBefore
    } else if (open.size >= limits.maxDataNesting) {
      scope.len = scopeBefore
      tooDeep(id)
    } else {
      open.append(id)
      openScope.append(scopeBefore)
    }
  }

  /** Element `id` opens deeper than `limits.maxDataNesting`: it is reported and uncertain, and its content is skipped
    * as one recovered region, matching tags as the parser does (Codex p6c #1): a start tag counts when its name is read
    * (one missing its `>` included) and an empty-element tag closes it; an end tag closes up to the nearest open element
    * of its name inside the skipped region (searched at most `maxSearch` deep), and one matching none there but an
    * element open outside it ends the skip before it (left to the parser, which closes the skipped element as not
    * closed); one matching nothing is skipped. The skipped element's names are kept on an explicit stack: linear. */
  def tooDeep(id: Z): Unit = {
    val b = cur.span.offset
    var e = b
    val names = Buffer.create[String]()
    names.append(nodes.data(id).name)
    var inStart = F
    var stop = F
    while (names.size > 0 && !stop && cur.kind != XmlTokenKind.Eof) {
      val k = cur.kind
      if (k == XmlTokenKind.TagOpen) {
        inStart = T
        e = cur.span.end
        advance()
        if (cur.kind == XmlTokenKind.Name) {
          names.append(source.text(cur.span))
          e = cur.span.end
          advance()
        } else {
          inStart = F
        }
      } else if (k == XmlTokenKind.EmptyTagClose && inStart) {
        names.len = names.size - 1
        inStart = F
        e = cur.span.end
        advance()
      } else if (k == XmlTokenKind.TagClose && inStart) {
        inStart = F
        e = cur.span.end
        advance()
      } else if (k == XmlTokenKind.EndTagOpen) {
        inStart = F
        val nameOpt: Option[String] =
          if (pos + 1 < ts.size && ts(pos + 1).kind == XmlTokenKind.Name) Some(source.text(ts(pos + 1).span)) else None()
        val floor: Z = if (names.size > limits.maxSearch) names.size - limits.maxSearch else 0
        var j = names.size - 1
        while (j >= floor && Some(names.data(j)) != nameOpt) {
          j = j - 1
        }
        var outside = F
        if (j < floor) {
          // (an element open outside, searched at most `maxSearch` deep, as the parser searches)
          val ofloor: Z = if (open.size > limits.maxSearch) open.size - limits.maxSearch else 0
          var o = open.size - 1
          while (o >= ofloor && !outside) {
            if (Some(nodes.data(open.data(o)).name) == nameOpt) {
              outside = T
            }
            o = o - 1
          }
        }
        if (j < floor && outside) {
          // (it closes an element open outside the skipped region: the parser closes this one as not closed)
          stop = T
        } else {
          // (the end tag, through its `>`)
          e = cur.span.end
          advance()
          while (cur.kind == XmlTokenKind.Name || cur.kind == XmlTokenKind.Bad) {
            e = cur.span.end
            advance()
          }
          if (cur.kind == XmlTokenKind.TagClose) {
            e = cur.span.end
            advance()
          }
          if (j >= floor) {
            names.len = j
          }
        }
      } else {
        e = cur.span.end
        advance()
      }
    }
    val nd = nodes.data(id)
    err(nd.startTagSpan, s"'${nd.name}' is nested too deep (more than ${limits.maxDataNesting} elements open); its content is skipped")
    regions.append(Region(RegionKind.Recovered, Span(b, e - b), "nested too deep"))
    set(id, nd(span = Span(nd.span.offset, e - nd.span.offset), contentSpanOpt = Some(Span(b, e - b)), uncertain = T))
  }

  /** the logical value of an attribute value at `span`, its bad references reported */
  def valueOf(span: Span): String = {
    val (v, bad, unknown, malformed) = XmlSyntax.decode(source, span, T)
    reportRefs(span, bad, unknown)
    if (malformed > 0) {
      err(span, "A bare '&' in an attribute value (write '&amp;')")
    }
    return v
  }

  def reportRefs(span: Span, bad: Z, unknown: Z): Unit = {
    if (bad > 0) {
      err(span, "A character reference to a character XML does not allow")
    }
    if (unknown > 0 && !sawDoctype) {
      err(span, "A reference to an undeclared entity (only lt, gt, amp, apos, and quot are predefined)")
    }
  }

  def endTag(): Unit = {
    val b = cur.span.offset
    var e = cur.span.end
    advance()
    var name: String = ""
    if (cur.kind == XmlTokenKind.Name) {
      name = source.text(cur.span)
      e = cur.span.end
      advance()
    }
    var junk = F
    while (cur.kind == XmlTokenKind.Name || cur.kind == XmlTokenKind.Eq || cur.kind == XmlTokenKind.Value ||
      cur.kind == XmlTokenKind.UnquotedValue || cur.kind == XmlTokenKind.Bad || cur.kind == XmlTokenKind.EmptyTagClose) {
      junk = T
      e = cur.span.end
      advance()
    }
    if (junk) {
      err(Span(b, e - b), s"Unexpected content in the end tag of '$name'")
    }
    if (cur.kind == XmlTokenKind.TagClose) {
      e = cur.span.end
      advance()
    } else {
      err(Span(b, e - b), s"Expected '>' closing the end tag of '$name'")
    }
    val endSpan = Span(b, e - b)
    val floor: Z = if (open.size > limits.maxSearch) open.size - limits.maxSearch else 0
    var k = open.size - 1
    while (k >= floor && nodes.data(open.data(k)).name != name) {
      k = k - 1
    }
    if (name != "" && k >= floor) {
      while (open.size - 1 > k) {
        closeUnclosed(b, s"by '</$name>'")
      }
      val id = open.data(k)
      val nd = nodes.data(id)
      set(id, nd(span = Span(nd.span.offset, e - nd.span.offset), endTagSpanOpt = Some(endSpan),
        contentSpanOpt = Some(Span(nd.startTagSpan.end, b - nd.startTagSpan.end))))
      scope.len = openScope.data(k)
      open.len = k
      openScope.len = k
    } else {
      err(endSpan, if (name == "") "An end tag without a name" else s"The end tag '</$name>' closes no open element")
      regions.append(Region(RegionKind.Recovered, endSpan, s"end tag '</$name>' matches no open element"))
      leaf(XmlNodeKind.Error, name, endSpan, endSpan, None(), "")
    }
  }

  def textRun(): Unit = {
    val b = cur.span.offset
    var e = b
    while (cur.kind == XmlTokenKind.Text || cur.kind == XmlTokenKind.EntityRef || cur.kind == XmlTokenKind.CharRef ||
      cur.kind == XmlTokenKind.Bad) {
      e = cur.span.end
      advance()
    }
    val sp = Span(b, e - b)
    // (a malformed reference in text is a `Bad` token, which the lexer reported)
    val (v, bad, unknown, _) = XmlSyntax.decode(source, sp, F)
    reportRefs(sp, bad, unknown)
    if (open.size == 0 && ops.StringOps(v).trim != "") {
      err(sp, "Text outside the root element")
    }
    leaf(XmlNodeKind.Text, "", sp, sp, None(), v)
  }

  def comment(): Unit = {
    val sp = cur.span
    advance()
    val terminated = sp.length >= 7 && source.startsWith(sp.end - 3, XmlLexer.commentClose)
    val body = Span(sp.offset + 4, if (terminated) sp.length - 7 else sp.length - 4)
    val text = source.text(body)
    comments.append(LineComment(sp, text))
    leaf(XmlNodeKind.Comment, "", sp, sp, Some(body), XmlSyntax.lineEnds(source, body))
  }

  def cdata(): Unit = {
    val sp = cur.span
    advance()
    val terminated = sp.length >= 12 && source.startsWith(sp.end - 3, XmlLexer.cdataClose)
    val body = Span(sp.offset + 9, if (terminated) sp.length - 12 else sp.length - 9)
    if (open.size == 0) {
      err(sp, "A CDATA section outside the root element")
    }
    leaf(XmlNodeKind.CData, "", sp, sp, Some(body), XmlSyntax.lineEnds(source, body))
  }

  def pi(isDecl: B): Unit = {
    val sp = cur.span
    advance()
    val cs = source.cis
    var t = sp.offset + 2
    while (t < sp.end && XmlLexer.isNameChar(cs(t))) {
      t = t + 1
    }
    val target = Span(sp.offset + 2, t - sp.offset - 2)
    var d = t
    while (d < sp.end && XmlLexer.isSpace(cs(d))) {
      d = d + 1
    }
    val terminated = sp.length >= 4 && source.startsWith(sp.end - 2, XmlLexer.piClose)
    val dataEnd: Z = if (terminated) sp.end - 2 else sp.end
    val data = Span(d, if (dataEnd > d) dataEnd - d else 0)
    if (isDecl) {
      val bom: Z = if (source.size > 0 && cs(0) == '﻿') 1 else 0
      if (sp.offset != bom || nodes.size != 0) {
        err(sp, "The XML declaration must be at the very start of the document")
      }
      checkDecl(sp, data)
    }
    val tname = source.text(target)
    if (target.length == 0 || !XmlLexer.isNameStart(cs(target.offset))) {
      err(sp, "A processing instruction without a target")
    } else if (!isDecl && ops.StringOps(tname).toLower == "xml") {
      err(target, s"The processing instruction target '$tname' is reserved")
    } else if (ops.StringOps(tname).contains(":")) {
      err(target, s"A processing instruction target with ':' ('$tname')")
    } else if (t < dataEnd && !XmlLexer.isSpace(cs(t))) {
      err(Span(t, 1), "Expected a space after the processing instruction's target")
    }
    leaf(if (isDecl) XmlNodeKind.XmlDecl else XmlNodeKind.PI, tname, target, sp, Some(data),
      XmlSyntax.lineEnds(source, data))
  }

  /** The XML declaration's pseudo-attributes at `data` checked: `version="1.x"` first, then optional
    * `encoding="EncName"` and `standalone="yes"|"no"`, in that order, each after whitespace, in either quote. The
    * first problem is reported. */
  def checkDecl(sp: Span, data: Span): Unit = {
    val cs = source.cis
    val e = data.end
    var i = data.offset
    val names = ISZ[String]("version", "encoding", "standalone")
    var next: Z = 0
    var first = T
    while (i < e) {
      if (!first) {
        if (!XmlLexer.isSpace(cs(i))) {
          err(Span(i, 1), "Expected a space between the XML declaration's attributes")
          return
        }
        while (i < e && XmlLexer.isSpace(cs(i))) {
          i = i + 1
        }
      }
      if (i < e) {
        first = F
        val nb = i
        while (i < e && XmlLexer.isNameChar(cs(i))) {
          i = i + 1
        }
        val name = source.text(Span(nb, i - nb))
        var k = next
        while (k < names.size && names(k) != name) {
          k = k + 1
        }
        if (k >= names.size) {
          err(Span(nb, if (i > nb) i - nb else 1),
            if (ops.ISZOps(names).contains(name)) s"'$name' is out of order in the XML declaration"
            else s"Unexpected '$name' in the XML declaration (version, encoding, standalone)")
          return
        }
        if (next == 0 && k != 0) {
          err(Span(nb, i - nb), "The XML declaration must start with 'version'")
          return
        }
        next = k + 1
        while (i < e && XmlLexer.isSpace(cs(i))) {
          i = i + 1
        }
        if (i >= e || cs(i) != '=') {
          err(Span(nb, i - nb), s"Expected '=' after '$name' in the XML declaration")
          return
        }
        i = i + 1
        while (i < e && XmlLexer.isSpace(cs(i))) {
          i = i + 1
        }
        if (i >= e || (cs(i) != '"' && cs(i) != '\'')) {
          err(Span(nb, i - nb), s"Expected a quoted value for '$name' in the XML declaration")
          return
        }
        val q = cs(i)
        val vb = i + 1
        i = vb
        while (i < e && cs(i) != q) {
          i = i + 1
        }
        if (i >= e) {
          err(Span(nb, i - nb), s"Unterminated value of '$name' in the XML declaration")
          return
        }
        val ve = i
        i = i + 1
        if (!XmlSyntax.declValueOk(k, ops.ISZOps(cs).slice(vb, ve))) {
          val v = source.text(Span(vb, ve - vb))
          err(Span(vb, ve - vb), s"Invalid $name '$v' in the XML declaration")
          return
        }
      }
    }
    if (next == 0) {
      err(sp, "The XML declaration needs a version")
    }
  }

  def doctype(): Unit = {
    val sp = cur.span
    advance()
    if (rootElement >= 0 || open.size > 0 || sawDoctype) {
      err(sp, "A DOCTYPE must come once, before the root element")
    }
    sawDoctype = T
    leaf(XmlNodeKind.Doctype, "", sp, sp, None(), source.text(sp))
  }
}
