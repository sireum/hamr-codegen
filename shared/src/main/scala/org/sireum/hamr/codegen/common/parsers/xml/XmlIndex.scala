// #Sireum
package org.sireum.hamr.codegen.common.parsers.xml

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span, StrIndex}

@enum object XmlNodeKind {
  "Element"
  /** character data (references decoded in `value`) */
  "Text"
  "CData"
  "Comment"
  /** a processing instruction (`name` is its target) */
  "PI"
  "XmlDecl"
  "Doctype"
  /** an end tag that closes nothing open (kept, recovered) */
  "Error"
}

/** One node of an XML document, in document order (`id` is its index). `parent` is the element it is in, -1 at the
  * top. For an element: `name` is its qualified name as written (`xi:include`), `prefix` and `local` its parts,
  * `namespace` the URI its prefix (or the default namespace) is bound to in scope, empty if none; `nameSpan` the name
  * in its start tag; `span` the whole element, from the `<` of its start tag through the `>` of its end tag (or of its
  * empty-element tag); `startTagSpan` and `endTagSpanOpt` the tags; `contentSpanOpt` what lies between them (none for
  * an empty-element tag); `attributes` its attributes in order. For a PI, `name` is its target. For the other kinds,
  * `nameSpan` and `startTagSpan` are `span`; `contentSpanOpt` is a comment's, CDATA section's, or PI's body; `value` is
  * a text's or CDATA section's logical value (references decoded, line ends normalized), a comment's body, or a PI's
  * data. `uncertain` marks an element recovery closed (a missing end tag or `>`). */
@datatype class XmlNode(val id: Z,
                        val kind: XmlNodeKind.Type,
                        val parent: Z,
                        val name: String,
                        val prefix: String,
                        val local: String,
                        val namespace: String,
                        val nameSpan: Span,
                        val span: Span,
                        val startTagSpan: Span,
                        val endTagSpanOpt: Option[Span],
                        val contentSpanOpt: Option[Span],
                        val value: String,
                        val attributes: ISZ[Z],
                        val uncertain: B) {

  @strictpure def isElement: B = kind == XmlNodeKind.Element
}

/** An attribute of element `element` (`id` is its index): its name as written, prefix, local part, and namespace (an
  * unprefixed attribute is in no namespace); `nameSpan`; `valueSpanOpt` the value inside its quotes (the whole
  * unquoted value; none if the attribute has no value); `rawSpanOpt` with its quotes; `value` its logical value
  * (references decoded, whitespace normalized to spaces). `uncertain` marks one recovery touched (no value, no quotes,
  * an unterminated value). Duplicates are kept, in order. */
@datatype class XmlAttribute(val id: Z,
                             val element: Z,
                             val name: String,
                             val prefix: String,
                             val local: String,
                             val namespace: String,
                             val nameSpan: Span,
                             val valueSpanOpt: Option[Span],
                             val rawSpanOpt: Option[Span],
                             val value: String,
                             val uncertain: B)

/** A marker region (§7.4 `markerRegion`): the marker, the innermost element holding it (-1 at the top), and that
  * element's child elements inside the region, in order. */
@datatype class XmlMarkerRegion(val marker: Marker, val enclosing: Z, val elements: ISZ[Z])

/** The index of one XML document (§7.4): its nodes in document order, with the tree as `firstChild`/`nextSibling`
  * links (-1: none), its attributes, its top-level nodes (`roots`; `rootElement` the first top-level element, -1 if
  * none), the regions recovery skipped or left uncertain, and the comment-borne markers, placeholders, and edit-policy
  * headers. Schema-agnostic: names and values as written, nothing about any vocabulary. Lookups return candidates in
  * document order (duplicates included, §4). */
@datatype class XmlIndex(val source: SourceText,
                         val tokens: XmlTokens,
                         val nodes: ISZ[XmlNode],
                         val attributes: ISZ[XmlAttribute],
                         val firstChild: ISZ[Z],
                         val nextSibling: ISZ[Z],
                         val roots: ISZ[Z],
                         val rootElement: Z,
                         val regions: ISZ[Region],
                         val markers: ISZ[Marker],
                         val placeholders: ISZ[Placeholder],
                         val headers: ISZ[EditPolicyHeader],
                         val lexErrors: Z,
                         val parseErrors: Z) {

  @strictpure def errorCount: Z = lexErrors + parseErrors

  /** the children of node `id` (-1: the top-level nodes), in order */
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

  /** the child elements of element `id` (-1: the top-level ones) named `name` as written (`*`: any) */
  @pure def childElements(id: Z, name: String): ISZ[XmlNode] = {
    if (name != "*") {
      // (a named step through the index by parent and name: the path query's steps do not scan siblings)
      return for (c <- byChild.lookup(st"$id:$name".render)) yield nodes(c)
    }
    val r = Buffer.create[XmlNode]()
    for (c <- children(id)) {
      val nd = nodes(c)
      if (nd.isElement) {
        r.append(nd)
      }
    }
    return r.toIS
  }

  /** the elements by parent and name as written (`<parent id>:<name>`, -1 at the top level; built once) */
  @memoize def byChild: StrIndex = {
    return StrIndex.build(for (nd <- nodes) yield if (nd.isElement) Some(st"${nd.parent}:${nd.name}".render) else None[String]())
  }

  /** the elements by name as written (built once, for repeated lookups) */
  @memoize def byName: StrIndex = {
    return StrIndex.build(for (nd <- nodes) yield if (nd.isElement) Some(nd.name) else None[String]())
  }

  /** the elements by expanded name: namespace, a newline (which no namespace name holds), and local name */
  @memoize def byExpandedName: StrIndex = {
    return StrIndex.build(for (nd <- nodes) yield if (nd.isElement) Some(st"${nd.namespace}\n${nd.local}".render) else None[String]())
  }

  /** the elements named `name` as written, anywhere, in document order */
  @pure def elements(name: String): ISZ[XmlNode] = {
    return for (id <- byName.lookup(name)) yield nodes(id)
  }

  /** the elements in namespace `namespace` (empty: none) with local name `local`, anywhere, in document order */
  @pure def elementsNs(namespace: String, local: String): ISZ[XmlNode] = {
    val r = Buffer.create[XmlNode]()
    for (id <- byExpandedName.lookup(st"$namespace\n$local".render)) {
      r.append(nodes(id))
    }
    return r.toIS
  }

  /** the attributes of element `id` named `name` as written */
  @pure def attribute(id: Z, name: String): ISZ[XmlAttribute] = {
    val r = Buffer.create[XmlAttribute]()
    for (a <- nodes(id).attributes if attributes(a).name == name) {
      r.append(attributes(a))
    }
    return r.toIS
  }

  /** the logical value of element `id`'s one attribute `name`, none if it has none or several */
  @pure def attributeValue(id: Z, name: String): Option[String] = {
    val as = attribute(id, name)
    return if (as.size == 1) Some(as(0).value) else None()
  }

  /** the logical text of element `id`: its text and CDATA children's values, concatenated */
  @pure def textOf(id: Z): String = {
    val r = Buffer.create[String]()
    for (c <- children(id) if nodes(c).kind == XmlNodeKind.Text || nodes(c).kind == XmlNodeKind.CData) {
      r.append(nodes(c).value)
    }
    return st"${(r.toIS, "")}".render
  }

  /** the innermost element whose span holds `offset` */
  @pure def elementAt(offset: Z): Option[XmlNode] = {
    var best: Z = -1
    var cur: Z = -1
    var more = T
    while (more) {
      more = F
      for (c <- children(cur) if nodes(c).isElement && nodes(c).span.contains(offset)) {
        best = c
        cur = c
        more = T
      }
    }
    return if (best < 0) None() else Some(nodes(best))
  }

  /** The elements a path query selects (§7.4), candidates in document order. A query is steps separated by `/`: a
    * name as written or `*`, each with optional predicates `[@attr='value']` (or `"value"`); the first step matches a
    * top-level element. It does not follow `xi:include`. A query it cannot read selects nothing. */
  @pure def path(query: String): ISZ[XmlNode] = {
    XmlIndex.parseQuery(query) match {
      case Some(steps) =>
        var cur = ISZ[Z](-1)
        for (step <- steps) {
          val next = Buffer.create[Z]()
          for (p <- cur; nd <- childElements(p, step._1)) {
            var ok = T
            for (pr <- step._2) {
              if (attributeValue(nd.id, pr._1) != Some(pr._2)) {
                ok = F
              }
            }
            if (ok) {
              next.append(nd.id)
            }
          }
          cur = next.toIS
        }
        return for (c <- cur) yield nodes(c)
      case _ => return ISZ()
    }
  }

  /** The regions of the markers with id `id` (§7.4 `markerRegion`): for each, the innermost element holding its begin
    * comment and that element's child elements between its begin and end comments (to the element's end if the
    * marker is not closed). */
  @pure def markerRegion(id: String): ISZ[XmlMarkerRegion] = {
    val r = Buffer.create[XmlMarkerRegion]()
    for (m <- markers if m.id == id) {
      val enclosing: Z = elementAt(m.beginSpan.offset) match {
        case Some(e) => e.id
        case _ => -1
      }
      val until: Z = m.endSpanOpt match {
        case Some(e) => e.offset
        case _ => if (enclosing < 0) source.size else nodes(enclosing).span.end
      }
      val els = Buffer.create[Z]()
      for (c <- children(enclosing) if nodes(c).isElement && nodes(c).span.offset >= m.beginSpan.end &&
        nodes(c).span.end <= until) {
        els.append(c)
      }
      r.append(XmlMarkerRegion(marker = m, enclosing = enclosing, elements = els.toIS))
    }
    return r.toIS
  }
}

object XmlIndex {

  /** a path query's steps: each a name (or `*`) and its `[@attr='value']` predicates; none if it cannot be read */
  @pure def parseQuery(query: String): Option[ISZ[(String, ISZ[(String, String)])]] = {
    val cs = conversions.String.toCis(query)
    val n = cs.size
    var i: Z = 0
    if (i < n && cs(i) == '/') {
      i = i + 1
    }
    var steps = ISZ[(String, ISZ[(String, String)])]()
    while (i < n) {
      val b = i
      while (i < n && cs(i) != '/' && cs(i) != '[') {
        i = i + 1
      }
      if (i == b) {
        return None()
      }
      val name = conversions.String.fromCis(ops.ISZOps(cs).slice(b, i))
      var preds = ISZ[(String, String)]()
      while (i < n && cs(i) == '[') {
        if (i + 1 >= n || cs(i + 1) != '@') {
          return None()
        }
        val ab = i + 2
        var j = ab
        while (j < n && cs(j) != '=') {
          j = j + 1
        }
        if (j + 1 >= n || (cs(j + 1) != '\'' && cs(j + 1) != '"')) {
          return None()
        }
        val q = cs(j + 1)
        var k = j + 2
        while (k < n && cs(k) != q) {
          k = k + 1
        }
        if (k + 1 >= n || cs(k + 1) != ']') {
          return None()
        }
        preds = preds :+ ((conversions.String.fromCis(ops.ISZOps(cs).slice(ab, j)),
          conversions.String.fromCis(ops.ISZOps(cs).slice(j + 2, k))))
        i = k + 2
      }
      steps = steps :+ ((name, preds))
      if (i < n) {
        if (cs(i) != '/') {
          return None()
        }
        i = i + 1
        if (i >= n) {
          return None()
        }
      }
    }
    return if (steps.isEmpty) None() else Some(steps)
  }
}
