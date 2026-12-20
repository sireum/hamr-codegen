// #Sireum
package org.sireum.hamr.codegen.common.parsers.aadl

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span}
import org.sireum.hamr.codegen.common.parsers.gumbo.{GumboAnnex, GumboDialect, GumboSyntax}
import org.sireum.message.Reporter

/** The AADL declarations parser (`RobustParsers-requirements.md` §7.1): packages (`public`/`private` sections, `with`,
  * `renames`, annex libraries, package properties), property sets (property types, definitions, constants), and
  * classifiers of every category (types and implementations, `extends` with prototype bindings, feature group types
  * with `inverse of`) with their sections: prototypes, features, subcomponents (arrays), internal and processor
  * features, calls, connections, flows (specifications, implementations, end-to-end flows), modes and mode
  * transitions, property associations (values kept as opaque spans; the `{ … }` lists of a feature, subcomponent, or
  * connection owned by it), and annex subclauses (bodies opaque, the GUMBO ones read by the GUMBO parser).
  *
  * Recovery envelope (§4). A damaged item is skipped to its `;` (at its own bracket depth), or up to the next section
  * keyword or the classifier's `end`, and kept as an `Error` symbol with a recovered region; the section goes on with
  * its next item. A classifier missing its `end` closes where the next classifier, package, or property set starts
  * (reported; what it holds is uncertain). Lexical damage (an unterminated string or annex body) runs to the end of the
  * file, as the lexer reports. Never halts: no recursion but one level for call sequences; linear in the tokens. */
object AadlSyntax {

  val kind: String = "AadlParser"

  def parse(source: SourceText, reporter: Reporter): AadlIndex = {
    val lr = Reporter.create
    val toks = AadlLexer.lex(source, lr)
    reporter.reports(lr.messages)
    val p = AadlParser(cis = source.cis, ts = toks.tokens, limits = ParserLimits.default, pos = 0, lastEnd = 0,
      syms = Buffer.create[AadlSymbol](), errs = Buffer.create[(Span, String)](), warns = Buffer.create[(Span, String)](),
      regions = Buffer.create[Region]())
    p.compilationUnit()
    val max = ParserLimits.default.maxReported
    var k: Z = 0
    while (k < p.errs.size && k < max) {
      reporter.error(Some(source.pos(p.errs.data(k)._1)), kind, p.errs.data(k)._2)
      k = k + 1
    }
    if (p.errs.size > max) {
      reporter.error(None(), kind, s"More than $max parse errors; the rest are only counted")
    }
    for (w <- p.warns.toIS) {
      reporter.warn(Some(source.pos(w._1)), kind, w._2)
    }
    val meta = AadlMeta.scan(toks, Reporter.create)
    // the GUMBO annexes (the name in any case), read by the GUMBO parser in the AADL dialect
    val gumbo = Buffer.create[(Z, GumboAnnex)]()
    var gumboErrors: Z = 0
    for (s <- p.syms.toIS if s.isAnnex && s.lower == "gumbo" && s.valueSpanOpt.nonEmpty) {
      val g = GumboSyntax.parse(source, s.valueSpanOpt.get, GumboDialect.Aadl, s.kind == AadlSymbolKind.AnnexLibrary, reporter)
      gumbo.append((s.id, g))
      gumboErrors = gumboErrors + g.lexErrors + g.parseErrors
    }
    return AadlIndex(source = source, tokens = toks, symbols = p.syms.toIS, regions = p.regions.toIS,
      markers = meta.markers, placeholders = meta.placeholders, headers = meta.headers, gumbo = gumbo.toIS,
      lexErrors = toks.errorCount, parseErrors = p.errs.size, gumboErrors = gumboErrors)
  }

  @strictpure def isSingleCategory(w: String): B =
    w == "abstract" || w == "bus" || w == "data" || w == "device" || w == "memory" || w == "process" ||
      w == "processor" || w == "system" || w == "subprogram" || w == "thread" || w == "virtual"

  /** the words that may make up a feature's direction and kind, or a connection's kind */
  @strictpure def isFeatureWord(w: String): B =
    w == "in" || w == "out" || w == "data" || w == "event" || w == "port" || w == "feature" || w == "group" ||
      w == "parameter" || w == "provides" || w == "requires" || w == "access" || w == "bus" || w == "subprogram" ||
      w == "virtual" || w == "prototype" || w == "inverse" || w == "of" || w == "abstract"
}

@record class AadlParser(val cis: ISZ[C],
                         val ts: ISZ[AadlToken],
                         val limits: ParserLimits,
                         var pos: Z,
                         var lastEnd: Z,
                         val syms: Buffer[AadlSymbol],
                         val errs: Buffer[(Span, String)],
                         val warns: Buffer[(Span, String)],
                         val regions: Buffer[Region]) {

  // ------------------------------------------------------------------------------------------------ cursor

  def cur(): AadlToken = {
    return ts(pos)
  }

  def la(k: Z): AadlToken = {
    val i = pos + k
    return if (i < ts.size) ts(i) else ts(ts.size - 1)
  }

  def atEnd(): B = {
    return ts(pos).kind == AadlTokenKind.Eof
  }

  def advance(): Unit = {
    if (!atEnd()) {
      lastEnd = ts(pos).span.end
      pos = pos + 1
    }
  }

  def isW(w: String): B = {
    return cur().isWord(w)
  }

  def laW(k: Z, w: String): B = {
    return la(k).isWord(w)
  }

  def isP(p: String): B = {
    return cur().isPunct(p)
  }

  def spanFrom(k: Z): Span = {
    val b = ts(k).span.offset
    return Span(b, if (lastEnd > b) lastEnd - b else 0)
  }

  /** the source text of tokens `from until to` as written */
  def textOf(from: Z, to: Z): String = {
    if (to <= from) {
      return ""
    }
    return conversions.String.fromCis(ops.ISZOps(cis).slice(ts(from).span.offset, ts(to - 1).span.end))
  }

  def err(span: Span, msg: String): Unit = {
    errs.append((span, msg))
  }

  def errHere(msg: String): Unit = {
    err(cur().span, msg)
  }

  def expectP(p: String): B = {
    if (isP(p)) {
      advance()
      return T
    }
    errHere(s"Expected '$p'")
    return F
  }

  // ------------------------------------------------------------------------------------------------ symbols

  def add(kind: AadlSymbolKind.Type, name: String, nameSpan: Span, span: Span, owner: Z, section: String): Z = {
    val id = syms.size
    syms.append(AadlSymbol(id = id, kind = kind, name = name, lower = AadlLexer.lowerAscii(name), nameSpan = nameSpan,
      span = span, headerSpan = span, owner = owner, section = section, category = "", classifier = "", extendsText = "",
      inverseOf = "", refined = F, detail = "", valueSpanOpt = None(), uncertain = F))
    return id
  }

  def setSym(id: Z, s: AadlSymbol): Unit = {
    syms.data(id) = s
  }

  // ------------------------------------------------------------------------------------------------ recovery

  /** a section keyword (or the classifier's `end`) at the cursor: where items stop */
  def atSectionStart(): B = {
    return isW("prototypes") || isW("features") || isW("flows") || isW("modes") || (isW("requires") && laW(1, "modes")) ||
      isW("properties") || isW("subcomponents") || (isW("internal") && laW(1, "features")) ||
      (isW("processor") && laW(1, "features")) || isW("calls") || isW("connections") || isW("annex") || atEndKw()
  }

  /** `end` closing a classifier, package, or property set (not `end to end flow`) */
  def atEndKw(): B = {
    return isW("end") && !laW(1, "to")
  }

  /** token `k` is the first on its line (after indentation) */
  def firstOnLine(k: Z): B = {
    var i = ts(k).span.offset - 1
    while (i >= 0 && (cis(i) == ' ' || cis(i) == '\t')) {
      i = i - 1
    }
    return i < 0 || cis(i) == '\n' || cis(i) == '\r'
  }

  /** the start of a classifier, package, or property set, first on its line (a classifier missing its `end` closes
    * there; the same words inside an item, `in data port`, do not count) */
  def atUnitStart(): B = {
    val w = cur().lower
    if (cur().kind != AadlTokenKind.Ident || !firstOnLine(pos)) {
      return F
    }
    if (w == "package" || (w == "property" && laW(1, "set"))) {
      return T
    }
    if (w == "feature" && laW(1, "group")) {
      return T
    }
    if (AadlSyntax.isSingleCategory(w)) {
      // (`processor features` is a section)
      return !(w == "processor" && laW(1, "features"))
    }
    return F
  }

  /** past the next `;` at this bracket depth, stopping before a section keyword, `end`, or a unit start at depth 0 */
  def sync(): Unit = {
    val start = pos
    var depth: Z = 0
    var done = F
    while (!done && !atEnd()) {
      val t = cur()
      if (depth == 0 && pos > start && (atSectionStart() || atUnitStart())) {
        done = T
      } else if (t.isPunct("(") || t.isPunct("[") || t.isPunct("{")) {
        depth = depth + 1
        advance()
      } else if (t.isPunct(")") || t.isPunct("]") || t.isPunct("}")) {
        if (depth > 0) {
          depth = depth - 1
        }
        advance()
      } else if (t.isPunct(";") && depth == 0) {
        advance()
        done = T
      } else {
        advance()
      }
    }
    if (pos > start) {
      regions.append(Region(RegionKind.Recovered, spanFrom(start), "skipped by error recovery"))
    }
  }

  /** a damaged item from token `start`: reported at the cursor, skipped, kept as an `Error` symbol */
  def damaged(start: Z, owner: Z, section: String, msg: String): Unit = {
    errHere(msg)
    sync()
    if (pos == start) {
      advance()
    }
    val id = add(AadlSymbolKind.Error, "", Span(ts(start).span.offset, 0), spanFrom(start), owner, section)
    setSym(id, syms.data(id)(uncertain = T))
  }

  // ------------------------------------------------------------------------------------------------ names

  /** `A::B::C` (a package or property name); the token index after it */
  def qualifiedName(): String = {
    val b = pos
    if (cur().kind != AadlTokenKind.Ident) {
      return ""
    }
    advance()
    while (isP("::") && la(1).kind == AadlTokenKind.Ident) {
      advance()
      advance()
    }
    return textOf(b, pos)
  }

  /** a classifier reference `A::B::T` or `A::B::T.i` */
  def classifierRef(): String = {
    val b = pos
    if (cur().kind != AadlTokenKind.Ident) {
      return ""
    }
    qualifiedName()
    if (isP(".") && la(1).kind == AadlTokenKind.Ident) {
      advance()
      advance()
    }
    return textOf(b, pos)
  }

  // ------------------------------------------------------------------------------------------------ units

  def compilationUnit(): Unit = {
    while (!atEnd()) {
      if (isW("package")) {
        packageDecl()
      } else if (isW("property") && laW(1, "set")) {
        propertySet()
      } else {
        val start = pos
        errHere(s"Expected 'package' or 'property set', found '${cur().text}'")
        while (!atEnd() && !isW("package") && !(isW("property") && laW(1, "set"))) {
          advance()
        }
        regions.append(Region(RegionKind.Recovered, spanFrom(start), "skipped by error recovery"))
      }
    }
  }

  /** `end Name ;` for the unit or classifier `name` (a different name is a warning: OSATE checks it in validation) */
  def endOf(name: String): Unit = {
    if (!atEndKw()) {
      errHere(s"Expected 'end $name;'")
      return
    }
    advance()
    val b = pos
    classifierRef()
    val written = textOf(b, pos)
    if (AadlLexer.lowerAscii(written) != AadlLexer.lowerAscii(name)) {
      // (a check OSATE makes in validation, not in its grammar: a warning here)
      warns.append((if (pos > b) spanFrom(b) else cur().span, s"'end $written' does not match '$name'"))
    }
    expectP(";")
  }

  def packageDecl(): Unit = {
    val start = pos
    advance()
    val nb = pos
    val name = qualifiedName()
    if (name == "") {
      errHere("Expected a package name")
    }
    val pid = add(AadlSymbolKind.Package, name, if (pos > nb) spanFrom(nb) else cur().span, spanFrom(start), -1, "")
    var section: String = ""
    var done = F
    while (!done && !atEnd()) {
      if (isW("public") || isW("private")) {
        section = cur().lower
        advance()
      } else if (isW("with")) {
        withClause(pid, section)
      } else if (isW("renames") || (cur().kind == AadlTokenKind.Ident && laW(1, "renames"))) {
        renames(pid, section)
      } else if (isW("annex")) {
        annexDecl(pid, section, AadlSymbolKind.AnnexLibrary)
      } else if (isW("properties")) {
        advance()
        propertiesSection(pid, "properties")
      } else if (atEndKw()) {
        endOf(name)
        done = T
      } else if (isW("package") || (isW("property") && laW(1, "set"))) {
        errHere(s"Expected 'end $name;' before the next unit")
        done = T
      } else if (atUnitStart()) {
        classifier(pid, section)
      } else {
        damaged(pos, pid, section, s"Expected a classifier, 'with', 'renames', an annex library, or 'end $name;'")
      }
    }
    setSym(pid, syms.data(pid)(span = spanFrom(start)))
  }

  def withClause(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    var more = T
    while (more && !atEnd()) {
      val nb = pos
      val nm = qualifiedName()
      if (nm == "") {
        damaged(start, owner, section, "Expected a package or property set name after 'with'")
        return
      }
      val id = add(AadlSymbolKind.With, nm, spanFrom(nb), spanFrom(nb), owner, section)
      setSym(id, syms.data(id)(span = spanFrom(start)))
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    expectP(";")
  }

  def renames(owner: Z, section: String): Unit = {
    val start = pos
    var name: String = ""
    var nameSpan = cur().span
    if (!isW("renames")) {
      name = cur().text
      nameSpan = cur().span
      advance()
    }
    sync()
    val id = add(AadlSymbolKind.Renames, name, nameSpan, spanFrom(start), owner, section)
    setSym(id, syms.data(id)(detail = textOf(start, pos)))
  }

  // ------------------------------------------------------------------------------------------------ classifiers

  /** a component category at the cursor: (its words in lower case, how many tokens), ("", 0) if none */
  def categoryAt(k: Z): (String, Z) = {
    val t = la(k)
    if (t.kind != AadlTokenKind.Ident) {
      return ("", 0)
    }
    val w = t.lower
    if ((w == "subprogram" || w == "thread") && laW(k + 1, "group")) {
      return (st"$w group".render, 2)
    }
    if (w == "virtual" && (laW(k + 1, "bus") || laW(k + 1, "processor"))) {
      return (st"virtual ${la(k + 1).lower}".render, 2)
    }
    if (AadlSyntax.isSingleCategory(w) && w != "virtual") {
      return (w, 1)
    }
    return ("", 0)
  }

  def classifier(owner: Z, section: String): Unit = {
    val start = pos
    var kind: AadlSymbolKind.Type = AadlSymbolKind.ComponentType
    var category: String = ""
    if (isW("feature") && laW(1, "group")) {
      advance()
      advance()
      kind = AadlSymbolKind.FeatureGroupType
      category = "feature group"
    } else {
      val c = categoryAt(0)
      category = c._1
      var n: Z = 0
      while (n < c._2) {
        advance()
        n = n + 1
      }
      if (isW("implementation")) {
        advance()
        kind = AadlSymbolKind.ComponentImplementation
      }
    }
    val nb = pos
    val name: String = if (kind == AadlSymbolKind.ComponentImplementation) classifierRef() else qualifiedName()
    if (name == "") {
      damaged(start, owner, section, s"Expected the name of a $category")
      return
    }
    val nameSpan = spanFrom(nb)
    var extendsText: String = ""
    if (isW("extends")) {
      advance()
      extendsText = classifierRef()
      if (isP("(")) {
        // prototype bindings: kept with the extends text
        val pb = pos
        skipBalanced()
        extendsText = st"$extendsText ${textOf(pb, pos)}".render
      }
    }
    val id = add(kind, name, nameSpan, spanFrom(start), owner, section)
    setSym(id, syms.data(id)(headerSpan = spanFrom(start), category = category, extendsText = extendsText))
    var done = F
    var closed = F
    var sec: String = ""
    while (!done && !atEnd()) {
      if (atEndKw()) {
        endOf(name)
        done = T
        closed = T
      } else if (atUnitStart() && !atSectionStart()) {
        errHere(s"Expected 'end $name;' before the next declaration")
        done = T
      } else if (isW("prototypes") || isW("features") || isW("flows") || isW("subcomponents") || isW("calls") ||
        isW("connections")) {
        sec = cur().lower
        advance()
      } else if (isW("modes")) {
        sec = "modes"
        advance()
      } else if (isW("requires") && laW(1, "modes")) {
        sec = "requires modes"
        advance()
        advance()
      } else if ((isW("internal") || isW("processor")) && laW(1, "features")) {
        sec = st"${cur().lower} features".render
        advance()
        advance()
      } else if (isW("properties")) {
        advance()
        propertiesSection(id, "properties")
        sec = "properties"
      } else if (isW("annex")) {
        annexDecl(id, "annex", AadlSymbolKind.AnnexSubclause)
      } else if (kind == AadlSymbolKind.FeatureGroupType && isW("inverse") && laW(1, "of")) {
        advance()
        advance()
        val inv = classifierRef()
        setSym(id, syms.data(id)(inverseOf = inv))
        if (isP(";")) {
          advance()
        }
      } else if (isW("none") && la(1).isPunct(";")) {
        advance()
        advance()
      } else if (sec == "") {
        damaged(pos, id, sec, "Expected a section or 'end'")
      } else {
        item(id, sec, kind)
      }
    }
    setSym(id, syms.data(id)(span = spanFrom(start), uncertain = !closed || syms.data(id).uncertain))
  }

  /** past a bracketed group at the cursor (`(`, `[`, or `{`) and what it holds, balanced by depth */
  def skipBalanced(): Unit = {
    var depth: Z = 0
    var first = T
    while (!atEnd() && (first || depth > 0)) {
      first = F
      val t = cur()
      if (t.isPunct("(") || t.isPunct("[") || t.isPunct("{")) {
        depth = depth + 1
      } else if (t.isPunct(")") || t.isPunct("]") || t.isPunct("}")) {
        depth = depth - 1
      } else if (t.isPunct(";") && depth > 0 && (la(1).kind == AadlTokenKind.Eof)) {
        depth = 0
      }
      advance()
      if (depth > 0 && atSectionStart() && !atEndKw()) {
        // (a section keyword inside brackets: the bracket was not closed)
        depth = 0
      }
    }
  }

  // ------------------------------------------------------------------------------------------------ items

  /** one item of section `sec` of classifier `owner` (of `ckind`) */
  def item(owner: Z, sec: String, ckind: AadlSymbolKind.Type): Unit = {
    val start = pos
    if (sec == "modes" || sec == "requires modes") {
      modeItem(owner, sec)
      return
    }
    if (cur().kind != AadlTokenKind.Ident || !la(1).isPunct(":")) {
      damaged(start, owner, sec, "Expected 'name :'")
      return
    }
    val nameTok = pos
    val name = cur().text
    advance()
    advance()
    var refined = F
    if (isW("refined") && laW(1, "to")) {
      advance()
      advance()
      refined = T
    }
    if (sec == "calls") {
      callSequence(owner, start, nameTok, refined)
      return
    }
    val kind: AadlSymbolKind.Type =
      if (sec == "features" || sec == "internal features" || sec == "processor features") AadlSymbolKind.Feature
      else if (sec == "subcomponents") AadlSymbolKind.Subcomponent
      else if (sec == "connections") AadlSymbolKind.Connection
      else if (sec == "prototypes") AadlSymbolKind.Prototype
      else if (sec == "flows" && ckind == AadlSymbolKind.ComponentImplementation && isW("end")) AadlSymbolKind.EndToEndFlow
      else if (sec == "flows" && ckind == AadlSymbolKind.ComponentImplementation) AadlSymbolKind.FlowImpl
      else if (sec == "flows") AadlSymbolKind.FlowSpec
      else AadlSymbolKind.Error
    val id = add(kind, name, ts(nameTok).span, spanFrom(start), owner, sec)
    setSym(id, syms.data(id)(refined = refined))
    // the kind words
    val kb = pos
    if (kind == AadlSymbolKind.EndToEndFlow) {
      // `end to end flow`
      var n: Z = 0
      while (n < 4 && cur().kind == AadlTokenKind.Ident) {
        advance()
        n = n + 1
      }
    } else if (kind == AadlSymbolKind.FlowSpec || kind == AadlSymbolKind.FlowImpl) {
      if (isW("flow")) {
        advance()
      }
      if (isW("source") || isW("sink") || isW("path")) {
        advance()
      }
    } else if (kind == AadlSymbolKind.Subcomponent || kind == AadlSymbolKind.Prototype) {
      val c = categoryAt(0)
      var n: Z = 0
      while (n < c._2) {
        advance()
        n = n + 1
      }
      if (c._2 == 0 && isW("feature") && laW(1, "group")) {
        advance()
        advance()
      }
    } else {
      while (cur().kind == AadlTokenKind.Ident && AadlSyntax.isFeatureWord(cur().lower) &&
        !(isW("inverse") && laW(1, "of") && pos > kb && !ts(pos - 1).isWord("group"))) {
        advance()
      }
    }
    var category: String = st"${(for (k <- kb until pos) yield ts(k).lower, " ")}".render
    if (kind == AadlSymbolKind.FlowSpec || kind == AadlSymbolKind.FlowImpl) {
      category = if (pos > kb) ts(pos - 1).lower else ""
    }
    var classifierText: String = ""
    var inverseOf: String = ""
    var detail: String = ""
    if (kind == AadlSymbolKind.Feature || kind == AadlSymbolKind.Subcomponent || kind == AadlSymbolKind.Prototype) {
      if (ops.StringOps(category).endsWith("inverse of")) {
        inverseOf = classifierRef()
        category = ops.StringOps(category).substring(0, category.size - " inverse of".size)
      } else if (cur().kind == AadlTokenKind.Ident && !isW("in") && !isW("applies")) {
        classifierText = classifierRef()
      }
      if (isP("[")) {
        val ab = pos
        skipBalanced()
        detail = textOf(ab, pos)
      }
      if (isP("(")) {
        // prototype bindings of a subcomponent
        skipBalanced()
      }
    } else {
      // a connection's `src -> dst`, a flow's path: as written, up to `{`, `in modes`, or `;`
      val db = pos
      while (!atEnd() && !isP(";") && !isP("{") && !(isW("in") && laW(1, "modes")) && !atSectionStart() && !atUnitStart()) {
        if (isP("(") || isP("[")) {
          skipBalanced()
        } else {
          advance()
        }
      }
      detail = textOf(db, pos)
    }
    if (isP("{")) {
      advance()
      propertyList(id)
    }
    if (isW("in") && laW(1, "modes")) {
      val mb = pos
      advance()
      advance()
      if (isP("(")) {
        skipBalanced()
      }
      detail = if (detail == "") textOf(mb, pos) else st"$detail ${textOf(mb, pos)}".render
    }
    if (isP(";")) {
      advance()
    } else {
      errHere("Expected ';'")
      sync()
      setSym(id, syms.data(id)(uncertain = T))
    }
    setSym(id, syms.data(id)(span = spanFrom(start), category = category, classifier = classifierText,
      inverseOf = inverseOf, detail = detail))
  }

  /** a mode `m: [initial] mode [{…}];` or a transition `[t:] src -[ triggers ]-> dst;` */
  def modeItem(owner: Z, sec: String): Unit = {
    val start = pos
    var name: String = ""
    var nameSpan = Span(cur().span.offset, 0)
    if (cur().kind == AadlTokenKind.Ident && la(1).isPunct(":")) {
      name = cur().text
      nameSpan = cur().span
      advance()
      advance()
    }
    if (isW("initial") || isW("mode")) {
      while (isW("initial") || isW("mode")) {
        advance()
      }
      val id = add(AadlSymbolKind.Mode, name, nameSpan, spanFrom(start), owner, sec)
      if (isP("{")) {
        advance()
        propertyList(id)
      }
      if (!isP(";")) {
        damaged(start, owner, sec, "Expected ';'")
        return
      }
      advance()
      setSym(id, syms.data(id)(span = spanFrom(start)))
      return
    }
    // a transition: tokens up to `;`
    val db = pos
    while (!atEnd() && !isP(";") && !atSectionStart() && !atUnitStart()) {
      advance()
    }
    if (!isP(";") || pos == db) {
      damaged(start, owner, sec, "Expected a mode or a mode transition")
      return
    }
    val id = add(AadlSymbolKind.ModeTransition, name, nameSpan, spanFrom(start), owner, sec)
    setSym(id, syms.data(id)(detail = textOf(db, pos)))
    advance()
    setSym(id, syms.data(id)(span = spanFrom(start)))
  }

  /** `seq : { c1 : subprogram X; … } [in modes (…)];` */
  def callSequence(owner: Z, start: Z, nameTok: Z, refined: B): Unit = {
    val id = add(AadlSymbolKind.CallSequence, ts(nameTok).text, ts(nameTok).span, spanFrom(start), owner, "calls")
    if (!isP("{")) {
      damaged(start, owner, "calls", "Expected '{' starting a call sequence")
      return
    }
    advance()
    while (!atEnd() && !isP("}") && !atSectionStart() && !atUnitStart()) {
      val cb = pos
      if (cur().kind == AadlTokenKind.Ident && la(1).isPunct(":")) {
        val cn = pos
        advance()
        advance()
        val db = pos
        while (!atEnd() && !isP(";") && !isP("}") && !atSectionStart()) {
          if (isP("{")) {
            skipBalanced()
          } else {
            advance()
          }
        }
        val cid = add(AadlSymbolKind.Call, ts(cn).text, ts(cn).span, spanFrom(cb), id, "calls")
        setSym(cid, syms.data(cid)(detail = textOf(db, pos)))
        if (isP(";")) {
          advance()
        }
        setSym(cid, syms.data(cid)(span = spanFrom(cb)))
      } else {
        damaged(cb, id, "calls", "Expected a call 'name : subprogram …;'")
      }
    }
    expectP("}")
    if (isW("in") && laW(1, "modes")) {
      advance()
      advance()
      if (isP("(")) {
        skipBalanced()
      }
    }
    expectP(";")
    setSym(id, syms.data(id)(span = spanFrom(start), refined = refined))
  }

  // ------------------------------------------------------------------------------------------------ properties

  /** a `properties` section's associations (owned by `owner`), up to the next section or `end`; `none;` allowed */
  def propertiesSection(owner: Z, sec: String): Unit = {
    while (!atEnd() && !atSectionStart() && !atUnitStart()) {
      if (isW("none") && la(1).isPunct(";")) {
        advance()
        advance()
      } else {
        propertyAssociation(owner, sec, ";")
      }
    }
  }

  /** `{ P => v; Q => w; }` after a feature, subcomponent, connection, or mode (the `{` consumed) */
  def propertyList(owner: Z): Unit = {
    while (!atEnd() && !isP("}") && !atSectionStart() && !atUnitStart()) {
      propertyAssociation(owner, "properties", ";")
    }
    expectP("}")
  }

  /** `P => v [applies to …] [in binding (…)] [in modes (…)];` with `P` or `S::P`, `=>` or `+=>`, optional `constant` */
  def propertyAssociation(owner: Z, sec: String, term: String): Unit = {
    val start = pos
    val nb = pos
    val name = qualifiedName()
    if (name == "" || !(isP("=>") || isP("+=>"))) {
      damaged(start, owner, sec, "Expected a property association 'Name => value;'")
      return
    }
    val nameSpan = spanFrom(nb)
    val op = cur().text
    advance()
    if (isW("constant")) {
      advance()
    }
    val vb = pos
    var depth: Z = 0
    while (!atEnd() && !(depth == 0 && (isP(term) || isP("}") || isW("applies") ||
      (isW("in") && (laW(1, "modes") || laW(1, "binding"))))) && !(depth == 0 && (atSectionStart() || atUnitStart()))) {
      if (isP("(") || isP("[")) {
        depth = depth + 1
      } else if ((isP(")") || isP("]")) && depth > 0) {
        depth = depth - 1
      }
      advance()
    }
    val valueSpan: Span = if (pos > vb) spanFrom(vb) else Span(cur().span.offset, 0)
    // `applies to …`, `in binding (…)`, `in modes (…)`
    val tb = pos
    var tailDone = F
    while (!tailDone && !atEnd() && !isP(term) && !isP("}")) {
      if (isW("in") && (laW(1, "modes") || laW(1, "binding"))) {
        advance()
        advance()
      } else if (isP("(") || isP("[")) {
        skipBalanced()
      } else if (atSectionStart() || atUnitStart()) {
        tailDone = T
      } else {
        advance()
      }
    }
    val tail = textOf(tb, pos)
    val id = add(AadlSymbolKind.PropertyAssociation, name, nameSpan, spanFrom(start), owner, sec)
    if (isP(term)) {
      advance()
    } else {
      errHere(s"Expected '$term'")
      setSym(id, syms.data(id)(uncertain = T))
    }
    setSym(id, syms.data(id)(span = spanFrom(start), category = op, detail = tail, valueSpanOpt = Some(valueSpan)))
  }

  // ------------------------------------------------------------------------------------------------ annexes

  /** `annex Name {** … **} [in modes (…)];` */
  def annexDecl(owner: Z, sec: String, kind: AadlSymbolKind.Type): Unit = {
    val start = pos
    advance()
    if (cur().kind != AadlTokenKind.Ident) {
      damaged(start, owner, sec, "Expected an annex name")
      return
    }
    val nameTok = pos
    advance()
    var body: Option[Span] = None()
    if (cur().kind == AadlTokenKind.Annex) {
      val b = cur().span
      body = Some(Span(b.offset + 3, if (b.length >= 6) b.length - 6 else 0))
      advance()
    } else if (!isW("none")) {
      errHere("Expected '{** … **}' or 'none'")
    } else {
      advance()
    }
    if (isW("in") && laW(1, "modes")) {
      advance()
      advance()
      if (isP("(")) {
        skipBalanced()
      }
    }
    expectP(";")
    val id = add(kind, ts(nameTok).text, ts(nameTok).span, spanFrom(start), owner, sec)
    setSym(id, syms.data(id)(category = ts(nameTok).text, valueSpanOpt = body))
  }

  // ------------------------------------------------------------------------------------------------ property sets

  def propertySet(): Unit = {
    val start = pos
    advance()
    advance()
    val nb = pos
    val name = qualifiedName()
    if (name == "") {
      errHere("Expected a property set name")
    }
    val sid = add(AadlSymbolKind.PropertySet, name, if (pos > nb) spanFrom(nb) else cur().span, spanFrom(start), -1, "")
    if (isW("is")) {
      advance()
    } else {
      errHere("Expected 'is'")
    }
    var done = F
    while (!done && !atEnd()) {
      if (isW("with")) {
        withClause(sid, "")
      } else if (atEndKw()) {
        endOf(name)
        done = T
      } else if (isW("package") || (isW("property") && laW(1, "set"))) {
        errHere(s"Expected 'end $name;' before the next unit")
        done = T
      } else if (cur().kind == AadlTokenKind.Ident && la(1).isPunct(":")) {
        propertyDecl(sid)
      } else {
        damaged(pos, sid, "", "Expected a property type, definition, or constant")
      }
    }
    setSym(sid, syms.data(sid)(span = spanFrom(start)))
  }

  /** `N : type …;`, `N : constant T => v;`, or `N : [inherit] T applies to (…);` */
  def propertyDecl(owner: Z): Unit = {
    val start = pos
    val nameTok = pos
    advance()
    advance()
    val kind: AadlSymbolKind.Type =
      if (isW("type")) AadlSymbolKind.PropertyType
      else if (isW("constant")) AadlSymbolKind.PropertyConstant
      else AadlSymbolKind.PropertyDefinition
    val db = pos
    var valueSpan: Option[Span] = None()
    var depth: Z = 0
    var vb: Z = -1
    while (!atEnd() && !(depth == 0 && isP(";")) && !atEndKw() && !(depth == 0 && cur().kind == AadlTokenKind.Ident && la(1).isPunct(":") && pos > db && !ts(pos - 1).isPunct("=>"))) {
      if (isP("(") || isP("[") || isP("{")) {
        depth = depth + 1
      } else if ((isP(")") || isP("]") || isP("}")) && depth > 0) {
        depth = depth - 1
      } else if (isP("=>") && depth == 0 && kind == AadlSymbolKind.PropertyConstant) {
        vb = pos + 1
      }
      advance()
    }
    if (vb >= 0 && pos > vb) {
      valueSpan = Some(spanFrom(vb))
    }
    val id = add(kind, ts(nameTok).text, ts(nameTok).span, spanFrom(start), owner, "")
    setSym(id, syms.data(id)(detail = textOf(db, pos), valueSpanOpt = valueSpan))
    if (isP(";")) {
      advance()
    } else {
      errHere("Expected ';'")
      setSym(id, syms.data(id)(uncertain = T))
    }
    setSym(id, syms.data(id)(span = spanFrom(start)))
  }
}
