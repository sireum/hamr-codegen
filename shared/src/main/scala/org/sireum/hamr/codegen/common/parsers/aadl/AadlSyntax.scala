// #Sireum
package org.sireum.hamr.codegen.common.parsers.aadl

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span}
import org.sireum.hamr.codegen.common.parsers.gumbo.{GumboAnnex, GumboDialect, GumboSyntax}
import org.sireum.message.Reporter

/** the number of paths an item's path list must have (`AadlParser.pathsMismatch`) */
@enum object AadlPathShape {
  "One"
  "Two"
  /** an odd number: a flow source's or sink's implementation */
  "Odd"
  /** two, or an odd number from three: a flow path's implementation */
  "FlowPathImpl"
  /** an odd number from three: an end to end flow */
  "EndToEnd"
}

/** The AADL declarations parser (`RobustParsers-requirements.md` §7.1): packages (`public`/`private` sections, `with`,
  * `renames`, annex libraries, package properties), property sets (property types, definitions, constants), and
  * classifiers of every category (types and implementations, `extends` with prototype bindings, feature group types
  * with `inverse of`) with their sections: prototypes (component, feature group, and `in`/`out` `feature` ones),
  * features, subcomponents (prototype bindings, arrays of any dimension, element implementations), internal and
  * processor features, calls, connections, flows (specifications, implementations, end-to-end flows), modes and mode
  * transitions, property associations (values kept as opaque spans; the `{ … }` lists of a feature, subcomponent,
  * connection, mode, transition, or call sequence owned by it), and annex subclauses (bodies opaque, the GUMBO ones read
  * by the GUMBO parser). Names are the tokens' texts joined (`P::T.i`, whatever trivia lies between them). Checked
  * beyond the declarations' structure: `public` or `private` in a package, `renames` and what it names, a
  * connection's kind and `source -> destination` (or `<->`), a flow's `flow source|sink|path` and its features or path
  * (the number of path elements as `Aadl2.xtext` has it), `end to end flow` and its path, and a mode transition's
  * `source -[ triggers ]-> destination`, and no keyword as a name (`keywords`); property values stay opaque. More
  * permissive than OSATE: a file may hold several packages and property sets (the AADL standard allows it; OSATE
  * reads one).
  *
  * Recovery envelope (§4). A damaged item is skipped to its `;` (outside any `{ … }` or `[ … ]` it opened), or up to the
  * next section keyword, `end`, or classifier start, whichever comes first, counted from the item's first token (so the
  * boundary where the damage shows is kept), and kept as an `Error` symbol with a recovered region; the section goes on
  * with its next item. An unclosed `(`, `[`, or `{` is reported where a `;` (for `(`), or a section keyword, `end`, or
  * classifier start first on its line, shows it cannot continue. A classifier, package, or property set missing its
  * `end` is reported, where the next one starts or at the end of the file, and is uncertain; the `end T;` of a
  * classifier whose header could not be read is reported and skipped (it does not close the package). An unclosed
  * property list `{ … }` stops at the next item `name :` first on its line (its owner uncertain, its `;` not looked
  * for). Lexical damage (an unterminated string or annex body) runs to the end of the file, as the lexer reports; an
  * unterminated annex and what its GUMBO parser reads in it are uncertain. Never halts: no recursion but one level for
  * call sequences; linear in the tokens. */
object AadlSyntax {

  val kind: String = "AadlParser"

  /** the keywords of OSATE's AADL lexer, in lower case: the words of the parser rules of `Aadl2.xtext` and
    * `Properties.xtext` (OSATE 2.17); each one, and no other, is rejected as a declaration's name by OSATE */
  val keywords: ISZ[String] = ISZ(
    "aadlboolean", "aadlinteger", "aadlreal", "aadlstring", "abstract", "access", "all", "annex", "applies",
    "binding", "bus", "calls", "classifier", "compute", "connections", "constant", "data", "delta", "device", "end",
    "enumeration", "event", "extends", "false", "feature", "features", "flow", "flows", "group", "implementation",
    "in", "inherit", "initial", "internal", "inverse", "is", "list", "memory", "mode", "modes", "none", "of", "out",
    "package", "parameter", "path", "port", "private", "process", "processor", "properties", "property", "prototype",
    "prototypes", "provides", "public", "range", "record", "reference", "refined", "renames", "requires", "self",
    "set", "sink", "source", "subcomponents", "subprogram", "system", "thread", "to", "true", "type", "units",
    "virtual", "with")

  val keywordSet: HashSet[String] = HashSet.empty[String] ++ keywords

  @pure def isKeyword(lower: String): B = {
    return keywordSet.contains(lower)
  }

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
      val g = GumboSyntax.parse(source = source, body = s.valueSpanOpt.get, dialect = GumboDialect.Aadl,
        isLibrary = s.kind == AadlSymbolKind.AnnexLibrary, uncertain = s.uncertain, reporter = reporter)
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

  /** the texts of tokens `from until to` joined without what lies between them (names) */
  def joined(from: Z, to: Z): String = {
    return st"${(for (k <- from until to) yield ts(k).text, "")}".render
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

  /** a new symbol; each part of its name (between `::` and `.`) that is a keyword reported */
  def add(kind: AadlSymbolKind.Type, name: String, nameSpan: Span, span: Span, owner: Z, section: String): Z = {
    for (part <- ops.StringOps(name).split((c: C) => c == ':' || c == '.') if part != "" &&
      AadlSyntax.isKeyword(AadlLexer.lowerAscii(part))) {
      err(nameSpan, s"'$part' is an AADL keyword, not a name")
    }
    val id = syms.size
    syms.append(AadlSymbol(id = id, kind = kind, name = name, lower = AadlLexer.lowerAscii(name), nameSpan = nameSpan,
      span = span, headerSpan = span, owner = owner, section = section, category = "", classifier = "", extendsText = "",
      inverseOf = "", refined = F, detail = "", valueSpanOpt = None(), uncertain = F))
    return id
  }

  def setSym(id: Z, s: AadlSymbol): Unit = {
    syms.data(id) = s
  }

  def markUncertain(id: Z): Unit = {
    setSym(id, syms.data(id)(uncertain = T))
  }

  // ------------------------------------------------------------------------------------------------ boundaries

  /** a section keyword (or the classifier's `end`) at the cursor: where items stop */
  def atSectionStart(): B = {
    return isW("prototypes") || isW("features") || isW("flows") || isW("modes") || (isW("requires") && laW(1, "modes")) ||
      isW("properties") || isW("subcomponents") || (isW("internal") && laW(1, "features")) ||
      (isW("processor") && laW(1, "features")) || isW("calls") || isW("connections") || isW("annex") || atEndKw()
  }

  /** `end` closing a classifier, package, or property set (neither `end` of `end to end flow`) */
  def atEndKw(): B = {
    return isW("end") && !laW(1, "to") && !(pos >= 2 && ts(pos - 1).isWord("to") && ts(pos - 2).isWord("end"))
  }

  /** token `k` is the first on its line (after indentation) */
  def firstOnLine(k: Z): B = {
    var i = ts(k).span.offset - 1
    while (i >= 0 && (cis(i) == ' ' || cis(i) == '\t')) {
      i = i - 1
    }
    return i < 0 || cis(i) == '\n' || cis(i) == '\r'
  }

  /** a classifier, package, or property set starts at the cursor (in a package, where nothing else can) */
  def atUnitHead(): B = {
    if (cur().kind != AadlTokenKind.Ident) {
      return F
    }
    val w = cur().lower
    if (w == "package" || (w == "property" && laW(1, "set")) || (w == "feature" && laW(1, "group"))) {
      return T
    }
    if (AadlSyntax.isSingleCategory(w)) {
      // (`processor features` is a section)
      return !(w == "processor" && laW(1, "features"))
    }
    return F
  }

  /** a unit start first on its line: where a classifier missing its `end`, or an item, stops (the same words inside an
    * item, `in data port`, do not count) */
  def atUnitStart(): B = {
    return atUnitHead() && firstOnLine(pos)
  }

  /** a boundary first on its line: a section keyword, `end`, or a unit start (where an unclosed bracket stops) */
  def atLineBoundary(): B = {
    return firstOnLine(pos) && (atSectionStart() || atUnitHead())
  }

  // ------------------------------------------------------------------------------------------------ recovery

  /** from the cursor, past the `;` that ends the item starting at token `itemStart` (outside any `{ … }` or `[ … ]`
    * opened since), stopping before a section keyword, `end`, or unit start (at the item's own level, or first on its
    * line at any depth), and before a `}` that closes a list around the item; never before `itemStart`'s own token */
  def sync(itemStart: Z): Unit = {
    val start = pos
    var braces: Z = 0
    var brackets: Z = 0
    var parens: Z = 0
    var done = F
    while (!done && !atEnd()) {
      val boundary: B = pos > itemStart && ((braces + brackets + parens == 0 && (atSectionStart() || atUnitStart())) ||
        atLineBoundary())
      if (boundary) {
        done = T
      } else if (isP("{")) {
        braces = braces + 1
        advance()
      } else if (isP("[")) {
        brackets = brackets + 1
        advance()
      } else if (isP("(")) {
        parens = parens + 1
        advance()
      } else if (isP("}")) {
        if (braces == 0) {
          done = T
        } else {
          braces = braces - 1
          advance()
        }
      } else if (isP("]")) {
        if (brackets > 0) {
          brackets = brackets - 1
        }
        advance()
      } else if (isP(")")) {
        if (parens > 0) {
          parens = parens - 1
        }
        advance()
      } else if (isP(";") && braces == 0 && brackets == 0) {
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

  /** a damaged item starting at token `start`: reported at the cursor, skipped, kept as an `Error` symbol */
  def damaged(start: Z, owner: Z, section: String, msg: String): Unit = {
    errHere(msg)
    sync(start)
    if (pos == start) {
      advance()
    }
    val id = add(kind = AadlSymbolKind.Error, name = "", nameSpan = Span(ts(start).span.offset, 0), span = spanFrom(start),
      owner = owner, section = section)
    markUncertain(id)
  }

  /** past a bracketed group at the cursor (`(`, `[`, or `{`) and what it holds, balanced by depth; an unclosed one is
    * reported where a `;` or a boundary first on its line shows it cannot continue (and the cursor stays there). T when
    * it closed. */
  def skipBalanced(): B = {
    val opener = cur()
    var depth: Z = 0
    var first = T
    while (!atEnd() && (first || depth > 0)) {
      if (!first && depth > 0 && (isP(";") || atLineBoundary())) {
        err(opener.span, s"Unclosed '${opener.text}'")
        return F
      }
      first = F
      val t = cur()
      if (t.isPunct("(") || t.isPunct("[") || t.isPunct("{")) {
        depth = depth + 1
      } else if (t.isPunct(")") || t.isPunct("]") || t.isPunct("}")) {
        depth = depth - 1
      }
      advance()
    }
    if (depth > 0) {
      err(opener.span, s"Unclosed '${opener.text}'")
      return F
    }
    return T
  }

  // ------------------------------------------------------------------------------------------------ names

  /** `A::B::C` (a package or property name): the tokens' texts joined */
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
    return joined(b, pos)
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
    return joined(b, pos)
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
  /** the name after the `end` at the cursor, as written (`P::T.i`), without moving */
  def endName(): String = {
    val b = pos + 1
    var k = b
    if (ts(k).kind == AadlTokenKind.Ident) {
      k = k + 1
      while ((ts(k).isPunct("::") || ts(k).isPunct(".")) && ts(k + 1).kind == AadlTokenKind.Ident) {
        k = k + 2
      }
    }
    return joined(b, k)
  }

  /** whether the `end X` at the cursor is not the package's own (`X` is not `name`) and more than its `;` follows: the
    * end of a classifier whose header the parser could not read */
  def strayEnd(name: String): B = {
    val written = endName()
    if (written == "" || AadlLexer.lowerAscii(written) == AadlLexer.lowerAscii(name)) {
      return F
    }
    var k = pos + 1
    while (!ts(k).isPunct(";") && ts(k).kind != AadlTokenKind.Eof && k <= pos + 17) {
      k = k + 1
    }
    if (ts(k).isPunct(";")) {
      k = k + 1
    }
    return ts(k).kind != AadlTokenKind.Eof
  }

  def endOf(name: String): Unit = {
    if (!atEndKw()) {
      errHere(s"Expected 'end $name;'")
      return
    }
    advance()
    val b = pos
    classifierRef()
    val written = joined(b, pos)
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
    val pid = add(kind = AadlSymbolKind.Package, name = name, nameSpan = if (pos > nb) spanFrom(nb) else cur().span,
      span = spanFrom(start), owner = -1, section = "")
    var section: String = ""
    var done = F
    var closed = F
    if (!isW("public") && !isW("private") && !atEndKw()) {
      errHere("Expected 'public' or 'private'")
    }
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
      } else if (atEndKw() && strayEnd(name)) {
        // (the `end T;` of a classifier whose header was damaged: skipped, so that it does not close the package)
        val b = pos
        errHere(s"Unexpected 'end ${endName()}': no classifier of that name is open")
        advance()
        classifierRef()
        if (isP(";")) {
          advance()
        }
        regions.append(Region(RegionKind.Recovered, spanFrom(b), "skipped by error recovery"))
        val id = add(kind = AadlSymbolKind.Error, name = "", nameSpan = Span(ts(b).span.offset, 0), span = spanFrom(b),
          owner = pid, section = section)
        markUncertain(id)
      } else if (atEndKw()) {
        endOf(name)
        done = T
        closed = T
      } else if (isW("package") || (isW("property") && laW(1, "set"))) {
        errHere(s"Expected 'end $name;' before the next unit")
        done = T
      } else if (atUnitHead()) {
        classifier(pid, section)
      } else {
        damaged(start = pos, owner = pid, section = section,
          msg = s"Expected a classifier, 'with', 'renames', an annex library, or 'end $name;'")
      }
    }
    if (!done) {
      errHere(s"Expected 'end $name;' (the file ends first)")
    }
    setSym(pid, syms.data(pid)(span = spanFrom(start), uncertain = !closed || syms.data(pid).uncertain))
  }

  def withClause(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    val ids = Buffer.create[Z]()
    var more = T
    while (more && !atEnd()) {
      val nb = pos
      val nm = qualifiedName()
      if (nm == "") {
        damaged(start = start, owner = owner, section = section, msg = "Expected a package or property set name after 'with'")
        return
      }
      ids.append(add(kind = AadlSymbolKind.With, name = nm, nameSpan = spanFrom(nb), span = spanFrom(nb), owner = owner,
        section = section))
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    val ok = expectP(";")
    // (each name's span is the whole clause, through its `;`)
    for (id <- ids.toIS) {
      setSym(id, syms.data(id)(span = spanFrom(start), uncertain = !ok))
    }
  }

  /** `renames` as `Aadl2.xtext` has it: `N renames package P;` (or `P::all`), `renames P::all;`, `[N] renames feature
    * group T;`, and `[N] renames <category> T;`; what it names kept as written in `detail`. Another shape, or a missing
    * `;`, is reported and recovered from (the symbol uncertain). */
  def renames(owner: Z, section: String): Unit = {
    val start = pos
    var name: String = ""
    var nameSpan = cur().span
    if (!isW("renames")) {
      name = cur().text
      nameSpan = cur().span
      advance()
    }
    advance()
    var shapeOk = T
    var expected: String = ""
    if (isW("package")) {
      advance()
      shapeOk = qualifiedName() != "" && name != ""
      expected = "'N renames package P;'"
    } else if (isW("feature") && laW(1, "group")) {
      advance()
      advance()
      shapeOk = classifierRef() != ""
      expected = "a feature group type after 'renames feature group'"
    } else if (categoryAt(0)._2 > 0) {
      val c = categoryAt(0)
      var n: Z = 0
      while (n < c._2) {
        advance()
        n = n + 1
      }
      shapeOk = classifierRef() != ""
      expected = "a classifier after the category"
    } else {
      val qb = pos
      shapeOk = qualifiedName() != "" && name == "" && pos - qb >= 3 && ts(pos - 1).isWord("all")
      expected = "'renames P::all;', 'N renames package P;', or 'N renames <category> T;'"
    }
    var ok = T
    if (shapeOk && isP(";")) {
      advance()
    } else {
      errHere(if (shapeOk) "Expected ';'" else st"Expected $expected".render)
      sync(start)
      ok = F
    }
    val id = add(kind = AadlSymbolKind.Renames, name = name, nameSpan = nameSpan, span = spanFrom(start), owner = owner,
      section = section)
    setSym(id, syms.data(id)(detail = textOf(start, pos), uncertain = !ok))
  }

  // ------------------------------------------------------------------------------------------------ classifiers

  /** a component category at token `pos + k`: (its words in lower case, how many tokens), ("", 0) if none */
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
      damaged(start = start, owner = owner, section = section, msg = s"Expected the name of a $category")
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
    val id = add(kind = kind, name = name, nameSpan = nameSpan, span = spanFrom(start), owner = owner, section = section)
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
        sec = "annex"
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
      } else if (sec == "" || sec == "annex" || sec == "properties") {
        damaged(start = pos, owner = id, section = sec, msg = "Expected a section or 'end'")
      } else {
        item(id, sec, kind)
      }
    }
    if (!done) {
      errHere(s"Expected 'end $name;' (the file ends first)")
    }
    setSym(id, syms.data(id)(span = spanFrom(start), uncertain = !closed || syms.data(id).uncertain))
  }

  // ------------------------------------------------------------------------------------------------ items

  /** Whether tokens `from until to` are `path (sep path)*`: a path is a name with `.name` parts and `[ … ]` indices,
    * `sep` is `->` (or `<->` when `bidi`), and the number of paths fits `shape` (as `Aadl2.xtext` has them: a
    * connection's two, a flow specification's one or two, a flow source's or sink's implementation an odd number, a
    * flow path's implementation two or an odd number from three, an end to end flow an odd number from three:
    * subcomponent flows and connections alternate). Returns the first token that does not fit (`to` when the count is
    * wrong), or -1. */
  def pathsMismatch(from: Z, to: Z, bidi: B, shape: AadlPathShape.Type): Z = {
    var k = from
    var paths: Z = 0
    var expectName = T
    while (k < to) {
      if (expectName) {
        if (ts(k).kind != AadlTokenKind.Ident) {
          return k
        }
        paths = paths + 1
        k = k + 1
        var more = T
        while (more && k < to) {
          if (ts(k).isPunct(".") && k + 1 < to && ts(k + 1).kind == AadlTokenKind.Ident) {
            k = k + 2
          } else if (ts(k).isPunct("[")) {
            var depth: Z = 0
            var done = F
            while (!done && k < to) {
              if (ts(k).isPunct("[")) {
                depth = depth + 1
              } else if (ts(k).isPunct("]")) {
                depth = depth - 1
                done = depth == 0
              }
              k = k + 1
            }
            if (!done) {
              return to
            }
          } else {
            more = F
          }
        }
        expectName = F
      } else {
        if (!(ts(k).isPunct("->") || (bidi && ts(k).isPunct("<->")))) {
          return k
        }
        k = k + 1
        expectName = T
      }
    }
    val odd: B = paths % 2 == 1
    val countOk: B =
      if (shape == AadlPathShape.One) paths == 1
      else if (shape == AadlPathShape.Two) paths == 2
      else if (shape == AadlPathShape.Odd) odd
      else if (shape == AadlPathShape.FlowPathImpl) paths == 2 || (odd && paths >= 3)
      else odd && paths >= 3
    if (expectName || !countOk) {
      return to
    }
    return -1
  }

  /** one item of section `sec` of classifier `owner` (of `ckind`) */
  def item(owner: Z, sec: String, ckind: AadlSymbolKind.Type): Unit = {
    val start = pos
    if (sec == "modes" || sec == "requires modes") {
      modeItem(owner, sec)
      return
    }
    if (cur().kind != AadlTokenKind.Ident || !la(1).isPunct(":")) {
      damaged(start = start, owner = owner, section = sec, msg = "Expected 'name :'")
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
    if (kind == AadlSymbolKind.Error) {
      damaged(start = start, owner = owner, section = sec, msg = s"Unexpected item in section '$sec'")
      return
    }
    val id = add(kind = kind, name = name, nameSpan = ts(nameTok).span, span = spanFrom(start), owner = owner, section = sec)
    setSym(id, syms.data(id)(refined = refined))
    // the kind words
    val kb = pos
    // (whether the kind words are there: a connection's kind, `flow source|sink|path`, `end to end flow`)
    var kindOk = T
    var flowPaths: Z = 0
    if (kind == AadlSymbolKind.EndToEndFlow) {
      kindOk = isW("end") && laW(1, "to") && laW(2, "end") && laW(3, "flow")
      if (kindOk) {
        advance()
        advance()
        advance()
        advance()
      }
    } else if (kind == AadlSymbolKind.FlowSpec || kind == AadlSymbolKind.FlowImpl) {
      kindOk = isW("flow") && (laW(1, "source") || laW(1, "sink") || laW(1, "path"))
      if (kindOk) {
        advance()
        flowPaths = if (isW("path")) 2 else 1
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
      } else if (c._2 == 0 && kind == AadlSymbolKind.Prototype && (isW("in") || isW("out") || isW("feature"))) {
        // a feature prototype `[in|out] feature`
        if (isW("in") || isW("out")) {
          advance()
        }
        if (isW("feature")) {
          advance()
        }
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
    var ok = T
    if (kind == AadlSymbolKind.Feature || kind == AadlSymbolKind.Subcomponent || kind == AadlSymbolKind.Prototype) {
      // (no classifier read at a boundary: a missing `;` before `flows` or `end` leaves them be)
      val atBoundary: B = atSectionStart() || atEndKw() || atUnitHead()
      if (ops.StringOps(category).endsWith("inverse of")) {
        inverseOf = classifierRef()
        category = ops.StringOps(category).substring(0, category.size - " inverse of".size)
      } else if (cur().kind == AadlTokenKind.Ident && !isW("in") && !isW("applies") && !atBoundary) {
        classifierText = classifierRef()
      }
      // prototype bindings, array dimensions, element implementations
      if (isP("(")) {
        ok = skipBalanced() && ok
      }
      val ab = pos
      while (isP("[")) {
        ok = skipBalanced() && ok
      }
      if (pos > ab) {
        detail = textOf(ab, pos)
      }
      if (isP("(")) {
        ok = skipBalanced() && ok
      }
    } else {
      // a connection's `src -> dst`, a flow's path: as written, up to `{`, `in modes`, or `;`
      if (kind == AadlSymbolKind.Connection) {
        kindOk = pos > kb
      }
      val db = pos
      while (!atEnd() && !isP(";") && !isP("{") && !(isW("in") && laW(1, "modes")) && !atSectionStart() && !atUnitStart()) {
        if (isP("(") || isP("[")) {
          ok = skipBalanced() && ok
        } else {
          advance()
        }
      }
      detail = textOf(db, pos)
      // the shape: a connection `src -> dst` (or `<->`), a flow specification's one or two features, a flow
      // implementation's or end to end flow's path; none for a refinement that only adds properties
      val bad: Z =
        if (!kindOk) kb
        else if (refined && pos == db) -1
        else pathsMismatch(from = db, to = pos, bidi = kind == AadlSymbolKind.Connection, shape =
          if (kind == AadlSymbolKind.Connection) AadlPathShape.Two
          else if (kind == AadlSymbolKind.FlowSpec && flowPaths == 2) AadlPathShape.Two
          else if (kind == AadlSymbolKind.FlowSpec) AadlPathShape.One
          else if (kind == AadlSymbolKind.FlowImpl && flowPaths == 2) AadlPathShape.FlowPathImpl
          else if (kind == AadlSymbolKind.FlowImpl) AadlPathShape.Odd
          else AadlPathShape.EndToEnd)
      if (bad >= 0) {
        val what: String =
          if (!kindOk && kind == AadlSymbolKind.Connection) "a connection kind ('port', 'feature group', 'data access', …)"
          else if (!kindOk && kind == AadlSymbolKind.EndToEndFlow) "'end to end flow'"
          else if (!kindOk) "'flow source', 'flow sink', or 'flow path'"
          else if (kind == AadlSymbolKind.Connection) "'source -> destination'"
          else if (kind == AadlSymbolKind.FlowSpec && flowPaths == 2) "'in_feature -> out_feature'"
          else if (kind == AadlSymbolKind.FlowSpec) "a feature"
          else if (kind == AadlSymbolKind.EndToEndFlow) "an end to end flow path 'a.f -> c -> b.g …'"
          else "a flow path 'a -> b …' (subcomponent flows and connections alternating)"
        err(ts(bad).span, s"Expected $what")
        ok = F
      }
    }
    var listOk = T
    if (isP("{")) {
      advance()
      listOk = propertyList(id)
    }
    if (isW("in") && laW(1, "modes")) {
      val mb = pos
      advance()
      advance()
      if (isP("(")) {
        ok = skipBalanced() && ok
      }
      detail = if (detail == "") textOf(mb, pos) else st"$detail ${textOf(mb, pos)}".render
    }
    if (isP(";")) {
      advance()
    } else if (listOk) {
      errHere("Expected ';'")
      sync(start)
      ok = F
    } else {
      ok = F
    }
    setSym(id, syms.data(id)(span = spanFrom(start), category = category, classifier = classifierText,
      inverseOf = inverseOf, detail = detail, uncertain = !ok))
  }

  /** a mode `m: [initial] mode [{…}];` or a transition `[t:] src -[ triggers ]-> dst [{…}];` */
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
      val id = add(kind = AadlSymbolKind.Mode, name = name, nameSpan = nameSpan, span = spanFrom(start), owner = owner,
        section = sec)
      var listOk = T
      if (isP("{")) {
        advance()
        listOk = propertyList(id)
      }
      if (isP(";")) {
        advance()
      } else if (listOk) {
        errHere("Expected ';'")
        sync(start)
        markUncertain(id)
      }
      setSym(id, syms.data(id)(span = spanFrom(start)))
      return
    }
    // a transition: tokens up to `{` or `;`
    val db = pos
    while (!atEnd() && !isP(";") && !isP("{") && !atSectionStart() && !atUnitStart()) {
      advance()
    }
    if (pos == db || !(isP(";") || isP("{"))) {
      damaged(start = start, owner = owner, section = sec, msg = "Expected a mode or a mode transition")
      return
    }
    val id = add(kind = AadlSymbolKind.ModeTransition, name = name, nameSpan = nameSpan, span = spanFrom(start),
      owner = owner, section = sec)
    setSym(id, syms.data(id)(detail = textOf(db, pos)))
    // the shape `src -[ triggers ]-> dst`
    var close: Z = -1
    if (pos - db >= 6 && ts(db).kind == AadlTokenKind.Ident && ts(db + 1).isPunct("-") && ts(db + 2).isPunct("[")) {
      close = db + 3
      while (close < pos && !ts(close).isPunct("]")) {
        close = close + 1
      }
    }
    if (!(close >= 0 && close + 3 == pos && ts(close + 1).isPunct("->") && ts(close + 2).kind == AadlTokenKind.Ident)) {
      err(ts(db).span, "Expected 'source -[ triggers ]-> destination'")
      markUncertain(id)
    }
    var listOk = T
    if (isP("{")) {
      advance()
      listOk = propertyList(id)
    }
    if (isP(";")) {
      advance()
    } else if (listOk) {
      errHere("Expected ';'")
      sync(start)
      markUncertain(id)
    }
    setSym(id, syms.data(id)(span = spanFrom(start)))
  }

  /** `seq : { c1 : subprogram X; … } [{…}] [in modes (…)];` */
  def callSequence(owner: Z, start: Z, nameTok: Z, refined: B): Unit = {
    if (!isP("{")) {
      damaged(start = start, owner = owner, section = "calls", msg = "Expected '{' starting a call sequence")
      return
    }
    val id = add(kind = AadlSymbolKind.CallSequence, name = ts(nameTok).text, nameSpan = ts(nameTok).span,
      span = spanFrom(start), owner = owner, section = "calls")
    advance()
    var ok = T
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
        val cid = add(kind = AadlSymbolKind.Call, name = ts(cn).text, nameSpan = ts(cn).span, span = spanFrom(cb),
          owner = id, section = "calls")
        setSym(cid, syms.data(cid)(detail = textOf(db, pos)))
        if (isP(";")) {
          advance()
        } else {
          errHere("Expected ';'")
          markUncertain(cid)
          ok = F
        }
        setSym(cid, syms.data(cid)(span = spanFrom(cb)))
      } else {
        damaged(start = cb, owner = id, section = "calls", msg = "Expected a call 'name : subprogram …;'")
        ok = F
      }
    }
    ok = expectP("}") && ok
    var listOk = T
    if (isP("{")) {
      advance()
      listOk = propertyList(id)
    }
    if (isW("in") && laW(1, "modes")) {
      advance()
      advance()
      if (isP("(")) {
        ok = skipBalanced() && ok
      }
    }
    if (listOk) {
      ok = expectP(";") && ok
    } else {
      ok = F
    }
    setSym(id, syms.data(id)(span = spanFrom(start), refined = refined, uncertain = !ok))
  }

  // ------------------------------------------------------------------------------------------------ properties

  /** a `properties` section's associations (owned by `owner`), up to the next section or `end`; `none;` allowed */
  def propertiesSection(owner: Z, sec: String): Unit = {
    while (!atEnd() && !atSectionStart() && !atUnitStart()) {
      if (isW("none") && la(1).isPunct(";")) {
        advance()
        advance()
      } else {
        propertyAssociation(owner, sec)
      }
    }
  }

  /** `{ P => v; Q => w; }` after a feature, subcomponent, connection, mode, transition, or call sequence (the `{`
    * consumed). An unclosed list is reported where a section keyword, `end`, unit start, or item `name :` first on its
    * line shows it (the owner is then uncertain, and its `;` is not looked for). T when it closed. */
  def propertyList(owner: Z): B = {
    while (!atEnd() && !isP("}") && !atSectionStart() && !atUnitStart() && !atItemLine()) {
      propertyAssociation(owner, "properties")
    }
    if (!expectP("}")) {
      markUncertain(owner)
      return F
    }
    return T
  }

  /** an item `name :` first on its line, where a property list or value that lost its closer stops */
  def atItemLine(): B = {
    return cur().kind == AadlTokenKind.Ident && la(1).isPunct(":") && firstOnLine(pos)
  }

  /** `P => v [applies to …] [in binding (…)] [in modes (…)];` with `P` or `S::P`, `=>` or `+=>`, optional `constant`.
    * The value runs to a `;` outside any `[ … ]` (records hold `;`), a `}`, `applies to`, or `in modes`/`in binding`,
    * or to a boundary or item `name :` first on its line (an unclosed bracket, reported); the tail (`applies to`, `in
    * modes`, `in binding`) to a `;`, a `}`, a section or unit start, or an item `name :` first on its line, where a
    * missing `;` is reported and the item is left to its section. */
  def propertyAssociation(owner: Z, sec: String): Unit = {
    val start = pos
    val nb = pos
    val name = qualifiedName()
    if (name == "" || !(isP("=>") || isP("+=>"))) {
      damaged(start = start, owner = owner, section = sec, msg = "Expected a property association 'Name => value;'")
      return
    }
    val nameSpan = spanFrom(nb)
    val op = cur().text
    advance()
    if (isW("constant")) {
      advance()
    }
    val vb = pos
    var parens: Z = 0
    var brackets: Z = 0
    var ok = T
    var done = F
    while (!done && !atEnd()) {
      val level0: B = parens == 0 && brackets == 0
      if (isP(";") && brackets == 0) {
        done = T
      } else if (level0 && (isP("}") || isW("applies") || (isW("in") && (laW(1, "modes") || laW(1, "binding"))) ||
        atSectionStart() || atUnitStart() || (pos > vb && atItemLine()))) {
        done = T
      } else if (!level0 && atLineBoundary()) {
        done = T
      } else if (isP("(")) {
        parens = parens + 1
        advance()
      } else if (isP("[")) {
        brackets = brackets + 1
        advance()
      } else if (isP(")") && parens > 0) {
        parens = parens - 1
        advance()
      } else if (isP("]") && brackets > 0) {
        brackets = brackets - 1
        advance()
      } else {
        advance()
      }
    }
    if (parens > 0 || brackets > 0) {
      err(ts(vb).span, s"Unclosed '${if (parens > 0) "(" else "["}' in the value of '$name'")
      ok = F
    }
    val valueSpan: Span = if (pos > vb) spanFrom(vb) else Span(cur().span.offset, 0)
    // `applies to …`, `in binding (…)`, `in modes (…)`
    val tb = pos
    var tailDone = F
    while (!tailDone && !atEnd() && !isP(";") && !isP("}")) {
      if (isW("in") && (laW(1, "modes") || laW(1, "binding"))) {
        advance()
        advance()
      } else if (isP("(") || isP("[")) {
        ok = skipBalanced() && ok
      } else if (atSectionStart() || atUnitStart() || atItemLine()) {
        // (an item `name :` first on its line ends the tail too: the association lost its `;` and its list its `}`)
        tailDone = T
      } else {
        advance()
      }
    }
    val tail = textOf(tb, pos)
    val id = add(kind = AadlSymbolKind.PropertyAssociation, name = name, nameSpan = nameSpan, span = spanFrom(start),
      owner = owner, section = sec)
    if (isP(";")) {
      advance()
    } else {
      errHere("Expected ';'")
      ok = F
    }
    setSym(id, syms.data(id)(span = spanFrom(start), category = op, detail = tail, valueSpanOpt = Some(valueSpan),
      uncertain = !ok))
  }

  // ------------------------------------------------------------------------------------------------ annexes

  /** `annex Name {** … **} [in modes (…)];` (an unterminated body: the rest of the file, the annex uncertain) */
  def annexDecl(owner: Z, sec: String, kind: AadlSymbolKind.Type): Unit = {
    val start = pos
    advance()
    if (cur().kind != AadlTokenKind.Ident) {
      damaged(start = start, owner = owner, section = sec, msg = "Expected an annex name")
      return
    }
    val nameTok = pos
    advance()
    var body: Option[Span] = None()
    var ok = T
    if (cur().kind == AadlTokenKind.Annex) {
      val b = cur().span
      val closed: B = b.length >= 6 && ops.StringOps(cur().text).endsWith("**}")
      body = Some(Span(b.offset + 3, if (closed) b.length - 6 else if (b.length >= 3) b.length - 3 else 0))
      ok = closed
      advance()
    } else if (!isW("none")) {
      errHere("Expected '{** … **}' or 'none'")
      ok = F
    } else {
      advance()
    }
    if (isW("in") && laW(1, "modes")) {
      advance()
      advance()
      if (isP("(")) {
        ok = skipBalanced() && ok
      }
    }
    ok = expectP(";") && ok
    val id = add(kind = kind, name = ts(nameTok).text, nameSpan = ts(nameTok).span, span = spanFrom(start), owner = owner,
      section = sec)
    setSym(id, syms.data(id)(category = ts(nameTok).text, valueSpanOpt = body, uncertain = !ok))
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
    val sid = add(kind = AadlSymbolKind.PropertySet, name = name, nameSpan = if (pos > nb) spanFrom(nb) else cur().span,
      span = spanFrom(start), owner = -1, section = "")
    if (isW("is")) {
      advance()
    } else {
      errHere("Expected 'is'")
    }
    var done = F
    var closed = F
    while (!done && !atEnd()) {
      if (isW("with")) {
        withClause(sid, "")
      } else if (atEndKw()) {
        endOf(name)
        done = T
        closed = T
      } else if (isW("package") || (isW("property") && laW(1, "set"))) {
        errHere(s"Expected 'end $name;' before the next unit")
        done = T
      } else if (cur().kind == AadlTokenKind.Ident && la(1).isPunct(":")) {
        propertyDecl(sid)
      } else {
        damaged(start = pos, owner = sid, section = "", msg = "Expected a property type, definition, or constant")
      }
    }
    if (!done) {
      errHere(s"Expected 'end $name;' (the file ends first)")
    }
    setSym(sid, syms.data(sid)(span = spanFrom(start), uncertain = !closed || syms.data(sid).uncertain))
  }

  /** `N : type …;`, `N : constant T => v;`, or `N : [inherit] T applies to (…);` (to its `;` outside brackets, or
    * `end` or, outside brackets, the next `N :`, first on its line: record fields `a: T;` are inside parentheses) */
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
    var done = F
    while (!done && !atEnd()) {
      if (depth == 0 && isP(";")) {
        done = T
      } else if (pos > db && firstOnLine(pos) && (atEndKw() || (depth == 0 && cur().kind == AadlTokenKind.Ident &&
        la(1).isPunct(":") && !ts(pos - 1).isPunct("=>")))) {
        done = T
      } else {
        if (isP("(") || isP("[") || isP("{")) {
          depth = depth + 1
        } else if ((isP(")") || isP("]") || isP("}")) && depth > 0) {
          depth = depth - 1
        } else if (isP("=>") && depth == 0 && kind == AadlSymbolKind.PropertyConstant) {
          vb = pos + 1
        }
        advance()
      }
    }
    if (vb >= 0 && pos > vb) {
      valueSpan = Some(spanFrom(vb))
    }
    val id = add(kind = kind, name = ts(nameTok).text, nameSpan = ts(nameTok).span, span = spanFrom(start), owner = owner,
      section = "")
    setSym(id, syms.data(id)(detail = textOf(db, pos), valueSpanOpt = valueSpan))
    if (isP(";")) {
      advance()
    } else {
      errHere("Expected ';'")
      markUncertain(id)
    }
    setSym(id, syms.data(id)(span = spanFrom(start)))
  }
}
