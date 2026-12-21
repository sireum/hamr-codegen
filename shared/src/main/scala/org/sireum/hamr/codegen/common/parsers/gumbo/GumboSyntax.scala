// #Sireum
package org.sireum.hamr.codegen.common.parsers.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span}
import org.sireum.message.Reporter

@enum object GumboClauseKind {
  /** a section: `state`, `functions`, `invariants`, `integration`, `initialize`, `compute`, `monitor` */
  "Section"
  "StateVar"
  "Function"
  "Invariant"
  "Assume"
  "Guarantee"
  /** `modifies a, b;` of `initialize`, `compute`, or a handler */
  "Modifies"
  "Case"
  /** `handle <port> :` (an owner, named by its port) */
  "Handler"
  "InfoFlow"
  /** `alert <guarantee> on <port>;` (named by the guarantee it refers to) */
  "Alert"
  "Composition"
  "ComponentAlias"
  "PortAlias"
  "StateAlias"
  /** `schema { … }` (its elements are `SchemaLabel` and `SchemaRef` clauses it owns) */
  "Schema"
  /** `label <id>` in a schema */
  "SchemaLabel"
  /** a component reference `<id>` or `<id> @ <label>` in a schema (named by the component it refers to) */
  "SchemaRef"
  "Property"
  /** a property binding `at|before|after <id> "…"? : e;` (named by the schema point it refers to) */
  "Binding"
  "Error"
}

/** One clause of a GUMBO annex (`RobustParsers-requirements.md` §7.1). `name` is its id as written (an assume's,
  * guarantee's, invariant's, case's, infoflow's, property's, composition's, or schema label's id; a state variable's,
  * function's, or alias's name), or for a reference-named clause what it refers to (a handler's port, an alert's
  * guarantee, a binding's schema point, a schema reference's component; a section's keyword), at `nameSpan`; `key` is
  * what lookups compare (case-folded in the AADL dialect). `span` is the whole clause, through its `;` (a section,
  * handler, composition, schema, or property through its last clause or `}`). `descriptorSpanOpt` is its descriptor
  * string, quotes included, as written (multi-line, margins and all). `owner` is the clause it is in (a section,
  * handler, composition, schema, or property), -1 for a section or composition. `section` is the section it is in
  * (`compute`, …; `composition` within one). `exprs` are its expressions, opaque: an invariant's, assume's,
  * guarantee's, or binding's predicate; a case's anonymous assume (when written) and guarantee, `caseAssume` telling
  * which; the expressions a `modifies` lists; a function's body. `fromEnds` and `toEnds` are an infoflow's endpoints,
  * each with its span; `refs` are an alert's guarantee and port, a property's parents, an alias's path, a schema
  * reference's component and occurrence label, a function's contract clauses (`reads`, `assume`, `modifies`,
  * `guarantee`, each with its expression's span), each with its span. `detail` is further text as written (a state
  * variable's type, a binding's point `at|before|after`, a function's signature, a schema element's nesting
  * `split.sequence`); `isAbstract` marks an abstract property. `uncertain` marks a clause recovery touched, or one in
  * an annex lexical damage cut short. */
@datatype class GumboClause(val id: Z,
                            val kind: GumboClauseKind.Type,
                            val name: String,
                            val key: String,
                            val nameSpan: Span,
                            val span: Span,
                            val descriptorSpanOpt: Option[Span],
                            val owner: Z,
                            val section: String,
                            val exprs: ISZ[Span],
                            val caseAssume: B,
                            val fromEnds: ISZ[(String, Span)],
                            val toEnds: ISZ[(String, Span)],
                            val refs: ISZ[(String, Span)],
                            val detail: String,
                            val isAbstract: B,
                            val uncertain: B) {

  /** a clause named by its own id (not by what it refers to) */
  @strictpure def hasId: B =
    kind == GumboClauseKind.StateVar || kind == GumboClauseKind.Function || kind == GumboClauseKind.Invariant ||
      kind == GumboClauseKind.Assume || kind == GumboClauseKind.Guarantee || kind == GumboClauseKind.Case ||
      kind == GumboClauseKind.InfoFlow || kind == GumboClauseKind.Composition || kind == GumboClauseKind.ComponentAlias ||
      kind == GumboClauseKind.PortAlias || kind == GumboClauseKind.StateAlias || kind == GumboClauseKind.Property ||
      kind == GumboClauseKind.SchemaLabel
}

/** The clauses of one GUMBO annex (a subclause, or a library when `isLibrary`), at `body` in its host file, read in
  * `dialect`, with the regions recovery skipped and the errors counted (lexical and syntactic). `uncertain`: the annex
  * was cut short by lexical damage in its host (then every clause is uncertain). */
@datatype class GumboAnnex(val body: Span,
                           val dialect: GumboDialect.Type,
                           val isLibrary: B,
                           val clauses: ISZ[GumboClause],
                           val regions: ISZ[Region],
                           val lexErrors: Z,
                           val parseErrors: Z,
                           val uncertain: B) {

  @pure def keyOf(s: String): String = {
    return if (dialect == GumboDialect.Aadl) GumboLexer.lowerAscii(s) else s
  }

  /** the clauses whose own id is `id` (compared as the dialect does; not those named by a reference: alerts, handlers,
    * bindings, schema references), in source order (duplicates included, §4) */
  @pure def clause(id: String): ISZ[GumboClause] = {
    val k = keyOf(id)
    return for (c <- clauses if c.key == k && c.hasId) yield c
  }

  /** the alerts on guarantee `guaranteeId` */
  @pure def alerts(guaranteeId: String): ISZ[GumboClause] = {
    val k = keyOf(guaranteeId)
    return for (c <- clauses if c.key == k && c.kind == GumboClauseKind.Alert) yield c
  }

  /** the handlers of port `port` */
  @pure def handlers(port: String): ISZ[GumboClause] = {
    val k = keyOf(port)
    return for (c <- clauses if c.key == k && c.kind == GumboClauseKind.Handler) yield c
  }

  /** the property bindings at schema point `point` */
  @pure def bindings(point: String): ISZ[GumboClause] = {
    val k = keyOf(point)
    return for (c <- clauses if c.key == k && c.kind == GumboClauseKind.Binding) yield c
  }

  @pure def sectionNamed(name: String): ISZ[GumboClause] = {
    return for (c <- clauses if c.kind == GumboClauseKind.Section && c.key == name) yield c
  }
}

/** The GUMBO structure parser (§7.1; the SysML dialect for §7.11). Sections in the grammar's order, each optional and at
  * most once, compositions repeated at the end (`Gumbo.xtext` at `76a647a`): `state` (`x : T;`), `functions`
  * (`@spec`? `def f[…](…) : T (:= (reads|assume|modifies|guarantee …;)* body)?;`), `invariants` (`inv`),
  * `integration` (`assume`, `guarantee`), `initialize` (`modifies`, `guarantee`, `infoflow`), `compute` (`modifies`,
  * `assume`, `guarantee`, `cases` or `compute_cases` groups of `case`, `handle <port> :` with its own clauses,
  * `infoflow`), `monitor` (`guarantee`, `alert g on p;`), and `composition c { components, ports, state aliases,
  * schema { … } with its labels, references, `split` and `sequence` groups, properties }`. A library (`isLibrary`)
  * holds `functions` only, written after `library` in the SysML dialect. Keywords are contextual: a section keyword
  * starts a section only where a clause can start, or first on its line and not after `.` or `::` (inside an
  * expression, `Mode.Initialize` is a name); clause keywords are compared only where a clause can start (in any case in
  * the AADL dialect). In the AADL dialect, a clause's id or naming reference that is a keyword of the grammar's
  * (`keywords`, in any case) is reported. Expressions are opaque spans up to their `;` (outside any `{ … }`: KerML
  * bodies hold `;`).
  *
  * Recovery envelope (§4). A damaged clause is skipped to its `;`, or up to the next section or clause keyword where a
  * clause can start (counted from the clause's first token, so the keyword where the damage shows is kept), and kept as
  * an `Error` clause with a recovered region; a section out of order or repeated is reported and read. An unclosed
  * `(` or `[` is reported at the `;` or keyword first on its line that shows it, and an unclosed `{` at a keyword first
  * on its line. A composition, schema, or property missing its `}` is reported and uncertain. Lexical damage (an
  * unterminated string, or an unterminated SysML comment) runs to the end of the annex. Never halts: no recursion (a
  * schema's nesting is an explicit counter); linear in the annex's tokens. */
object GumboSyntax {

  val kind: String = "GumboParser"

  val sectionOrder: ISZ[String] = ISZ("state", "functions", "invariants", "integration", "initialize", "compute", "monitor")

  /** the keywords of the GUMBO grammar's lexer, in lower case: the words of `Gumbo.xtext`'s parser rules (at `76a647a`)
    * and of the `Properties.xtext` rules they use (`applies`, `binding`, `classifier`, `constant`, `delta`, `modes`,
    * `reference`); each one, and no other AADL or GUMBO word, is rejected as an id by OSATE 2.17 with that GUMBO build.
    * In the AADL dialect, where keywords match in any case, none of them is an id (`f` is the literal `F`) */
  val keywords: ISZ[String] = ISZ(
    "_", "abstract", "after", "alert", "all", "always", "and", "applies", "assert", "assume", "at", "before",
    "binding", "by", "case", "cases", "classifier", "components", "composition", "compute", "compute_cases",
    "constant", "def", "delta", "do", "else", "eventually", "exists", "f", "f32", "f64", "false", "for", "from",
    "functions", "future", "globally", "guarantee", "halt", "handle", "hasevent", "historically", "if", "implies",
    "in", "infoflow", "initialize", "integration", "inv", "invariant", "invariants", "label", "match", "maysend",
    "modes", "modifies", "monitor", "mustsend", "mut", "nosend", "not", "on", "once", "or", "ports", "property",
    "reads", "reference", "release", "res", "return", "schema", "sequence", "since", "size", "spec", "specializes",
    "split", "state", "t", "to", "tob", "toc", "tof32", "tof64", "tor", "tos16", "tos32", "tos64", "tos8", "tou16",
    "tou32", "tou64", "tou8", "toz", "trigger", "true", "until", "val", "var", "while", "yield")

  val keywordSet: HashSet[String] = HashSet.empty[String] ++ keywords

  @pure def isKeyword(lower: String): B = {
    return keywordSet.contains(lower)
  }

  def parse(source: SourceText, body: Span, dialect: GumboDialect.Type, isLibrary: B, uncertain: B,
            reporter: Reporter): GumboAnnex = {
    val toks = GumboLexer.lex(source = source, body = body, dialect = dialect, reporter = reporter)
    val p = GumboParser(cis = source.cis, ts = toks.tokens, dialect = dialect, pos = 0, lastEnd = body.offset,
      clauses = Buffer.create[GumboClause](), errs = Buffer.create[(Span, String)](), regions = Buffer.create[Region]())
    p.annex(isLibrary)
    val max = ParserLimits.default.maxReported
    var k: Z = 0
    while (k < p.errs.size && k < max) {
      reporter.error(Some(source.pos(p.errs.data(k)._1)), kind, p.errs.data(k)._2)
      k = k + 1
    }
    val clauses: ISZ[GumboClause] = if (uncertain) for (c <- p.clauses.toIS) yield c(uncertain = T) else p.clauses.toIS
    return GumboAnnex(body = body, dialect = dialect, isLibrary = isLibrary, clauses = clauses, regions = p.regions.toIS,
      lexErrors = toks.errorCount, parseErrors = p.errs.size, uncertain = uncertain)
  }
}

@record class GumboParser(val cis: ISZ[C],
                          val ts: ISZ[GumboToken],
                          val dialect: GumboDialect.Type,
                          var pos: Z,
                          var lastEnd: Z,
                          val clauses: Buffer[GumboClause],
                          val errs: Buffer[(Span, String)],
                          val regions: Buffer[Region]) {

  // ------------------------------------------------------------------------------------------------ cursor

  def cur(): GumboToken = {
    return ts(pos)
  }

  def la(k: Z): GumboToken = {
    val i = pos + k
    return if (i < ts.size) ts(i) else ts(ts.size - 1)
  }

  def atEnd(): B = {
    return ts(pos).kind == GumboTokenKind.Eof
  }

  def advance(): Unit = {
    if (!atEnd()) {
      lastEnd = ts(pos).span.end
      pos = pos + 1
    }
  }

  def isKw(k: String): B = {
    return cur().isKw(k)
  }

  def isP(p: String): B = {
    return cur().isPunct(p)
  }

  def spanFrom(k: Z): Span = {
    val b = ts(k).span.offset
    return Span(b, if (lastEnd > b) lastEnd - b else 0)
  }

  def textOf(from: Z, to: Z): String = {
    if (to <= from) {
      return ""
    }
    return conversions.String.fromCis(ops.ISZOps(cis).slice(ts(from).span.offset, ts(to - 1).span.end))
  }

  def errHere(msg: String): Unit = {
    errs.append((cur().span, msg))
  }

  def expectP(p: String): B = {
    if (isP(p)) {
      advance()
      return T
    }
    errHere(s"Expected '$p'")
    return F
  }

  def isName(t: GumboToken): B = {
    return t.kind == GumboTokenKind.Ident || t.kind == GumboTokenKind.Quoted
  }

  /** token `k` is the first on its line (after indentation) */
  def firstOnLine(k: Z): B = {
    var i = ts(k).span.offset - 1
    while (i >= 0 && (cis(i) == ' ' || cis(i) == '\t')) {
      i = i - 1
    }
    return i < 0 || cis(i) == '\n' || cis(i) == '\r'
  }

  // ------------------------------------------------------------------------------------------------ clauses

  /** a new clause; in the AADL dialect, its id or naming reference reported when it is a keyword (a section, schema, or
    * `modifies` is named by its own keyword) */
  def add(kind: GumboClauseKind.Type, name: String, key: String, nameSpan: Span, start: Z, owner: Z, section: String): Z = {
    if (dialect == GumboDialect.Aadl && kind != GumboClauseKind.Section && kind != GumboClauseKind.Schema &&
      kind != GumboClauseKind.Modifies && kind != GumboClauseKind.Error && name != "" && GumboSyntax.isKeyword(key)) {
      errs.append((nameSpan, s"'$name' is a GUMBO keyword, not an id"))
    }
    val id = clauses.size
    clauses.append(GumboClause(id = id, kind = kind, name = name, key = key, nameSpan = nameSpan, span = spanFrom(start),
      descriptorSpanOpt = None(), owner = owner, section = section, exprs = ISZ(), caseAssume = F, fromEnds = ISZ(),
      toEnds = ISZ(), refs = ISZ(), detail = "", isAbstract = F, uncertain = F))
    return id
  }

  def set(id: Z, c: GumboClause): Unit = {
    clauses.data(id) = c
  }

  /** a section keyword at the cursor (`library` only in the SysML dialect) */
  def atSection(): B = {
    return isKw("state") || isKw("functions") || isKw("invariants") || isKw("integration") || isKw("initialize") ||
      isKw("compute") || isKw("monitor") || isKw("composition") || (dialect == GumboDialect.Sysml && isKw("library"))
  }

  /** a clause keyword at the cursor (where recovery stops) */
  def atClause(): B = {
    return isKw("inv") || isKw("assume") || isKw("guarantee") || isKw("case") || isKw("cases") ||
      isKw("compute_cases") || isKw("handle") || isKw("infoflow") || isKw("alert") || isKw("modifies") ||
      isKw("def") || isP("@") || isKw("property") || isKw("abstract") || isKw("at") || isKw("before") ||
      isKw("after") || isKw("components") || isKw("ports") || isKw("schema")
  }

  /** a section or clause keyword inside an expression that starts a new clause: first on its line and not after `.`
    * or `::` (`Mode.Initialize`, `x.monitor` are names) */
  def atKeywordLine(): B = {
    if (!firstOnLine(pos) || (pos > 0 && (ts(pos - 1).isPunct(".") || ts(pos - 1).isPunct("::")))) {
      return F
    }
    return atSection() || atClause()
  }

  /** from the cursor, past the `;` ending the clause that starts at token `itemStart` (outside any `{ … }` opened
    * since), stopping before a section or clause keyword (at the clause's level, or first on its line at any depth) and
    * before an unmatched closer; never before `itemStart`'s own token */
  def sync(itemStart: Z): Unit = {
    val start = pos
    var braces: Z = 0
    var others: Z = 0
    var done = F
    while (!done && !atEnd()) {
      if (pos > itemStart && ((braces + others == 0 && (atSection() || atClause())) || atKeywordLine())) {
        done = T
      } else if (isP("{")) {
        braces = braces + 1
        advance()
      } else if (isP("(") || isP("[")) {
        others = others + 1
        advance()
      } else if (isP("}")) {
        if (braces == 0) {
          done = T
        } else {
          braces = braces - 1
          advance()
        }
      } else if (isP(")") || isP("]")) {
        if (others > 0) {
          others = others - 1
        }
        advance()
      } else if (isP(";") && braces == 0) {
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

  def damaged(start: Z, owner: Z, section: String, msg: String): Unit = {
    errHere(msg)
    sync(start)
    if (pos == start && !atEnd()) {
      advance()
    }
    val id = add(kind = GumboClauseKind.Error, name = "", key = "", nameSpan = Span(ts(start).span.offset, 0),
      start = start, owner = owner, section = section)
    set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
  }

  /** an expression up to `;` (or `,` when `comma`) outside any `{ … }`, not consuming it: (its span, empty if none;
    * whether its brackets closed). An unclosed bracket is reported at the `;` (for `(` and `[`) or the keyword first on
    * its line that shows it. */
  def expr(comma: B): (Span, B) = {
    val b = pos
    var braces: Z = 0
    var others: Z = 0
    var done = F
    while (!done && !atEnd()) {
      val level0: B = braces == 0 && others == 0
      if (braces == 0 && (isP(";") || (comma && level0 && isP(",")))) {
        done = T
      } else if (pos > b && atKeywordLine()) {
        done = T
      } else if (isP("{")) {
        braces = braces + 1
        advance()
      } else if (isP("(") || isP("[")) {
        others = others + 1
        advance()
      } else if (isP("}")) {
        if (braces == 0) {
          done = T
        } else {
          braces = braces - 1
          advance()
        }
      } else if (isP(")") || isP("]")) {
        if (level0) {
          done = T
        } else {
          if (others > 0) {
            others = others - 1
          }
          advance()
        }
      } else {
        advance()
      }
    }
    val closed: B = braces == 0 && others == 0
    if (!closed) {
      errs.append((ts(b).span, "Unclosed bracket in an expression"))
    }
    return (if (pos > b) spanFrom(b) else Span(cur().span.offset, 0), closed)
  }

  /** `<kw> <id> "desc"? : <expr> ;` */
  def specClause(kind: GumboClauseKind.Type, owner: Z, section: String): Z = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = owner, section = section, msg = s"Expected an id after '${ts(start).text}'")
      return -1
    }
    val name = cur().text
    val key = cur().key
    val nameSpan = cur().span
    advance()
    var desc: Option[Span] = None()
    if (cur().kind == GumboTokenKind.Str) {
      desc = Some(cur().span)
      advance()
    }
    if (!isP(":")) {
      damaged(start = start, owner = owner, section = section, msg = "Expected ':'")
      return -1
    }
    advance()
    val e = expr(F)
    val id = add(kind = kind, name = name, key = key, nameSpan = nameSpan, start = start, owner = owner, section = section)
    var ok = e._2
    if (!expectP(";")) {
      ok = F
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, exprs = ISZ(e._1), uncertain = !ok))
    return id
  }

  /** `modifies e, f ;` */
  def modifies(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    val es = Buffer.create[Span]()
    var ok = T
    var more = T
    while (more && !atEnd()) {
      val e = expr(T)
      es.append(e._1)
      ok = ok && e._2
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    val id = add(kind = GumboClauseKind.Modifies, name = "modifies", key = "modifies", nameSpan = ts(start).span,
      start = start, owner = owner, section = section)
    if (!expectP(";")) {
      ok = F
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), exprs = es.toIS, uncertain = !ok))
  }

  /** `case <id> "desc"? : (assume e;)? guarantee e;` */
  def caseClause(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = owner, section = section, msg = "Expected an id after 'case'")
      return
    }
    val nameTok = pos
    advance()
    var desc: Option[Span] = None()
    if (cur().kind == GumboTokenKind.Str) {
      desc = Some(cur().span)
      advance()
    }
    if (!isP(":")) {
      damaged(start = start, owner = owner, section = section, msg = "Expected ':'")
      return
    }
    advance()
    val es = Buffer.create[Span]()
    var hasAssume = F
    var ok = T
    if (isKw("assume")) {
      advance()
      val a = expr(F)
      es.append(a._1)
      hasAssume = T
      ok = expectP(";") && a._2
    }
    if (isKw("guarantee")) {
      advance()
      val g = expr(F)
      es.append(g._1)
      ok = expectP(";") && g._2 && ok
    } else {
      errHere("Expected 'guarantee' in a case")
      ok = F
    }
    val id = add(kind = GumboClauseKind.Case, name = ts(nameTok).text, key = ts(nameTok).key, nameSpan = ts(nameTok).span,
      start = start, owner = owner, section = section)
    if (!ok && !(atSection() || atClause())) {
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, exprs = es.toIS, caseAssume = hasAssume,
      uncertain = !ok))
  }

  /** `(a, b)`: the names in parentheses with their spans, into `out`; F when it is not closed */
  def nameList(out: Buffer[(String, Span)]): B = {
    if (!expectP("(")) {
      return F
    }
    while (!atEnd() && !isP(")") && !isP(";") && !atSection() && !atClause()) {
      if (isName(cur())) {
        out.append((cur().text, cur().span))
        advance()
      } else if (isP(",")) {
        advance()
      } else {
        errHere("Expected a name")
        advance()
      }
    }
    return expectP(")")
  }

  /** `infoflow <id> "desc"? : from (…), to (…);` */
  def infoflow(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = owner, section = section, msg = "Expected an id after 'infoflow'")
      return
    }
    val nameTok = pos
    advance()
    var desc: Option[Span] = None()
    if (cur().kind == GumboTokenKind.Str) {
      desc = Some(cur().span)
      advance()
    }
    if (!isP(":") || !la(1).isKw("from")) {
      damaged(start = start, owner = owner, section = section, msg = "Expected ': from (…), to (…);'")
      return
    }
    advance()
    advance()
    val from = Buffer.create[(String, Span)]()
    val to = Buffer.create[(String, Span)]()
    var ok = nameList(from)
    ok = expectP(",") && ok
    if (isKw("to")) {
      advance()
      ok = nameList(to) && ok
    } else {
      errHere("Expected 'to'")
      ok = F
    }
    ok = expectP(";") && ok
    val id = add(kind = GumboClauseKind.InfoFlow, name = ts(nameTok).text, key = ts(nameTok).key,
      nameSpan = ts(nameTok).span, start = start, owner = owner, section = section)
    if (!ok && !(atSection() || atClause())) {
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, fromEnds = from.toIS, toEnds = to.toIS,
      uncertain = !ok))
  }

  /** `state x : T;` … */
  def stateVar(owner: Z): Unit = {
    val start = pos
    if (!isName(cur()) || !la(1).isPunct(":")) {
      damaged(start = start, owner = owner, section = "state", msg = "Expected 'name : Type;'")
      return
    }
    val nameTok = pos
    advance()
    advance()
    val e = expr(F)
    val id = add(kind = GumboClauseKind.StateVar, name = ts(nameTok).text, key = ts(nameTok).key,
      nameSpan = ts(nameTok).span, start = start, owner = owner, section = "state")
    var ok = e._2
    if (!expectP(";")) {
      ok = F
      sync(start)
    }
    val ty: String = if (e._1.length > 0) conversions.String.fromCis(ops.ISZOps(cis).slice(e._1.offset, e._1.end)) else ""
    set(id, clauses.data(id)(span = spanFrom(start), detail = ty, uncertain = !ok))
  }

  /** `@spec? def f[…](…) : T (:= (reads|assume|modifies|guarantee …;)* body)? ;` */
  def function(owner: Z): Unit = {
    val start = pos
    if (isP("@")) {
      advance()
      if (isName(cur())) {
        advance()
      }
    }
    if (!isKw("def")) {
      damaged(start = start, owner = owner, section = "functions", msg = "Expected 'def'")
      return
    }
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = owner, section = "functions", msg = "Expected a function name after 'def'")
      return
    }
    val nameTok = pos
    advance()
    val sb = pos
    // the signature, up to `:=` or `;`
    var depth: Z = 0
    while (!atEnd() && !(depth == 0 && (isP(":=") || isP(";"))) && !(pos > sb && atKeywordLine())) {
      if (isP("(") || isP("[")) {
        depth = depth + 1
      } else if ((isP(")") || isP("]")) && depth > 0) {
        depth = depth - 1
      }
      advance()
    }
    val sig = textOf(sb, pos)
    var ok = depth == 0
    val es = Buffer.create[Span]()
    val contract = Buffer.create[(String, Span)]()
    if (isP(":=")) {
      advance()
      // the contract clauses, then the body
      while (isKw("reads") || isKw("assume") || isKw("modifies") || isKw("guarantee")) {
        val kw = cur().key
        advance()
        val c = expr(F)
        contract.append((kw, c._1))
        ok = expectP(";") && c._2 && ok
      }
      val bodyE = expr(F)
      es.append(bodyE._1)
      ok = ok && bodyE._2
    }
    val id = add(kind = GumboClauseKind.Function, name = ts(nameTok).text, key = ts(nameTok).key,
      nameSpan = ts(nameTok).span, start = start, owner = owner, section = "functions")
    if (!expectP(";")) {
      ok = F
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), exprs = es.toIS, refs = contract.toIS, detail = sig, uncertain = !ok))
  }

  /** `handle <port> : modifies? assume* guarantee* (cases case+)*` */
  def handler(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = owner, section = "compute", msg = "Expected a port after 'handle'")
      return
    }
    val portTok = pos
    advance()
    if (!isP(":")) {
      damaged(start = start, owner = owner, section = "compute", msg = "Expected ':'")
      return
    }
    advance()
    val id = add(kind = GumboClauseKind.Handler, name = ts(portTok).text, key = ts(portTok).key,
      nameSpan = ts(portTok).span, start = start, owner = owner, section = "compute")
    var done = F
    while (!done && !atEnd()) {
      if (isKw("modifies")) {
        modifies(id, "compute")
      } else if (isKw("assume")) {
        specClause(GumboClauseKind.Assume, id, "compute")
      } else if (isKw("guarantee")) {
        specClause(GumboClauseKind.Guarantee, id, "compute")
      } else if (isKw("cases") || isKw("compute_cases")) {
        advance()
      } else if (isKw("case")) {
        caseClause(id, "compute")
      } else {
        done = T
      }
    }
    set(id, clauses.data(id)(span = spanFrom(start)))
  }

  /** `alert <guarantee> on <port> ;` */
  def alert(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isName(cur()) || !la(1).isKw("on") || !isName(la(2))) {
      damaged(start = start, owner = owner, section = "monitor", msg = "Expected 'alert <guarantee> on <port>;'")
      return
    }
    val g = cur()
    advance()
    advance()
    val p = cur()
    advance()
    val id = add(kind = GumboClauseKind.Alert, name = g.text, key = g.key, nameSpan = g.span, start = start, owner = owner,
      section = "monitor")
    var ok = T
    if (!expectP(";")) {
      ok = F
      sync(start)
    }
    set(id, clauses.data(id)(span = spanFrom(start), refs = ISZ((g.text, g.span), (p.text, p.span)), uncertain = !ok))
  }

  /** `composition c { components … ports … state … schema { … } property* }` */
  def composition(): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start = start, owner = -1, section = "composition", msg = "Expected a composition id")
      return
    }
    val nameTok = pos
    advance()
    val id = add(kind = GumboClauseKind.Composition, name = ts(nameTok).text, key = ts(nameTok).key,
      nameSpan = ts(nameTok).span, start = start, owner = -1, section = "composition")
    if (!expectP("{")) {
      sync(start)
      set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
      return
    }
    var aliasKind: GumboClauseKind.Type = GumboClauseKind.ComponentAlias
    var done = F
    var closed = F
    while (!done && !atEnd()) {
      if (isP("}")) {
        advance()
        done = T
        closed = T
      } else if (isKw("components") || isKw("ports") || (isKw("state") && isName(la(1)) && la(2).isPunct("="))) {
        aliasKind = if (isKw("components")) GumboClauseKind.ComponentAlias else if (isKw("ports")) GumboClauseKind.PortAlias
          else GumboClauseKind.StateAlias
        advance()
      } else if (isKw("schema")) {
        schema(id)
      } else if (isKw("abstract") || isKw("property")) {
        property(id)
      } else if (isName(cur()) && la(1).isPunct("=")) {
        val ab = pos
        val nm = cur()
        advance()
        advance()
        val pb = pos
        while (!atEnd() && !isP(";") && !isP("}") && !(pos > pb && atKeywordLine())) {
          advance()
        }
        val pathSpan: Span = if (pos > pb) spanFrom(pb) else Span(ts(pb).span.offset, 0)
        val path = textOf(pb, pos)
        val aid = add(kind = aliasKind, name = nm.text, key = nm.key, nameSpan = nm.span, start = ab, owner = id,
          section = "composition")
        val ok = expectP(";")
        set(aid, clauses.data(aid)(span = spanFrom(ab), refs = ISZ((path, pathSpan)), uncertain = !ok))
      } else if (atSection()) {
        done = T
      } else {
        damaged(start = pos, owner = id, section = "composition", msg = "Expected an alias, 'schema', or a property")
      }
    }
    if (!closed) {
      errHere(s"Expected '}' closing composition '${ts(nameTok).text}'")
    }
    set(id, clauses.data(id)(span = spanFrom(start), uncertain = !closed))
  }

  /** `schema { … }`: its elements (`label l`, component references `c` or `c @ l`, `split { … , … }`,
    * `sequence { … ; … }`) as `SchemaLabel` and `SchemaRef` clauses with their nesting in `detail`. Checked as
    * `Gumbo.xtext` has it: elements separated by `;` (one may end a list), a split's two or more branches each a
    * `sequence { … }` separated by `,`, no empty group, and `split`, `sequence`, and `label` reserved; only a schema's
    * first error is reported (the rest would echo it), and the schema is then uncertain. */
  def schema(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isP("{")) {
      damaged(start = start, owner = owner, section = "composition", msg = "Expected '{' after 'schema'")
      return
    }
    val id = add(kind = GumboClauseKind.Schema, name = "schema", key = "schema", nameSpan = ts(start).span, start = start,
      owner = owner, section = "composition")
    advance()
    // the groups open, outermost first (an explicit stack: no recursion); per level, the schema's first, whether an
    // element was just read (its separator comes next) and how many it has
    val groups = Buffer.create[String]()
    val afterElem = Buffer.create[B]()
    val counts = Buffer.create[Z]()
    afterElem.append(F)
    counts.append(0)
    var depth: Z = 1
    var ok = T
    var unclosed = F

    // (the first error of a schema is reported, the rest would be its echo; the schema is then uncertain)
    def schemaErr(msg: String): Unit = {
      if (ok) {
        errHere(msg)
      }
      ok = F
    }

    while (depth > 0 && !atEnd()) {
      val top = depth - 1
      val inSplit: B = groups.size > 0 && groups.data(groups.size - 1) == "split"
      val sep: String = if (inSplit) "," else ";"
      if (isP("}")) {
        if (inSplit && counts.data(top) < 2) {
          schemaErr("Expected at least two 'sequence { … }' branches in a split")
        } else if (counts.data(top) == 0) {
          schemaErr("Expected a schema element")
        }
        depth = depth - 1
        if (groups.size > 0) {
          groups.len = groups.size - 1
        }
        afterElem.len = afterElem.size - 1
        counts.len = counts.size - 1
        advance()
        if (depth > 0) {
          // (the group just closed is an element of the level around it)
          afterElem.data(depth - 1) = T
          counts.data(depth - 1) = counts.data(depth - 1) + 1
        }
      } else if (isP(";") || isP(",")) {
        if (cur().text != sep) {
          schemaErr(if (inSplit) "Expected ',' between the branches of a split" else "Expected ';' between schema elements")
        } else if (!afterElem.data(top)) {
          schemaErr("Expected a schema element")
        }
        afterElem.data(top) = F
        advance()
      } else if (atKeywordLine() || isKw("property") || isKw("abstract")) {
        unclosed = T
        depth = 0
      } else {
        // an element: a separator must come before it, and a split's branches are sequences
        if (afterElem.data(top)) {
          schemaErr(s"Expected '$sep' before '${cur().text}'")
        }
        if (inSplit && !isKw("sequence")) {
          schemaErr("Expected 'sequence { … }' (a split's branches are sequences)")
        }
        if ((isKw("split") || isKw("sequence")) && la(1).isPunct("{")) {
          groups.append(cur().key)
          afterElem.append(F)
          counts.append(0)
          depth = depth + 1
          advance()
          advance()
        } else if (isKw("split") || isKw("sequence") || (isKw("label") && !isName(la(1)))) {
          // (reserved words: not component references)
          schemaErr(s"Expected '${if (isKw("label")) "label <id>" else "{"}' after '${cur().text}'")
          advance()
          afterElem.data(top) = T
          counts.data(top) = counts.data(top) + 1
        } else if (isKw("label")) {
          val lb = pos
          advance()
          val l = cur()
          advance()
          val lid = add(kind = GumboClauseKind.SchemaLabel, name = l.text, key = l.key, nameSpan = l.span, start = lb,
            owner = id, section = "composition")
          set(lid, clauses.data(lid)(detail = st"${(groups.toIS, ".")}".render))
          afterElem.data(top) = T
          counts.data(top) = counts.data(top) + 1
        } else if (isName(cur())) {
          val rb = pos
          val c = cur()
          advance()
          var refs = ISZ[(String, Span)]((c.text, c.span))
          if (isP("@") && isName(la(1))) {
            advance()
            refs = refs :+ ((cur().text, cur().span))
            advance()
          }
          val rid = add(kind = GumboClauseKind.SchemaRef, name = c.text, key = c.key, nameSpan = c.span, start = rb,
            owner = id, section = "composition")
          set(rid, clauses.data(rid)(refs = refs, detail = st"${(groups.toIS, ".")}".render))
          afterElem.data(top) = T
          counts.data(top) = counts.data(top) + 1
        } else {
          schemaErr(s"Unexpected '${cur().text}' in a schema")
          advance()
        }
      }
    }
    if (depth > 0 || unclosed) {
      errHere("Expected '}' closing the schema")
      ok = F
    }
    set(id, clauses.data(id)(span = spanFrom(start), uncertain = !ok))
  }

  /** `abstract? property p (:>|specializes a, b)? "desc"? { (at|before|after x "desc"? : e;)* }` */
  def property(owner: Z): Unit = {
    val start = pos
    var isAbstract = F
    if (isKw("abstract")) {
      isAbstract = T
      advance()
    }
    if (!isKw("property") || !isName(la(1))) {
      damaged(start = start, owner = owner, section = "composition", msg = "Expected 'property <id>'")
      return
    }
    advance()
    val nameTok = pos
    advance()
    val parents = Buffer.create[(String, Span)]()
    if (isP(":>") || isKw("specializes")) {
      advance()
      var more = T
      while (more && isName(cur())) {
        parents.append((cur().text, cur().span))
        advance()
        if (isP(",")) {
          advance()
        } else {
          more = F
        }
      }
    }
    var desc: Option[Span] = None()
    if (cur().kind == GumboTokenKind.Str) {
      desc = Some(cur().span)
      advance()
    }
    val id = add(kind = GumboClauseKind.Property, name = ts(nameTok).text, key = ts(nameTok).key,
      nameSpan = ts(nameTok).span, start = start, owner = owner, section = "composition")
    set(id, clauses.data(id)(isAbstract = isAbstract, refs = parents.toIS, descriptorSpanOpt = desc))
    if (!expectP("{")) {
      sync(start)
      set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
      return
    }
    while (!atEnd() && !isP("}") && !atSection() && !isKw("property") && !isKw("abstract")) {
      val bb = pos
      if ((isKw("at") || isKw("before") || isKw("after")) && isName(la(1))) {
        val point = cur().key
        advance()
        val nt = cur()
        advance()
        var bdesc: Option[Span] = None()
        if (cur().kind == GumboTokenKind.Str) {
          bdesc = Some(cur().span)
          advance()
        }
        if (!isP(":")) {
          damaged(start = bb, owner = id, section = "composition", msg = "Expected ':'")
        } else {
          advance()
          val e = expr(F)
          val bid = add(kind = GumboClauseKind.Binding, name = nt.text, key = nt.key, nameSpan = nt.span, start = bb,
            owner = id, section = "composition")
          var ok = e._2
          if (!expectP(";")) {
            ok = F
            sync(bb)
          }
          set(bid, clauses.data(bid)(span = spanFrom(bb), descriptorSpanOpt = bdesc, exprs = ISZ(e._1), detail = point,
            uncertain = !ok))
        }
      } else {
        damaged(start = bb, owner = id, section = "composition", msg = "Expected a binding 'at|before|after <id> : e;'")
      }
    }
    val closed = expectP("}")
    set(id, clauses.data(id)(span = spanFrom(start), uncertain = !closed))
  }

  // ------------------------------------------------------------------------------------------------ the annex

  def annex(isLibrary: B): Unit = {
    var lastSection: Z = -1
    var seen = ISZ[String]()
    if (dialect == GumboDialect.Sysml) {
      // (a SysML library is written `library functions …`; a subclause has no `library`)
      if (isKw("library")) {
        if (!isLibrary) {
          errHere("Unexpected 'library' in a GUMBO subclause")
        }
        advance()
      } else if (isLibrary) {
        errHere("Expected 'library' starting a GUMBO library")
      }
    }
    while (!atEnd()) {
      if (isKw("composition")) {
        composition()
        lastSection = GumboSyntax.sectionOrder.size
      } else if (atSection() && !isKw("library")) {
        val w = cur().key
        val start = pos
        val order = ops.ISZOps(GumboSyntax.sectionOrder).indexOf(w)
        if (ops.ISZOps(seen).contains(w)) {
          errHere(s"Section '${cur().text}' appears twice")
        } else if (order < lastSection) {
          errHere(s"Section '${cur().text}' is out of order (state, functions, invariants, integration, initialize, compute, monitor, compositions)")
        } else if (isLibrary && w != "functions") {
          errHere(s"A GUMBO library holds only 'functions', found '${cur().text}'")
        }
        seen = seen :+ w
        if (order > lastSection) {
          lastSection = order
        }
        advance()
        val sid = add(kind = GumboClauseKind.Section, name = ts(start).text, key = w, nameSpan = ts(start).span,
          start = start, owner = -1, section = w)
        section(sid, w)
        set(sid, clauses.data(sid)(span = spanFrom(start)))
      } else {
        damaged(start = pos, owner = -1, section = "", msg = "Expected a GUMBO section")
      }
    }
  }

  /** the clauses of section `w` (its keyword consumed), up to the next section */
  def section(sid: Z, w: String): Unit = {
    var done = F
    while (!done && !atEnd()) {
      if (atSection()) {
        done = T
      } else if (w == "state") {
        stateVar(sid)
      } else if (w == "functions") {
        function(sid)
      } else if (w == "invariants" && isKw("inv")) {
        specClause(GumboClauseKind.Invariant, sid, w)
      } else if ((w == "integration" || w == "initialize" || w == "compute" || w == "monitor") && isKw("guarantee")) {
        specClause(GumboClauseKind.Guarantee, sid, w)
      } else if ((w == "integration" || w == "compute") && isKw("assume")) {
        specClause(GumboClauseKind.Assume, sid, w)
      } else if ((w == "initialize" || w == "compute") && isKw("modifies")) {
        modifies(sid, w)
      } else if ((w == "initialize" || w == "compute") && isKw("infoflow")) {
        infoflow(sid, w)
      } else if (w == "compute" && (isKw("cases") || isKw("compute_cases"))) {
        advance()
      } else if (w == "compute" && isKw("case")) {
        caseClause(sid, w)
      } else if (w == "compute" && isKw("handle")) {
        handler(sid)
      } else if (w == "monitor" && isKw("alert")) {
        alert(sid)
      } else {
        damaged(start = pos, owner = sid, section = w, msg = s"Unexpected '${cur().text}' in section '$w'")
      }
    }
  }
}
