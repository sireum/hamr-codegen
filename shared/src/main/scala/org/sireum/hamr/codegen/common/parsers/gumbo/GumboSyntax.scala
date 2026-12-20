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
  "Alert"
  "Composition"
  "ComponentAlias"
  "PortAlias"
  "StateAlias"
  /** `schema { … }` (its elements kept in `detail`) */
  "Schema"
  "Property"
  /** a property binding `at|before|after <id> "…"? : e;` */
  "Binding"
  "Error"
}

/** One clause of a GUMBO annex (`RobustParsers-requirements.md` §7.1). `name` is its id as written (an assume's,
  * guarantee's, invariant's, case's, infoflow's, property's, or binding's id; a state variable's, function's, or
  * alias's name; a handler's port; an alert's guarantee id; a section's keyword), at `nameSpan`; `key` is what lookups
  * compare (case-folded in the AADL dialect). `span` is the whole clause, through its `;` (a section, handler,
  * composition, schema, or property through its last clause or `}`). `descriptorSpanOpt` is its descriptor string,
  * quotes included, as written (multi-line, margins and all). `owner` is the clause it is in (a section, handler,
  * composition, or property), -1 for a section. `section` is the section it is in (`compute`, …; `composition` within
  * one). `exprs` are its expressions, opaque: an invariant's, assume's, guarantee's, or binding's predicate; a case's
  * anonymous assume (when written) and guarantee, `caseAssume` telling which; the expressions a `modifies` lists; a
  * function's body. `fromEnds` and `toEnds` are an infoflow's endpoints, each with its span; `refs` are an alert's
  * guarantee and port, a property's parents, an alias's path, each with its span. `detail` is further text as written
  * (a state variable's type, a binding's point `at|before|after`, a function's signature, a schema's elements);
  * `isAbstract` marks an abstract property. `uncertain` marks a clause recovery touched. */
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
                            val uncertain: B)

/** The clauses of one GUMBO annex (a subclause, or a library when `isLibrary`), at `body` in its host file, read in
  * `dialect`, with the regions recovery skipped and the errors counted (lexical and syntactic). */
@datatype class GumboAnnex(val body: Span,
                           val dialect: GumboDialect.Type,
                           val isLibrary: B,
                           val clauses: ISZ[GumboClause],
                           val regions: ISZ[Region],
                           val lexErrors: Z,
                           val parseErrors: Z) {

  /** the clauses whose id is `id` (compared as the dialect does), in source order (duplicates included, §4) */
  @pure def clause(id: String): ISZ[GumboClause] = {
    val k: String = if (dialect == GumboDialect.Aadl) GumboLexer.lowerAscii(id) else id
    return for (c <- clauses if c.key == k && c.kind != GumboClauseKind.Section && c.kind != GumboClauseKind.Modifies) yield c
  }

  @pure def sectionNamed(name: String): ISZ[GumboClause] = {
    return for (c <- clauses if c.kind == GumboClauseKind.Section && c.key == name) yield c
  }
}

/** The GUMBO structure parser (§7.1; the SysML dialect for §7.11). Sections in the grammar's order, each optional and at
  * most once, compositions repeated at the end (`Gumbo.xtext` at `76a647a`): `state` (`x : T;`), `functions`
  * (`@spec`? `def f[…](…) : T (:= (reads|assume|modifies|guarantee …;)* body)?;`), `invariants` (`inv`), `integration` (`assume`, `guarantee`),
  * `initialize` (`modifies`, `guarantee`, `infoflow`), `compute` (`modifies`, `assume`, `guarantee`, `cases` or
  * `compute_cases` groups of `case`, `handle <port> :` with its own clauses, `infoflow`), `monitor` (`guarantee`,
  * `alert g on p;`), and `composition c { components, ports, state aliases, schema { … }, properties }`. A library
  * (`isLibrary`) holds `functions` only (the SysML dialect writes `library` before it). Keywords are contextual: they
  * are compared only where a clause or section can start (in any case in the AADL dialect). Expressions are opaque,
  * balanced spans up to their `;`.
  *
  * Recovery envelope (§4). A damaged clause is skipped to its `;` (at its own bracket depth), or up to the next
  * section or clause keyword, and kept as an `Error` clause with a recovered region; a section out of order or
  * repeated is reported and read. Lexical damage (an unterminated string, or an unterminated SysML comment) runs to the end of the
  * annex. Never halts: no recursion; linear in the annex's tokens. */
object GumboSyntax {

  val kind: String = "GumboParser"

  val sectionOrder: ISZ[String] = ISZ("state", "functions", "invariants", "integration", "initialize", "compute", "monitor")

  def parse(source: SourceText, body: Span, dialect: GumboDialect.Type, isLibrary: B, reporter: Reporter): GumboAnnex = {
    val toks = GumboLexer.lex(source, body, dialect, reporter)
    val p = GumboParser(cis = source.cis, ts = toks.tokens, pos = 0, lastEnd = body.offset,
      clauses = Buffer.create[GumboClause](), errs = Buffer.create[(Span, String)](), regions = Buffer.create[Region]())
    p.annex(isLibrary)
    val max = ParserLimits.default.maxReported
    var k: Z = 0
    while (k < p.errs.size && k < max) {
      reporter.error(Some(source.pos(p.errs.data(k)._1)), kind, p.errs.data(k)._2)
      k = k + 1
    }
    return GumboAnnex(body = body, dialect = dialect, isLibrary = isLibrary, clauses = p.clauses.toIS,
      regions = p.regions.toIS, lexErrors = toks.errorCount, parseErrors = p.errs.size)
  }
}

@record class GumboParser(val cis: ISZ[C],
                          val ts: ISZ[GumboToken],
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

  // ------------------------------------------------------------------------------------------------ clauses

  def add(kind: GumboClauseKind.Type, name: String, key: String, nameSpan: Span, start: Z, owner: Z, section: String): Z = {
    val id = clauses.size
    clauses.append(GumboClause(id = id, kind = kind, name = name, key = key, nameSpan = nameSpan, span = spanFrom(start),
      descriptorSpanOpt = None(), owner = owner, section = section, exprs = ISZ(), caseAssume = F, fromEnds = ISZ(),
      toEnds = ISZ(), refs = ISZ(), detail = "", isAbstract = F, uncertain = F))
    return id
  }

  def set(id: Z, c: GumboClause): Unit = {
    clauses.data(id) = c
  }

  /** the end of clause `id` is here */
  def close(id: Z, start: Z): Unit = {
    set(id, clauses.data(id)(span = spanFrom(start)))
  }

  /** a section keyword at the cursor */
  def atSection(): B = {
    return isKw("state") || isKw("functions") || isKw("invariants") || isKw("integration") || isKw("initialize") ||
      isKw("compute") || isKw("monitor") || isKw("composition") || isKw("library")
  }

  /** a clause keyword at the cursor (where recovery stops) */
  def atClause(): B = {
    return isKw("inv") || isKw("assume") || isKw("guarantee") || isKw("case") || isKw("cases") ||
      isKw("compute_cases") || isKw("handle") || isKw("infoflow") || isKw("alert") || isKw("modifies") ||
      isKw("def") || isP("@") || isKw("property") || isKw("abstract") || isKw("at") || isKw("before") ||
      isKw("after") || isKw("components") || isKw("ports") || isKw("schema")
  }

  /** past the next `;` at this bracket depth, stopping before a section or clause keyword, or an unmatched closer */
  def sync(): Unit = {
    val start = pos
    var depth: Z = 0
    var done = F
    while (!done && !atEnd()) {
      if (depth == 0 && pos > start && (atSection() || atClause())) {
        done = T
      } else if (isP("(") || isP("[") || isP("{")) {
        depth = depth + 1
        advance()
      } else if (isP(")") || isP("]") || isP("}")) {
        if (depth == 0) {
          done = T
        } else {
          depth = depth - 1
          advance()
        }
      } else if (isP(";") && depth == 0) {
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
    sync()
    if (pos == start && !atEnd()) {
      advance()
    }
    val id = add(GumboClauseKind.Error, "", "", Span(ts(start).span.offset, 0), start, owner, section)
    set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
  }

  /** an expression up to `;` (or `,` when `comma`) at depth 0, not consuming it; its span (empty if none) */
  def expr(comma: B): Span = {
    val b = pos
    var depth: Z = 0
    var done = F
    while (!done && !atEnd()) {
      if (depth == 0 && (isP(";") || (comma && isP(",")))) {
        done = T
      } else if (isP("(") || isP("[") || isP("{")) {
        depth = depth + 1
        advance()
      } else if (isP(")") || isP("]") || isP("}")) {
        if (depth == 0) {
          done = T
        } else {
          depth = depth - 1
          advance()
        }
      } else if (depth == 0 && atSection()) {
        done = T
      } else {
        advance()
      }
    }
    return if (pos > b) spanFrom(b) else Span(cur().span.offset, 0)
  }

  /** `<kw> <id> "desc"? : <expr> ;` (an id-less form when `anonymous`: `<kw> <expr> ;`) */
  def specClause(kind: GumboClauseKind.Type, owner: Z, section: String, anonymous: B): Z = {
    val start = pos
    advance()
    var name: String = ""
    var key: String = ""
    var nameSpan = Span(cur().span.offset, 0)
    var desc: Option[Span] = None()
    if (!anonymous) {
      if (!isName(cur())) {
        damaged(start, owner, section, s"Expected an id after '${ts(start).text}'")
        return -1
      }
      name = cur().text
      key = cur().key
      nameSpan = cur().span
      advance()
      if (cur().kind == GumboTokenKind.Str) {
        desc = Some(cur().span)
        advance()
      }
      if (!isP(":")) {
        damaged(start, owner, section, "Expected ':'")
        return -1
      }
      advance()
    }
    val e = expr(F)
    val id = add(kind, name, key, nameSpan, start, owner, section)
    if (!expectP(";")) {
      set(id, clauses.data(id)(uncertain = T))
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, exprs = ISZ(e)))
    return id
  }

  /** `modifies e, f ;` */
  def modifies(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    val es = Buffer.create[Span]()
    var more = T
    while (more && !atEnd()) {
      es.append(expr(T))
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    val id = add(GumboClauseKind.Modifies, "modifies", "modifies", ts(start).span, start, owner, section)
    if (!expectP(";")) {
      set(id, clauses.data(id)(uncertain = T))
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), exprs = es.toIS))
  }

  /** `case <id> "desc"? : (assume e;)? guarantee e;` */
  def caseClause(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start, owner, section, "Expected an id after 'case'")
      return
    }
    val nameTok = pos
    advance()
    var desc: Option[Span] = None()
    if (cur().kind == GumboTokenKind.Str) {
      desc = Some(cur().span)
      advance()
    }
    if (!expectP(":")) {
      damaged(start, owner, section, "Expected ':'")
      return
    }
    val es = Buffer.create[Span]()
    var hasAssume = F
    if (isKw("assume")) {
      advance()
      es.append(expr(F))
      hasAssume = T
      expectP(";")
    }
    var ok = T
    if (isKw("guarantee")) {
      advance()
      es.append(expr(F))
      ok = expectP(";")
    } else {
      errHere("Expected 'guarantee' in a case")
      ok = F
    }
    val id = add(GumboClauseKind.Case, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, owner, section)
    if (!ok) {
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, exprs = es.toIS, caseAssume = hasAssume,
      uncertain = !ok))
  }

  /** `(a, b)`: the names in parentheses with their spans */
  def nameList(): ISZ[(String, Span)] = {
    val r = Buffer.create[(String, Span)]()
    if (!expectP("(")) {
      return r.toIS
    }
    while (!atEnd() && !isP(")") && !isP(";")) {
      if (isName(cur())) {
        r.append((cur().text, cur().span))
        advance()
      } else if (isP(",")) {
        advance()
      } else {
        errHere("Expected a name")
        advance()
      }
    }
    expectP(")")
    return r.toIS
  }

  /** `infoflow <id> "desc"? : from (…), to (…);` */
  def infoflow(owner: Z, section: String): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start, owner, section, "Expected an id after 'infoflow'")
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
      damaged(start, owner, section, "Expected ': from (…), to (…);'")
      return
    }
    advance()
    advance()
    val from = nameList()
    expectP(",")
    var to = ISZ[(String, Span)]()
    if (isKw("to")) {
      advance()
      to = nameList()
    } else {
      errHere("Expected 'to'")
    }
    val ok = expectP(";")
    val id = add(GumboClauseKind.InfoFlow, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, owner, section)
    if (!ok) {
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), descriptorSpanOpt = desc, fromEnds = from, toEnds = to,
      uncertain = !ok))
  }

  /** `state x : T;` … */
  def stateVar(owner: Z): Unit = {
    val start = pos
    if (!isName(cur()) || !la(1).isPunct(":")) {
      damaged(start, owner, "state", "Expected 'name : Type;'")
      return
    }
    val nameTok = pos
    advance()
    advance()
    val tb = pos
    expr(F)
    val id = add(GumboClauseKind.StateVar, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, owner, "state")
    val ok = expectP(";")
    if (!ok) {
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), detail = textOf(tb, pos - (if (ok) 1 else 0)), uncertain = !ok))
  }

  /** `@spec? def f[…](…) : T (:= (reads|requires|modifies|guarantee …;)* body)? ;` */
  def function(owner: Z): Unit = {
    val start = pos
    if (isP("@")) {
      advance()
      if (isName(cur())) {
        advance()
      }
    }
    if (!isKw("def")) {
      damaged(start, owner, "functions", "Expected 'def'")
      return
    }
    advance()
    if (!isName(cur())) {
      damaged(start, owner, "functions", "Expected a function name after 'def'")
      return
    }
    val nameTok = pos
    advance()
    val sb = pos
    // the signature, up to `:=` or `;`
    var depth: Z = 0
    while (!atEnd() && !(depth == 0 && (isP(":=") || isP(";"))) && !(depth == 0 && atSection())) {
      if (isP("(") || isP("[")) {
        depth = depth + 1
      } else if ((isP(")") || isP("]")) && depth > 0) {
        depth = depth - 1
      }
      advance()
    }
    val sig = textOf(sb, pos)
    val es = Buffer.create[Span]()
    if (isP(":=")) {
      advance()
      // the contract clauses, then the body
      while (isKw("reads") || isKw("assume") || isKw("modifies") || isKw("guarantee")) {
        advance()
        expr(F)
        expectP(";")
      }
      es.append(expr(F))
    }
    val id = add(GumboClauseKind.Function, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, owner, "functions")
    val ok = expectP(";")
    if (!ok) {
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), exprs = es.toIS, detail = sig, uncertain = !ok))
  }

  /** `handle <port> : modifies? assume* guarantee* (cases case+)*` */
  def handler(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start, owner, "compute", "Expected a port after 'handle'")
      return
    }
    val portTok = pos
    advance()
    if (!expectP(":")) {
      damaged(start, owner, "compute", "Expected ':'")
      return
    }
    val id = add(GumboClauseKind.Handler, ts(portTok).text, ts(portTok).key, ts(portTok).span, start, owner, "compute")
    var done = F
    while (!done && !atEnd()) {
      if (isKw("modifies")) {
        modifies(id, "compute")
      } else if (isKw("assume")) {
        specClause(GumboClauseKind.Assume, id, "compute", F)
      } else if (isKw("guarantee")) {
        specClause(GumboClauseKind.Guarantee, id, "compute", F)
      } else if (isKw("cases") || isKw("compute_cases")) {
        advance()
      } else if (isKw("case")) {
        caseClause(id, "compute")
      } else {
        done = T
      }
    }
    close(id, start)
  }

  /** `alert <guarantee> on <port> ;` */
  def alert(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isName(cur()) || !la(1).isKw("on") || !isName(la(2))) {
      damaged(start, owner, "monitor", "Expected 'alert <guarantee> on <port>;'")
      return
    }
    val g = cur()
    advance()
    advance()
    val p = cur()
    advance()
    val id = add(GumboClauseKind.Alert, g.text, g.key, g.span, start, owner, "monitor")
    val ok = expectP(";")
    if (!ok) {
      sync()
    }
    set(id, clauses.data(id)(span = spanFrom(start), refs = ISZ((g.text, g.span), (p.text, p.span)), uncertain = !ok))
  }

  /** `composition c { components … ports … state … schema { … } property* }` */
  def composition(): Unit = {
    val start = pos
    advance()
    if (!isName(cur())) {
      damaged(start, -1, "composition", "Expected a composition id")
      return
    }
    val nameTok = pos
    advance()
    val id = add(GumboClauseKind.Composition, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, -1, "composition")
    if (!expectP("{")) {
      sync()
      set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
      return
    }
    var aliasKind: GumboClauseKind.Type = GumboClauseKind.ComponentAlias
    var done = F
    while (!done && !atEnd()) {
      if (isP("}")) {
        advance()
        done = T
      } else if (isKw("components") || isKw("ports") || (isKw("state") && la(1).kind != GumboTokenKind.Punct)) {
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
        while (!atEnd() && !isP(";") && !isP("}")) {
          advance()
        }
        val aid = add(aliasKind, nm.text, nm.key, nm.span, ab, id, "composition")
        val path = textOf(pb, pos)
        val ok = expectP(";")
        set(aid, clauses.data(aid)(span = spanFrom(ab), refs = ISZ((path, if (pos > pb) Span(ts(pb).span.offset, ts(pos - 1).span.offset - ts(pb).span.offset) else Span(ts(pb).span.offset, 0))),
          uncertain = !ok))
      } else if (atSection() && !isKw("state")) {
        errHere("Expected '}' closing the composition")
        done = T
      } else {
        damaged(pos, id, "composition", "Expected an alias, 'schema', or a property")
      }
    }
    set(id, clauses.data(id)(span = spanFrom(start)))
  }

  /** `schema { … }`: kept whole, its elements as written in `detail` */
  def schema(owner: Z): Unit = {
    val start = pos
    advance()
    if (!isP("{")) {
      damaged(start, owner, "composition", "Expected '{' after 'schema'")
      return
    }
    val bb = pos
    var depth: Z = 0
    var first = T
    while (!atEnd() && (first || depth > 0)) {
      first = F
      if (isP("{")) {
        depth = depth + 1
      } else if (isP("}")) {
        depth = depth - 1
      }
      advance()
      if (depth > 0 && (isKw("property") || isKw("abstract"))) {
        errHere("Expected '}' closing the schema")
        depth = 0
      }
    }
    val id = add(GumboClauseKind.Schema, "schema", "schema", ts(start).span, start, owner, "composition")
    set(id, clauses.data(id)(span = spanFrom(start), detail = textOf(bb, pos)))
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
      damaged(start, owner, "composition", "Expected 'property <id>'")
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
    val id = add(GumboClauseKind.Property, ts(nameTok).text, ts(nameTok).key, ts(nameTok).span, start, owner, "composition")
    set(id, clauses.data(id)(isAbstract = isAbstract, refs = parents.toIS, descriptorSpanOpt = desc))
    if (!expectP("{")) {
      sync()
      set(id, clauses.data(id)(span = spanFrom(start), uncertain = T))
      return
    }
    while (!atEnd() && !isP("}") && !(atSection() && !isKw("state"))) {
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
        if (!expectP(":")) {
          damaged(bb, id, "composition", "Expected ':'")
        } else {
          val e = expr(F)
          val bid = add(GumboClauseKind.Binding, nt.text, nt.key, nt.span, bb, id, "composition")
          val ok = expectP(";")
          if (!ok) {
            sync()
          }
          set(bid, clauses.data(bid)(span = spanFrom(bb), descriptorSpanOpt = bdesc, exprs = ISZ(e), detail = point,
            uncertain = !ok))
        }
      } else {
        damaged(bb, id, "composition", "Expected a binding 'at|before|after <id> : e;'")
      }
    }
    expectP("}")
    set(id, clauses.data(id)(span = spanFrom(start)))
  }

  // ------------------------------------------------------------------------------------------------ the annex

  def annex(isLibrary: B): Unit = {
    var lastSection: Z = -1
    var seen = ISZ[String]()
    if (isLibrary && isKw("library")) {
      advance()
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
        val sid = add(GumboClauseKind.Section, ts(start).text, w, ts(start).span, start, -1, w)
        section(sid, w)
        close(sid, start)
      } else {
        damaged(pos, -1, "", "Expected a GUMBO section")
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
        specClause(GumboClauseKind.Invariant, sid, w, F)
      } else if ((w == "integration" || w == "initialize" || w == "compute" || w == "monitor") && isKw("guarantee")) {
        specClause(GumboClauseKind.Guarantee, sid, w, F)
      } else if ((w == "integration" || w == "compute") && isKw("assume")) {
        specClause(GumboClauseKind.Assume, sid, w, F)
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
        damaged(pos, sid, w, s"Unexpected '${cur().text}' in section '$w'")
      }
    }
  }
}
