// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

/** Phase 0 spike: item-level Rust/Verus parser (RobustParsers-requirements.md §5, §11 Phase 0).
  * It parses items, signatures, fields, impls, traits, modules, `verus!` bodies (transparently,
  * in Verus mode), Verus signature specs, and `#[verus_spec(…)]` clause lists, and attaches GUMBO
  * comments, markers, and GUMBOX doc ids. Function bodies, initializers, and expressions are kept
  * as token trees (Phase 1 parses them). Never halts: delimiters are matched in one linear pre-pass
  * that tolerates missing and mismatched delimiters, every loop advances, and an item that cannot
  * be parsed becomes an `Error` item up to the next item boundary. */
object RustItemParser {

  val kind: String = "RustItemParser"

  /** Spec keywords that start a clause after a signature (§5.3) or inside `#[verus_spec]`. */
  val specKeywords: ISZ[String] = ISZ("requires", "recommends", "ensures", "default_ensures", "returns",
    "decreases", "opens_invariants", "no_unwind", "invariant", "invariant_except_break", "invariant_ensures",
    "with", "by", "atomically")

  val itemStartKeywords: ISZ[String] = ISZ("fn", "struct", "enum", "union", "impl", "trait", "mod", "use",
    "extern", "const", "static", "type", "pub", "macro_rules", "verus", "unsafe", "async", "spec", "proof",
    "exec", "axiom", "open", "closed", "uninterp", "broadcast", "assume_specification", "global", "tracked",
    "ghost")

  val syntheticIds: ISZ[String] = ISZ("AADL_Requirement", "Monitor_Requirement")

  @pure def isOpener(t: RustToken): B = {
    return t.kind == RustTokenKind.Punct && (t.text == "(" || t.text == "[" || t.text == "{")
  }

  @pure def isCloser(t: RustToken): B = {
    return t.kind == RustTokenKind.Punct && (t.text == ")" || t.text == "]" || t.text == "}")
  }

  @pure def closerOf(open: String): String = {
    return if (open == "(") ")" else if (open == "[") "]" else "}"
  }

  /** For each opener its matching closer's index, and for each closer its opener's index; -1 when
    * unmatched (an unclosed opener extends to its enclosing group's end; `parse` reports it). A
    * mismatched closer pops to a matching opener at most `ParserLimits.maxSearch` entries down the
    * stack, else it is stray; so the pass is O(n · maxSearch), linear in the input. */
  @pure def matchDelimiters(tokens: ISZ[RustToken]): ISZ[Z] = {
    val m = MSZ.create[Z](tokens.size, -1)
    val stack = Buffer.createWithCapacity[Z](64, 0)
    var i: Z = 0
    while (i < tokens.size) {
      val t = tokens(i)
      if (isOpener(t)) {
        stack.append(i)
      } else if (isCloser(t)) {
        val floor: Z = if (stack.size > ParserLimits.maxSearch) stack.size - ParserLimits.maxSearch else 0
        var k: Z = stack.size - 1
        while (k >= floor && closerOf(tokens(stack.data(k)).text) != t.text) {
          k = k - 1
        }
        if (k < floor) {
          k = -1
        }
        if (k >= 0) {
          val o = stack.data(k)
          m(o) = i
          m(i) = o
          stack.len = k
        }
      }
      i = i + 1
    }
    return m.toIS
  }

  @strictpure def trimmed(s: String): String = ops.StringOps(s).trim

  @pure def firstWordAndRest(s: String): (String, String) = {
    val cis = conversions.String.toCis(s)
    var i: Z = 0
    while (i < cis.size && !cis(i).isWhitespace) {
      i = i + 1
    }
    val w = conversions.String.fromCis(ops.ISZOps(cis).slice(0, i))
    val rest = conversions.String.fromCis(ops.ISZOps(cis).slice(i, cis.size))
    return (w, trimmed(rest))
  }

  /** comment body: the text after `//` (or `///`, `//!`), untrimmed */
  @pure def lineCommentBody(source: SourceText, tr: Trivia): String = {
    val t = source.text(tr.span)
    return ops.StringOps(t).substring(2, ops.StringOps(t).size)
  }

  @pure def gumboKindOf(w: String): Option[GumboKind.Type] = {
    w match {
      case "guarantee" => return Some(GumboKind.Guarantee)
      case "assume" => return Some(GumboKind.Assume)
      case "case" => return Some(GumboKind.Case)
      case "invariant" => return Some(GumboKind.Invariant)
      case _ => return None()
    }
  }

  /** The metadata text of a line comment, or None for an indented description line: like the
    * legacy parser, an id or marker comment has at most one space after `//`, while description
    * lines are indented with two or more (§5.4). */
  @pure def metaBody(raw: String): Option[String] = {
    val cis = conversions.String.toCis(raw)
    if (cis.size >= 2 && cis(0).isWhitespace && cis(1).isWhitespace) {
      return None()
    }
    return Some(trimmed(raw))
  }

  @pure def isMarkerLine(body: String): B = {
    val t = trimmed(body)
    return ops.StringOps(t).startsWith("BEGIN ") || ops.StringOps(t).startsWith("END ") ||
      ops.StringOps(t).startsWith("PLACEHOLDER ")
  }

  val positionalPhrase: String = "dditions within these tags will be preserved when re-running Codegen"

  /** Pass 1: markers and placeholders from every line comment (§4, comment-borne metadata). */
  def scanMarkers(toks: RustTokens, reporter: Reporter): (ISZ[RustMarker], ISZ[RustPlaceholder]) = {
    val source = toks.source
    val markers = Buffer.create[RustMarker]()
    val placeholders = Buffer.create[RustPlaceholder]()
    val open = Buffer.create[(String, Span)]()
    var positionalOpen: Option[(String, Span)] = None()
    for (tr <- toks.trivia if tr.kind == TriviaKind.LineComment) {
      val raw = lineCommentBody(source, tr)
      val body = trimmed(raw)
      val (w, rest): (String, String) = metaBody(raw) match {
        case Some(b) => firstWordAndRest(b)
        case _ => ("", "")
      }
      if (w == "BEGIN" && rest != "") {
        open.append((rest, tr.span))
      } else if (w == "END" && rest != "") {
        val floor: Z = if (open.size > ParserLimits.maxSearch) open.size - ParserLimits.maxSearch else 0
        var k: Z = open.size - 1
        while (k >= floor && open.data(k)._1 != rest) {
          k = k - 1
        }
        if (k >= floor) {
          var j: Z = open.size - 1
          while (j > k) {
            reporter.warn(Some(source.pos(open.data(j)._2)), kind, s"Marker '${open.data(j)._1}' is not closed")
            markers.append(RustMarker(id = open.data(j)._1, form = MarkerForm.Keyword, beginSpan = open.data(j)._2, endSpanOpt = None()))
            j = j - 1
          }
          markers.append(RustMarker(id = rest, form = MarkerForm.Keyword, beginSpan = open.data(k)._2, endSpanOpt = Some(tr.span)))
          open.len = k
        } else {
          reporter.warn(Some(source.pos(tr.span)), kind, s"END marker '$rest' has no BEGIN")
        }
      } else if (w == "PLACEHOLDER" && rest != "") {
        placeholders.append(RustPlaceholder(rest, tr.span))
      } else if (ops.StringOps(body).contains(positionalPhrase)) {
        positionalOpen match {
          case Some((id, sp)) =>
            markers.append(RustMarker(id = id, form = MarkerForm.Positional, beginSpan = sp, endSpanOpt = Some(tr.span)))
            positionalOpen = None()
          case _ => positionalOpen = Some((body, tr.span))
        }
      }
    }
    for (o <- open.toIS) {
      reporter.warn(Some(source.pos(o._2)), kind, s"Marker '${o._1}' is not closed")
      markers.append(RustMarker(id = o._1, form = MarkerForm.Keyword, beginSpan = o._2, endSpanOpt = None()))
    }
    positionalOpen match {
      case Some((id, sp)) =>
        reporter.warn(Some(source.pos(sp)), kind, "Positional marker has no closing line")
        markers.append(RustMarker(id = id, form = MarkerForm.Positional, beginSpan = sp, endSpanOpt = None()))
      case _ =>
    }
    return (markers.toIS, placeholders.toIS)
  }

  def parse(toks: RustTokens, reporter: Reporter): RustIndex = {
    val (markers, placeholders) = scanMarkers(toks, reporter)
    val m = matchDelimiters(toks.tokens)
    val p = RustItemParser(toks = toks, matchIdx = m, markers = markers, reporter = reporter, errors = 0,
      opaque = 0, docIds = ISZ(), regions = ISZ())
    // unmatched delimiters: reported once each; an unclosed opener makes the rest of its
    // enclosing group uncertain (§4, recovery envelope)
    var i: Z = 0
    while (i < toks.tokens.size) {
      val t = toks.tokens(i)
      if (m(i) < 0 && isOpener(t)) {
        p.error(i, s"Unclosed '${t.text}'")
        p.regions = p.regions :+ Region(RegionKind.Uncertain, Span(t.span.offset, toks.source.size - t.span.offset),
          st"unclosed '${t.text}'".render)
      } else if (m(i) < 0 && isCloser(t)) {
        p.error(i, s"Unmatched '${t.text}'")
        p.regions = p.regions :+ Region(RegionKind.Recovered, t.span, st"unmatched '${t.text}'".render)
      }
      i = i + 1
    }
    val items = p.parseItems(start = 0, end = toks.tokens.size - 1, modPath = ISZ(), verus = F, uncertain = F, depth = 0)
    return RustIndex(source = toks.source, items = items, markers = markers, placeholders = placeholders,
      docIds = p.docIds, lexErrors = toks.errorCount, parseErrors = p.errors, opaqueMacroCalls = p.opaque,
      regions = p.regions)
  }

  def parseText(uriOpt: Option[String], text: String, reporter: Reporter): RustIndex = {
    val source = SourceText.create(uriOpt, text)
    return parse(RustLexer.lex(source, reporter), reporter)
  }
}

@record class RustItemParser(val toks: RustTokens,
                             val matchIdx: ISZ[Z],
                             val markers: ISZ[RustMarker],
                             val reporter: Reporter,
                             var errors: Z,
                             var opaque: Z,
                             var docIds: ISZ[GumboDocId],
                             var regions: ISZ[Region]) {

  @pure def tok(i: Z): RustToken = {
    val ts = toks.tokens
    return if (i < ts.size) ts(i) else ts(ts.size - 1)
  }

  @pure def isP(i: Z, p: String): B = {
    return tok(i).isPunct(p)
  }

  @pure def isId(i: Z, name: String): B = {
    return tok(i).isIdent(name)
  }

  @pure def spanOf(a: Z, b: Z): Span = {
    if (b <= a) {
      return Span(tok(a).span.offset, 0)
    }
    val first = tok(a).span
    val last = tok(b - 1).span
    return Span(first.offset, last.offset + last.length - first.offset)
  }

  @pure def textOf(a: Z, b: Z): String = {
    return toks.source.text(spanOf(a, b))
  }

  /** index just past the token tree starting at `i`, never beyond `limit` */
  @pure def skipTree(i: Z, limit: Z): Z = {
    if (RustItemParser.isOpener(tok(i))) {
      val m = matchIdx(i)
      return if (m >= 0 && m < limit) m + 1 else limit
    }
    return i + 1
  }

  /** index of the closer for the opener at `i`, or `limit` when unclosed within `limit` */
  @pure def closeOf(i: Z, limit: Z): Z = {
    val m = matchIdx(i)
    return if (m >= 0 && m < limit) m else limit
  }

  /** index just past a generic list `<…>` starting at `i` (which must be `<`) */
  @pure def skipAngles(i: Z, limit: Z): Z = {
    var depth: Z = 0
    var k = i
    while (k < limit) {
      val t = tok(k)
      if (t.kind == RustTokenKind.Punct) {
        if (t.text == "<") {
          depth = depth + 1
        } else if (t.text == "<<") {
          depth = depth + 2
        } else if (t.text == ">" || t.text == ">=") {
          depth = depth - 1
        } else if (t.text == ">>" || t.text == ">>=") {
          depth = depth - 2
        } else if (t.text == ";" || t.text == "{") {
          return k
        }
      }
      k = skipTree(k, limit)
      if (depth <= 0) {
        return k
      }
    }
    return k
  }

  def error(i: Z, msg: String): Unit = {
    errors = errors + 1
    reporter.error(Some(toks.source.pos(tok(i).span)), RustItemParser.kind, msg)
  }

  @pure def isItemBoundary(i: Z): B = {
    val t = tok(i)
    if (t.kind == RustTokenKind.Eof) {
      return T
    }
    if (t.isPunct("#")) {
      return T
    }
    return t.kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.itemStartKeywords).contains(t.text)
  }

  /** Split `[a, b)` at top-level `sep` tokens; angle brackets count as nesting when `angles`. */
  @pure def splitTop(a: Z, b: Z, sep: String, angles: B): ISZ[(Z, Z)] = {
    var r = ISZ[(Z, Z)]()
    var start = a
    var depth: Z = 0
    var k = a
    while (k < b) {
      val t = tok(k)
      if (depth == 0 && t.isPunct(sep)) {
        r = r :+ ((start, k))
        start = k + 1
        k = k + 1
      } else {
        if (angles && t.kind == RustTokenKind.Punct) {
          if (t.text == "<") {
            depth = depth + 1
          } else if (t.text == ">" && depth > 0) {
            depth = depth - 1
          } else if (t.text == ">>" && depth > 0) {
            depth = if (depth >= 2) depth - 2 else 0
          }
        }
        k = skipTree(k, b)
      }
    }
    if (start < b) {
      r = r :+ ((start, b))
    }
    return r
  }

  /** first index in `[a, b)` of a top-level token satisfying the keyword/punct test, or `b` */
  @pure def findTop(a: Z, b: Z, words: ISZ[String], puncts: ISZ[String]): Z = {
    var k = a
    while (k < b) {
      val t = tok(k)
      if (t.kind == RustTokenKind.Ident && ops.ISZOps(words).contains(t.text)) {
        return k
      }
      if (t.kind == RustTokenKind.Punct && ops.ISZOps(puncts).contains(t.text)) {
        return k
      }
      k = skipTree(k, b)
    }
    return b
  }

  @pure def markerAt(offset: Z): Option[String] = {
    var best: Option[(String, Z)] = None()
    for (m <- markers) {
      m.endSpanOpt match {
        case Some(e) if m.beginSpan.offset < offset && offset < e.offset =>
          best match {
            case Some((_, start)) if start >= m.beginSpan.offset =>
            case _ => best = Some((m.id, m.beginSpan.offset))
          }
        case _ =>
      }
    }
    best match {
      case Some((id, _)) => return Some(id)
      case _ => return None()
    }
  }

  /** The GUMBO id comment of the entry spanning tokens `[i, e)`: the last id comment (with its
    * description lines) in the entry's leading trivia, else the first one inside the entry
    * (§5.4: these comments are recognized anywhere); and whether a marker line precedes it. */
  @pure def gumboComment(i: Z, e: Z): (Option[GumboId], B) = {
    val (lead, sawMarker) = gumboCommentIn(tok(i).triviaStart, tok(i).triviaEnd, T)
    if (lead.nonEmpty || e <= i + 1) {
      return (lead, sawMarker)
    }
    val (inner, _) = gumboCommentIn(tok(i + 1).triviaStart, tok(e - 1).triviaEnd, F)
    return (inner, sawMarker)
  }

  /** GUMBO id comment among trivia `[a, b)`: the last one (`last`) or the first one */
  @pure def gumboCommentIn(a: Z, b: Z, last: B): (Option[GumboId], B) = {
    var found: Option[GumboId] = None()
    var desc = ISZ[String]()
    var sawMarker = F
    var k = a
    while (k < b && (last || found.isEmpty)) {
      val tr = toks.trivia(k)
      if (tr.kind == TriviaKind.LineComment) {
        val raw = RustItemParser.lineCommentBody(toks.source, tr)
        val body = RustItemParser.trimmed(raw)
        val meta = RustItemParser.metaBody(raw)
        val (w, rest): (String, String) = meta match {
          case Some(mb) => RustItemParser.firstWordAndRest(mb)
          case _ => ("", "")
        }
        if (meta.nonEmpty && RustItemParser.isMarkerLine(body)) {
          sawMarker = T
          found = None()
          desc = ISZ()
        } else {
          RustItemParser.gumboKindOf(w) match {
            case Some(gk) if rest != "" && !ops.StringOps(rest).contains(" ") =>
              found = Some(GumboId(kind = gk, id = rest, idSpan = tr.span, description = ISZ(),
                synthetic = ops.ISZOps(RustItemParser.syntheticIds).contains(rest)))
              desc = ISZ()
            case _ =>
              if (found.nonEmpty && body != "") {
                desc = desc :+ body
              }
          }
        }
      }
      k = k + 1
    }
    found match {
      case Some(g) => return (Some(g(description = desc)), sawMarker)
      case _ => return (None(), sawMarker)
    }
  }

  /** Parse spec clauses starting at `k` (a spec keyword) up to `limit`. In macro form a top-level
    * `{` that does not continue an expression ends the specs (it is the body). Returns the clauses
    * and the index where scanning stopped. */
  def parseSpecs(k0: Z, limit: Z, form: SpecForm.Type): (ISZ[Clause], Z) = {
    var clauses = ISZ[Clause]()
    var k = k0
    var stop = F
    while (!stop && k < limit && tok(k).kind == RustTokenKind.Ident &&
      ops.ISZOps(RustItemParser.specKeywords).contains(tok(k).text)) {
      val kw = tok(k).text
      val kwSpan = tok(k).span
      k = k + 1
      if (kw == "by" || kw == "atomically") {
        // prover `by(…)`; atomic spec `atomically (…) { … }`
        while (k < limit && RustItemParser.isOpener(tok(k))) {
          k = skipTree(k, limit)
        }
      } else {
        var entries = ISZ[ClauseEntry]()
        var active: Option[GumboId] = None()
        var moreEntries = T
        while (moreEntries && !stop && k < limit) {
          val entryStart = k
          var pendingCtl: Z = 0
          var entryDone = F
          while (!entryDone && k < limit) {
            val t = tok(k)
            if (t.isPunct(",") || t.isPunct(";")) {
              entryDone = T
            } else if (t.kind == RustTokenKind.Ident && k > entryStart &&
              ops.ISZOps(RustItemParser.specKeywords).contains(t.text) && t.text != "by" && t.text != "with") {
              entryDone = T
            } else if (k == entryStart && t.kind == RustTokenKind.Ident &&
              ops.ISZOps(RustItemParser.specKeywords).contains(t.text)) {
              entryDone = T
            } else if (form == SpecForm.Macro && t.isPunct("{")) {
              val prev = tok(k - 1)
              // a `{` after an expression-ending token (`)`, `]`, `}`, `?`, the Verus view `@`, an
              // identifier, or a literal) is the body; after an operator it continues the expression.
              // A block at the start of an entry is an expression only when a `,` follows it
              // (a bare `{…},` entry); otherwise it is the function body after an empty clause
              val continues = (k == entryStart && isP(skipTree(k, limit), ",")) ||
                (k > entryStart && pendingCtl > 0) ||
                (k > entryStart && prev.kind == RustTokenKind.Punct && !(prev.text == ")" || prev.text == "]" || prev.text == "}" || prev.text == "?" || prev.text == "@")) ||
                (k > entryStart && prev.kind == RustTokenKind.Ident && (prev.text == "else" || prev.text == "unsafe" || prev.text == "loop" || prev.text == "proof"))
              if (continues) {
                if (pendingCtl > 0) {
                  pendingCtl = pendingCtl - 1
                }
                k = skipTree(k, limit)
              } else {
                entryDone = T
                stop = T
              }
            } else {
              if (t.kind == RustTokenKind.Ident && (t.text == "if" || t.text == "match" || t.text == "while" || t.text == "for")) {
                pendingCtl = pendingCtl + 1
              }
              k = skipTree(k, limit)
            }
          }
          if (k > entryStart) {
            val (gOpt, sawMarker) = gumboComment(entryStart, k)
            if (sawMarker) {
              active = None()
            }
            val g: Option[GumboId] = gOpt match {
              case Some(gid) =>
                active = if (gid.synthetic) Some(gid) else None()
                gOpt
              case _ => active
            }
            val sp = spanOf(entryStart, k)
            entries = entries :+ ClauseEntry(span = sp, gumboOpt = g, markerOpt = markerAt(sp.offset))
          }
          if (!stop && k < limit && tok(k).isPunct(",")) {
            k = k + 1
            val nt = tok(k)
            if (k >= limit || (nt.kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.specKeywords).contains(nt.text)) ||
              (form == SpecForm.Macro && nt.isPunct("{"))) {
              // a trailing comma before the next clause, the end, or the body
              if (form == SpecForm.Macro && nt.isPunct("{")) {
                stop = T
              }
              moreEntries = F
            }
          } else {
            moreEntries = F
          }
        }
        clauses = clauses :+ Clause(keyword = kw, form = form, keywordSpan = kwSpan, entries = entries)
      }
      if (k < limit && tok(k).isPunct(";")) {
        stop = T
      }
    }
    return (clauses, k)
  }

  /** the clauses inside `#[verus_spec(…)]` whose `(` is at index `open` */
  def attrSpecs(open: Z, attrClose: Z): ISZ[Clause] = {
    // bounded by the attribute's own `]`, so an unbalanced `(` cannot run past the attribute
    val close = closeOf(open, attrClose)
    var k = open + 1
    // named return `r =>`, or typed `r: T =>`
    if (tok(k).isIdentLike && isP(k + 1, "=>")) {
      k = k + 2
    } else if (tok(k).isIdentLike && isP(k + 1, ":")) {
      val arrow = findTop(a = k + 2, b = close, words = ISZ(), puncts = ISZ("=>"))
      if (arrow < close && arrow == skipTree(k + 2, close)) {
        k = arrow + 1
      }
    }
    if (k < close && tok(k).kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.specKeywords).contains(tok(k).text)) {
      return parseSpecs(k, close, SpecForm.Attribute)._1
    }
    return ISZ()
  }

  /** GUMBOX / contracts.rs doc ids in the leading trivia of token `i`, owned by `owner` */
  def collectDocIds(first: Z, last: Z, owner: ISZ[String]): Unit = {
    // the leading trivia of every token from the item's first token (an attribute or `pub`) to
    // its keyword, so a doc comment after an attribute is found too
    var k = tok(first).triviaStart
    val kEnd = tok(last).triviaEnd
    while (k < kEnd) {
      val tr = toks.trivia(k)
      if (tr.kind == TriviaKind.DocBlockComment) {
        val text = toks.source.text(tr.span)
        val lines = ops.StringOps(text).split((c: C) => c == '\n')
        var section: String = ""
        var li: Z = 0
        for (line <- lines) {
          var l = RustItemParser.trimmed(line)
          if (li == 0) {
            l = RustItemParser.trimmed(ops.StringOps(l).substring(3, ops.StringOps(l).size))
            val (w, rest) = RustItemParser.firstWordAndRest(l)
            if (ops.StringOps(l).startsWith("I-Assm")) {
              section = "I-Assm"
            } else if (ops.StringOps(l).startsWith("I-Guar")) {
              section = "I-Guar"
            } else if (ops.StringOps(l).startsWith("Initialize")) {
              section = "Initialize"
            } else if (ops.StringOps(l).startsWith("Compute")) {
              section = "Compute"
            } else if (w == "guarantee" && rest != "") {
              section = "Case"
              docIds = docIds :+ GumboDocId(kind = "guarantee", id = RustItemParser.firstWordAndRest(rest)._1, idSpan = tr.span, section = section, ownerPath = owner)
            } else if ((w == "initialize" || w == "compute" || w == "integration") && rest != "") {
              val (k2, rest2) = RustItemParser.firstWordAndRest(rest)
              section = st"$w $k2".render
              docIds = docIds :+ GumboDocId(kind = k2, id = RustItemParser.firstWordAndRest(rest2)._1, idSpan = tr.span, section = section, ownerPath = owner)
            } else {
              section = l
            }
          } else if (ops.StringOps(line).contains("* ")) {
            // id lines have exactly one space after the `*`; descriptor lines have more
            val star = ops.StringOps(line).stringIndexOf("*")
            val after = ops.StringOps(line).substring(star + 1, ops.StringOps(line).size)
            if (ops.StringOps(after).startsWith(" ") && !ops.StringOps(after).startsWith("  ")) {
              val (w, rest) = RustItemParser.firstWordAndRest(RustItemParser.trimmed(after))
              if ((w == "assume" || w == "assumes" || w == "guarantee") && rest != "" && !ops.StringOps(rest).contains(" ")) {
                docIds = docIds :+ GumboDocId(kind = w, id = rest, idSpan = tr.span, section = section, ownerPath = owner)
              }
            }
          }
          li = li + 1
        }
      }
      k = k + 1
    }
  }

  /** Parse the items in `[start, end)`. */
  def parseItems(start: Z, end: Z, modPath: ISZ[String], verus: B, uncertain: B, depth: Z): ISZ[RustItem] = {
    if (depth > ParserLimits.maxNesting) {
      // §4: a documented nesting limit; deeper input is one opaque region, never a stack overflow
      error(start, s"Item nesting deeper than ${ParserLimits.maxNesting}")
      regions = regions :+ Region(RegionKind.Opaque, spanOf(start, end), "nesting limit")
      return ISZ()
    }
    var items = ISZ[RustItem]()
    var i = start
    while (i < end && tok(i).kind != RustTokenKind.Eof) {
      val itemStart = i
      var attrs = ISZ[RustAttr]()
      var attrSpecClauses = ISZ[Clause]()
      // attributes
      var moreAttrs = T
      while (moreAttrs && i < end && isP(i, "#")) {
        val inner = isP(i + 1, "!")
        val br: Z = if (inner) i + 2 else i + 1
        if (isP(br, "[")) {
          val cl = closeOf(br, end)
          val pathEnd = findTop(a = br + 1, b = cl, words = ISZ(), puncts = ISZ("(", "[", "=", "{"))
          val path = textOf(br + 1, pathEnd)
          attrs = attrs :+ RustAttr(path = path, span = spanOf(i, cl + 1), isInner = inner)
          if (path == "verus_spec" && pathEnd < cl && isP(pathEnd, "(")) {
            attrSpecClauses = attrSpecClauses ++ attrSpecs(pathEnd, cl)
          }
          i = if (cl < end) cl + 1 else end
        } else {
          moreAttrs = F
        }
      }
      if (i < end && attrs.nonEmpty && ops.ISZOps(attrs).forall((a: RustAttr) => a.isInner) && !isItemBoundary(i) && tok(i).kind == RustTokenKind.Eof) {
        // only inner attributes left
        i = end
      } else if (i < end) {
        // visibility
        var vis: String = ""
        if (isId(i, "pub")) {
          val vs = i
          i = i + 1
          if (isP(i, "(") && (isId(i + 1, "crate") || isId(i + 1, "super") || isId(i + 1, "self") || isId(i + 1, "in"))) {
            i = skipTree(i, end)
          }
          vis = textOf(vs, i)
        }
        // qualifiers (Rust and Verus)
        var quals = ISZ[String]()
        var moreQuals = T
        while (moreQuals && i < end) {
          val t = tok(i)
          val w = t.text
          val isVerusMode = w == "open" || w == "closed" || w == "uninterp" || w == "spec" || w == "proof" ||
            w == "exec" || w == "axiom" || w == "tracked" || w == "ghost"
          if (t.kind != RustTokenKind.Ident) {
            moreQuals = F
          } else if (w == "default" && tok(i + 1).kind == RustTokenKind.Ident) {
            quals = quals :+ w
            i = i + 1
          } else if (w == "const" && (isId(i + 1, "fn") || isId(i + 1, "unsafe") || isId(i + 1, "async") || isId(i + 1, "extern"))) {
            quals = quals :+ w
            i = i + 1
          } else if (w == "async" && !isP(i + 1, "{") && !isId(i + 1, "move")) {
            quals = quals :+ w
            i = i + 1
          } else if (w == "unsafe" && !isP(i + 1, "{")) {
            quals = quals :+ w
            i = i + 1
          } else if (w == "extern" && !isId(i + 1, "crate")) {
            i = i + 1
            if (tok(i).kind == RustTokenKind.Str || tok(i).kind == RustTokenKind.RawStr) {
              quals = quals :+ st"extern ${textOf(i, i + 1)}".render
              i = i + 1
            } else {
              quals = quals :+ "extern"
            }
          } else if (verus && (w == "open" || w == "closed" || w == "spec") && isP(i + 1, "(")) {
            val e = skipTree(i + 1, end)
            quals = quals :+ textOf(i, e)
            i = e
          } else if (verus && isVerusMode) {
            quals = quals :+ w
            i = i + 1
          } else if (verus && w == "broadcast" && !isId(i + 1, "group") && !isId(i + 1, "use")) {
            quals = quals :+ w
            i = i + 1
          } else if (w == "auto" && isId(i + 1, "trait")) {
            quals = quals :+ w
            i = i + 1
          } else {
            moreQuals = F
          }
        }
        val kwIdx = i
        val t = tok(i)
        val docOwnerTok = itemStart
        val proto = RustItem(kind = RustItemKind.Error, name = "", path = modPath, span = spanOf(itemStart, kwIdx + 1),
          nameSpanOpt = None(), vis = vis, attrs = attrs, qualifiers = quals, params = ISZ(), retText = "",
          bodySpanOpt = None(), clauses = ISZ(), fields = ISZ(), selfType = "", traitOpt = None(), children = ISZ(),
          inVerus = verus, uncertain = uncertain)
        if (t.isIdent("fn")) {
          val (item, next) = parseFn(kwIdx = kwIdx, end = end, item0 = mk(proto = proto, itemStart = itemStart, k = RustItemKind.Fn, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1), verus = verus)
          val fn = item(clauses = attrSpecClauses ++ item.clauses)
          collectDocIds(first = docOwnerTok, last = kwIdx, owner = fn.path)
          items = items :+ fn
          i = next
        } else if (t.isIdent("struct") || t.isIdent("enum") || (t.isIdent("union") && tok(i + 1).isIdentLike)) {
          val (item, next) = parseAdt(kwIdx, end, mk(proto = proto, itemStart = itemStart, k = RustItemKind.Struct, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1))
          items = items :+ item
          i = next
        } else if (t.isIdent("impl")) {
          val (item, next) = parseImpl(kwIdx = kwIdx, end = end, item0 = mk(proto = proto, itemStart = itemStart, k = RustItemKind.Impl, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1),
            modPath = modPath, verus = verus, depth = depth)
          items = items :+ item
          i = next
        } else if (t.isIdent("trait")) {
          val nameIdx = kwIdx + 1
          val name = tok(nameIdx).text
          val br = findTop(a = nameIdx + 1, b = end, words = ISZ(), puncts = ISZ("{", ";"))
          if (br < end && isP(br, "{")) {
            val cl = closeOf(br, end)
            val unc = uncertain || matchIdx(br) < 0
            val children = parseItems(start = br + 1, end = cl, modPath = modPath :+ name, verus = verus, uncertain = unc, depth = depth + 1)
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Trait, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = cl + 1)(children = children, uncertain = unc,
              bodySpanOpt = Some(spanOf(br, cl + 1)))
            i = if (cl < end) cl + 1 else end
          } else {
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Trait, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = br + 1)
            i = if (br < end) br + 1 else end
          }
        } else if (t.isIdent("mod") && tok(i + 1).isIdentLike) {
          val name = tok(i + 1).text
          if (isP(i + 2, "{")) {
            val cl = closeOf(i + 2, end)
            val unc = uncertain || matchIdx(i + 2) < 0
            val children = parseItems(start = i + 3, end = cl, modPath = modPath :+ name, verus = verus, uncertain = unc, depth = depth + 1)
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Module, name = name, nameSpanOpt = Some(tok(i + 1).span), endIdx = cl + 1)(children = children, uncertain = unc)
            i = if (cl < end) cl + 1 else end
          } else {
            val semi = findTop(a = i + 2, b = end, words = ISZ(), puncts = ISZ(";"))
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Module, name = name, nameSpanOpt = Some(tok(i + 1).span), endIdx = semi + 1)
            i = if (semi < end) semi + 1 else end
          }
        } else if (t.isIdent("use") || (t.isIdent("extern") && isId(i + 1, "crate")) ||
          (t.isIdent("broadcast") && isId(i + 1, "use"))) {
          val semi = findTop(a = i + 1, b = end, words = ISZ(), puncts = ISZ(";"))
          val k: RustItemKind.Type = if (t.isIdent("use")) RustItemKind.Use else if (t.isIdent("extern")) RustItemKind.ExternCrate else RustItemKind.BroadcastUse
          items = items :+ mk(proto = proto, itemStart = itemStart, k = k, name = "", nameSpanOpt = None(), endIdx = semi + 1)
          i = if (semi < end) semi + 1 else end
        } else if (isP(i, "{") && ops.ISZOps(quals).exists((q: String) => ops.StringOps(q).startsWith("extern"))) {
          val cl = closeOf(i, end)
          val unc = uncertain || matchIdx(i) < 0
          val children = parseItems(start = i + 1, end = cl, modPath = modPath, verus = verus, uncertain = unc, depth = depth + 1)
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.ExternBlock, name = "", nameSpanOpt = None(), endIdx = cl + 1)(children = children, uncertain = unc)
          i = if (cl < end) cl + 1 else end
        } else if (t.isIdent("const") || t.isIdent("static")) {
          var nameIdx = i + 1
          if (isId(nameIdx, "mut")) {
            nameIdx = nameIdx + 1
          }
          val name = tok(nameIdx).text
          val next = constEnd(nameIdx + 1, end)
          items = items :+ mk(proto = proto, itemStart = itemStart, k = if (t.isIdent("const")) RustItemKind.Const else RustItemKind.Static, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = next)
          i = next
        } else if (t.isIdent("type")) {
          val semi = findTop(a = i + 1, b = end, words = ISZ(), puncts = ISZ(";"))
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.TypeAlias, name = tok(i + 1).text, nameSpanOpt = Some(tok(i + 1).span), endIdx = semi + 1)
          i = if (semi < end) semi + 1 else end
        } else if (t.isIdent("macro_rules") && isP(i + 1, "!")) {
          val name = tok(i + 2).text
          var next = skipTree(i + 3, end)
          if (isP(next, ";")) {
            next = next + 1
          }
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.MacroRules, name = name, nameSpanOpt = Some(tok(i + 2).span), endIdx = next)
          i = next
        } else if (t.isIdent("verus") && isP(i + 1, "!") && isP(i + 2, "{")) {
          // verus! { … } is transparent: its items join this level, in Verus mode
          val cl = closeOf(i + 2, end)
          items = items ++ parseItems(start = i + 3, end = cl, modPath = modPath, verus = T,
            uncertain = uncertain || matchIdx(i + 2) < 0, depth = depth + 1)
          i = if (cl < end) cl + 1 else end
        } else if (t.isIdent("broadcast") && isId(i + 1, "group")) {
          val name = tok(i + 2).text
          val br = findTop(a = i + 3, b = end, words = ISZ(), puncts = ISZ("{", ";"))
          val next = skipTree(br, end)
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.BroadcastGroup, name = name, nameSpanOpt = Some(tok(i + 2).span), endIdx = next)
          i = next
        } else if (t.isIdent("assume_specification")) {
          val next = constEnd(i + 1, end)
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.AssumeSpecification, name = "", nameSpanOpt = None(), endIdx = next)
          i = next
        } else if (t.isIdentLike && (isP(i + 1, "!") || isP(i + 1, "::"))) {
          // macro invocation `path!(…)` / `path! { … }`
          var k = i
          while (tok(k).isIdentLike && isP(k + 1, "::")) {
            k = k + 2
          }
          if (tok(k).isIdentLike && isP(k + 1, "!") && RustItemParser.isOpener(tok(k + 2))) {
            var next = skipTree(k + 2, end)
            if (isP(next, ";")) {
              next = next + 1
            }
            opaque = opaque + 1
            regions = regions :+ Region(RegionKind.Opaque, spanOf(i, next), "macro invocation")
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.MacroCall, name = textOf(i, k + 1), nameSpanOpt = None(), endIdx = next)
            i = next
          } else {
            i = recover(itemStart, i, end)
            items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Error, name = "", nameSpanOpt = None(), endIdx = i)
          }
        } else if (isP(i, ";")) {
          i = i + 1
        } else {
          i = recover(itemStart, i, end)
          items = items :+ mk(proto = proto, itemStart = itemStart, k = RustItemKind.Error, name = "", nameSpanOpt = None(), endIdx = i)
        }
      }
      if (i <= itemStart) {
        // every iteration must advance (§4)
        i = itemStart + 1
      }
    }
    return items
  }

  @pure def mk(proto: RustItem, itemStart: Z, k: RustItemKind.Type, name: String, nameSpanOpt: Option[Span], endIdx: Z): RustItem = {
    return proto(kind = k, name = name, path = if (name == "") proto.path else proto.path :+ name,
      span = spanOf(itemStart, endIdx), nameSpanOpt = nameSpanOpt)
  }

  /** error recovery: report, then skip token trees to the next item boundary at this level */
  def recover(itemStart: Z, at: Z, end: Z): Z = {
    error(at, s"Expected an item, found '${textOf(at, at + 1)}'")
    val r = recoverEnd(itemStart, at, end)
    regions = regions :+ Region(RegionKind.Recovered, spanOf(itemStart, r), "item recovery")
    return r
  }

  @pure def recoverEnd(itemStart: Z, at: Z, end: Z): Z = {
    var k = skipTree(at, end)
    var done = F
    while (!done && k < end) {
      if (isP(k - 1, ";") || isItemBoundary(k)) {
        done = T
      } else {
        k = skipTree(k, end)
      }
    }
    return if (k <= itemStart) itemStart + 1 else k
  }

  /** end of a const/static/assume_specification item: after its `;`, or after a block body that is
    * not followed by `;` (Verus `exec const C: T ensures E { … }`) */
  @pure def constEnd(a: Z, end: Z): Z = {
    var sawEq = F
    var k = a
    while (k < end) {
      val t = tok(k)
      if (t.isPunct(";")) {
        return k + 1
      }
      if (t.isPunct("=")) {
        sawEq = T
      }
      if (t.isPunct("{") && !sawEq) {
        val after = skipTree(k, end)
        return if (isP(after, ";")) after + 1 else after
      }
      k = skipTree(k, end)
    }
    return end
  }

  def parseFn(kwIdx: Z, end: Z, item0: RustItem, verus: B): (RustItem, Z) = {
    val nameIdx = kwIdx + 1
    if (!tok(nameIdx).isIdentLike) {
      error(nameIdx, "Expected a function name")
      val next = findTop(a = nameIdx, b = end, words = ISZ(), puncts = ISZ(";", "{"))
      val e = skipTree(next, end)
      return (item0(kind = RustItemKind.Error, span = spanOf(kwIdx, e)), e)
    }
    val name = tok(nameIdx).text
    var k = nameIdx + 1
    if (isP(k, "<")) {
      k = skipAngles(k, end)
    }
    var params = ISZ[RustParam]()
    if (isP(k, "(")) {
      val cl = closeOf(k, end)
      for (r <- splitTop(a = k + 1, b = cl, sep = ",", angles = T) if r._2 > r._1) {
        params = params :+ param(r._1, r._2)
      }
      k = if (cl < end) cl + 1 else end
    } else {
      error(k, s"Expected '(' after function name '$name'")
    }
    var retText: String = ""
    if (isP(k, "->")) {
      val re = findTop(a = k + 1, b = end, words = ops.ISZOps(RustItemParser.specKeywords) :+ "where", puncts = ISZ("{", ";"))
      retText = textOf(k + 1, re)
      k = re
    }
    if (isId(k, "where")) {
      k = findTop(a = k + 1, b = end, words = RustItemParser.specKeywords, puncts = ISZ("{", ";"))
    }
    var clauses = ISZ[Clause]()
    if (verus && tok(k).kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.specKeywords).contains(tok(k).text)) {
      val (cs, next) = parseSpecs(k, end, SpecForm.Macro)
      clauses = cs
      k = next
    }
    var bodyOpt: Option[Span] = None()
    var next: Z = k
    var unc: B = item0.uncertain
    if (isP(k, "{")) {
      val cl = closeOf(k, end)
      bodyOpt = Some(spanOf(k, cl + 1))
      next = if (cl < end) cl + 1 else end
      unc = unc || matchIdx(k) < 0
    } else if (isP(k, ";")) {
      next = k + 1
    } else {
      error(k, s"Expected a body or ';' for function '$name'")
      next = findTop(a = k, b = end, words = ISZ(), puncts = ISZ(";", "{"))
      next = skipTree(next, end)
    }
    val item = item0(kind = RustItemKind.Fn, name = name, path = item0.path :+ name,
      nameSpanOpt = Some(tok(nameIdx).span), params = params, retText = retText, bodySpanOpt = bodyOpt,
      clauses = clauses, uncertain = unc)
    return (item(span = Span(item0.span.offset, spanOf(kwIdx, next).end - item0.span.offset)), next)
  }

  def param(a: Z, b: Z): RustParam = {
    var s = a
    var tracked = F
    if (isId(s, "tracked")) {
      tracked = T
      s = s + 1
    }
    val colon = findTop(a = s, b = b, words = ISZ(), puncts = ISZ(":"))
    val patText = textOf(s, colon)
    val tyText: String = if (colon < b) textOf(colon + 1, b) else ""
    var nameSpanOpt: Option[Span] = None()
    var p = s
    if (isP(p, "&")) {
      p = p + 1
      if (tok(p).kind == RustTokenKind.Lifetime) {
        p = p + 1
      }
    }
    if (isId(p, "mut")) {
      p = p + 1
    }
    if (tok(p).isIdentLike && (p + 1 == colon || p + 1 == b)) {
      nameSpanOpt = Some(tok(p).span)
    }
    return RustParam(patternText = patText, typeText = tyText, tracked = tracked, span = spanOf(a, b),
      nameSpanOpt = nameSpanOpt)
  }

  def parseAdt(kwIdx: Z, end: Z, item0: RustItem): (RustItem, Z) = {
    val kw = tok(kwIdx).text
    val k0: RustItemKind.Type = if (kw == "enum") RustItemKind.Enum else if (kw == "union") RustItemKind.Union else RustItemKind.Struct
    val nameIdx = kwIdx + 1
    val name = tok(nameIdx).text
    var k = nameIdx + 1
    if (isP(k, "<")) {
      k = skipAngles(k, end)
    }
    // a tuple struct's `(` follows the name/generics directly; otherwise skip a where clause
    // (whose bounds may contain `Fn(u8)`) to the `{` or `;`
    k = if (isP(k, "(")) k else findTop(a = k, b = end, words = ISZ(), puncts = ISZ("{", ";"))
    var fields = ISZ[RustField]()
    var next: Z = k
    if (isP(k, "{")) {
      val cl = closeOf(k, end)
      if (k0 != RustItemKind.Enum) {
        for (r <- splitTop(a = k + 1, b = cl, sep = ",", angles = T) if r._2 > r._1) {
          field(r._1, r._2) match {
            case Some(f) => fields = fields :+ f
            case _ =>
          }
        }
      }
      next = if (cl < end) cl + 1 else end
    } else if (isP(k, "(")) {
      next = findTop(a = k, b = end, words = ISZ(), puncts = ISZ(";"))
      next = if (next < end) next + 1 else end
    } else if (isP(k, ";")) {
      next = k + 1
    }
    val item = item0(kind = k0, name = name, path = item0.path :+ name, nameSpanOpt = Some(tok(nameIdx).span),
      fields = fields)
    return (item(span = Span(item0.span.offset, spanOf(kwIdx, next).end - item0.span.offset)), next)
  }

  def field(a: Z, b: Z): Option[RustField] = {
    var s = a
    while (s < b && isP(s, "#")) {
      s = skipTree(s + 1, b)
    }
    var vis: String = ""
    if (isId(s, "pub")) {
      val vs = s
      s = s + 1
      if (isP(s, "(")) {
        s = skipTree(s, b)
      }
      vis = textOf(vs, s)
    }
    var mode: String = ""
    if ((isId(s, "ghost") || isId(s, "tracked") || isId(s, "exec")) && tok(s + 1).isIdentLike && isP(s + 2, ":")) {
      mode = tok(s).text
      s = s + 1
    }
    if (tok(s).isIdentLike && isP(s + 1, ":")) {
      return Some(RustField(name = tok(s).text, vis = vis, mode = mode, span = spanOf(a, b), nameSpan = tok(s).span))
    }
    return None()
  }

  def parseImpl(kwIdx: Z, end: Z, item0: RustItem, modPath: ISZ[String], verus: B, depth: Z): (RustItem, Z) = {
    var k = kwIdx + 1
    if (isP(k, "<")) {
      k = skipAngles(k, end)
    }
    if (isP(k, "!")) {
      k = k + 1
    }
    val br = findTop(a = k, b = end, words = ISZ(), puncts = ISZ("{", ";"))
    val whereIdx = findTop(a = k, b = br, words = ISZ("where"), puncts = ISZ())
    val forIdx = findTop(a = k, b = whereIdx, words = ISZ("for"), puncts = ISZ())
    val (traitOpt, selfType): (Option[String], String) =
      if (forIdx < whereIdx) (Some(textOf(k, forIdx)), textOf(forIdx + 1, whereIdx))
      else (None(), textOf(k, whereIdx))
    val seg: String = traitOpt match {
      case Some(tr) => st"<$tr for $selfType>".render
      case _ => st"<$selfType>".render
    }
    var children = ISZ[RustItem]()
    var unc: B = item0.uncertain
    var next: Z = br
    var bodyOpt: Option[Span] = None()
    if (isP(br, "{")) {
      val cl = closeOf(br, end)
      unc = item0.uncertain || matchIdx(br) < 0
      children = parseItems(start = br + 1, end = cl, modPath = modPath :+ seg, verus = verus, uncertain = unc, depth = depth + 1)
      bodyOpt = Some(spanOf(br, cl + 1))
      next = if (cl < end) cl + 1 else end
    } else {
      next = if (br < end) br + 1 else end
    }
    val item = item0(selfType = selfType, traitOpt = traitOpt, children = children, bodySpanOpt = bodyOpt, uncertain = unc)
    return (item(span = Span(item0.span.offset, spanOf(kwIdx, next).end - item0.span.offset)), next)
  }
}
