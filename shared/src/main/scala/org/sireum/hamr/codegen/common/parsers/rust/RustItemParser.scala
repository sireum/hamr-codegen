// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, LineComment, Marker, ParserLimits, Region, RegionKind, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

/** Item-level Rust/Verus parser (RobustParsers-requirements.md §5). It parses items, signatures,
  * fields, impls, traits, modules, `verus!` bodies (transparently, in Verus mode), Verus signature
  * specs, and `#[verus_spec(…)]` clause lists (each entry bounded by expression parsing), attaches
  * GUMBO comments, markers, and GUMBOX doc ids, and hands parameters and bodies to
  * `RustBodyParser` (Phase 1). Never halts: delimiters are matched in one linear pre-pass that
  * tolerates missing and mismatched delimiters, every loop advances, and an item that cannot be
  * parsed becomes an `Error` item up to the next item boundary.
  *
  * Recovery envelope (§4): damage inside a matched group is confined to that group. An unclosed
  * opener makes the rest of its enclosing group an `Uncertain` region; an item starting in it, or
  * whose own extent runs into it, is flagged `uncertain`. A function signature that does not reach
  * a body or `;` resynchronizes at the next item boundary. */
object RustItemParser {

  val kind: String = "RustItemParser"

  /** Spec keywords that start a clause after a signature (§5.3) or inside `#[verus_spec]`. */
  val specKeywords: ISZ[String] = ISZ("requires", "recommends", "ensures", "default_ensures", "returns",
    "decreases", "opens_invariants", "no_unwind", "invariant", "invariant_except_break", "invariant_ensures",
    "with", "by", "atomically")

  /** clauses whose entries are plain expressions (the rest have their own grammar, §5.5, e.g.
    * `recommends … via f`) */
  val listClauses: ISZ[String] = ISZ("requires", "ensures", "default_ensures", "returns",
    "invariant", "invariant_except_break", "invariant_ensures")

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
    * mismatched closer pops to a matching opener at most `maxSearch` entries down the stack, else it
    * is stray; so the pass is O(n · maxSearch), linear in the input. */
  @pure def matchDelimiters(tokens: ISZ[RustToken], maxSearch: Z): ISZ[Z] = {
    val m = MSZ.create[Z](tokens.size, -1)
    val stack = Buffer.createWithCapacity[Z](64, 0)
    var i: Z = 0
    while (i < tokens.size) {
      val t = tokens(i)
      if (isOpener(t)) {
        stack.append(i)
      } else if (isCloser(t)) {
        val floor: Z = if (stack.size > maxSearch) stack.size - maxSearch else 0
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

  /** For each unclosed opener (unmatched in `m`), the index of the end of its enclosing group: the
    * closer of the nearest matched opener around it, or the EOF token. Linear. */
  @pure def unclosedEnds(tokens: ISZ[RustToken], m: ISZ[Z]): ISZ[(Z, Z)] = {
    val r = Buffer.create[(Z, Z)]()
    val stack = Buffer.createWithCapacity[Z](64, 0)
    var i: Z = 0
    while (i < tokens.size) {
      val t = tokens(i)
      if (isOpener(t)) {
        stack.append(i)
      } else if (isCloser(t) && m(i) >= 0) {
        // pop to the matching opener; unclosed openers above it end with this group
        var more = T
        while (more && stack.size > 0) {
          val o = stack.data(stack.size - 1)
          stack.len = stack.size - 1
          if (o == m(i)) {
            more = F
          } else if (m(o) < 0) {
            r.append((o, i))
          }
        }
      }
      i = i + 1
    }
    var j = stack.size - 1
    while (j >= 0) {
      val o = stack.data(j)
      if (m(o) < 0) {
        r.append((o, tokens.size - 1))
      }
      j = j - 1
    }
    return r.toIS
  }

  @strictpure def trimmed(s: String): String = CommentMeta.trimmed(s)

  @pure def firstWordAndRest(s: String): (String, String) = {
    return CommentMeta.firstWordAndRest(s)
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
    return CommentMeta.metaBody(raw)
  }


  @pure def isMarkerLine(body: String): B = {
    return CommentMeta.isMarkerLine(body)
  }


  /** Markers, placeholders, and edit-policy headers from every (non-doc) line comment, through the
    * shared scanner (§4, comment-borne metadata). */
  def scanMeta(toks: RustTokens, limits: ParserLimits, reporter: Reporter): org.sireum.hamr.codegen.common.parsers.CommentMetadata = {
    val cs: ISZ[LineComment] = for (tr <- toks.trivia if tr.kind == TriviaKind.LineComment)
      yield LineComment(tr.span, lineCommentBody(toks.source, tr))
    return CommentMeta.scan(toks.source, cs, limits, reporter)
  }

  def parse(toks: RustTokens, reporter: Reporter): RustIndex = {
    return parseWith(toks, ParserLimits.default, reporter)
  }

  def parseWith(toks: RustTokens, limits: ParserLimits, reporter: Reporter): RustIndex = {
    val meta = scanMeta(toks, limits, reporter)
    val markers = meta.markers
    val m = matchDelimiters(toks.tokens, limits.maxSearch)
    // §4 recovery envelope: an unclosed opener makes the rest of its enclosing group uncertain;
    // `covered(i)` counts the tokens before `i` inside such a region, so an item's certainty is
    // one subtraction
    val n = toks.tokens.size
    val diff = MSZ.create[Z](n + 1, 0)
    val regions = Buffer.create[Region]()
    val unclosed = unclosedEnds(toks.tokens, m)
    for (u <- unclosed) {
      diff(u._1) = diff(u._1) + 1
      diff(u._2 + 1) = diff(u._2 + 1) - 1
    }
    val covered = MSZ.create[Z](n + 1, 0)
    var run: Z = 0
    var acc: Z = 0
    var i: Z = 0
    while (i < n) {
      run = run + diff(i)
      covered(i) = acc
      if (run > 0) {
        acc = acc + 1
      }
      i = i + 1
    }
    covered(n) = acc
    val unclosedSorted = ops.ISZOps(unclosed).sortWith((x: (Z, Z), y: (Z, Z)) => x._1 < y._1)
    val p = RustItemParser(toks = toks, matchIdx = m, markerIndex = MarkerIndex.create(markers), reporter = reporter,
      limits = limits, covered = covered.toIS, unclosed = unclosedSorted, errors = 0, opaque = 0, docIds = Buffer.create[GumboDocId](),
      regions = regions, scopeCount = 0)
    // unmatched delimiters: reported once each
    for (u <- unclosed) {
      val t = toks.tokens(u._1)
      p.error(u._1, s"Unclosed '${t.text}'")
      val endOff = toks.tokens(u._2).span.end
      p.regions.append(Region(RegionKind.Uncertain, Span(t.span.offset, endOff - t.span.offset), st"unclosed '${t.text}'".render))
    }
    i = 0
    while (i < n) {
      val t = toks.tokens(i)
      if (m(i) < 0 && isCloser(t)) {
        p.error(i, s"Unmatched '${t.text}'")
        p.regions.append(Region(RegionKind.Recovered, t.span, st"unmatched '${t.text}'".render))
      }
      i = i + 1
    }
    val items = p.parseItems(start = 0, end = n - 1, modPath = ISZ(), verus = F, uncertain = F, depth = 0)
    return RustIndex(source = toks.source, tokens = toks, items = items, markers = markers, placeholders = meta.placeholders,
      headers = meta.headers,
      docIds = p.docIds.toIS, lexErrors = toks.errorCount, parseErrors = p.errors, opaqueMacroCalls = p.opaque,
      regions = p.regions.toIS)
  }

  def parseText(uriOpt: Option[String], text: String, reporter: Reporter): RustIndex = {
    val source = SourceText.create(uriOpt, text)
    return parse(RustLexer.lex(source, reporter), reporter)
  }
}

/** Closed markers by begin offset, with each one's innermost enclosing marker, so the innermost
  * marker around an offset is a binary search plus a walk up the (shallow) marker nesting. */
@datatype class MarkerIndex(val begins: ISZ[Z], val ends: ISZ[Z], val ids: ISZ[String], val parents: ISZ[Z]) {

  @pure def at(offset: Z): Option[String] = {
    // last marker beginning before `offset`
    var lo: Z = 0
    var hi: Z = begins.size - 1
    var best: Z = -1
    while (lo <= hi) {
      val mid = (lo + hi) / 2
      if (begins(mid) < offset) {
        best = mid
        lo = mid + 1
      } else {
        hi = mid - 1
      }
    }
    var k = best
    while (k >= 0) {
      if (offset < ends(k)) {
        return Some(ids(k))
      }
      k = parents(k)
    }
    return None()
  }
}

object MarkerIndex {
  def create(markers: ISZ[Marker]): MarkerIndex = {
    val closed: ISZ[Marker] = for (m <- markers if m.endSpanOpt.nonEmpty) yield m
    val sorted = ops.ISZOps(closed).sortWith((a: Marker, b: Marker) => a.beginSpan.offset < b.beginSpan.offset)
    val begins = Buffer.create[Z]()
    val ends = Buffer.create[Z]()
    val ids = Buffer.create[String]()
    val parents = Buffer.create[Z]()
    val stack = Buffer.create[Z]()
    for (m <- sorted) {
      val b = m.beginSpan.offset
      val e: Z = m.endSpanOpt match {
        case Some(sp) => sp.offset
        case _ => b
      }
      while (stack.size > 0 && ends.data(stack.data(stack.size - 1)) <= b) {
        stack.len = stack.size - 1
      }
      val parent: Z = if (stack.size > 0) stack.data(stack.size - 1) else -1
      begins.append(b)
      ends.append(e)
      ids.append(m.id)
      parents.append(parent)
      stack.append(begins.size - 1)
    }
    return MarkerIndex(begins = begins.toIS, ends = ends.toIS, ids = ids.toIS, parents = parents.toIS)
  }
}

@record class RustItemParser(val toks: RustTokens,
                             val matchIdx: ISZ[Z],
                             val markerIndex: MarkerIndex,
                             val reporter: Reporter,
                             val limits: ParserLimits,
                             /** tokens inside an uncertain region before each index (see `parseWith`) */
                             val covered: ISZ[Z],
                             /** unclosed openers with their enclosing group's end, by opener index */
                             val unclosed: ISZ[(Z, Z)],
                             var errors: Z,
                             var opaque: Z,
                             val docIds: Buffer[GumboDocId],
                             val regions: Buffer[Region],
                             var scopeCount: Z) {

  /** Whether the item spanning tokens `[a, b)` is uncertain (§4): it starts inside an uncertain
    * region, or its own extent runs into one (an unclosed opener in it whose enclosing group ends
    * at or past `b`, so the item's end was decided by the damage). Damage confined to a body (the
    * group closes at the item's own last token or before) leaves the declaration exact. */
  @pure def itemUncertain(a: Z, b: Z): B = {
    val n = covered.size - 1
    if (0 <= a && a < n && covered(a + 1) > covered(a)) {
      return T
    }
    var lo: Z = 0
    var hi: Z = unclosed.size
    while (lo < hi) {
      val mid = (lo + hi) / 2
      if (unclosed(mid)._1 < a) {
        lo = mid + 1
      } else {
        hi = mid
      }
    }
    var k = lo
    while (k < unclosed.size && unclosed(k)._1 < b) {
      if (unclosed(k)._2 >= b) {
        return T
      }
      k = k + 1
    }
    return F
  }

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
        } else if (t.text == ">") {
          // the lexer splits `>>`, `>=`, `>>=`, so a closer is always one `>`
          depth = depth - 1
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
    val r = Buffer.create[(Z, Z)]()
    var start = a
    var depth: Z = 0
    var k = a
    while (k < b) {
      val t = tok(k)
      if (depth == 0 && t.isPunct(sep)) {
        r.append((start, k))
        start = k + 1
        k = k + 1
      } else {
        if (angles && t.kind == RustTokenKind.Punct) {
          if (t.text == "<") {
            depth = depth + 1
          } else if (t.text == "<<") {
            depth = depth + 2
          } else if (t.text == ">" && depth > 0) {
            depth = depth - 1
          }
        }
        k = skipTree(k, b)
      }
    }
    if (start < b) {
      r.append((start, b))
    }
    return r.toIS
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
    return markerIndex.at(offset)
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

  /** GUMBO id comment among trivia `[a, b)`: the last one (`last`) or the first one, with the
    * description lines that directly follow it (only whitespace between, no token) */
  @pure def gumboCommentIn(a: Z, b: Z, last: B): (Option[GumboId], B) = {
    var found: Option[GumboId] = None()
    var desc = ISZ[String]()
    var sawMarker = F
    var k = a
    var done = F
    while (k < b && !done) {
      val tr = toks.trivia(k)
      if (!last && found.nonEmpty && k > a && toks.trivia(k - 1).span.end != tr.span.offset) {
        // a token separates this trivia from the first id's comment: its description has ended
        done = T
      } else if (tr.kind == TriviaKind.LineComment) {
        val raw = RustItemParser.lineCommentBody(toks.source, tr)
        val body = RustItemParser.trimmed(raw)
        val meta = RustItemParser.metaBody(raw)
        val (w, rest): (String, String) = meta match {
          case Some(mb) => RustItemParser.firstWordAndRest(mb)
          case _ => ("", "")
        }
        if (meta.nonEmpty && RustItemParser.isMarkerLine(body)) {
          if (!last && found.nonEmpty) {
            done = T
          } else {
            sawMarker = T
            found = None()
            desc = ISZ()
          }
        } else {
          RustItemParser.gumboKindOf(w) match {
            case Some(gk) if rest != "" && !ops.StringOps(rest).contains(" ") =>
              if (!last && found.nonEmpty) {
                done = T
              } else {
                found = Some(GumboId(kind = gk, id = rest, idSpan = tr.span, description = ISZ(),
                  synthetic = ops.ISZOps(RustItemParser.syntheticIds).contains(rest)))
                desc = ISZ()
              }
            case _ =>
              if (found.nonEmpty && body != "") {
                desc = desc :+ body
              }
          }
        }
      } else if (!last && found.nonEmpty && tr.kind != TriviaKind.Whitespace) {
        done = T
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
  def parseSpecs(k0: Z, limit: Z, form: SpecForm.Type, depth: Z): (ISZ[Clause], Z) = {
    val clauses = Buffer.create[Clause]()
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
        val entries = Buffer.create[ClauseEntry]()
        var active: Option[GumboId] = None()
        var moreEntries = T
        while (moreEntries && !stop && k < limit) {
          val entryStart = k
          if (isSpecKeyword(k) || isP(k, ";")) {
            // an empty clause before the next one, or a trailing comma before a bodyless `;`
          } else if (form == SpecForm.Macro && isP(k, "{") && !isP(skipTree(k, limit), ",")) {
            // an empty clause before the body (a bare `{…},` entry is an expression)
            stop = T
          } else if (!ops.ISZOps(RustItemParser.listClauses).contains(kw)) {
            // a clause with its own grammar (`with`, `recommends … via`, `decreases … when … via`,
            // `opens_invariants`, `no_unwind when`): Phase 2 parses it; its extent is scanned
            k = scanEntryEnd(entryStart, limit, form)
            if (form == SpecForm.Macro && isP(k, "{")) {
              stop = T
            }
          } else {
            // §5.4: an entry of a list-shaped clause is one expression (struct literals excluded,
            // as in Verus); its end is where expression parsing stops, so commas inside generic
            // arguments or groups never split it
            val (e, diags, regs) = RustBodyParser.exprEndAt(toks = toks, matchIdx = matchIdx, i = k, end = limit,
              verus = T, depth0 = depth, limits = limits)
            val boundary = e >= limit || isP(e, ",") || isP(e, ";") || isSpecKeyword(e) ||
              (form == SpecForm.Macro && isP(e, "{"))
            if (diags.isEmpty && boundary) {
              k = e
            } else {
              // recovery: report, then resynchronize at the next `,`, `;`, clause keyword, or body
              reportAll(diags)
              for (r <- regs) {
                regions.append(r)
              }
              if (diags.isEmpty) {
                error(e, s"Unexpected '${textOf(e, e + 1)}' in a clause entry")
              }
              val r0: Z = if (diags.isEmpty) e else k
              k = scanEntryEnd(entryStart, limit, form)
              if (k > r0) {
                regions.append(Region(RegionKind.Recovered, spanOf(r0, k), "clause entry"))
              }
            }
            if (form == SpecForm.Macro && isP(k, "{")) {
              stop = T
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
            entries.append(ClauseEntry(span = sp, gumboOpt = g, markerOpt = markerAt(sp.offset)))
          }
          if (!stop && k < limit && tok(k).isPunct(",")) {
            k = k + 1
            val nt = tok(k)
            // a block after the comma is the body, unless a comma follows it: `{…},` is an entry
            val atBody = form == SpecForm.Macro && nt.isPunct("{") && !isP(skipTree(k, limit), ",")
            if (k >= limit || isSpecKeyword(k) || atBody) {
              // a trailing comma before the next clause, the end, or the body
              if (atBody) {
                stop = T
              }
              moreEntries = F
            }
          } else {
            moreEntries = F
          }
        }
        clauses.append(Clause(keyword = kw, form = form, keywordSpan = kwSpan, entries = entries.toIS))
      }
      if (k < limit && tok(k).isPunct(";")) {
        stop = T
      }
    }
    return (clauses.toIS, k)
  }

  @pure def isSpecKeyword(k: Z): B = {
    val t = tok(k)
    return t.kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.specKeywords).contains(t.text)
  }

  /** Recovery for a clause entry that does not parse as an expression: the token scan of the
    * Phase 0 spike, to the next top-level `,`, `;`, clause keyword, or (macro form) the body's `{`
    * (a `{` after an operator or control keyword continues the entry). */
  @pure def scanEntryEnd(entryStart: Z, limit: Z, form: SpecForm.Type): Z = {
    var k = entryStart
    var pendingCtl: Z = 0
    while (k < limit) {
      val t = tok(k)
      if (t.isPunct(",") || t.isPunct(";")) {
        return k
      } else if (t.kind == RustTokenKind.Ident && k > entryStart &&
        ops.ISZOps(RustItemParser.specKeywords).contains(t.text) && t.text != "by" && t.text != "with") {
        return k
      } else if (form == SpecForm.Macro && t.isPunct("{")) {
        val prev = tok(k - 1)
        val continues = (k == entryStart && isP(skipTree(k, limit), ",")) ||
          (k > entryStart && pendingCtl > 0) ||
          (k > entryStart && prev.kind == RustTokenKind.Punct && !(prev.text == ")" || prev.text == "]" || prev.text == "}" || prev.text == "?" || prev.text == "@")) ||
          (k > entryStart && prev.kind == RustTokenKind.Ident && (prev.text == "else" || prev.text == "unsafe" || prev.text == "loop" || prev.text == "proof"))
        if (!continues) {
          return k
        }
        if (pendingCtl > 0) {
          pendingCtl = pendingCtl - 1
        }
        k = skipTree(k, limit)
      } else {
        if (t.kind == RustTokenKind.Ident && (t.text == "if" || t.text == "match" || t.text == "while" || t.text == "for")) {
          pendingCtl = pendingCtl + 1
        }
        k = skipTree(k, limit)
      }
    }
    return k
  }

  /** the clauses inside `#[verus_spec(…)]` whose `(` is at index `open` */
  def attrSpecs(open: Z, attrClose: Z, depth: Z): ISZ[Clause] = {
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
      return parseSpecs(k, close, SpecForm.Attribute, depth)._1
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
              docIds.append(GumboDocId(kind = "guarantee", id = RustItemParser.firstWordAndRest(rest)._1, idSpan = tr.span, section = section, ownerPath = owner))
            } else if ((w == "initialize" || w == "compute" || w == "integration") && rest != "") {
              val (k2, rest2) = RustItemParser.firstWordAndRest(rest)
              section = st"$w $k2".render
              docIds.append(GumboDocId(kind = k2, id = RustItemParser.firstWordAndRest(rest2)._1, idSpan = tr.span, section = section, ownerPath = owner))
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
                docIds.append(GumboDocId(kind = w, id = rest, idSpan = tr.span, section = section, ownerPath = owner))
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
    if (depth > limits.maxNesting) {
      // §4: a documented nesting limit; deeper input is one opaque region, never a stack overflow
      error(start, s"Item nesting deeper than ${limits.maxNesting}")
      regions.append(Region(RegionKind.Opaque, spanOf(start, end), "nesting limit"))
      return ISZ()
    }
    val items = Buffer.create[RustItem]()
    var i = start
    while (i < end && tok(i).kind != RustTokenKind.Eof) {
      val itemStart = i
      val itemsBefore = items.size
      var transparent = F
      val attrsB = Buffer.create[RustAttr]()
      val attrClausesB = Buffer.create[Clause]()
      // attributes
      var moreAttrs = T
      while (moreAttrs && i < end && isP(i, "#")) {
        val inner = isP(i + 1, "!")
        val br: Z = if (inner) i + 2 else i + 1
        if (isP(br, "[")) {
          val cl = closeOf(br, end)
          val pathEnd = findTop(a = br + 1, b = cl, words = ISZ(), puncts = ISZ("(", "[", "=", "{"))
          val path = textOf(br + 1, pathEnd)
          attrsB.append(RustAttr(path = path, span = spanOf(i, cl + 1), isInner = inner))
          if (path == "verus_spec" && pathEnd < cl && isP(pathEnd, "(")) {
            for (c <- attrSpecs(pathEnd, cl, depth)) {
              attrClausesB.append(c)
            }
          }
          i = if (cl < end) cl + 1 else end
        } else {
          moreAttrs = F
        }
      }
      val attrs = attrsB.toIS
      val attrSpecClauses = attrClausesB.toIS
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
          inVerus = verus, uncertain = uncertain, body = None())
        if ((t.isIdent("struct") || t.isIdent("enum") || t.isIdent("trait") || t.isIdent("type") ||
          t.isIdent("const") || t.isIdent("static")) && !hasName(i)) {
          i = recover(itemStart, i, end)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Error, name = "", nameSpanOpt = None(), endIdx = i))
        } else if (t.isIdent("fn")) {
          val (item, next) = parseFn(kwIdx = kwIdx, end = end, item0 = mk(proto = proto, itemStart = itemStart, k = RustItemKind.Fn, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1), verus = verus, depth = depth)
          val fn = item(clauses = attrSpecClauses ++ item.clauses)
          collectDocIds(first = docOwnerTok, last = kwIdx, owner = fn.path)
          items.append(fn)
          i = next
        } else if (t.isIdent("struct") || t.isIdent("enum") || (t.isIdent("union") && tok(i + 1).isIdentLike)) {
          val (item, next) = parseAdt(kwIdx, end, mk(proto = proto, itemStart = itemStart, k = RustItemKind.Struct, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1))
          items.append(item)
          i = next
        } else if (t.isIdent("impl")) {
          val (item, next) = parseImpl(kwIdx = kwIdx, end = end, item0 = mk(proto = proto, itemStart = itemStart, k = RustItemKind.Impl, name = "", nameSpanOpt = None(), endIdx = kwIdx + 1),
            modPath = modPath, verus = verus, depth = depth)
          items.append(item)
          i = next
        } else if (t.isIdent("trait")) {
          val nameIdx = kwIdx + 1
          val name = tok(nameIdx).text
          val br = findRequired(from = kwIdx, a = nameIdx + 1, b = end, puncts = ISZ("{", ";"), what = "trait header")
          if (br < end && isP(br, "{")) {
            val cl = closeOf(br, end)
            val unc = uncertain || matchIdx(br) < 0
            val children = parseItems(start = br + 1, end = cl, modPath = modPath :+ name, verus = verus, uncertain = unc, depth = depth + 1)
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Trait, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = cl + 1)(children = children, uncertain = unc,
              bodySpanOpt = Some(spanOf(br, cl + 1))))
            i = if (cl < end) cl + 1 else end
          } else {
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Trait, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = pastSemi(br, end)))
            i = pastSemi(br, end)
          }
        } else if (t.isIdent("mod") && tok(i + 1).isIdentLike) {
          val name = tok(i + 1).text
          if (isP(i + 2, "{")) {
            val cl = closeOf(i + 2, end)
            val unc = uncertain || matchIdx(i + 2) < 0
            val children = parseItems(start = i + 3, end = cl, modPath = modPath :+ name, verus = verus, uncertain = unc, depth = depth + 1)
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Module, name = name, nameSpanOpt = Some(tok(i + 1).span), endIdx = cl + 1)(children = children, uncertain = unc))
            i = if (cl < end) cl + 1 else end
          } else {
            val next = pastSemi(findRequired(from = kwIdx, a = i + 2, b = end, puncts = ISZ(";"), what = "module declaration"), end)
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Module, name = name, nameSpanOpt = Some(tok(i + 1).span), endIdx = next))
            i = next
          }
        } else if (t.isIdent("use") || (t.isIdent("extern") && isId(i + 1, "crate")) ||
          (t.isIdent("broadcast") && isId(i + 1, "use"))) {
          val pathStart: Z = if (t.isIdent("use")) i + 1 else i + 2
          val next = pastSemi(findRequired(from = kwIdx, a = pathStart, b = end, puncts = ISZ(";"), what = "use declaration"), end)
          val k: RustItemKind.Type = if (t.isIdent("use")) RustItemKind.Use else if (t.isIdent("extern")) RustItemKind.ExternCrate else RustItemKind.BroadcastUse
          items.append(mk(proto = proto, itemStart = itemStart, k = k, name = "", nameSpanOpt = None(), endIdx = next))
          i = next
        } else if (isP(i, "{") && ops.ISZOps(quals).exists((q: String) => ops.StringOps(q).startsWith("extern"))) {
          val cl = closeOf(i, end)
          val unc = uncertain || matchIdx(i) < 0
          val children = parseItems(start = i + 1, end = cl, modPath = modPath, verus = verus, uncertain = unc, depth = depth + 1)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.ExternBlock, name = "", nameSpanOpt = None(), endIdx = cl + 1)(children = children, uncertain = unc))
          i = if (cl < end) cl + 1 else end
        } else if (t.isIdent("const") || t.isIdent("static")) {
          var nameIdx = i + 1
          if (isId(nameIdx, "mut")) {
            nameIdx = nameIdx + 1
          }
          val name = tok(nameIdx).text
          val next = constEnd(kwIdx, nameIdx + 1, end)
          items.append(mk(proto = proto, itemStart = itemStart, k = if (t.isIdent("const")) RustItemKind.Const else RustItemKind.Static, name = name, nameSpanOpt = Some(tok(nameIdx).span), endIdx = next))
          i = next
        } else if (t.isIdent("type")) {
          val next = pastSemi(findRequired(from = kwIdx, a = i + 2, b = end, puncts = ISZ(";"), what = "type alias"), end)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.TypeAlias, name = tok(i + 1).text, nameSpanOpt = Some(tok(i + 1).span), endIdx = next))
          i = next
        } else if (t.isIdent("macro_rules") && isP(i + 1, "!")) {
          val name = tok(i + 2).text
          var next = skipTree(i + 3, end)
          if (isP(next, ";")) {
            next = next + 1
          }
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.MacroRules, name = name, nameSpanOpt = Some(tok(i + 2).span), endIdx = next))
          i = next
        } else if (t.isIdent("verus") && isP(i + 1, "!") && isP(i + 2, "{")) {
          // verus! { … } is transparent: its items join this level, in Verus mode
          val cl = closeOf(i + 2, end)
          for (vi <- parseItems(start = i + 3, end = cl, modPath = modPath, verus = T,
            uncertain = uncertain || matchIdx(i + 2) < 0, depth = depth + 1)) {
            items.append(vi)
          }
          transparent = T
          i = if (cl < end) cl + 1 else end
        } else if (t.isIdent("broadcast") && isId(i + 1, "group")) {
          val name = tok(i + 2).text
          val br = findRequired(from = kwIdx, a = i + 3, b = end, puncts = ISZ("{", ";"), what = "broadcast group")
          val next: Z = if (br < end && isP(br, "{")) skipTree(br, end) else pastSemi(br, end)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.BroadcastGroup, name = name, nameSpanOpt = Some(tok(i + 2).span), endIdx = next))
          i = next
        } else if (t.isIdent("assume_specification")) {
          val next = constEnd(kwIdx, i + 1, end)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.AssumeSpecification, name = "", nameSpanOpt = None(), endIdx = next))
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
            regions.append(Region(RegionKind.Opaque, spanOf(i, next), "macro invocation"))
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.MacroCall, name = textOf(i, k + 1), nameSpanOpt = None(), endIdx = next))
            i = next
          } else {
            i = recover(itemStart, i, end)
            items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Error, name = "", nameSpanOpt = None(), endIdx = i))
          }
        } else if (isP(i, ";")) {
          i = i + 1
        } else {
          i = recover(itemStart, i, end)
          items.append(mk(proto = proto, itemStart = itemStart, k = RustItemKind.Error, name = "", nameSpanOpt = None(), endIdx = i))
        }
      }
      if (i <= itemStart) {
        // every iteration must advance (§4)
        i = itemStart + 1
      }
      // §4: an item overlapping an uncertain region (an unclosed delimiter's enclosing group) is
      // never presented as exact
      // (the items of a transparent `verus!` block were checked individually)
      var ii = itemsBefore
      while (!transparent && ii < items.size) {
        val it = items.data(ii)
        if (!it.uncertain && itemUncertain(itemStart, i)) {
          items.data(ii) = it(uncertain = T)
        }
        ii = ii + 1
      }
    }
    return items.toIS
  }

  /** A token that can only start an item, at the top level of an item's header or tail: unlike
    * `isItemBoundary`, never a token that types and expressions also use (`fn(u8)`, `impl Tr`,
    * `unsafe { … }`, `const`). */
  @pure def isStrongItemStart(i: Z): B = {
    val t = tok(i)
    if (t.kind != RustTokenKind.Ident) {
      return F
    }
    val w = t.text
    if (w == "fn" || w == "struct" || w == "enum" || w == "trait" || w == "mod" || w == "type" || w == "static") {
      return tok(i + 1).isIdentLike
    }
    if (w == "use") {
      return tok(i + 1).isIdentLike || isP(i + 1, "::") || isP(i + 1, "{")
    }
    return w == "pub" || ((w == "macro_rules" || w == "verus") && isP(i + 1, "!"))
  }

  /** the first top-level token in `[a, b)` that is one of `words` or `puncts`, or an unmistakable
    * start of the next item (§4: damage never swallows the next item); `b` if none */
  @pure def scanHeader(a: Z, b: Z, words: ISZ[String], puncts: ISZ[String]): Z = {
    var k = a
    while (k < b) {
      val t = tok(k)
      if ((t.kind == RustTokenKind.Ident && ops.ISZOps(words).contains(t.text)) ||
        (t.kind == RustTokenKind.Punct && ops.ISZOps(puncts).contains(t.text)) || isStrongItemStart(k)) {
        return k
      }
      k = skipTree(k, b)
    }
    return b
  }

  /** `scanHeader` for a required punctuation token of `what`: when it is missing, that is diagnosed
    * and `[from, result)` is recorded as recovered */
  def findRequired(from: Z, a: Z, b: Z, puncts: ISZ[String], what: String): Z = {
    val k = scanHeader(a, b, ISZ(), puncts)
    if (k >= b || tok(k).kind != RustTokenKind.Punct) {
      missing(from, k, st"${(for (p <- puncts) yield st"'$p'", " or ")}".render, what)
    }
    return k
  }

  def missing(from: Z, k: Z, expected: String, what: String): Unit = {
    error(k, s"Expected $expected in $what")
    if (k > from) {
      regions.append(Region(RegionKind.Recovered, spanOf(from, k), what))
    }
  }

  /** just past the `;` at `k`, or `k` itself when there is none there */
  @pure def pastSemi(k: Z, end: Z): Z = {
    return if (k < end && isP(k, ";")) k + 1 else k
  }

  /** whether the item keyword at `i` is followed by a name (after `mut` for a static) */
  @pure def hasName(i: Z): B = {
    val n: Z = if (isId(i, "static") && isId(i + 1, "mut")) i + 2 else i + 1
    return tok(n).isIdentLike && !isStrongItemStart(n)
  }

  @pure def mk(proto: RustItem, itemStart: Z, k: RustItemKind.Type, name: String, nameSpanOpt: Option[Span], endIdx: Z): RustItem = {
    return proto(kind = k, name = name, path = if (name == "") proto.path else proto.path :+ name,
      span = spanOf(itemStart, endIdx), nameSpanOpt = nameSpanOpt)
  }

  /** error recovery: report, then skip token trees to the next item boundary at this level */
  def recover(itemStart: Z, at: Z, end: Z): Z = {
    error(at, s"Expected an item, found '${textOf(at, at + 1)}'")
    val r = recoverEnd(itemStart, at, end)
    regions.append(Region(RegionKind.Recovered, spanOf(itemStart, r), "item recovery"))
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
    * not followed by `;` (Verus `exec const C: T ensures E { … }`); a missing end is diagnosed */
  def constEnd(from: Z, a: Z, end: Z): Z = {
    var k = a
    var sawEq = F
    while (k < end && !isStrongItemStart(k)) {
      val t = tok(k)
      if (t.isPunct(";")) {
        return k + 1
      }
      if (t.isPunct("=")) {
        sawEq = T
      }
      if (t.isPunct("{") && !sawEq) {
        return pastSemi(skipTree(k, end), end)
      }
      k = skipTree(k, end)
    }
    missing(from, k, "';'", "constant or specification item")
    return k
  }

  /** The end of a damaged function signature from `k` (§4): this item's `;` or body `{`, but never
    * past the next item boundary, which may be at `k` itself (`fn a() fn b() {}` keeps `b`). */
  def resyncFn(k: Z, end: Z): Z = {
    var r = k
    while (r < end && !isP(r, ";") && !isP(r, "{") && !isItemBoundary(r)) {
      r = skipTree(r, end)
    }
    if (r > k) {
      regions.append(Region(RegionKind.Recovered, spanOf(k, r), "function signature"))
    }
    return r
  }

  def parseFn(kwIdx: Z, end: Z, item0: RustItem, verus: B, depth: Z): (RustItem, Z) = {
    val nameIdx = kwIdx + 1
    if (!tok(nameIdx).isIdentLike || isStrongItemStart(nameIdx)) {
      error(nameIdx, "Expected a function name")
      val r = resyncFn(nameIdx, end)
      val e: Z = if (r < end && isP(r, "{")) skipTree(r, end) else pastSemi(r, end)
      return (item0(kind = RustItemKind.Error, span = spanOf(kwIdx, e)), e)
    }
    val name = tok(nameIdx).text
    var k = nameIdx + 1
    if (isP(k, "<")) {
      k = skipAngles(k, end)
    }
    val params = Buffer.create[RustParam]()
    val paramRanges = Buffer.create[(Z, Z)]()
    val sigOpen: Z = if (isP(k, "(")) k else nameIdx
    if (isP(k, "(")) {
      val cl = closeOf(k, end)
      for (r <- splitTop(a = k + 1, b = cl, sep = ",", angles = T) if r._2 > r._1) {
        params.append(param(r._1, r._2))
        paramRanges.append(r)
      }
      k = if (cl < end) cl + 1 else end
    } else {
      error(k, s"Expected '(' after function name '$name'")
    }
    var retText: String = ""
    if (isP(k, "->")) {
      val (re, diags, regs) = RustBodyParser.returnTypeEndAt(toks = toks, matchIdx = matchIdx, i = k + 1, end = end,
        verus = verus, depth0 = depth, limits = limits)
      reportAll(diags)
      for (r <- regs) {
        regions.append(r)
      }
      retText = textOf(k + 1, re)
      k = re
    }
    if (isId(k, "where")) {
      k = scanHeader(k + 1, end, RustItemParser.specKeywords, ISZ("{", ";"))
    }
    var clauses = ISZ[Clause]()
    if (verus && isSpecKeyword(k)) {
      val (cs, next) = parseSpecs(k, end, SpecForm.Macro, depth)
      clauses = cs
      k = next
    }
    var bodyOpen: Z = -1
    var next: Z = k
    if (isP(k, "{")) {
      bodyOpen = k
    } else if (isP(k, ";")) {
      next = k + 1
    } else {
      error(k, s"Expected a body or ';' for function '$name', found '${textOf(k, k + 1)}'")
      val r = resyncFn(k, end)
      if (r < end && isP(r, "{")) {
        bodyOpen = r
      } else {
        next = pastSemi(r, end)
      }
    }
    var bodyOpt: Option[Span] = None()
    var unc: B = item0.uncertain
    val nested = Buffer.create[RustItem]()
    val bodyClose: Z = if (bodyOpen >= 0) closeOf(bodyOpen, end) else -1
    if (bodyOpen >= 0) {
      bodyOpt = Some(spanOf(bodyOpen, bodyClose + 1))
      next = if (bodyClose < end) bodyClose + 1 else end
      unc = unc || matchIdx(bodyOpen) < 0
    }
    // Phase 1: parameters (also of bodyless functions) and the body are parsed (§5.2, §5.5); items
    // inside the body are parsed here as nested items, at the depth where the body parser met them
    val br = RustBodyParser.parseFn(toks = toks, matchIdx = matchIdx, sigOpen = sigOpen, params = paramRanges.toIS,
      bodyOpen = bodyOpen, bodyClose = bodyClose, sigEnd = next, verus = verus, scopeBase = scopeCount,
      depth0 = depth, limits = limits)
    scopeCount = scopeCount + br.scopes.size
    reportAll(br.diagnostics)
    for (r <- br.regions) {
      regions.append(r)
    }
    for (r <- br.itemRanges) {
      for (ni <- parseItems(start = r._1, end = r._2, modPath = item0.path :+ name, verus = verus,
        uncertain = unc, depth = r._3)) {
        nested.append(ni)
      }
    }
    val item = item0(kind = RustItemKind.Fn, name = name, path = item0.path :+ name,
      nameSpanOpt = Some(tok(nameIdx).span), params = params.toIS, retText = retText, bodySpanOpt = bodyOpt,
      clauses = clauses, uncertain = unc, body = Some(br), children = nested.toIS)
    return (item(span = Span(item0.span.offset, spanOf(kwIdx, next).end - item0.span.offset)), next)
  }

  /** report diagnostics returned by a body parser */
  def reportAll(diags: ISZ[(Span, String)]): Unit = {
    for (d <- diags) {
      errors = errors + 1
      reporter.error(Some(toks.source.pos(d._1)), RustBodyParser.kind, d._2)
    }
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
    if (!isP(k, "(")) {
      k = findRequired(from = kwIdx, a = k, b = end, puncts = ISZ("{", ";"), what = "type definition")
    }
    val fields = Buffer.create[RustField]()
    var next: Z = k
    if (isP(k, "{")) {
      val cl = closeOf(k, end)
      if (k0 != RustItemKind.Enum) {
        for (r <- splitTop(a = k + 1, b = cl, sep = ",", angles = T) if r._2 > r._1) {
          field(r._1, r._2) match {
            case Some(f) => fields.append(f)
            case _ =>
          }
        }
      }
      next = if (cl < end) cl + 1 else end
    } else if (isP(k, "(")) {
      next = pastSemi(findRequired(from = kwIdx, a = k, b = end, puncts = ISZ(";"), what = "tuple struct"), end)
    } else if (isP(k, ";")) {
      next = k + 1
    }
    val item = item0(kind = k0, name = name, path = item0.path :+ name, nameSpanOpt = Some(tok(nameIdx).span),
      fields = fields.toIS)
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
    val br = findRequired(from = kwIdx, a = k, b = end, puncts = ISZ("{", ";"), what = "impl header")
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
      next = pastSemi(br, end)
    }
    val item = item0(selfType = selfType, traitOpt = traitOpt, children = children, bodySpanOpt = bodyOpt, uncertain = unc)
    return (item(span = Span(item0.span.offset, spanOf(kwIdx, next).end - item0.span.offset)), next)
  }
}
