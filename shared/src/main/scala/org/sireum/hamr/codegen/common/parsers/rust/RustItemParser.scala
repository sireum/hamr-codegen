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
  * whose own extent runs into it, is flagged `uncertain`. Headers are parsed by
  * `RustBodyParser.itemHead` for items at every level; where a required part is missing, the item
  * ends at its own terminator or the start of the next item, whichever is first, with a diagnostic
  * and a recovered region, so it never swallows its successor. */
object RustItemParser {
  // the places of qualifiers before a function (inventory §4.A), and other words that exclude one another
  val publishRank: Z = 1
  val broadcastRank: Z = 7
  val modeRank: Z = 8

  /** an attribute of one word that neither removes nor rewrites what it is on (not `cfg`, `derive`, which adds
    * items, counts as one, or `rustc_intrinsic`, which stands for a body) */
  @pure def isInertAttr(w: String): B = {
    w match {
      case "allow" => return T
      case "expect" => return T
      case "warn" => return T
      case "deny" => return T
      case "forbid" => return T
      case "deprecated" => return T
      case "must_use" => return T
      case "doc" => return T
      case "inline" => return T
      case "cold" => return T
      case "no_mangle" => return T
      case "unsafe" => return T
      case "export_name" => return T
      case "link_section" => return T
      case "link" => return T
      case "link_name" => return T
      case "repr" => return T
      case "derive" => return T
      case "non_exhaustive" => return T
      case "track_caller" => return T
      case "target_feature" => return T
      case "used" => return T
      case "path" => return T
      case "macro_use" => return T
      case "macro_export" => return T
      case "automatically_derived" => return T
      case "feature" => return T
      case "no_std" => return T
      case "no_main" => return T
      case "no_implicit_prelude" => return T
      case "crate_name" => return T
      case "crate_type" => return T
      case "recursion_limit" => return T
      case "type_length_limit" => return T
      case "verifier" => return T
      case "verus_verify" => return T
      case "via_fn" => return T
      case "trigger" => return T
      case _ => return F
    }
  }

  /** the place of the qualifier `w` in the order before a function */
  @pure def qualifierRank(w: String): Z = {
    w match {
      case "default" => return 0
      case "open" => return publishRank
      case "closed" => return publishRank
      case "uninterp" => return publishRank
      case "const" => return 2
      case "async" => return 3
      case "unsafe" => return 4
      case "safe" => return 4
      case "auto" => return 5
      case "extern" => return 6
      case "broadcast" => return broadcastRank
      case _ => return modeRank
    }
  }


  val kind: String = "RustItemParser"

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

  /** For each stray closer (unmatched in `m`), the index of the first token of its enclosing group:
    * the one after the nearest matched opener around it, or the first of the file. Linear. */
  @pure def strayClosers(tokens: ISZ[RustToken], m: ISZ[Z]): ISZ[(Z, Z)] = {
    val r = Buffer.create[(Z, Z)]()
    val stack = Buffer.createWithCapacity[Z](64, 0)
    var i: Z = 0
    while (i < tokens.size) {
      val t = tokens(i)
      if (m(i) >= 0 && isOpener(t)) {
        stack.append(i)
      } else if (m(i) >= 0 && isCloser(t)) {
        if (stack.size > 0) {
          stack.len = stack.size - 1
        }
      } else if (isCloser(t)) {
        r.append((i, if (stack.size > 0) stack.data(stack.size - 1) + 1 else 0))
      }
      i = i + 1
    }
    return r.toIS
  }

  @strictpure def trimmed(s: String): String = CommentMeta.trimmed(s)

  @pure def firstWordAndRest(s: String): (String, String) = {
    return CommentMeta.firstWordAndRest(s)
  }


  /** comment body: the text after `//` (or `///`, `//!`), untrimmed */
  @pure def lineCommentBody(source: SourceText, tr: Trivia): String = {
    return source.text(Span(tr.span.offset + 2, tr.span.length - 2))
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

  /** the kind and id of a GUMBO id comment (`// guarantee <id>`) whose text after `//` is `raw` */
  @pure def gumboIdOf(raw: String): Option[(GumboKind.Type, String)] = {
    metaBody(raw) match {
      case Some(mb) =>
        val (w, rest) = firstWordAndRest(mb)
        if (rest == "" || isMarkerLine(mb) || ops.StringOps(rest).contains(" ")) {
          return None()
        }
        gumboKindOf(w) match {
          case Some(gk) => return Some((gk, rest))
          case _ => return None()
        }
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
    // a stray closer makes what precedes it in its group uncertain: an opener may be missing there, or
    // an earlier closer may have ended the wrong group
    val strays = strayClosers(toks.tokens, m)
    for (u <- strays) {
      diff(u._2) = diff(u._2) + 1
      diff(u._1 + 1) = diff(u._1 + 1) - 1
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
    val p = RustItemParser(stream = RustStream.create(toks, m, unclosedSorted), markerIndex = MarkerIndex.create(markers), reporter = reporter,
      limits = limits, covered = covered.toIS, unclosed = unclosedSorted, errors = 0, warnings = 0, opaque = 0, docIds = Buffer.create[GumboDocId](),
      fileAttrs = Buffer.create[RustAttr](), regions = regions, scopeCount = 0, derived = Buffer.create[RustDerived](), verusTop = ISZ(),
      errorOffsets = Buffer.create[Z](), earlyErrors = ISZ())
    for (m <- reporter.messages if m.isError) {
      m.posOpt match {
        case Some(pos) => p.errorOffsets.append(pos.offset)
        case _ =>
      }
    }
    // unmatched delimiters: reported once each
    for (u <- unclosed) {
      val t = toks.tokens(u._1)
      p.error(u._1, s"Unclosed '${t.text}'")
      val endOff = toks.tokens(u._2).span.end
      p.regions.append(Region(RegionKind.Uncertain, Span(t.span.offset, endOff - t.span.offset), st"unclosed '${t.text}'".render))
    }
    for (u <- strays) {
      val t = toks.tokens(u._1)
      p.error(u._1, s"Unmatched '${t.text}'")
      p.regions.append(Region(RegionKind.Recovered, t.span, st"unmatched '${t.text}'".render))
      val from = toks.tokens(u._2).span.offset
      p.regions.append(Region(RegionKind.Uncertain, Span(from, t.span.end - from), st"unmatched '${t.text}'".render))
    }
    p.earlyErrors = ops.ISZOps(p.errorOffsets.toIS).sortWith((x: Z, y: Z) => x < y)
    p.innerAttrs(0, n - 1, p.fileAttrs)
    val items = p.parseItems(start = 0, end = n - 1, modPath = ISZ(), container = RustItemKind.Module, verus = F, uncertain = F, isOpen = F, inSpec = F, depth = 0)
    // the record holds a copy of `reporter` when Slang code calls this (a mutable object stored in a field is copied)
    reporter.setMessages(p.reporter.messages)
    // §4: a record derived from an uncertain item is never exact. Each record gets its item's certainty when it is
    // made; this also covers an item found uncertain only afterwards (in a `struct_with_invariants!` that is not a
    // struct and a function).
    val derived0 = p.derived.toIS
    val uncSources = Buffer.create[(ISZ[String], Span)]()
    def collectUncertain(xs: ISZ[RustItem]): Unit = {
      for (x <- xs) {
        if (x.uncertain) {
          uncSources.append((x.path, x.span))
        }
        collectUncertain(x.children)
      }
    }
    if (derived0.nonEmpty) {
      collectUncertain(items)
    }
    // (an index built once, by span: a persistent set copies its table on every insertion)
    val unc = uncSources.toIS
    val byUncSpan = ChainIndex.create(for (u <- unc) yield u._2.offset * 31 + u._2.length)
    @pure def isUncertainSource(d: RustDerived): B = {
      var k = byUncSpan.first(d.sourceSpan.offset * 31 + d.sourceSpan.length)
      while (k >= 0) {
        if (unc(k)._2 == d.sourceSpan && unc(k)._1 == d.sourcePath) {
          return T
        }
        k = byUncSpan.nexts(k)
      }
      return F
    }
    val derived: ISZ[RustDerived] = for (d <- derived0) yield if (!d.uncertain && isUncertainSource(d)) d(uncertain = T) else d
    return RustIndex(source = toks.source, tokens = toks, attrs = p.fileAttrs.toIS, items = items, markers = markers, placeholders = meta.placeholders,
      headers = meta.headers,
      docIds = p.docIds.toIS, lexErrors = toks.errorCount, parseErrors = p.errors, opaqueMacroCalls = p.opaque,
      regions = p.regions.toIS, derived = derived)
  }

  /** `x` and everything in it, uncertain (§4) */
  @strictpure def allUncertain(x: RustItem): RustItem = x(uncertain = T, children = for (c <- x.children) yield allUncertain(c))

  /** `s` in Pascal case as Verus's `convert_case` writes it: words split at `_`, `-`, spaces, a lower case letter before
    * an upper case one, letters next to digits, and before the last capital of an acronym (`HTTPCode`), each then
    * capitalized and the rest of it in lower case */
  @pure def pascalCase(s: String): String = {
    val cs = conversions.String.toCis(s)
    val r = Buffer.create[C]()
    var start = T
    var i: Z = 0
    while (i < cs.size) {
      val c = cs(i)
      if (c == '_' || c == '-' || c == ' ') {
        start = T
      } else {
        val p: C = if (i > 0) cs(i - 1) else ' '
        val digit = '0' <= c && c <= '9'
        val pDigit = '0' <= p && p <= '9'
        val upper = 'A' <= c && c <= 'Z'
        val pUpper = 'A' <= p && p <= 'Z'
        val pLower = 'a' <= p && p <= 'z'
        val nextLower = i + 1 < cs.size && 'a' <= cs(i + 1) && cs(i + 1) <= 'z'
        val boundary = (pLower && upper) || ((pLower || pUpper) && digit) || (pDigit && !digit) || (pUpper && upper && nextLower)
        r.append(if (start || boundary) ops.COps(c).toUpper else ops.COps(c).toLower)
        start = F
      }
      i = i + 1
    }
    return conversions.String.fromCis(r.toIS)
  }

  def parseText(uriOpt: Option[String], text: String, reporter: Reporter): RustIndex = {
    val source = SourceText.create(uriOpt, text)
    return parse(RustLexer.lex(source, reporter), reporter)
  }

  /** Parse one file, with a reporter of its own: its index and its messages. */
  def parseFile(uriOpt: Option[String], text: String): (RustIndex, ISZ[message.Message]) = {
    val reporter = Reporter.create
    val idx = parseText(uriOpt, text, reporter)
    return (idx, reporter.messages)
  }

  /** Parse each of `files` (its URI and text) on its own, in parallel on up to `cores` cores (all of them with 0):
    * the indexes and each file's messages in the order of `files`, the same as `parseFile` gives one by one. */
  def parseFiles(files: ISZ[(Option[String], String)], cores: Z): ISZ[(RustIndex, ISZ[message.Message])] = {
    return ops.ISZOps(files).mParMapCores((f: (Option[String], String)) => parseFile(f._1, f._2), cores)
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

@record class RustItemParser(val stream: RustStream,
                             val markerIndex: MarkerIndex,
                             val reporter: Reporter,
                             val limits: ParserLimits,
                             /** tokens inside an uncertain region before each index (see `parseWith`) */
                             val covered: ISZ[Z],
                             /** unclosed openers with their enclosing group's end, by opener index */
                             val unclosed: ISZ[(Z, Z)],
                             var errors: Z,
                             /** comments that label nothing; not errors */
                             var warnings: Z,
                             var opaque: Z,
                             /** the inner attributes at the head of the file, and of `verus!` blocks in it */
                             val fileAttrs: Buffer[RustAttr],
                             val docIds: Buffer[GumboDocId],
                             val regions: Buffer[Region],
                             var scopeCount: Z,
                             /** what Verus generates from the items (`RustIndex.derived`) */
                             val derived: Buffer[RustDerived],
                             /** the module path at the `verus!` invocation being parsed, where Verus puts the items it generates */
                             var verusTop: ISZ[String],
                             /** the offset of each error, reported or only counted, in the order of reporting (`damagedIn`) */
                             val errorOffsets: Buffer[Z],
                             /** the offsets of the errors found before the items are parsed (the lexer's and the unmatched
                               * delimiters'), sorted */
                             var earlyErrors: ISZ[Z]) {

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
    return stream.tok(i)
  }

  @pure def isP(i: Z, p: String): B = {
    return stream.isP(i, p)
  }

  @pure def isId(i: Z, name: String): B = {
    return stream.isId(i, name)
  }

  @pure def spanOf(a: Z, b: Z): Span = {
    return stream.spanOf(a, b)
  }

  @pure def textOf(a: Z, b: Z): String = {
    return stream.textOf(a, b)
  }

  @pure def skipTree(i: Z, limit: Z): Z = {
    return stream.skipTree(i, limit)
  }

  def error(i: Z, msg: String): Unit = {
    report(tok(i).span, RustItemParser.kind, msg)
  }

  /** Count every error and report the first `limits.maxReported`: a reporter copies its list on each
    * report, so reporting all of them in a hopeless file would take quadratic time. */
  def report(span: Span, kind: String, msg: String): Unit = {
    errors = errors + 1
    errorOffsets.append(span.offset)
    if (errors <= limits.maxReported) {
      reporter.error(Some(stream.toks.source.pos(span)), kind, msg)
    } else if (errors == limits.maxReported + 1) {
      reporter.error(Some(stream.toks.source.pos(span)), kind, s"More than ${limits.maxReported} errors; the rest are only counted")
    }
  }

  /** a GUMBO id comment that labels nothing; the code is valid, so this is a warning */
  def warnLabel(g: GumboId, why: String): Unit = {
    warnings = warnings + 1
    if (warnings <= limits.maxReported) {
      reporter.warn(Some(stream.toks.source.pos(g.idSpan)), RustItemParser.kind, s"The GUMBO id comment '${g.id}' $why")
    } else if (warnings == limits.maxReported + 1) {
      reporter.warn(Some(stream.toks.source.pos(g.idSpan)), RustItemParser.kind, s"More than ${limits.maxReported} warnings; the rest are only counted")
    }
  }

  /** every GUMBO id comment among trivia `[a, b)` */
  @pure def labelsIn(a: Z, b: Z): ISZ[GumboId] = {
    val r = Buffer.create[GumboId]()
    var k = a
    while (k < b) {
      val tr = stream.toks.trivia(k)
      if (tr.kind == TriviaKind.LineComment) {
        RustItemParser.gumboIdOf(RustItemParser.lineCommentBody(stream.toks.source, tr)) match {
          case Some((gk, id)) => r.append(GumboId(kind = gk, id = id, idSpan = tr.span, description = ISZ(),
            synthetic = ops.ISZOps(RustItemParser.syntheticIds).contains(id)))
          case _ =>
        }
      }
      k = k + 1
    }
    return r.toIS
  }

  @pure def markerAt(offset: Z): Option[String] = {
    return markerIndex.at(offset)
  }

  /** The GUMBO id comment of entry `e` (§5.4): the last id comment (with its description lines) before its
    * expression, also before or between its attributes, else the first one inside it that is not in `inner`,
    * the source ranges of the contracts and items inside it, whose labels are theirs; and whether a marker line precedes
    * it. */
  @pure def gumboComment(e: EntryHead, inner: ISZ[(Z, Z)]): (Option[GumboId], B) = {
    // (without an expression, the comments before the next token are not this entry's)
    val x = tok(e.exprFirst)
    val (lead, sawMarker) = gumboCommentIn(a = tok(e.first).triviaStart, b = if (e.end > e.exprFirst) x.triviaEnd else x.triviaStart, last = T, inner = inner)
    if (lead.nonEmpty || e.end <= e.exprFirst + 1) {
      return (lead, sawMarker)
    }
    var k = tok(e.exprFirst + 1).triviaStart
    val end = tok(e.end - 1).triviaEnd
    while (k < end) {
      val tr = stream.toks.trivia(k)
      if (tr.kind == TriviaKind.LineComment && !inRanges(inner, tr.span.offset) && RustItemParser.gumboIdOf(RustItemParser.lineCommentBody(stream.toks.source, tr)).nonEmpty) {
        return (gumboCommentIn(a = k, b = end, last = F, inner = inner)._1, sawMarker)
      }
      k = k + 1
    }
    return (None(), sawMarker)
  }

  /** `offset` is in one of the disjoint ranges `rs`, which are in increasing order */
  @pure def inRanges(rs: ISZ[(Z, Z)], offset: Z): B = {
    // the first range that ends after the offset
    var lo: Z = 0
    var hi: Z = rs.size
    while (lo < hi) {
      val mid = (lo + hi) / 2
      if (rs(mid)._2 <= offset) {
        lo = mid + 1
      } else {
        hi = mid
      }
    }
    return lo < rs.size && rs(lo)._1 <= offset
  }

  /** The source ranges of the contracts of closures, loops, and assertions and of the items inside entry `e`,
    * disjoint and in order, where `heads` are all clauses and `items` the token ranges of the nested items of the
    * item, both in source order. */
  @pure def innerContracts(e: EntryHead, heads: ISZ[ClauseHead], items: ISZ[(Z, Z, Z, B, B)]): ISZ[(Z, Z)] = {
    // the first clause whose keyword is in the entry
    var i: Z = 0
    var hi: Z = heads.size
    while (i < hi) {
      val mid = (i + hi) / 2
      if (heads(mid).keyword <= e.first) {
        i = mid + 1
      } else {
        hi = mid
      }
    }
    // the first item in it
    var j: Z = 0
    hi = items.size
    while (j < hi) {
      val mid = (j + hi) / 2
      if (items(mid)._1 < e.first) {
        j = mid + 1
      } else {
        hi = mid
      }
    }
    val r = Buffer.create[(Z, Z)]()
    while ((i < heads.size && heads(i).keyword < e.end) || (j < items.size && items(j)._1 < e.end)) {
      var range: (Z, Z) = (0, 0)
      if (j >= items.size || items(j)._1 >= e.end || (i < heads.size && heads(i).keyword < items(j)._1)) {
        range = (heads(i).keyword, clauseEnd(heads(i)))
        i = i + 1
      } else {
        range = (items(j)._1, items(j)._2)
        j = j + 1
      }
      addRange(r, tok(range._1).span.offset, tok(range._2 - 1).span.end)
    }
    return r.toIS
  }

  /** add `[start, end)` to the disjoint ranges `r`, which start before it */
  def addRange(r: Buffer[(Z, Z)], start: Z, end: Z): Unit = {
    if (r.size > 0 && start < r.data(r.size - 1)._2) {
      // it starts inside the one before it
      val last = r.data(r.size - 1)
      r.data(r.size - 1) = (last._1, if (end > last._2) end else last._2)
    } else if (end > start) {
      r.append((start, end))
    }
  }

  /** the index after the last entry or part of clause `h` */
  @pure def clauseEnd(h: ClauseHead): Z = {
    if (h.parts.nonEmpty) {
      return h.parts(h.parts.size - 1).entry.end
    }
    return if (h.entries.isEmpty) h.keyword + 1 else h.entries(h.entries.size - 1).end
  }

  /** GUMBO id comment among trivia `[a, b)`: the last one (`last`) or the first one, with the
    * description lines that directly follow it (only whitespace between, no token). Comments in the source
    * ranges `inner` are skipped. */
  @pure def gumboCommentIn(a: Z, b: Z, last: B, inner: ISZ[(Z, Z)]): (Option[GumboId], B) = {
    var found: Option[GumboId] = None()
    // the description is the indented lines directly after the id (§5.4)
    var inDesc = F
    val desc = Buffer.create[String]()
    var sawMarker = F
    var k = a
    var done = F
    while (k < b && !done) {
      val tr = stream.toks.trivia(k)
      if (!last && found.nonEmpty && k > a && stream.toks.trivia(k - 1).span.end != tr.span.offset) {
        // a token separates this trivia from the first id's comment: its description has ended
        done = T
      } else if (tr.kind == TriviaKind.LineComment && !inRanges(inner, tr.span.offset)) {
        val raw = RustItemParser.lineCommentBody(stream.toks.source, tr)
        val body = RustItemParser.trimmed(raw)
        val meta = RustItemParser.metaBody(raw)
        if (meta.nonEmpty && RustItemParser.isMarkerLine(body)) {
          if (!last && found.nonEmpty) {
            done = T
          } else {
            sawMarker = T
            found = None()
            desc.len = 0
          }
        } else {
          RustItemParser.gumboIdOf(raw) match {
            case Some((gk, id)) =>
              if (!last && found.nonEmpty) {
                done = T
              } else {
                found = Some(GumboId(kind = gk, id = id, idSpan = tr.span, description = ISZ(),
                  synthetic = ops.ISZOps(RustItemParser.syntheticIds).contains(id)))
                desc.len = 0
                inDesc = T
              }
            case _ =>
              if (meta.nonEmpty && body != "") {
                inDesc = F
              } else if (found.nonEmpty && inDesc && body != "") {
                desc.append(body)
              }
          }
        }
      } else if (!last && found.nonEmpty && tr.kind != TriviaKind.Whitespace) {
        done = T
      }
      k = k + 1
    }
    found match {
      case Some(g) => return (Some(g(description = desc.toIS)), sawMarker)
      case _ => return (None(), sawMarker)
    }
  }

  def entryOf(e: EntryHead, gumboOpt: Option[GumboId]): ClauseEntry = {
    // (an entry that is missing is right after what precedes it)
    val sp: Span = if (e.end > e.exprFirst || e.exprFirst == 0) spanOf(e.exprFirst, e.end) else Span(tok(e.exprFirst - 1).span.end, 0)
    return ClauseEntry(span = sp, attrs = for (a <- e.attrs) yield attrAt(a), mode = e.mode, typeText = if (e.typ._2 > e.typ._1) textOf(e.typ._1, e.typ._2) else "", scope = e.scope, nodeOpt = e.nodeOpt, gumboOpt = gumboOpt, markerOpt = markerAt(sp.offset))
  }

  /** The clauses `heads` with their GUMBO ids and markers (§5.4), where `all` are all clauses of the item and `items` the
    * token ranges of its nested items. A
    * synthetic id labels the entries after it until the next id or marker line. The offsets of the labels that
    * belong to an entry, or were warned about, are added to `done`. */
  def clausesOf(heads: ISZ[ClauseHead], all: ISZ[ClauseHead], items: ISZ[(Z, Z, Z, B, B)], done: Buffer[Z]): ISZ[Clause] = {
    val r = Buffer.create[Clause]()
    for (h <- heads) {
      val entries = Buffer.create[ClauseEntry]()
      var active: Option[GumboId] = None()
      for (e <- h.entries) {
        val inner = innerContracts(e, all, items)
        val (gOpt, sawMarker) = gumboComment(e, inner)
        if (sawMarker) {
          active = None()
        }
        val g: Option[GumboId] = gOpt match {
          case Some(gid) =>
            active = if (gid.synthetic) Some(gid) else None()
            done.append(gid.idSpan.offset)
            gOpt
          case _ => active
        }
        // an entry has one id: any other comment in front of or inside it labels nothing
        for (l <- labelsIn(tok(e.first).triviaStart, tok(e.end - 1).triviaEnd) if !inRanges(inner, l.idSpan.offset)) {
          val isOwn: B = gOpt match {
            case Some(own) => own.idSpan == l.idSpan
            case _ => F
          }
          if (!isOwn) {
            done.append(l.idSpan.offset)
            warnLabel(l, "has no clause entry of its own")
          }
        }
        entries.append(entryOf(e, g))
      }
      val parts: ISZ[ClausePart] = for (q <- h.parts) yield ClausePart(keyword = tok(q.keyword).text, keywordSpan = tok(q.keyword).span, entry = entryOf(q.entry, None()))
      r.append(Clause(keyword = if (h.context == ClauseContext.Call) "with" else tok(h.keyword).text, form = if (h.inAttr) SpecForm.Attribute else SpecForm.Macro, context = h.context,
        ownerSpan = tok(h.owner).span, keywordSpan = tok(h.keyword).span, triggers = h.triggers, entries = entries.toIS, parts = parts))
    }
    return r.toIS
  }

  /** Warn about the labels in the contracts of the item with header `h` (in Verus or not) and clauses `heads` that no entry has
    * and that are not in `done`: one before a first clause keyword, after a last entry, or on a part labels
    * nothing. Other comments in a body are no labels. */
  def warnOrphans(h: ItemHead, verus: B, heads: ISZ[ClauseHead], items: ISZ[(Z, Z, Z, B, B)], envelopes: ISZ[(Z, Z)], done: ISZ[Z]): Unit = {
    // the tokens of the attributes that are contracts, of the header, of the contracts in the body up to the token
    // after each, and of the payloads of attributes and `proof_with!`; merged in order, so they are disjoint
    val cands = Buffer.create[(Z, Z)]()
    for (a <- h.attrs if RustStream.attrMacros(stream, a._1, a._2, "verus_spec").nonEmpty) {
      cands.append((a._1 + 1, a._2))
    }
    val hasContract = h.kind == RustItemKind.Fn || h.kind == RustItemKind.AssumeSpecification || h.kind == RustItemKind.Const || h.kind == RustItemKind.Static
    if (verus && hasContract) {
      cands.append((h.keyword + 1, if (h.bodyOpen >= 0) h.bodyOpen + 1 else if (h.init._2 > h.init._1) h.init._1 else h.end))
    }
    for (c <- heads) {
      // up to the token after the contract, also after a trailing comma
      val end = clauseEnd(c)
      val e: Z = if (end < h.end && isP(end, ",")) end + 1 else end
      cands.append((c.keyword + 1, if (e < h.end) e + 1 else e))
    }
    // the whole of a contract in an attribute of a statement or expression, or of a `proof_with!` payload, also before
    // its first clause
    for (e <- envelopes) {
      cands.append((e._1 + 1, if (e._2 > e._1 + 1) e._2 else e._1 + 2))
    }
    val ranges = Buffer.create[(Z, Z)]()
    for (c <- ops.ISZOps(cands.toIS).sortWith((x: (Z, Z), y: (Z, Z)) => x._1 < y._1)) {
      addRange(ranges, c._1, c._2)
    }
    // the labels of nested items are theirs
    val itemSpans = Buffer.create[(Z, Z)]()
    for (r <- items) {
      addRange(itemSpans, tok(r._1).span.offset, tok(r._2 - 1).span.end)
    }
    val nested = itemSpans.toIS
    val sorted = ops.ISZOps(done).sortWith((x: Z, y: Z) => x < y)
    var i: Z = 0
    for (r <- ranges.toIS; l <- labelsIn(tok(r._1).triviaStart, tok(r._2 - 1).triviaEnd)) {
      while (i < sorted.size && sorted(i) < l.idSpan.offset) {
        i = i + 1
      }
      if ((i >= sorted.size || sorted(i) != l.idSpan.offset) && !inRanges(nested, l.idSpan.offset)) {
        warnLabel(l, "labels no clause entry")
      }
    }
  }

  /** GUMBOX / contracts.rs doc ids in the leading trivia of token `i`, owned by `owner` */
  def collectDocIds(first: Z, last: Z, owner: ISZ[String], ownerSpan: Span): Unit = {
    // the leading trivia of every token from the item's first token (an attribute or `pub`) to
    // its keyword, so a doc comment after an attribute is found too
    var k = tok(first).triviaStart
    val kEnd = tok(last).triviaEnd
    while (k < kEnd) {
      val tr = stream.toks.trivia(k)
      if (tr.kind == TriviaKind.DocBlockComment) {
        docIdsIn(tr.span, owner, ownerSpan)
      }
      k = k + 1
    }
  }

  /** The GUMBO ids in the doc comment at `span` of the item with path `owner`, line by line (§5.4): the first line
    * names a section (`I-Assm`, `I-Guar`, `Initialize`, `Compute`) or has an id (`guarantee <id>`, `compute <kind>
    * <id>`), and a later `* assume <id>` or `* guarantee <id>` line, with one space after the `*`, has one. Lines are
    * looked at as offsets into the source; text is made only for what is found. */
  def docIdsIn(span: Span, owner: ISZ[String], ownerSpan: Span): Unit = {
    val src = stream.toks.source
    var section: String = ""
    var a = span.offset
    var isFirst = T
    while (a < span.end) {
      var e = a
      while (e < span.end && src.cis(e) != '\n') {
        e = e + 1
      }
      // the line `[a, e)`, without the white space around it and a closing `*/`
      val t0 = trimBounds(a, e)
      var b = t0._1
      var c = t0._2
      if (c - b >= 2 && src.cis(c - 2) == '*' && src.cis(c - 1) == '/') {
        val t = trimBounds(b, c - 2)
        b = t._1
        c = t._2
      }
      if (isFirst) {
        // after the opener `/**`
        if (c - b > 3) {
          val t = trimBounds(b + 3, c)
          b = t._1
          c = t._2
        } else {
          b = c
        }
        val w = wordEnd(b, c)
        val (rb, rc) = trimBounds(w, c)
        val word = src.text(Span(b, w - b))
        if (startsAt(b, c, "I-Assm")) {
          section = "I-Assm"
        } else if (startsAt(b, c, "I-Guar")) {
          section = "I-Guar"
        } else if (startsAt(b, c, "Initialize")) {
          section = "Initialize"
        } else if (startsAt(b, c, "Compute")) {
          section = "Compute"
        } else if (word == "guarantee" && rc > rb) {
          section = "Case"
          docIds.append(GumboDocId(kind = "guarantee", id = src.text(Span(rb, wordEnd(rb, rc) - rb)), idSpan = span, section = section, ownerPath = owner, ownerSpan = ownerSpan))
        } else if ((word == "initialize" || word == "compute" || word == "integration") && rc > rb) {
          val w2 = wordEnd(rb, rc)
          val k2 = src.text(Span(rb, w2 - rb))
          val (sb, sc) = trimBounds(w2, rc)
          section = st"$word $k2".render
          docIds.append(GumboDocId(kind = k2, id = src.text(Span(sb, wordEnd(sb, sc) - sb)), idSpan = span, section = section, ownerPath = owner, ownerSpan = ownerSpan))
        } else {
          section = src.text(Span(b, c - b))
        }
      } else if (c - b >= 3 && src.cis(b) == '*' && src.cis(b + 1) == ' ' && src.cis(b + 2) != ' ') {
        // an id line has exactly one space after the `*`; a descriptor line has more
        val (xb, xc) = trimBounds(b + 1, c)
        val w = wordEnd(xb, xc)
        val (rb, rc) = trimBounds(w, xc)
        val word = src.text(Span(xb, w - xb))
        if ((word == "assume" || word == "assumes" || word == "guarantee") && rc > rb && !hasSpace(rb, rc)) {
          docIds.append(GumboDocId(kind = word, id = src.text(Span(rb, rc - rb)), idSpan = span, section = section, ownerPath = owner, ownerSpan = ownerSpan))
        }
      }
      isFirst = F
      a = e + 1
    }
  }

  /** `[a, b)` without the white space at either end */
  @pure def trimBounds(a: Z, b: Z): (Z, Z) = {
    val cis = stream.toks.source.cis
    var i = a
    while (i < b && cis(i).isWhitespace) {
      i = i + 1
    }
    var j = b
    while (j > i && cis(j - 1).isWhitespace) {
      j = j - 1
    }
    return (i, j)
  }

  /** the end of the word at `a`, before white space or `b` */
  @pure def wordEnd(a: Z, b: Z): Z = {
    val cis = stream.toks.source.cis
    var i = a
    while (i < b && !cis(i).isWhitespace) {
      i = i + 1
    }
    return i
  }

  /** the text `[a, b)` starts with `s` */
  @pure def startsAt(a: Z, b: Z, s: String): B = {
    val cs = conversions.String.toCis(s)
    return b - a >= cs.size && stream.toks.source.startsWith(a, cs)
  }

  /** the text `[a, b)` has a space */
  @pure def hasSpace(a: Z, b: Z): B = {
    var i = a
    while (i < b) {
      if (stream.toks.source.cis(i) == ' ') {
        return T
      }
      i = i + 1
    }
    return F
  }

  /** report diagnostics returned by a body parser */
  def reportAll(diags: ISZ[(Span, String)]): Unit = {
    for (d <- diags) {
      report(d._1, RustBodyParser.kind, d._2)
    }
  }

  def addRegions(rs: ISZ[Region]): Unit = {
    for (r <- rs) {
      regions.append(r)
    }
  }

  def param(a: Z, b: Z, verus: B): RustParam = {
    var s = stream.attrsEnd(a, b)
    var tracked = F
    if (verus && isId(s, "tracked") && s + 1 < b && !isP(s + 1, "::")) {
      tracked = T
      s = s + 1
    }
    val colon = stream.findPunct(s, b, ":")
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
    if (isId(p, "ref")) {
      p = p + 1
    }
    if (isId(p, "mut")) {
      p = p + 1
    }
    // one name for the whole parameter, also in `whole @ (a, b)`
    if (tok(p).isIdentLike && (p + 1 == colon || p + 1 == b || isP(p + 1, "@"))) {
      nameSpanOpt = Some(tok(p).span)
    }
    return RustParam(patternText = patText, typeText = tyText, tracked = tracked, span = spanOf(a, b),
      nameSpanOpt = nameSpanOpt)
  }

  /** the field with head `f`, the `i`-th of its list */
  def fieldOf(f: FieldHead, i: Z): RustField = {
    return RustField(name = if (f.name >= 0) tok(f.name).text else i.string, vis = textOf(f.vis._1, f.vis._2), mode = if (f.mode >= 0) tok(f.mode).text else "",
      typeText = textOf(f.typ._1, f.typ._2), span = spanOf(f.all._1, f.all._2), nameSpan = tok(if (f.name >= 0) f.name else f.typ._1).span)
  }

  def fieldsOf(fs: ISZ[FieldHead]): ISZ[RustField] = {
    val r = Buffer.create[RustField]()
    for (f <- fs) {
      r.append(fieldOf(f, r.size))
    }
    return r.toIS
  }

  def variantOf(v: VariantHead): RustVariant = {
    return RustVariant(name = tok(v.name).text, shape = shapeOf(v.open), fields = fieldsOf(v.fields), discriminantOpt = if (v.value._2 > v.value._1) Some(spanOf(v.value._1, v.value._2)) else None(),
      span = spanOf(v.all._1, v.all._2), nameSpan = tok(v.name).span)
  }

  def returnOf(r: ReturnHead): RustReturn = {
    val x: Z = if (isId(r.pattern._1, "mut")) r.pattern._1 + 1 else r.pattern._1
    return RustReturn(text = textOf(r.all._1, r.all._2), patternText = textOf(r.pattern._1, r.pattern._2), typeText = textOf(r.typ._1, r.typ._2), tracked = r.tracked,
      span = spanOf(r.all._1, r.all._2), nameSpanOpt = if (r.pattern._2 == x + 1) Some(tok(x).span) else None())
  }

  /** Parse the items in `[start, end)`, which are in an item of kind `container` (`Module` also for a file, and
    * `Fn` for any block). With `isOpen`, an attribute around them can be a macro or a `cfg` that rewrites or removes
    * them (see `checkItem`). `inSpec` as in `RustBodyParser`. */
  def parseItems(start: Z, end: Z, modPath: ISZ[String], container: RustItemKind.Type, verus: B, uncertain: B, isOpen: B, inSpec: B, depth: Z): ISZ[RustItem] = {
    // the item before was a damaged prefix that runs into the next one
    var afterDamage = F
    // the path of the items here (`struct_with_invariants!` changes it after its struct)
    var path = modPath
    if (depth > limits.maxNesting) {
      // §4: a documented nesting limit; deeper input is one opaque region, never a stack overflow
      error(start, s"Item nesting deeper than ${limits.maxNesting}")
      regions.append(Region(RegionKind.Opaque, spanOf(start, end), "nesting limit"))
      return ISZ()
    }
    val items = Buffer.create[RustItem]()
    // the inner attributes at the head are the container's
    var i = innerAttrsEnd(start, end)
    val open = isOpen || canRewrite(attrRanges(start, i))
    while (i < end && tok(i).kind != RustTokenKind.Eof) {
      val attrsEnd = stream.attrsEnd(i, end)
      if (i < end && isP(i, ";")) {
        error(i, "Expected an item, found ';'")
        regions.append(Region(RegionKind.Recovered, spanOf(i, i + 1), "item"))
        i = i + 1
      } else if (i < end && isP(i, "}")) {
        // the closer of something around an item here that lost its own, which is diagnosed
        regions.append(Region(RegionKind.Recovered, spanOf(i, i + 1), "item"))
        i = i + 1
      } else if (attrsEnd >= end || tok(attrsEnd).kind == RustTokenKind.Eof) {
        // attributes with no item after them (the container's inner attributes are skipped above): rustc and Verus reject
        // them, and the GUMBO ids in a contract among them label nothing
        if (attrsEnd > i) {
          error(i, "Expected an item after attributes")
          regions.append(Region(RegionKind.Recovered, spanOf(i, attrsEnd), "attributes without an item"))
          var a = i
          while (a < attrsEnd) {
            val b = stream.attrEnd(a, attrsEnd)
            if (b <= a) {
              a = attrsEnd
            } else {
              if (RustStream.attrMacros(stream, a, b, "verus_spec").nonEmpty) {
                for (l <- labelsIn(tok(a + 1).triviaStart, tok(b - 1).triviaEnd)) {
                  warnLabel(l, "labels no clause entry")
                }
              }
              a = b
            }
          }
        }
        i = end
      } else {
        // (the errors from here on are this item's until its nested items are parsed)
        val errStart = errorOffsets.size
        val (h, br) = RustBodyParser.itemAt(stream = stream, i = i, end = end, verus = verus, inSpec = inSpec, invariantBody = container == RustItemKind.MacroCall,
          scopeBase = scopeCount, depth0 = depth, limits = limits)
        scopeCount = scopeCount + br.scopes.size
        reportAll(br.diagnostics)
        addRegions(br.regions)
        if (h.verusBlock) {
          // verus! { … } is transparent: its items join this level, in Verus mode. `verus!` reads them as free items,
          // also in an impl or trait, while `verus_impl!` and `verus_trait_impl!` read members of an impl.
          if (modPath.isEmpty) {
            innerAttrs(h.bodyOpen + 1, stream.closeOf(h.bodyOpen, end), fileAttrs)
          }
          val verusTop0 = verusTop
          verusTop = modPath
          for (vi <- parseItems(start = h.bodyOpen + 1, end = stream.closeOf(h.bodyOpen, end), modPath = modPath,
            container = if (isId(h.bodyOpen - 2, "verus")) RustItemKind.Module else RustItemKind.Impl, verus = T,
            uncertain = uncertain || stream.matchIdx(h.bodyOpen) < 0, isOpen = open || canRewrite(h.attrs), inSpec = F, depth = depth + 1)) {
            items.append(vi)
          }
          verusTop = verusTop0
        } else {
          // §4: an item overlapping an uncertain region (an unclosed delimiter's enclosing group) is
          // never presented as exact
          checkItem(h = h, br = br, container = container, verus = verus, isOpen = open || canRewrite(h.attrs))
          // (decided before `itemOf`, so that the item's children and the records derived from it get it too)
          val item = itemOf(h = h, br = br, start = i, end = end, modPath = path, verus = verus, uncertain = uncertain || afterDamage || itemUncertain(i, h.end),
            isOpen = open || canRewrite(h.attrs), inSpec = inSpec, depth = depth, errStart = errStart)
          items.append(item)
          if (container == RustItemKind.MacroCall && item.kind == RustItemKind.Struct && path.size == modPath.size) {
            // in `struct_with_invariants!` the function after the struct is a method of it
            val gs: ISZ[String] = for (g <- item.generics) yield g.name
            path = modPath :+ (if (gs.isEmpty) st"<${item.name}>".render else st"<${item.name}<${(gs, ", ")}>>".render)
          }
          // what a damaged prefix could not hold (qualifiers before a misspelled word) may belong to the next item,
          // unless the prefix ended a statement or block of its own
          afterDamage = h.kind == RustItemKind.Error && h.end > i && !isP(h.end - 1, ";") && !isP(h.end - 1, "}") && holdsQualifier(i, h.end, verus)
        }
        i = h.end
      }
    }
    // an outer doc comment with no item after it documents nothing (rustc E0585), and its GUMBO ids are lost
    val last: Z = if (i < end) i else end
    if (container != RustItemKind.Fn && (isP(last, "}") || tok(last).kind == RustTokenKind.Eof)) {
      var k = tok(last).triviaStart
      while (k < tok(last).triviaEnd) {
        val tr = stream.toks.trivia(k)
        if ((tr.kind == TriviaKind.DocLineComment || tr.kind == TriviaKind.DocBlockComment) && !ops.StringOps(stream.toks.source.text(tr.span)).startsWith("//!") &&
          !ops.StringOps(stream.toks.source.text(tr.span)).startsWith("/*!")) {
          report(tr.span, RustItemParser.kind, "A doc comment with no item after it documents nothing")
          regions.append(Region(RegionKind.Recovered, tr.span, "doc comment without an item"))
          k = tok(last).triviaEnd
        } else {
          k = k + 1
        }
      }
    }
    return items.toIS
  }

  /** index past the inner attributes at `i` */
  @pure def innerAttrsEnd(i: Z, end: Z): Z = {
    var k = i
    while (k < end && isP(k, "#") && isP(k + 1, "!") && stream.attrEnd(k, end) > k) {
      k = stream.attrEnd(k, end)
    }
    return k
  }

  /** the token ranges of the attributes in `[a, b)` */
  @pure def attrRanges(a: Z, b: Z): ISZ[(Z, Z)] = {
    val r = Buffer.create[(Z, Z)]()
    var k = a
    var n = stream.attrEnd(k, b)
    while (n > k) {
      r.append((k, n))
      k = n
      n = stream.attrEnd(k, b)
    }
    return r.toIS
  }

  /** add the inner attributes at `i`, the first token in a file or in braces, to `r`, and check them */
  def innerAttrs(i: Z, end: Z, r: Buffer[RustAttr]): Unit = {
    val e = innerAttrsEnd(i, end)
    if (e > i) {
      reportAll(RustBodyParser.checkAttrsAt(stream, i, e, limits))
      for (a <- attrRanges(i, e)) {
        r.append(attrAt(a))
      }
    }
  }

  /** One of the attributes `as` is a `cfg` or can be a macro, which can remove or rewrite what it is on. Rust's and
    * Verus's own that do not are known by name. */
  @pure def canRewrite(as: ISZ[(Z, Z)]): B = {
    for (a <- as) {
      val k: Z = if (isP(a._1 + 1, "!")) a._1 + 3 else a._1 + 2
      val w = tok(k).text
      val inert: B = if (isP(k + 1, "::")) w == "verifier" || w == "verus" || w == "rustfmt" || w == "clippy" || w == "diagnostic"
        else RustItemParser.isInertAttr(w)
      if (!inert && RustStream.verusSpecEnd(stream, a) < 0) {
        return T
      }
    }
    return F
  }

  /** the attribute in the token range `a` */
  def attrAt(a: (Z, Z)): RustAttr = {
    val inner = isP(a._1 + 1, "!")
    val open: Z = if (inner) a._1 + 2 else a._1 + 1
    val close = stream.closeOf(open, a._2)
    var pathEnd = open + 1
    while (pathEnd < close && !isP(pathEnd, "(") && !isP(pathEnd, "[") && !isP(pathEnd, "=") && !isP(pathEnd, "{")) {
      pathEnd = pathEnd + 1
    }
    return RustAttr(path = textOf(open + 1, pathEnd), span = spanOf(a._1, a._2), isInner = inner)
  }

  /** The item with header `h`, starting at token `start`, its members and nested items included.
    * `br` is what `itemAt` found in it: scopes, bindings, clauses, and its body or initializer. */
  def itemOf(h: ItemHead, br: BodyResult, start: Z, end: Z, modPath: ISZ[String], verus: B, uncertain: B, isOpen: B, inSpec: B, depth: Z, errStart: Z): RustItem = {
    val attrs = Buffer.create[RustAttr]()
    for (a <- h.attrs) {
      attrs.append(attrAt(a))
    }
    if (h.bodyOpen >= 0 && (h.kind == RustItemKind.Module || h.kind == RustItemKind.Impl || h.kind == RustItemKind.Trait || h.kind == RustItemKind.ExternBlock)) {
      innerAttrs(h.bodyOpen + 1, stream.closeOf(h.bodyOpen, h.end), attrs)
    }
    val quals = Buffer.create[String]()
    var mode: String = ""
    var publish: String = ""
    var isBroadcast = F
    for (q <- h.quals) {
      val text: String = if (isId(q._1, "extern") && q._2 > q._1 + 1) st"extern ${textOf(q._1 + 1, q._2)}".render else stream.nameText(q._1, q._2)
      val rank = RustItemParser.qualifierRank(tok(q._1).text)
      if (rank == RustItemParser.publishRank) {
        publish = text
      } else if (rank == RustItemParser.broadcastRank) {
        isBroadcast = T
      } else if (rank == RustItemParser.modeRank) {
        mode = text
      } else {
        quals.append(text)
      }
    }
    if (h.kind == RustItemKind.Static && isId(h.keyword + 1, "mut")) {
      quals.append("mut")
    }
    val retOpt: Option[RustReturn] = h.retOpt match {
      case Some(r) => Some(returnOf(r))
      case _ => None()
    }
    val isTarget = h.kind == RustItemKind.AssumeSpecification && h.parts.nonEmpty
    val named = h.name >= 0 && h.kind != RustItemKind.MacroCall
    val name: String = if (named) tok(h.name).text else if (h.kind == RustItemKind.MacroCall) textOf(h.keyword, h.name + 1) else if (isTarget) stream.nameText(h.parts(0)._1, h.parts(0)._2) else ""
    val path: ISZ[String] = if (name == "") modPath else modPath :+ name
    val nameSpanOpt: Option[Span] = if (named) Some(tok(h.name).span) else if (isTarget) Some(spanOf(h.parts(0)._1, h.parts(0)._2)) else None()
    val hasBody = h.bodyOpen >= 0 && isP(h.bodyOpen, "{")
    // (a list of members can end before what matches its opener, see `memberClose`)
    val unc = uncertain || h.isDamaged || (hasBody && (stream.matchIdx(h.bodyOpen) < 0 || stream.matchIdx(h.bodyOpen) >= h.end))
    val close: Z = if (h.bodyOpen >= 0) stream.closeOf(h.bodyOpen, h.end) else h.end
    val bodySpanOpt: Option[Span] = if (hasBody) Some(spanOf(h.bodyOpen, stream.skipTree(h.bodyOpen, h.end))) else None()
    val labels = Buffer.create[Z]()
    val ownClauses = clausesOf(heads = for (c <- br.clauses if c.isItemClause) yield c, all = br.clauses, items = br.itemRanges, done = labels)
    val innerClauses = clausesOf(heads = for (c <- br.clauses if !c.isItemClause) yield c, all = br.clauses, items = br.itemRanges, done = labels)
    if (h.kind == RustItemKind.Fn || h.kind == RustItemKind.AssumeSpecification || h.kind == RustItemKind.Const || h.kind == RustItemKind.Static ||
      br.clauses.nonEmpty || br.envelopes.nonEmpty) {
      warnOrphans(h = h, verus = verus, heads = br.clauses, items = br.itemRanges, envelopes = br.envelopes, done = labels.toIS)
    }
    if (h.kind == RustItemKind.Fn && named) {
      derivedOfFn(h = h, br = br, name = name, modPath = modPath, span = spanOf(start, h.end), unc = unc, errStart = errStart)
    }
    val headStart: Z = if (h.vis._2 > h.vis._1) h.vis._1 else if (h.quals.nonEmpty) h.quals(0)._1 else h.keyword
    // a constant without an initializer, or an item of another kind, has a body only for its clauses
    val hasResult = h.kind == RustItemKind.Fn || br.nodeOpt.nonEmpty || br.scopes.nonEmpty
    val base = RustItem(kind = h.kind, name = name, path = path, span = spanOf(start, h.end), nameSpanOpt = nameSpanOpt,
      vis = if (h.vis._2 > h.vis._1) textOf(h.vis._1, h.vis._2) else "", attrs = attrs.toIS, qualifiers = quals.toIS, mode = mode, publish = publish, isBroadcast = isBroadcast,
      generics = genericsOf(h.generics), genericsText = if (h.generics._2 > h.generics._1 + 2) stream.nameText(h.generics._1 + 1, h.generics._2 - 1) else "", params = for (r <- h.params) yield param(r._1, r._2, verus), retOpt = retOpt, typeText = textOf(h.typ._1, h.typ._2),
      headSpan = spanOf(headStart, if (h.bodyOpen > headStart) h.bodyOpen else if (h.init._2 > h.init._1) h.init._1 - 1 else h.end), bodySpanOpt = bodySpanOpt,
      clauses = ownClauses, innerClauses = innerClauses, fields = ISZ(), shapeOpt = if (h.kind != RustItemKind.Struct) None() else Some(shapeOf(h.bodyOpen)), variants = ISZ(),
      paths = if (h.kind == RustItemKind.GlobalLayout) ISZ() else for (p <- h.parts) yield RustPathRef(text = stream.nameText(p._1, p._2), span = spanOf(p._1, p._2)),
      layoutOpt = if (h.kind == RustItemKind.GlobalLayout && h.parts.size > 1) Some(layoutOf(h)) else None(), selfType = "", traitOpt = None(), isNegativeImpl = F, children = ISZ(), inVerus = verus,
      uncertain = unc, body = if (hasResult) Some(br) else None())
    // `#[verus_verify]` on an impl is for its functions, and on a module or trait for nothing in it
    val inner: B = if (h.kind == RustItemKind.Fn || h.kind == RustItemKind.Const || h.kind == RustItemKind.Static || h.kind == RustItemKind.Impl) br.inSpec else inSpec
    if (h.bodyOpen >= 0 && (h.kind == RustItemKind.Struct || h.kind == RustItemKind.Union || h.kind == RustItemKind.Enum)) {
      return base(fields = fieldsOf(br.fields), variants = for (v <- br.variants) yield variantOf(v), children = nestedItems(br, base, isOpen))
    }
    // any item can have items in its clauses, its body or value, or a constant in a type
    val nested = nestedItems(br, base, isOpen)
    h.kind match {
      case RustItemKind.Fn =>
        collectDocIds(start, h.keyword, path, spanOf(start, h.end))
        return base(children = nested)
      case RustItemKind.Error =>
        // the ids of a doc comment before damage stay in the index, owned by no function (a `*/` inside a GUMBOX
        // descriptor ends the comment early, and what follows it is reported as no item)
        collectDocIds(start, start, ISZ(), spanOf(start, h.end))
        return base(children = nested)
      case RustItemKind.Impl =>
        val selfType: String = if (h.implSelf._2 > h.implSelf._1) stream.nameText(h.implSelf._1, h.implSelf._2) else ""
        val isTraitImpl = h.implTrait._2 > h.implTrait._1
        val traitText: String = if (isTraitImpl) stream.nameText(h.implTrait._1, h.implTrait._2) else ""
        val isNegative = isTraitImpl && isP(h.implTrait._1 - 1, "!")
        val seg: String = if (isNegative) st"<!$traitText for $selfType>".render else if (isTraitImpl) st"<$traitText for $selfType>".render else st"<$selfType>".render
        val traitOpt: Option[String] = if (isTraitImpl) Some(traitText) else None()
        return base(selfType = selfType, traitOpt = traitOpt, isNegativeImpl = isNegative,
          children = nested ++ membersOf(h = h, close = close, path = modPath :+ seg, verus = verus, unc = unc, isOpen = isOpen, inSpec = inner, depth = depth))
      case RustItemKind.Trait =>
        return base(children = nested ++ membersOf(h = h, close = close, path = path, verus = verus, unc = unc, isOpen = isOpen, inSpec = inner, depth = depth))
      case RustItemKind.Module =>
        return base(children = nested ++ membersOf(h = h, close = close, path = path, verus = verus, unc = unc, isOpen = isOpen, inSpec = inner, depth = depth))
      case RustItemKind.ExternBlock =>
        return base(children = nested ++ membersOf(h = h, close = close, path = path, verus = verus, unc = unc, isOpen = isOpen, inSpec = inner, depth = depth))
      case RustItemKind.MacroCall =>
        val open = h.name + 2
        // (unlike `seq!`, the name is no other crate's, and the macro wraps what it makes in `verus!` itself)
        if (isId(h.name, "struct_with_invariants") && open < h.end && stream.isOpener(open)) {
          return base(children = withInvariants(h = h, open = open, modPath = modPath, unc = unc, isOpen = isOpen, inSpec = inSpec, depth = depth))
        }
        opaque = opaque + 1
        regions.append(Region(RegionKind.Opaque, spanOf(h.keyword, h.end), "macro invocation"))
        return base
      case _ => return base(children = nested)
    }
  }

  /** What Verus generates from the function `name` with header `h` (§5.5 `Derived`): the spec function of `dual_spec`, the
    * verified function of an attribute-form `with` (in a function with a body), and the predicate type of an atomic spec,
    * which is at the module level also for a method. */
  def derivedOfFn(h: ItemHead, br: BodyResult, name: String, modPath: ISZ[String], span: Span, unc: B, errStart: Z): Unit = {
    val source = modPath :+ name
    // a diagnostic in the tokens `[a, b)`: the part that gives a name is damaged. It is the item's own (its body's, or
    // one reported since `errStart`), or one found before the items were parsed; the rest are other items'. The item's
    // own are sorted when first asked for, so each record costs a binary search.
    var ownOpt: Option[ISZ[Z]] = None()
    @pure def firstAtOrAfter(xs: ISZ[Z], o: Z): Z = {
      var lo: Z = 0
      var hi: Z = xs.size
      while (lo < hi) {
        val mid = (lo + hi) / 2
        if (xs(mid) < o) {
          lo = mid + 1
        } else {
          hi = mid
        }
      }
      return lo
    }
    def damaged(a: Z, b: Z): B = {
      val sp = spanOf(a, b)
      val own: ISZ[Z] = ownOpt match {
        case Some(xs) => xs
        case _ =>
          val buf = Buffer.create[Z]()
          for (d <- br.diagnostics) {
            buf.append(d._1.offset)
          }
          var k = errStart
          while (k < errorOffsets.size) {
            buf.append(errorOffsets.data(k))
            k = k + 1
          }
          val xs = ops.ISZOps(buf.toIS).sortWith((x: Z, y: Z) => x < y)
          ownOpt = Some(xs)
          xs
      }
      val i = firstAtOrAfter(own, sp.offset)
      if (i < own.size && own(i) < sp.end) {
        return T
      }
      val e = firstAtOrAfter(earlyErrors, sp.offset)
      return e < earlyErrors.size && earlyErrors(e) < sp.end
    }
    for (a <- h.attrs; v <- RustStream.attrMacros(stream, a._1, a._2, "verus_verify") if v.open >= 0) {
      for (r <- stream.splitTop(v.open + 1, stream.closeOf(v.open, v.limit), ",") if r._2 > r._1 && isId(r._1, "dual_spec")) {
        val k = r._1
        val n: String = if (isP(k + 1, "(") && stream.nameable(k + 2)) tok(k + 2).text else st"__VERUS_SPEC_$name".render
        derived.append(RustDerived(kind = DerivedKind.DualSpec, name = n, path = modPath :+ n, sourcePath = source, sourceSpan = span, uncertain = unc || damaged(a._1, a._2)))
      }
    }
    var verified = F
    for (c <- br.clauses if c.isItemClause) {
      val w = tok(c.keyword).text
      if (c.inAttr && w == "with" && h.bodyOpen >= 0 && !verified) {
        verified = T
        val n = st"_VERUS_VERIFIED_$name".render
        derived.append(RustDerived(kind = DerivedKind.VerifiedFunction, name = n, path = modPath :+ n, sourcePath = source, sourceSpan = span, uncertain = unc))
      }
      if (!c.inAttr && w == "atomically") {
        var n = st"${RustItemParser.pascalCase(name)}AtomicUpdatePredicate".render
        for (q <- c.parts if isId(q.keyword, "type")) {
          n = textOf(q.entry.first, q.entry.end)
        }
        // (the clause with its `{ … }`, also when nothing in it could be parsed)
        val ce0 = clauseEnd(c)
        val ce: Z = if (isP(ce0, ")")) ce0 + 1 else ce0
        val atomicEnd: Z = if (isP(ce, "{") && ce != h.bodyOpen) stream.closeOf(ce, h.end) + 1 else ce
        // (at the top of the `verus!` invocation, `additional_items`, also for a method or a function in a module)
        derived.append(RustDerived(kind = DerivedKind.AtomicPredicate, name = n, path = verusTop :+ n, sourcePath = source, sourceSpan = span,
          uncertain = unc || damaged(c.keyword, atomicEnd)))
      }
    }
  }

  /** The items of `struct_with_invariants!` (`struct_decl_inv.rs`), whose argument opens at `open`: a struct, and a `spec`
    * function whose first parameter is `self` and whose body has invariant declarations (`RustBodyParser.invariantDecls`);
    * the function is a method of the struct. */
  def withInvariants(h: ItemHead, open: Z, modPath: ISZ[String], unc: B, isOpen: B, inSpec: B, depth: Z): ISZ[RustItem] = {
    val r = parseItems(start = open + 1, end = stream.closeOf(open, h.end), modPath = modPath, container = RustItemKind.MacroCall, verus = T,
      uncertain = unc || stream.matchIdx(open) < 0, isOpen = isOpen, inSpec = inSpec, depth = depth + 1)
    val shaped = r.size == 2 && r(0).kind == RustItemKind.Struct && r(1).kind == RustItemKind.Fn
    if (!shaped) {
      error(h.name, "struct_with_invariants holds a struct and then a spec function")
      // (what is there cannot be told for sure: the function's path, for one, depends on the struct)
      return for (x <- r) yield RustItemParser.allUncertain(x)
    } else if (r(0).shapeOpt != Some(RustShape.Struct)) {
      error(h.name, "The struct of struct_with_invariants has named fields")
    } else if (r(1).mode != "spec") {
      error(h.name, "The function of struct_with_invariants is a spec function")
    } else if (r(1).params.isEmpty || !ops.StringOps(r(1).params(0).patternText).endsWith("self")) {
      error(h.name, "The first parameter of the function of struct_with_invariants is self")
    }
    if (r.size >= 1 && r(0).kind == RustItemKind.Struct) {
      // the type aliases of the fields, and the predicate types of the fields with an invariant
      val s = r(0)
      for (f <- s.fields) {
        val n = st"FieldType_${s.name}_${f.name}".render
        derived.append(RustDerived(kind = DerivedKind.FieldTypeAlias, name = n, path = modPath :+ n, sourcePath = s.path, sourceSpan = s.span, uncertain = s.uncertain))
      }
      if (r.size >= 2) {
        r(1).body match {
          case Some(b) =>
            for (k <- b.invariantFields) {
              val n = st"InvariantPredicate_auto_${s.name}_${tok(k).text}".render
              derived.append(RustDerived(kind = DerivedKind.InvariantPredicate, name = n, path = modPath :+ n, sourcePath = s.path, sourceSpan = s.span,
                uncertain = s.uncertain || r(1).uncertain))
            }
          case _ =>
        }
      }
    }
    return r
  }

  def membersOf(h: ItemHead, close: Z, path: ISZ[String], verus: B, unc: B, isOpen: B, inSpec: B, depth: Z): ISZ[RustItem] = {
    if (h.bodyOpen < 0) {
      return ISZ()
    }
    return parseItems(start = h.bodyOpen + 1, end = close, modPath = path, container = h.kind, verus = verus, uncertain = unc, isOpen = isOpen, inSpec = inSpec, depth = depth + 1)
  }

  def layoutOf(h: ItemHead): RustLayout = {
    def number(i: Z): String = {
      return stream.toks.source.text(spanOf(h.parts(i)._1, h.parts(i)._2))
    }
    return RustLayout(isLayout = isId(h.keyword + 1, "layout"), typeText = textOf(h.parts(0)._1, h.parts(0)._2), size = number(1),
      alignOpt = if (h.parts.size > 2) Some(number(2)) else None())
  }

  /** Whether the item with header `h` is what its container, its qualifiers, and its body allow. Most of it is
    * Verus's (syn `parse_signature`, `peek_signature`, and `stmt::parse_stmt`, and the checks in
    * `builtin_macros`); rules about types, and whether a name is visible where `open` needs it, are left to it.
    *
    * With `isOpen`, an attribute on the item or around it can rewrite or remove it. Then only the rules of the
    * grammar count, not those that the compiler or `builtin_macros` check afterwards. */
  def checkItem(h: ItemHead, br: BodyResult, container: RustItemKind.Type, verus: B, isOpen: B): Unit = {
    if (h.kind == RustItemKind.Error || h.kind == RustItemKind.MacroCall || h.kind == RustItemKind.MacroRules) {
      return
    }
    val inTrait = container == RustItemKind.Trait
    val kw = h.keyword
    val isFn = h.kind == RustItemKind.Fn
    val isConst = h.kind == RustItemKind.Const
    val isStatic = h.kind == RustItemKind.Static
    val isType = h.kind == RustItemKind.Struct || h.kind == RustItemKind.Enum
    // ---- what the container holds
    val fits: B = container match {
      case RustItemKind.Impl => isFn || isConst || h.kind == RustItemKind.TypeAlias || h.kind == RustItemKind.BroadcastGroup
      case RustItemKind.Trait => isFn || isConst || h.kind == RustItemKind.TypeAlias
      case RustItemKind.ExternBlock => isFn || isStatic || h.kind == RustItemKind.TypeAlias
      case _ => T
    }
    if (!fits) {
      val where: String = if (container == RustItemKind.ExternBlock) "extern block" else if (inTrait) "trait" else "impl"
      error(kw, s"This item cannot be in ${if (where == "trait") "a" else "an"} $where")
    }
    if (container == RustItemKind.Fn && verus) {
      checkNested(h)
    }
    if ((h.kind == RustItemKind.BroadcastUse || h.kind == RustItemKind.GlobalLayout) && h.vis._2 > h.vis._1) {
      error(h.vis._1, s"'${tok(kw).text}' has no visibility here")
    }
    // ---- the qualifiers and their order
    var mode: Z = -1
    var publish: Z = -1
    var broadcast: Z = -1
    var last: Z = -1
    for (q <- h.quals) {
      val w = tok(q._1).text
      val rank = RustItemParser.qualifierRank(w)
      if (rank == RustItemParser.modeRank) {
        mode = q._1
      } else if (rank == RustItemParser.publishRank) {
        publish = q._1
      } else if (rank == RustItemParser.broadcastRank) {
        broadcast = q._1
      }
      val isData = w == "ghost" || w == "tracked"
      val allowed: B =
        if (isOpen && (w == "safe" || w == "unsafe" || ((isConst || isStatic) && rank == RustItemParser.modeRank)) && (isFn || isConst || isStatic)) T
        else if (isFn) !isData && (rank < RustItemParser.broadcastRank && rank != RustItemParser.publishRank || container != RustItemKind.ExternBlock) && w != "auto" && (w != "safe" || container == RustItemKind.ExternBlock)
        else if (isConst) (rank == RustItemParser.modeRank && !isData && w != "axiom") || (rank == RustItemParser.publishRank && w != "uninterp") || w == "default"
        else if (isStatic) (container == RustItemKind.ExternBlock && (w == "unsafe" || w == "safe")) || w == "exec" || rank == RustItemParser.publishRank
        else if (isType) isData || w == "exec"
        else if (h.kind == RustItemKind.Trait) w == "unsafe" || w == "auto" || w == "const"
        else if (h.kind == RustItemKind.Impl) w == "unsafe" || w == "default" || w == "const"
        else if (h.kind == RustItemKind.ExternBlock) w == "unsafe" || w == "extern"
        else h.kind == RustItemKind.TypeAlias && w == "default"
      if (!allowed) {
        error(q._1, s"'$w' does not apply to this item")
      } else if (rank == last) {
        error(q._1, if (w == tok(q._1 - 1).text) s"Repeated '$w'" else s"'$w' does not go with the word before it")
      } else if (rank < last && !(isConst && w == "default")) {
        error(q._1, s"'$w' is too late: the order is 'default', 'open' or 'closed', 'const', 'async', 'unsafe', 'extern', 'broadcast', and the mode")
      }
      last = rank
      if (q._2 > q._1 + 1 && w != "extern") {
        val isPath = isId(q._1 + 2, "in") && q._2 > q._1 + 4
        val isOne = q._2 == q._1 + 4 && (isId(q._1 + 2, "crate") || isId(q._1 + 2, "self") || isId(q._1 + 2, "super"))
        if (!((w == "open" && (isPath || isOne)) || (w == "spec" && q._2 == q._1 + 4 && isId(q._1 + 2, "checked")))) {
          error(q._1 + 1, s"Unexpected argument of '$w'")
        }
      }
    }
    if (inTrait && isConst && (mode >= 0 || publish >= 0)) {
      error(if (publish >= 0) publish else mode, "A constant in a trait has no mode")
    }
    if (inTrait && isConst) {
      for (c <- br.clauses if !c.inAttr && c.context == ClauseContext.Constant) {
        error(c.keyword, "A constant in a trait has no contract")
      }
    }
    if (isOpen) {
      return
    }
    // (what is missing in a damaged item is diagnosed already)
    val intact = br.diagnostics.isEmpty
    if (isFn) {
      val m: String = if (mode >= 0) tok(mode).text else ""
      val isProof = m == "proof" || m == "axiom"
      val hasBody = h.bodyOpen >= 0
      if (publish >= 0 && m != "spec") {
        error(publish, s"Only a spec function can be '${tok(publish).text}'")
      }
      if (broadcast >= 0 && !isProof) {
        error(broadcast, "Only a proof function can be 'broadcast'")
      }
      for (q <- h.quals if (isId(q._1, "unsafe") || isId(q._1, "async")) && (isProof || m == "spec")) {
        error(q._1, s"Only an exec function can be '${tok(q._1).text}'")
      }
      if (hasBody) {
        if (publish >= 0 && isId(publish, "uninterp")) {
          error(h.bodyOpen, "An 'uninterp' function has no body")
        } else if (m == "spec" && publish < 0 && h.vis._2 > h.vis._1) {
          error(mode, "A spec function that is not private must be 'open' or 'closed'")
        }
        if (m == "axiom") {
          error(h.bodyOpen, "An 'axiom' has no body")
        }
        if (container == RustItemKind.ExternBlock) {
          error(h.bodyOpen, "A function in an extern block has no body")
        }
      } else if (intact && container != RustItemKind.Trait && container != RustItemKind.ExternBlock) {
        if (m == "proof") {
          error(mode, "A 'proof' function must have a body; an 'axiom' has none")
        } else if (!verus) {
          error(h.name, "A function outside of a trait or an extern block must have a body")
        }
      }
      if (m == "axiom" && inTrait) {
        error(mode, "A trait has no 'axiom'")
      }
    } else if (isConst || isStatic) {
      val hasInit = h.init._2 > h.init._1
      if (intact && !hasInit && !inTrait && container != RustItemKind.ExternBlock) {
        error(h.name, "A constant outside of a trait must have a value")
      }
      for (c <- br.clauses if !c.inAttr && c.context == ClauseContext.Constant) {
        if (!inTrait && (mode < 0 || !(isId(mode, "exec") || isId(mode, "proof")))) {
          error(c.keyword, "Only an 'exec' or 'proof' constant has a contract")
        }
      }
    }
  }

  /** In a block, Verus reads only some of its items as such: those that start with `pub`, and `spec fn`,
    * `proof fn`, `spec const`, `exec const`, a `ghost` or `tracked` type, `broadcast use`, and
    * `broadcast proof fn`. */
  def checkNested(h: ItemHead): Unit = {
    if (h.vis._2 > h.vis._1) {
      return
    }
    val first: Z = if (h.quals.nonEmpty) h.quals(0)._1 else if (h.kind == RustItemKind.BroadcastGroup) h.keyword - 1 else h.keyword
    val next = first + 1
    val w = tok(first).text
    val ok: B = w match {
      case "spec" => isId(next, "fn") || isId(next, "const")
      case "proof" => isId(next, "fn")
      case "exec" => isId(next, "const")
      case "ghost" => isId(next, "struct") || isId(next, "enum")
      case "tracked" => isId(next, "struct") || isId(next, "enum")
      case "broadcast" => isId(next, "use") || isId(next, "proof")
      case "open" => F
      case "closed" => F
      case "uninterp" => F
      case "axiom" => F
      case "assume_specification" => F
      case "global" => F
      case _ => T
    }
    if (!ok) {
      error(first, s"Verus does not read an item that starts with '$w' in a block${if (w == "assume_specification" || w == "global") "" else "; 'pub' before it would help"}")
    }
  }

  /** The items nested in a function, in a constant's initializer (which often holds whole impls,
    * `const _: () = { … };`), or in a clause, parsed at the depth where the body parser met them (§5.2,
    * §5.5). */
  /** the tokens `[a, b)` have a visibility or a qualifier, which an item after them may have lost */
  @pure def holdsQualifier(a: Z, b: Z, verus: B): B = {
    var k = a
    while (k < b) {
      if (tok(k).kind == RustTokenKind.Ident && (tok(k).text == "pub" || RustStream.isQualifierWord(tok(k).text, verus))) {
        return T
      }
      k = k + 1
    }
    return F
  }

  /** the items in `ranges`: the range, the nesting around it, whether it is Verus code, and whether `proof_with!` has an
    * effect there (`RustBodyParser.inSpec`), as the body parser found them */
  def nestedItems(br: BodyResult, base: RustItem, isOpen: B): ISZ[RustItem] = {
    val nested = Buffer.create[RustItem]()
    val damagedStarts = HashSSet.empty[Z] ++ br.damagedItems
    for (r <- br.itemRanges) {
      // (after a damaged prefix that held a qualifier, as `afterDamage` at item level)
      val damaged = damagedStarts.contains(r._1)
      for (ni <- parseItems(start = r._1, end = r._2, modPath = base.path, container = RustItemKind.Fn, verus = r._4, uncertain = base.uncertain || damaged, isOpen = isOpen,
        inSpec = r._5, depth = r._3)) {
        nested.append(ni)
      }
    }
    return nested.toIS
  }

  /** the generic parameters in the tokens `g`, from the `<` past the `>` */
  def genericsOf(g: (Z, Z)): ISZ[RustGeneric] = {
    val r = Buffer.create[RustGeneric]()
    if (g._2 > g._1 + 2 && isP(g._1, "<") && stream.angleEnd(g._1, g._2) == g._2) {
      for (p <- stream.splitTop(g._1 + 1, g._2 - 1, ",")) {
        val a = stream.attrsEnd(p._1, p._2)
        val isConst = isId(a, "const")
        val x: Z = if (isConst) a + 1 else a
        if (x < p._2) {
          r.append(RustGeneric(name = stream.nameText(x, x + 1), isConst = isConst, text = textOf(a, p._2), span = spanOf(a, p._2), nameSpan = tok(x).span))
        }
      }
    }
    return r.toIS
  }

  /** the shape of a struct or variant whose list opens at `open`, or that has none (-1) */
  @pure def shapeOf(open: Z): RustShape.Type = {
    return if (open < 0) RustShape.Unit else if (isP(open, "(")) RustShape.Tuple else RustShape.Struct
  }
}
