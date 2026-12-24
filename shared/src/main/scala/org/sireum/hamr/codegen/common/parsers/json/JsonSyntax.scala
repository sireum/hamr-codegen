// #Sireum
package org.sireum.hamr.codegen.common.parsers.json

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, EditPolicyHeader, LineComment, ParserLimits, Region,
  RegionKind, SourceText, Span, TriviaKind}

/** The JSON parser (§7.5) over `JsonLexer`'s tokens, by mode: an explicit stack of open objects and arrays (no
  * recursion; nesting is bounded by `limits.maxDataNesting`), every value indexed with its span, members with their keys' spans.
  * The comments of `HashComment` and `Jsonc` go to `CommentMeta` (markers, placeholders, edit-policy headers); a
  * top-level `"_comment"` member is the file's edit-policy header (§4).
  *
  * Recovery envelope (§4). A missing `,` between members or elements, or a missing `:` after a key, is reported and
  * assumed. A trailing comma is reported (allowed in `Jsonc`). A key that is not a string (a word, a number) is
  * reported and taken as the key; a missing key (a `:`, `{`, or `[` where a key belongs) is reported and the member
  * read without one. A member (`"key":`) inside an array closes the arrays up to the object it is in (the array is
  * missing its `]`), each reported and uncertain; a member where a value belongs (or at the top level) opens an
  * object without its `{`, reported and uncertain, which the next `}` closes. A closer that does not match the innermost container closes up to the nearest one it
  * matches (searched at most `limits.maxSearch` deep), each container it skips reported and uncertain; one that matches
  * none, and any other token where it cannot stand, is reported and skipped (a recovered region). A value missing
  * where one is required is a `Missing` value. Containers open at the end of the input close there, reported and
  * uncertain; the values of a container recovery closed are uncertain too (they may be its parent's). A container
  * nested deeper than `limits.maxDataNesting` (10,000 by default), an object missing its `{` included, is reported and
  * uncertain, its content skipped through its matching closer as one recovered region (a closer matching nothing
  * inside it ends the skip if it matches a container open outside, and is skipped otherwise). A second top-level value is reported and kept. Lexical damage (an unterminated string ends at its line's
  * end; an unterminated block comment runs to the end) is the lexer's. Never halts; linear in the tokens (times
  * `maxSearch` for a mismatched closer). */
object JsonSyntax {

  val kind: String = "JsonParser"

  def parse(source: SourceText, mode: JsonMode.Type, reporter: Reporter): JsonIndex = {
    return parseWith(source = source, mode = mode, limits = ParserLimits.default, reporter = reporter)
  }

  def parseWith(source: SourceText, mode: JsonMode.Type, limits: ParserLimits, reporter: Reporter): JsonIndex = {
    val toks = JsonLexer.lex(source, mode, reporter)
    val p = JsonParser(source = source, ts = toks.tokens, mode = mode, limits = limits,
      errs = Buffer.create[(Span, String)](), vals = Buffer.create[JsonValue](), regions = Buffer.create[Region](),
      open = Buffer.create[Z](), state = Buffer.create[Z](), lastKid = Buffer.create[Z](), prevKid = Buffer.create[Z](),
      pos = 0, pendingKey = Span(-1, 0), roots = 0)
    p.document()
    var reported: Z = 0
    for (e <- p.errs.toIS if reported < limits.maxReported) {
      reporter.error(Some(source.pos(e._1)), kind, e._2)
      reported = reported + 1
    }
    val vs = p.vals.toIS
    val n = vs.size
    val first = MSZ.create(n, -1)
    val next = MSZ.create(n, -1)
    val last = MSZ.create(n, -1)
    val rootsBuf = Buffer.create[Z]()
    for (v <- vs) {
      val q = v.parent
      if (q < 0) {
        rootsBuf.append(v.id)
      } else {
        if (first(q) < 0) {
          first(q) = v.id
        } else {
          next(last(q)) = v.id
        }
        last(q) = v.id
      }
    }
    // comment-borne metadata (`#` and `//` comments: openers of 1 and 2), and the `"_comment"` member's policy
    val roots = rootsBuf.toIS
    val hash = Buffer.create[LineComment]()
    val slash = Buffer.create[LineComment]()
    for (t <- toks.trivia if t.kind == TriviaKind.LineComment) {
      val opener: Z = if (source.cis(t.span.offset) == '#') 1 else 2
      val body = source.text(Span(t.span.offset + opener, t.span.length - opener))
      if (opener == 1) {
        hash.append(LineComment(t.span, body))
      } else {
        slash.append(LineComment(t.span, body))
      }
    }
    val m1 = CommentMeta.scanWith(source = source, comments = hash.toIS, openerLength = 1, limits = limits, reporter = reporter)
    val m2 = CommentMeta.scan(source, slash.toIS, limits, reporter)
    var headers: ISZ[EditPolicyHeader] = m1.headers ++ m2.headers
    var commentMember: Option[Z] = None()
    if (roots.size >= 1 && vs(roots(0)).kind == JsonValueKind.Object) {
      var c = first(roots(0))
      while (c >= 0 && commentMember.isEmpty) {
        vs(c).keySpanOpt match {
          case Some(k) if JsonIndex.decode(source, k) == "_comment" && vs(c).kind == JsonValueKind.Str =>
            commentMember = Some(c)
            CommentMeta.policyOf(JsonIndex.decode(source, vs(c).span)) match {
              case Some(pol) => headers = headers :+ EditPolicyHeader(pol, Span(k.offset, vs(c).span.end - k.offset))
              case _ =>
            }
          case _ =>
        }
        c = next(c)
      }
    }
    return JsonIndex(source = source, tokens = toks, values = vs, firstChild = first.toIS, nextSibling = next.toIS,
      roots = roots, regions = p.regions.toIS, markers = m1.markers ++ m2.markers,
      placeholders = m1.placeholders ++ m2.placeholders, headers = headers, commentMemberOpt = commentMember,
      lexErrors = toks.errorCount, parseErrors = p.errs.size)
  }

  // the parser's states for an open container
  val objFirst: Z = 0 // after `{`: a key or `}`
  val objKey: Z = 1 // after `,`: a key (`}` in Jsonc)
  val objColon: Z = 2 // after a key: `:`
  val objValue: Z = 3 // after `:`: a value
  val objNext: Z = 4 // after a member: `,` or `}`
  val arrFirst: Z = 5 // after `[`: a value or `]`
  val arrValue: Z = 6 // after `,`: a value (`]` in Jsonc)
  val arrNext: Z = 7 // after an element: `,` or `]`
}

/** The parser's state (`JsonSyntax.parseWith`): the tokens, the errors (reported after the parse), the values so far,
  * the open containers with their states, the key awaiting its value, and the number of top-level values. */
@record class JsonParser(val source: SourceText,
                         val ts: ISZ[JsonToken],
                         val mode: JsonMode.Type,
                         val limits: ParserLimits,
                         val errs: Buffer[(Span, String)],
                         val vals: Buffer[JsonValue],
                         val regions: Buffer[Region],
                         val open: Buffer[Z],
                         val state: Buffer[Z],
                         val lastKid: Buffer[Z],
                         val prevKid: Buffer[Z],
                         var pos: Z,
                         var pendingKey: Span,
                         var roots: Z) {

  def err(span: Span, msg: String): Unit = {
    errs.append((span, msg))
  }

  def cur: JsonToken = {
    return ts(pos)
  }

  def advance(): Unit = {
    if (pos < ts.size - 1) {
      pos = pos + 1
    }
  }

  @strictpure def isValueStart(k: JsonTokenKind.Type): B = k == JsonTokenKind.LBrace || k == JsonTokenKind.LBracket ||
    k == JsonTokenKind.Str || k == JsonTokenKind.Num || k == JsonTokenKind.True || k == JsonTokenKind.False ||
    k == JsonTokenKind.Null

  def top: Z = {
    return if (open.size == 0) -1 else open.data(open.size - 1)
  }

  def topState: Z = {
    return state.data(state.size - 1)
  }

  def setState(s: Z): Unit = {
    state.data(state.size - 1) = s
  }

  /** adds a value of `kind` at `span` in the innermost container (with the pending key, if any) */
  def add(kind: JsonValueKind.Type, span: Span): Z = {
    val id = vals.size
    val key: Option[Span] = if (pendingKey.offset >= 0) Some(pendingKey) else None()
    val p = top
    prevKid.append(if (p >= 0) lastKid.data(p) else -1)
    lastKid.append(-1)
    if (p >= 0) {
      lastKid.data(p) = id
    }
    vals.append(JsonValue(id = id, kind = kind, parent = p, span = span, keySpanOpt = key, uncertain = F))
    pendingKey = Span(-1, 0)
    if (open.size == 0) {
      if (roots > 0) {
        err(span, "A second top-level value")
      }
      roots = roots + 1
    }
    return id
  }

  /** the value at the cursor: a scalar is added; `{` or `[` opens a container */
  def value(): Unit = {
    val t = cur
    val k = t.kind
    if ((k == JsonTokenKind.LBrace || k == JsonTokenKind.LBracket) && open.size >= limits.maxDataNesting) {
      tooDeep()
      return
    }
    if (k == JsonTokenKind.LBrace) {
      val id = add(JsonValueKind.Object, t.span)
      open.append(id)
      state.append(JsonSyntax.objFirst)
    } else if (k == JsonTokenKind.LBracket) {
      val id = add(JsonValueKind.Array, t.span)
      open.append(id)
      state.append(JsonSyntax.arrFirst)
    } else {
      val vk: JsonValueKind.Type =
        if (k == JsonTokenKind.Str) JsonValueKind.Str else if (k == JsonTokenKind.Num) JsonValueKind.Num
        else if (k == JsonTokenKind.True) JsonValueKind.True else if (k == JsonTokenKind.False) JsonValueKind.False
        else JsonValueKind.Null
      add(vk, t.span)
    }
    advance()
  }

  /** A container at the cursor opens deeper than `limits.maxDataNesting`: it is added, reported, and uncertain, and its
    * content skipped as one recovered region (`skipNested`). */
  def tooDeep(): Unit = {
    val t = cur
    val isObj = t.kind == JsonTokenKind.LBrace
    val kind: JsonValueKind.Type = if (isObj) JsonValueKind.Object else JsonValueKind.Array
    val id = add(kind, t.span)
    advance()
    skipNested(id = id, b = t.span.offset, end = t.span.end, isObj = isObj, errSpan = t.span,
      msg = s"Nested too deep (more than ${limits.maxDataNesting} containers open); the content is skipped")
  }

  /** Skips the content of the container `id` (opened at `b`, its opener, if any, ending at `end`; an object if `isObj`;
    * reported at `errSpan`),
    * one deeper than `limits.maxDataNesting`, through its closer, matching closers as the parser does (Codex p6c #2,
    * p6d #1): openers keep their kind on an explicit stack; a closer closes up to the nearest opener of its kind inside
    * the skipped region (searched at most `maxSearch` deep); one matching none there ends the skip before it if it
    * matches a container open outside (searched the same way; left to the parser, which closes it), and is skipped with
    * the content otherwise. `id` is reported, uncertain, and spans the skipped region. Linear (times `maxSearch`). */
  def skipNested(id: Z, b: Z, end: Z, isObj: B, errSpan: Span, msg: String): Unit = {
    val kinds = Buffer.create[B]()
    kinds.append(isObj)
    var e = end
    var stop = F
    while (kinds.size > 0 && !stop && cur.kind != JsonTokenKind.Eof) {
      val k = cur.kind
      if (k == JsonTokenKind.LBrace || k == JsonTokenKind.LBracket) {
        kinds.append(k == JsonTokenKind.LBrace)
        e = cur.span.end
        advance()
      } else if (k == JsonTokenKind.RBrace || k == JsonTokenKind.RBracket) {
        val closesObj = k == JsonTokenKind.RBrace
        val floor: Z = if (kinds.size > limits.maxSearch) kinds.size - limits.maxSearch else 0
        var j = kinds.size - 1
        while (j >= floor && kinds.data(j) != closesObj) {
          j = j - 1
        }
        if (j >= floor) {
          kinds.len = j
          e = cur.span.end
          advance()
        } else if (matchesOpen(closesObj)) {
          stop = T
        } else {
          // (it closes nothing, inside or out: skipped with the content)
          e = cur.span.end
          advance()
        }
      } else {
        e = cur.span.end
        advance()
      }
    }
    err(errSpan, msg)
    regions.append(Region(RegionKind.Recovered, Span(b, e - b), "nested too deep"))
    vals.data(id) = vals.data(id)(span = Span(b, e - b), uncertain = T)
  }

  /** whether a container of the kind a closer closes (an object if `closesObj`) is open (searched at most `maxSearch`
    * deep, as `closer` does) */
  def matchesOpen(closesObj: B): B = {
    val want: JsonValueKind.Type = if (closesObj) JsonValueKind.Object else JsonValueKind.Array
    val floor: Z = if (open.size > limits.maxSearch) open.size - limits.maxSearch else 0
    var k = open.size - 1
    while (k >= floor && vals.data(open.data(k)).kind != want) {
      k = k - 1
    }
    return k >= floor
  }

  /** a value is missing at the cursor (before the token there) */
  def missing(): Unit = {
    val at = cur.span.offset
    err(cur.span, "Expected a value")
    add(JsonValueKind.Missing, Span(at, 0))
  }

  /** closes the innermost container with the closer at the cursor (`uncertain` if recovery closes it) */
  def close(at: Z, uncertain: B): Unit = {
    val id = top
    val v = vals.data(id)
    vals.data(id) = v(span = Span(v.span.offset, at - v.span.offset), uncertain = uncertain || v.uncertain)
    if (uncertain) {
      // (where its closer was, hence which values are its own and which its parent's, is not known)
      var k = lastKid.data(id)
      while (k >= 0) {
        vals.data(k) = vals.data(k)(uncertain = T)
        k = prevKid.data(k)
      }
      regions.append(Region(RegionKind.Uncertain, Span(v.span.offset, at - v.span.offset), "container not closed"))
    }
    // (the parent's state moved past this value when it opened)
    open.len = open.size - 1
    state.len = state.size - 1
  }

  /** a closer at the cursor: closes the container it matches (those inside it as not closed), or is skipped */
  def closer(): Unit = {
    val isObj = cur.kind == JsonTokenKind.RBrace
    val want: JsonValueKind.Type = if (isObj) JsonValueKind.Object else JsonValueKind.Array
    val floor: Z = if (open.size > limits.maxSearch) open.size - limits.maxSearch else 0
    var k = open.size - 1
    while (k >= floor && vals.data(open.data(k)).kind != want) {
      k = k - 1
    }
    if (k >= floor) {
      while (open.size - 1 > k) {
        err(vals.data(top).span, s"Not closed before '${source.text(cur.span)}'")
        close(cur.span.offset, T)
      }
      close(cur.span.end, F)
    } else {
      skip(s"'${source.text(cur.span)}' closes nothing open")
    }
    advance()
  }

  /** whether the cursor is at a member, `"key":` */
  def atMember: B = {
    return cur.kind == JsonTokenKind.Str && pos + 1 < ts.size && ts(pos + 1).kind == JsonTokenKind.Colon
  }

  /** an object whose `{` is missing opens at the cursor (a member where a value belongs), reported and uncertain; past
    * the nesting limit, its content is skipped (`skipNested`) */
  def implicitObject(): Unit = {
    if (open.size >= limits.maxDataNesting) {
      // (an object missing its `{`, past the nesting limit, Codex p6c #4, p6d #2: added, and its members skipped as the
      // content of an object, through the `}` that closes it, as one recovered region)
      val key = cur.span
      val b = key.offset
      val id = add(JsonValueKind.Object, Span(b, 0))
      skipNested(id = id, b = b, end = b, isObj = T, errSpan = key,
        msg = s"Nested too deep (more than ${limits.maxDataNesting} containers open); the object missing its '{' is skipped")
      return
    }
    err(cur.span, "Expected '{' before the member")
    val id = add(JsonValueKind.Object, Span(cur.span.offset, 0))
    vals.data(id) = vals.data(id)(uncertain = T)
    regions.append(Region(RegionKind.Recovered, Span(cur.span.offset, 0), "object without its '{'"))
    open.append(id)
    state.append(JsonSyntax.objFirst)
  }

  /** the arrays open inside the innermost object (searched at most `limits.maxSearch` deep), when a member is at the
    * cursor: they are missing their `]` and close before it (reported, uncertain); 0 if there is no such object */
  def arraysBeforeObject: Z = {
    val floor: Z = if (open.size > limits.maxSearch) open.size - limits.maxSearch else 0
    var k = open.size - 1
    while (k >= floor && vals.data(open.data(k)).kind == JsonValueKind.Array) {
      k = k - 1
    }
    return if (k >= floor && vals.data(open.data(k)).kind == JsonValueKind.Object) open.size - 1 - k else 0
  }

  /** the token at the cursor cannot stand here: reported and skipped (not advanced) */
  def skip(msg: String): Unit = {
    err(cur.span, msg)
    regions.append(Region(RegionKind.Recovered, cur.span, msg))
  }

  def document(): Unit = {
    while (cur.kind != JsonTokenKind.Eof) {
      val k = cur.kind
      if (open.size == 0) {
        if (atMember) {
          implicitObject()
        } else if (isValueStart(k)) {
          value()
        } else if (k == JsonTokenKind.RBrace || k == JsonTokenKind.RBracket) {
          skip(s"'${source.text(cur.span)}' closes nothing open")
          advance()
        } else {
          if (k != JsonTokenKind.Bad) {
            skip(s"Unexpected '${source.text(cur.span)}'")
          } else {
            regions.append(Region(RegionKind.Recovered, cur.span, "unexpected"))
          }
          advance()
        }
      } else {
        step(k)
      }
    }
    while (open.size > 0) {
      err(vals.data(top).span, "Not closed at the end of the input")
      close(cur.span.offset, T)
    }
    if (roots == 0) {
      err(Span(0, 0), "No value")
    }
  }

  /** one token inside the innermost open container */
  def step(k: JsonTokenKind.Type): Unit = {
    val s = topState
    val inObj = s <= JsonSyntax.objNext
    val arrays: Z = if (!inObj && atMember) arraysBeforeObject else 0
    if (arrays > 0) {
      // (a member inside an array: the arrays are missing their `]`; the member is the object's)
      var j: Z = 0
      while (j < arrays) {
        err(vals.data(top).span, "Not closed before a member")
        close(cur.span.offset, T)
        j = j + 1
      }
      setState(JsonSyntax.objKey)
    } else if (k == JsonTokenKind.RBrace || k == JsonTokenKind.RBracket) {
      if (s == JsonSyntax.objColon || s == JsonSyntax.objValue) {
        // (a member's value is missing)
        missing()
        setState(JsonSyntax.objNext)
      } else if ((s == JsonSyntax.objKey || s == JsonSyntax.arrValue) && mode != JsonMode.Jsonc &&
        (k == JsonTokenKind.RBrace) == inObj) {
        err(cur.span, "A trailing comma (not allowed in this JSON mode)")
      }
      closer()
    } else if (s == JsonSyntax.objFirst || s == JsonSyntax.objKey) {
      if (k == JsonTokenKind.Str) {
        pendingKey = cur.span
        advance()
        setState(JsonSyntax.objColon)
      } else if (k == JsonTokenKind.Num || k == JsonTokenKind.Bad || k == JsonTokenKind.True ||
        k == JsonTokenKind.False || k == JsonTokenKind.Null) {
        err(cur.span, "Expected a string key")
        pendingKey = cur.span
        advance()
        setState(JsonSyntax.objColon)
      } else if (k == JsonTokenKind.Comma) {
        skip("Expected a key")
        advance()
      } else if (k == JsonTokenKind.Colon) {
        // (the key is missing: the member is read without one)
        err(cur.span, "Expected a key before ':'")
        advance()
        setState(JsonSyntax.objValue)
      } else if (k == JsonTokenKind.LBrace || k == JsonTokenKind.LBracket) {
        // (the key and its `:` are missing)
        err(cur.span, "Expected a key")
        setState(JsonSyntax.objValue)
      } else {
        skip("Expected a key")
        advance()
      }
    } else if (s == JsonSyntax.objColon) {
      if (k == JsonTokenKind.Colon) {
        advance()
        setState(JsonSyntax.objValue)
      } else if (isValueStart(k)) {
        err(cur.span, "Expected ':'")
        setState(JsonSyntax.objValue)
      } else if (k == JsonTokenKind.Comma) {
        missing()
        setState(JsonSyntax.objNext)
      } else {
        skip("Expected ':'")
        advance()
      }
    } else if (s == JsonSyntax.objValue || s == JsonSyntax.arrFirst || s == JsonSyntax.arrValue) {
      if (s == JsonSyntax.objValue && atMember) {
        // (the value is an object missing its `{`)
        setState(JsonSyntax.objNext)
        implicitObject()
      } else if (isValueStart(k)) {
        setState(if (s == JsonSyntax.objValue) JsonSyntax.objNext else JsonSyntax.arrNext)
        value()
      } else if (k == JsonTokenKind.Comma) {
        missing()
        setState(if (s == JsonSyntax.objValue) JsonSyntax.objNext else JsonSyntax.arrNext)
      } else {
        if (k != JsonTokenKind.Bad) {
          skip(s"Unexpected '${source.text(cur.span)}'")
        } else {
          regions.append(Region(RegionKind.Recovered, cur.span, "unexpected"))
        }
        advance()
      }
    } else {
      // objNext or arrNext: `,` or the closer
      if (k == JsonTokenKind.Comma) {
        advance()
        setState(if (inObj) JsonSyntax.objKey else JsonSyntax.arrValue)
      } else if (inObj && k == JsonTokenKind.Str) {
        err(cur.span, "Expected ',' between members")
        setState(JsonSyntax.objKey)
      } else if (!inObj && isValueStart(k)) {
        err(cur.span, "Expected ',' between elements")
        setState(JsonSyntax.arrValue)
      } else {
        if (k != JsonTokenKind.Bad) {
          skip(s"Unexpected '${source.text(cur.span)}'")
        } else {
          regions.append(Region(RegionKind.Recovered, cur.span, "unexpected"))
        }
        advance()
      }
    }
  }
}
