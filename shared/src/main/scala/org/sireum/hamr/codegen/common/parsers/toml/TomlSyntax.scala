// #Sireum
package org.sireum.hamr.codegen.common.parsers.toml

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, LineComment, ParserLimits, Region, RegionKind, SourceText,
  Span, StrTable, Trivia, TriviaKind}

/** The TOML parser (§7.6, TOML 1.0.0): a scanner the parser drives (a TOML token depends on whether a key or a value
  * is expected), recording every token and trivia (spaces, tabs, and `#` comments) so the stream stays lossless.
  * Tables `[a.b]`, arrays of tables `[[a.b]]`, bare, quoted, and dotted keys, inline tables, arrays over several lines
  * (comments and a trailing comma allowed), the four string forms, integers in every base with `_`, floats with
  * `inf` and `nan`, booleans, and the four date-time forms (`T`, `t`, or a space between date and time). The `#`
  * comments go to `CommentMeta`.
  *
  * Semantic errors are reported and the entries kept: a key defined twice; a table defined twice; a table or key below
  * a value; an inline table extended outside it; a table by a header after dotted keys defined it, or a header table
  * extended by dotted keys elsewhere; an array of tables and another kind under one name; the same inside each inline
  * table, one in an array included. Lexical errors too: an invalid escape or a Unicode escape that names no scalar
  * value, a control character in a string, a date or time out of range (February 30, hour 24).
  *
  * Recovery envelope (§4): a line. A line that cannot be read (a missing `=`, `]`, or key; text after a value) is
  * reported and the rest of it skipped (a recovered region). A value that cannot be read is an `Invalid` value; what
  * cannot start a value inside an array is reported and skipped to the next `,` or `]`. An array missing its `]`
  * (each one open, however deep) ends where a line starts a new key/value pair or header; an inline table missing its `}`
  * ends at its line's end; both uncertain. A single-line string missing its closing quote ends at its line's end; a
  * multi-line string missing its closing delimiter runs to the end of the input. Never halts: arrays and inline
  * tables nest on an explicit counter, no recursion beyond one level per nesting (bounded by `limits.maxNesting`,
  * deeper is reported and skipped); linear. */
object TomlSyntax {

  val kind: String = "TomlParser"

  def parse(source: SourceText, reporter: Reporter): TomlIndex = {
    return parseWith(source = source, limits = ParserLimits.default, reporter = reporter)
  }

  def parseWith(source: SourceText, limits: ParserLimits, reporter: Reporter): TomlIndex = {
    val p = TomlParser(source = source, cs = source.cis, limits = limits, toks = Buffer.create[TomlToken](),
      trivia = Buffer.create[Trivia](), errs = Buffer.create[(Span, String)](), keys = Buffer.create[TomlKey](),
      vals = Buffer.create[TomlValue](), headers = Buffer.create[TomlHeader](), regions = Buffer.create[Region](),
      defs = StrTable.create[(Z, Span)]((0, Span(0, 0))), arrayCounts = StrTable.create[Z](0), i = 0, table = ISZ(),
      header = -1, depth = 0)
    p.document()
    var reported: Z = 0
    for (e <- p.errs.toIS if reported < limits.maxReported) {
      reporter.error(Some(source.pos(e._1)), kind, e._2)
      reported = reported + 1
    }
    val cs = Buffer.create[LineComment]()
    for (t <- p.trivia.toIS if t.kind == TriviaKind.LineComment) {
      cs.append(LineComment(t.span, source.text(Span(t.span.offset + 1, t.span.length - 1))))
    }
    val meta = CommentMeta.scanWith(source = source, comments = cs.toIS, openerLength = 1, limits = limits, reporter = reporter)
    return TomlIndex(source = source, tokens = p.toks.toIS, trivia = p.trivia.toIS, keys = p.keys.toIS,
      values = p.vals.toIS, headers = p.headers.toIS, regions = p.regions.toIS, markers = meta.markers,
      placeholders = meta.placeholders, policyHeaders = meta.headers, lexErrors = 0, parseErrors = p.errs.size)
  }

  // the kinds of a defined path
  val defValue: Z = 0
  val defInline: Z = 1
  val defHeaderTable: Z = 2
  val defImplicitTable: Z = 3
  val defDottedTable: Z = 4
  val defArrayOfTables: Z = 5

  @strictpure def isBareKeyChar(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') ||
    c == '_' || c == '-'

  @strictpure def isWordChar(c: C): B = isBareKeyChar(c) || c == '+' || c == '.' || c == ':'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  @strictpure def isHex(c: C): B = isDigit(c) || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

  @strictpure def isOct(c: C): B = '0' <= c && c <= '7'

  @strictpure def isBin(c: C): B = c == '0' || c == '1'

  /** whether `c` is a digit in `radix` (2, 8, 10, or 16) */
  @strictpure def isRadixDigit(c: C, radix: Z): B =
    if (radix == 16) isHex(c) else if (radix == 8) isOct(c) else if (radix == 2) isBin(c) else isDigit(c)

  /** the end of `d (_? d)*` from `i` in `cs(… until e)` with digits in `radix`, or -1 */
  @pure def digits(cs: ISZ[C], i: Z, e: Z, radix: Z): Z = {
    if (i >= e || !isRadixDigit(cs(i), radix)) {
      return -1
    }
    var k = i + 1
    while (k < e) {
      if (isRadixDigit(cs(k), radix)) {
        k = k + 1
      } else if (cs(k) == '_' && k + 1 < e && isRadixDigit(cs(k + 1), radix)) {
        k = k + 2
      } else {
        return k
      }
    }
    return k
  }

  /** whether `cs(i until i + len)` are all decimal digits */
  @pure def fixedDigits(cs: ISZ[C], i: Z, len: Z, e: Z): B = {
    if (i + len > e) {
      return F
    }
    var k = i
    while (k < i + len) {
      if (!isDigit(cs(k))) {
        return F
      }
      k = k + 1
    }
    return T
  }

  /** the end of a time `HH:MM:SS(.frac)?` at `i`, or -1 */
  @pure def timeAt(cs: ISZ[C], i: Z, e: Z): Z = {
    if (!(fixedDigits(cs, i, 2, e) && i + 2 < e && cs(i + 2) == ':' && fixedDigits(cs, i + 3, 2, e) && i + 5 < e &&
      cs(i + 5) == ':' && fixedDigits(cs, i + 6, 2, e))) {
      return -1
    }
    var k = i + 8
    if (k < e && cs(k) == '.') {
      val d = k + 1
      k = d
      while (k < e && isDigit(cs(k))) {
        k = k + 1
      }
      if (k == d) {
        return -1
      }
    }
    return k
  }

  @strictpure def num2(cs: ISZ[C], i: Z): Z = (cs(i).toZ - '0'.toZ) * 10 + (cs(i + 1).toZ - '0'.toZ)

  /** whether the date `YYYY-MM-DD` at `i` (its shape checked) exists: a month 01–12 and a day in it, February 29 in a
    * leap year only */
  @pure def dateOk(cs: ISZ[C], i: Z): B = {
    val y = num2(cs, i) * 100 + num2(cs, i + 2)
    val m = num2(cs, i + 5)
    val d = num2(cs, i + 8)
    if (m < 1 || m > 12 || d < 1) {
      return F
    }
    val leap = y % 4 == 0 && (y % 100 != 0 || y % 400 == 0)
    val dim: Z = if (m == 2) (if (leap) 29 else 28) else if (m == 4 || m == 6 || m == 9 || m == 11) 30 else 31
    return d <= dim
  }

  /** whether the time `HH:MM:SS` at `i` (its shape checked) is in range: hour 00–23, minute 00–59, second 00–60 (a
    * leap second, as TOML 1.0.0's grammar allows) */
  @strictpure def timeOk(cs: ISZ[C], i: Z): B = num2(cs, i) <= 23 && num2(cs, i + 3) <= 59 && num2(cs, i + 6) <= 60

  /** what the value word `cs(b until e)` is, `Invalid` if none (a date or time out of range included) */
  @pure def classify(cs: ISZ[C], b: Z, e: Z): TomlValueKind.Type = {
    val w = conversions.String.fromCis(ops.ISZOps(cs).slice(b, e))
    if (w == "true" || w == "false") {
      return TomlValueKind.Boolean
    }
    if (w == "inf" || w == "+inf" || w == "-inf" || w == "nan" || w == "+nan" || w == "-nan") {
      return TomlValueKind.Float
    }
    // date-times
    if (fixedDigits(cs, b, 4, e) && b + 4 < e && cs(b + 4) == '-') {
      if (!(fixedDigits(cs, b + 5, 2, e) && b + 7 < e && cs(b + 7) == '-' && fixedDigits(cs, b + 8, 2, e)) ||
        !dateOk(cs, b)) {
        return TomlValueKind.Invalid
      }
      val d = b + 10
      if (d == e) {
        return TomlValueKind.LocalDate
      }
      if (!(cs(d) == 'T' || cs(d) == 't' || cs(d) == ' ')) {
        return TomlValueKind.Invalid
      }
      val t = timeAt(cs, d + 1, e)
      if (t < 0 || !timeOk(cs, d + 1)) {
        return TomlValueKind.Invalid
      }
      if (t == e) {
        return TomlValueKind.LocalDateTime
      }
      if ((cs(t) == 'Z' || cs(t) == 'z') && t + 1 == e) {
        return TomlValueKind.OffsetDateTime
      }
      if ((cs(t) == '+' || cs(t) == '-') && t + 6 == e && fixedDigits(cs, t + 1, 2, e) && cs(t + 3) == ':' &&
        fixedDigits(cs, t + 4, 2, e) && num2(cs, t + 1) <= 23 && num2(cs, t + 4) <= 59) {
        return TomlValueKind.OffsetDateTime
      }
      return TomlValueKind.Invalid
    }
    if (fixedDigits(cs, b, 2, e) && b + 2 < e && cs(b + 2) == ':') {
      return if (timeAt(cs, b, e) == e && timeOk(cs, b)) TomlValueKind.LocalTime else TomlValueKind.Invalid
    }
    // integers in another base
    if (e - b > 2 && cs(b) == '0' && (cs(b + 1) == 'x' || cs(b + 1) == 'o' || cs(b + 1) == 'b')) {
      val radix: Z = if (cs(b + 1) == 'x') 16 else if (cs(b + 1) == 'o') 8 else 2
      val k = digits(cs, b + 2, e, radix)
      return if (k == e) TomlValueKind.Integer else TomlValueKind.Invalid
    }
    // decimal integers and floats
    var i = b
    if (i < e && (cs(i) == '+' || cs(i) == '-')) {
      i = i + 1
    }
    if (i >= e || !isDigit(cs(i))) {
      return TomlValueKind.Invalid
    }
    val intEnd: Z = if (cs(i) == '0') i + 1 else digits(cs, i, e, 10)
    if (intEnd == e) {
      return TomlValueKind.Integer
    }
    var k = intEnd
    var isFloat = F
    if (k < e && cs(k) == '.') {
      k = digits(cs, k + 1, e, 10)
      if (k < 0) {
        return TomlValueKind.Invalid
      }
      isFloat = T
    }
    if (k < e && (cs(k) == 'e' || cs(k) == 'E')) {
      k = k + 1
      if (k < e && (cs(k) == '+' || cs(k) == '-')) {
        k = k + 1
      }
      k = digits(cs, k, e, 10)
      if (k < 0) {
        return TomlValueKind.Invalid
      }
      isFloat = T
    }
    return if (isFloat && k == e) TomlValueKind.Float else TomlValueKind.Invalid
  }

  /** a key path as one string, injectively: each segment's length, `:`, and the segment */
  @pure def pathKey(p: ISZ[String]): String = {
    return st"${(for (s <- p) yield st"${s.size}:$s", "")}".render
  }
}

/** The parser's state (`TomlSyntax.parseWith`): the input, the tokens and trivia so far, the errors (reported after
  * the parse), the entries, the paths defined so far with their kinds (`defs`) and the element counts of the arrays of
  * tables, the cursor, the current table's path and header, and the nesting depth of arrays and inline tables. */
@record class TomlParser(val source: SourceText,
                         val cs: ISZ[C],
                         val limits: ParserLimits,
                         val toks: Buffer[TomlToken],
                         val trivia: Buffer[Trivia],
                         val errs: Buffer[(Span, String)],
                         val keys: Buffer[TomlKey],
                         val vals: Buffer[TomlValue],
                         val headers: Buffer[TomlHeader],
                         val regions: Buffer[Region],
                         val defs: StrTable[(Z, Span)],
                         val arrayCounts: StrTable[Z],
                         var i: Z,
                         var table: ISZ[String],
                         var header: Z,
                         var depth: Z) {

  def n: Z = {
    return cs.size
  }

  def err(span: Span, msg: String): Unit = {
    errs.append((span, msg))
  }

  def tok(k: TomlTokenKind.Type, e: Z): Unit = {
    toks.append(TomlToken(k, Span(i, e - i)))
    i = e
  }

  def lastTokenIsNewline: B = {
    return toks.size > 0 && toks.data(toks.size - 1).kind == TomlTokenKind.Newline
  }

  /** spaces and tabs */
  def ws(): Unit = {
    var e = i
    while (e < n && (cs(e) == ' ' || cs(e) == '\t')) {
      e = e + 1
    }
    if (e > i) {
      trivia.append(Trivia(TriviaKind.Whitespace, Span(i, e - i)))
      i = e
    }
  }

  /** a `#` comment to the end of its line (not the newline) */
  def comment(): Unit = {
    var e = i
    while (e < n && cs(e) != '\n' && !(cs(e) == '\r' && e + 1 < n && cs(e + 1) == '\n')) {
      e = e + 1
    }
    trivia.append(Trivia(TriviaKind.LineComment, Span(i, e - i)))
    i = e
  }

  @strictpure def isNewlineAt(k: Z): B = k < cs.size && (cs(k) == '\n' || (cs(k) == '\r' && k + 1 < cs.size && cs(k + 1) == '\n'))

  def newline(): Unit = {
    tok(TomlTokenKind.Newline, if (cs(i) == '\r') i + 2 else i + 1)
  }

  /** the rest of the line, skipped (reported already) */
  def skipLine(): Unit = {
    var e = i
    while (e < n && !isNewlineAt(e)) {
      e = e + 1
    }
    if (e > i) {
      regions.append(Region(RegionKind.Recovered, Span(i, e - i), "rest of the line skipped"))
      tok(TomlTokenKind.Bad, e)
    }
  }

  /** spaces, tabs, comments, and newlines (between array elements) */
  def wsNewlines(): Unit = {
    var more = T
    while (more) {
      ws()
      if (i < n && cs(i) == '#') {
        comment()
      } else if (isNewlineAt(i)) {
        newline()
      } else {
        more = F
      }
    }
  }

  def document(): Unit = {
    while (i < n) {
      ws()
      if (i < n) {
        val c = cs(i)
        if (c == '#') {
          comment()
        } else if (isNewlineAt(i)) {
          newline()
        } else if (c == '\r') {
          err(Span(i, 1), "A carriage return without a line feed")
          tok(TomlTokenKind.Bad, i + 1)
        } else if (c == '[') {
          tableHeader()
          endOfLine()
        } else {
          keyVal(table, -1, T)
          endOfLine()
        }
      }
    }
  }

  /** after an expression: spaces, a comment, and the newline (or the end); anything else is reported and skipped */
  def endOfLine(): Unit = {
    ws()
    if (i < n && cs(i) == '#') {
      comment()
    }
    if (i < n) {
      if (isNewlineAt(i)) {
        newline()
      } else if (!lastTokenIsNewline) {
        err(Span(i, 1), "Expected the end of the line")
        skipLine()
        if (isNewlineAt(i)) {
          newline()
        }
      }
    }
  }

  /** The contents `cs(b until ce)` of a string (`basic`: `"`-quoted; `ml`: multi-line) checked (TOML 1.0.0): in a
    * basic string only the escapes `\b \t \n \f \r \" \\`, `\uXXXX` and `\UXXXXXXXX` naming a Unicode scalar value,
    * and in a multi-line one a line-ending backslash; no control character but a tab (and in a multi-line string a
    * newline). The first problem is reported; the text is kept as written. */
  def checkString(b: Z, ce: Z, basic: B, ml: B): Unit = {
    var k = b
    while (k < ce) {
      val c = cs(k)
      if (basic && c == '\\') {
        val x: C = if (k + 1 < ce) cs(k + 1) else ' '
        if (k + 1 >= ce) {
          err(Span(k, 1), "A '\\' at the end of a string")
          return
        } else if (x == 'b' || x == 't' || x == 'n' || x == 'f' || x == 'r' || x == '"' || x == '\\') {
          k = k + 2
        } else if (x == 'u' || x == 'U') {
          val len: Z = if (x == 'u') 4 else 8
          var v: Z = 0
          var j = k + 2
          while (j < k + 2 + len) {
            if (j >= ce || !TomlSyntax.isHex(cs(j))) {
              err(Span(k, j - k), s"An invalid '\\$x' escape (it needs $len hexadecimal digits)")
              return
            }
            v = v * 16 + TomlIndex.hexValue(cs(j))
            j = j + 1
          }
          if (v > 0x10FFFF || (0xD800 <= v && v <= 0xDFFF)) {
            err(Span(k, j - k), "A Unicode escape that is not a Unicode scalar value")
            return
          }
          k = j
        } else if (ml && (x == ' ' || x == '\t' || isNewlineAt(k + 1))) {
          // (a line-ending backslash: only spaces and tabs before the newline)
          var j = k + 1
          while (j < ce && (cs(j) == ' ' || cs(j) == '\t')) {
            j = j + 1
          }
          if (j < ce && isNewlineAt(j)) {
            k = j
          } else {
            err(Span(k, 2), "A '\\' followed by a space that does not end the line")
            return
          }
        } else {
          err(Span(k, if (k + 1 < ce) 2 else 1), s"An invalid escape '\\$x'")
          return
        }
      } else if (ml && isNewlineAt(k)) {
        k = k + (if (c == '\r') 2 else 1)
      } else if ((c < ' ' && c != '\t') || c == '\u007F') {
        err(Span(k, 1), "A control character in a string (it must be escaped)")
        return
      } else {
        k = k + 1
      }
    }
  }

  /** a simple key at the cursor: its decoded text and span, or none */
  def simpleKey(): Option[(String, Span)] = {
    val b = i
    if (i < n && (cs(i) == '"' || cs(i) == '\'')) {
      val q = cs(i)
      var e = i + 1
      while (e < n && cs(e) != q && !isNewlineAt(e)) {
        // (a backslash before a line end does not take the line end: a quoted key ends on its line)
        e = e + (if (q == '"' && cs(e) == '\\' && e + 1 < n && !isNewlineAt(e + 1)) 2 else 1)
      }
      checkString(b + 1, e, q == '"', F)
      if (e < n && cs(e) == q) {
        tok(if (q == '"') TomlTokenKind.BasicString else TomlTokenKind.LiteralString, e + 1)
      } else {
        err(Span(b, e - b), "Unterminated quoted key")
        tok(if (q == '"') TomlTokenKind.BasicString else TomlTokenKind.LiteralString, e)
      }
      return Some((TomlIndex.decode(source, Span(b, i - b)), Span(b, i - b)))
    }
    var e = i
    while (e < n && TomlSyntax.isBareKeyChar(cs(e))) {
      e = e + 1
    }
    if (e == i) {
      return None()
    }
    tok(TomlTokenKind.Bare, e)
    return Some((source.text(Span(b, e - b)), Span(b, e - b)))
  }

  /** a dotted key at the cursor: its segments, their spans, and its span; none (reported) if it cannot be read */
  def dottedKey(): Option[(ISZ[String], ISZ[Span], Span)] = {
    val b = i
    simpleKey() match {
      case Some((s, sp)) =>
        var segs = ISZ[String](s)
        var spans = ISZ[Span](sp)
        var end = sp.end
        ws()
        while (i < n && cs(i) == '.') {
          tok(TomlTokenKind.Dot, i + 1)
          ws()
          simpleKey() match {
            case Some((s2, sp2)) =>
              segs = segs :+ s2
              spans = spans :+ sp2
              end = sp2.end
            case _ =>
              err(Span(i, 0), "Expected a key after '.'")
              return None()
          }
          ws()
        }
        return Some((segs, spans, Span(b, end - b)))
      case _ =>
        err(Span(i, if (i < n) 1 else 0), "Expected a key")
        return None()
    }
  }

  /** the path of the tables `segs` lead through, as defined so far: an array of tables' last element entered; a value
    * or inline table on the way reported (at `at`); undefined tables defined as `implicitKind` */
  def walk(base: ISZ[String], segs: ISZ[Span], names: ISZ[String], implicitKind: Z, at: Span): ISZ[String] = {
    var cur = base
    for (k <- 0 until names.size) {
      cur = cur :+ names(k)
      val key = TomlSyntax.pathKey(cur)
      defs.get(key) match {
        case Some((TomlSyntax.defArrayOfTables, _)) =>
          val cnt = arrayCounts.get(key).getOrElse(1)
          cur = cur :+ s"[${cnt - 1}]"
        case Some((TomlSyntax.defValue, _)) =>
          err(segs(k), s"'${names(k)}' is a value, not a table")
        case Some((TomlSyntax.defInline, _)) =>
          err(segs(k), s"'${names(k)}' is an inline table, which cannot be extended")
        case Some((TomlSyntax.defHeaderTable, _)) if implicitKind == TomlSyntax.defDottedTable =>
          err(segs(k), s"'${names(k)}' is a table defined by a header, which dotted keys cannot extend")
        case Some((_, _)) =>
        case _ =>
          defs.put(key, (implicitKind, segs(k)))
      }
    }
    return cur
  }

  def tableHeader(): Unit = {
    val b = i
    val isArray = i + 1 < n && cs(i + 1) == '['
    tok(if (isArray) TomlTokenKind.LLBracket else TomlTokenKind.LBracket, if (isArray) i + 2 else i + 1)
    ws()
    val keyOpt = dottedKey()
    keyOpt match {
      case Some((names, spans, keySpan)) =>
        ws()
        val closeOk: B = if (isArray) i + 1 < n && cs(i) == ']' && cs(i + 1) == ']' else i < n && cs(i) == ']'
        if (closeOk) {
          tok(if (isArray) TomlTokenKind.RRBracket else TomlTokenKind.RBracket, if (isArray) i + 2 else i + 1)
        } else {
          err(Span(b, i - b), if (isArray) "Expected ']]'" else "Expected ']'")
        }
        val prefix = walk(ISZ(), spans, ops.ISZOps(names).dropRight(1), TomlSyntax.defImplicitTable, keySpan)
        val full = prefix :+ names(names.size - 1)
        val key = TomlSyntax.pathKey(full)
        val last = spans(spans.size - 1)
        var path = full
        if (isArray) {
          defs.get(key) match {
            case Some((TomlSyntax.defArrayOfTables, _)) =>
              val cnt = arrayCounts.get(key).getOrElse(1) + 1
              arrayCounts.put(key, cnt)
              path = full :+ s"[${cnt - 1}]"
            case Some((_, _)) =>
              err(last, s"'${names(names.size - 1)}' is already defined, not as an array of tables")
              path = full :+ "[0]"
            case _ =>
              defs.put(key, (TomlSyntax.defArrayOfTables, last))
              arrayCounts.put(key, 1)
              path = full :+ "[0]"
          }
        } else {
          defs.get(key) match {
            case Some((TomlSyntax.defImplicitTable, _)) =>
              defs.put(key, (TomlSyntax.defHeaderTable, last))
            case Some((TomlSyntax.defHeaderTable, _)) =>
              err(keySpan, s"The table [${st"${(names, ".")}".render}] is defined twice")
            case Some((TomlSyntax.defDottedTable, _)) =>
              err(keySpan, s"The table [${st"${(names, ".")}".render}] was defined by dotted keys")
            case Some((TomlSyntax.defArrayOfTables, _)) =>
              err(keySpan, s"'${names(names.size - 1)}' is an array of tables")
            case Some((_, _)) =>
              err(keySpan, s"'${names(names.size - 1)}' is a value, not a table")
            case _ =>
              defs.put(key, (TomlSyntax.defHeaderTable, last))
          }
        }
        table = path
        header = headers.size
        headers.append(TomlHeader(id = header, isArray = isArray, path = path, span = Span(b, i - b), keySpan = keySpan,
          segmentSpans = spans))
      case _ =>
        skipLine()
    }
  }

  /** a key/value pair at the cursor in the table `base` (in the inline table `inline`, -1 if none); `define`: its
    * paths go into `defs` (an inline table inside an array is defined under its element's path `a.[k]`, so each
    * instance is checked on its own) */
  def keyVal(base: ISZ[String], inline: Z, define: B): Unit = {
    dottedKey() match {
      case Some((names, spans, keySpan)) =>
        ws()
        if (i < n && cs(i) == '=') {
          tok(TomlTokenKind.Eq, i + 1)
        } else {
          err(Span(i, if (i < n) 1 else 0), "Expected '='")
          skipLine()
          return
        }
        ws()
        val prefix: ISZ[String] =
          if (define) walk(base, spans, ops.ISZOps(names).dropRight(1), TomlSyntax.defDottedTable, keySpan)
          else base ++ ops.ISZOps(names).dropRight(1)
        val full = prefix :+ names(names.size - 1)
        val key = TomlSyntax.pathKey(full)
        if (define) {
          defs.get(key) match {
            case Some((_, _)) => err(keySpan, s"The key '${st"${(names, ".")}".render}' is defined twice")
            case _ =>
          }
        }
        val v = value(full, -1, define)
        if (define) {
          val dk: Z = if (vals.data(v).kind == TomlValueKind.InlineTable) TomlSyntax.defInline else TomlSyntax.defValue
          defs.put(key, (dk, keySpan))
        }
        keys.append(TomlKey(id = keys.size, path = full, keySpan = keySpan, segmentSpans = spans, value = v,
          header = header, inline = inline))
      case _ =>
        skipLine()
    }
  }

  /** a value at the cursor for the key path `path`, in container `parent`; its id */
  def value(path: ISZ[String], parent: Z, define: B): Z = {
    val b = i
    val id = vals.size
    if (i >= n || isNewlineAt(i)) {
      err(Span(i, 0), "Expected a value")
      vals.append(TomlValue(id = id, kind = TomlValueKind.Invalid, parent = parent, span = Span(i, 0), uncertain = F))
      return id
    }
    val c = cs(i)
    if (c == '"' || c == '\'') {
      val ml = i + 2 < n && cs(i + 1) == c && cs(i + 2) == c
      if (ml) {
        var e = i + 3
        var found = F
        while (!found && e < n) {
          if (cs(e) == '\\' && c == '"') {
            e = e + 2
          } else if (e + 2 < n && cs(e) == c && cs(e + 1) == c && cs(e + 2) == c) {
            found = T
            e = e + 3
            // (up to two more quotes belong to the content)
            var extra: Z = 0
            while (extra < 2 && e < n && cs(e) == c) {
              e = e + 1
              extra = extra + 1
            }
          } else {
            e = e + 1
          }
        }
        if (!found) {
          err(Span(b, n - b), "Unterminated multi-line string")
          e = n
        }
        checkString(b + 3, if (found) e - 3 else n, c == '"', T)
        tok(if (c == '"') TomlTokenKind.MlBasicString else TomlTokenKind.MlLiteralString, e)
      } else {
        var e = i + 1
        while (e < n && cs(e) != c && !isNewlineAt(e)) {
          e = e + (if (c == '"' && cs(e) == '\\' && e + 1 < n && !isNewlineAt(e + 1)) 2 else 1)
        }
        checkString(b + 1, e, c == '"', F)
        if (e < n && cs(e) == c) {
          e = e + 1
        } else {
          err(Span(b, e - b), "Unterminated string")
        }
        tok(if (c == '"') TomlTokenKind.BasicString else TomlTokenKind.LiteralString, e)
      }
      vals.append(TomlValue(id = id, kind = TomlValueKind.Str, parent = parent, span = Span(b, i - b), uncertain = F))
      return id
    }
    if (c == '[' || c == '{') {
      if (depth >= limits.maxNesting) {
        err(Span(i, 1), "Nesting too deep")
        vals.append(TomlValue(id = id, kind = TomlValueKind.Invalid, parent = parent, span = Span(i, 0), uncertain = F))
        skipLine()
        return id
      }
      depth = depth + 1
      if (c == '[') {
        array(path, parent, define, id)
      } else {
        inlineTable(path, parent, define, id)
      }
      depth = depth - 1
      return id
    }
    // a word: a number, boolean, or date-time (a date, a space, and a time are one word)
    var e = i
    while (e < n && TomlSyntax.isWordChar(cs(e))) {
      e = e + 1
    }
    if (e - b == 10 && e + 3 < n && cs(e) == ' ' && TomlSyntax.isDigit(cs(e + 1)) && TomlSyntax.isDigit(cs(e + 2)) &&
      cs(e + 3) == ':' && TomlSyntax.fixedDigits(cs, b, 4, e) && cs(b + 4) == '-') {
      e = e + 1
      while (e < n && TomlSyntax.isWordChar(cs(e))) {
        e = e + 1
      }
    }
    if (e == b) {
      err(Span(i, 1), "Expected a value")
      vals.append(TomlValue(id = id, kind = TomlValueKind.Invalid, parent = parent, span = Span(i, 0), uncertain = F))
      return id
    }
    val k = TomlSyntax.classify(cs, b, e)
    if (k == TomlValueKind.Invalid) {
      err(Span(b, e - b), s"Not a TOML value: '${source.text(Span(b, e - b))}'")
    }
    tok(TomlTokenKind.Word, e)
    vals.append(TomlValue(id = id, kind = k, parent = parent, span = Span(b, e - b), uncertain = F))
    return id
  }

  /** the end of a dotted key from `e0` (bare and quoted segments, spaces and tabs around the dots, the spaces after
    * it), and whether all its segments are quoted; -1 if none can be read there */
  def keyEndFrom(e0: Z): (Z, B) = {
    var e = e0
    var allQuoted = T
    var more = T
    while (more) {
      while (e < n && (cs(e) == ' ' || cs(e) == '\t')) {
        e = e + 1
      }
      if (e < n && (cs(e) == '"' || cs(e) == '\'')) {
        val q = cs(e)
        e = e + 1
        while (e < n && cs(e) != q && !isNewlineAt(e)) {
          e = e + (if (q == '"' && cs(e) == '\\' && e + 1 < n && !isNewlineAt(e + 1)) 2 else 1)
        }
        if (!(e < n && cs(e) == q)) {
          return (-1, F)
        }
        e = e + 1
      } else {
        val s = e
        while (e < n && TomlSyntax.isBareKeyChar(cs(e))) {
          e = e + 1
        }
        if (e == s) {
          return (-1, F)
        }
        allQuoted = F
      }
      while (e < n && (cs(e) == ' ' || cs(e) == '\t')) {
        e = e + 1
      }
      if (e < n && cs(e) == '.') {
        e = e + 1
      } else {
        more = F
      }
    }
    return (e, allQuoted)
  }

  /** whether only spaces, tabs, and a comment are left on the line from `e0` */
  def restOfLineEmpty(e0: Z): B = {
    var e = e0
    while (e < n && (cs(e) == ' ' || cs(e) == '\t')) {
      e = e + 1
    }
    return e >= n || cs(e) == '#' || isNewlineAt(e)
  }

  /** Whether a line starting at the cursor, inside an array, starts a key/value pair or a header (so the array is
    * missing its `]`): a bare or quoted dotted key followed by `=`; or `[key]` or `[[key]]` alone on its line, unless
    * what is bracketed is itself an array element: a value (`[1]`, `[1.5]`, `[true]`) or only quoted segments
    * (`["a"]`, an array of a string). */
  def startsEntry: B = {
    if (i < n && cs(i) == '[') {
      val dbl = i + 1 < n && cs(i + 1) == '['
      val k0: Z = if (dbl) i + 2 else i + 1
      val (e, allQuoted) = keyEndFrom(k0)
      if (e < 0 || allQuoted) {
        return F
      }
      val closeEnd: Z =
        if (dbl) (if (e + 1 < n && cs(e) == ']' && cs(e + 1) == ']') e + 2 else -1)
        else (if (e < n && cs(e) == ']') e + 1 else -1)
      if (closeEnd < 0 || !restOfLineEmpty(closeEnd)) {
        return F
      }
      var vb = k0
      while (cs(vb) == ' ' || cs(vb) == '\t') {
        vb = vb + 1
      }
      var ve = e
      while (cs(ve - 1) == ' ' || cs(ve - 1) == '\t') {
        ve = ve - 1
      }
      return TomlSyntax.classify(cs, vb, ve) == TomlValueKind.Invalid
    }
    val (e, _) = keyEndFrom(i)
    return e > i && e < n && cs(e) == '='
  }

  def array(path: ISZ[String], parent: Z, define: B, id: Z): Unit = {
    val b = i
    vals.append(TomlValue(id = id, kind = TomlValueKind.Array, parent = parent, span = Span(b, 1), uncertain = F))
    tok(TomlTokenKind.LBracket, i + 1)
    var k: Z = 0
    var expectValue = T
    var done = F
    while (!done) {
      wsNewlines()
      if (i >= n) {
        err(Span(b, 1), "Unclosed array (at the end of the input)")
        vals.data(id) = vals.data(id)(span = Span(b, i - b), uncertain = T)
        regions.append(Region(RegionKind.Uncertain, Span(b, i - b), "array not closed"))
        done = T
      } else if (cs(i) == ']') {
        tok(TomlTokenKind.RBracket, i + 1)
        vals.data(id) = vals.data(id)(span = Span(b, i - b))
        done = T
      } else if (cs(i) == ',') {
        if (expectValue) {
          err(Span(i, 1), "Expected a value before ','")
        }
        tok(TomlTokenKind.Comma, i + 1)
        expectValue = T
      } else if (toks.data(toks.size - 1).kind == TomlTokenKind.Newline && startsEntry) {
        // (at a line's start: each array open, however deep, ends here)
        err(Span(b, 1), "Unclosed array")
        val last = toks.data(toks.size - 1).span.offset
        vals.data(id) = vals.data(id)(span = Span(b, last - b), uncertain = T)
        regions.append(Region(RegionKind.Uncertain, Span(b, last - b), "array not closed"))
        done = T
      } else {
        if (!expectValue) {
          err(Span(i, 1), "Expected ',' between elements")
        }
        val c = cs(i)
        if (c == '"' || c == '\'' || c == '[' || c == '{' || TomlSyntax.isWordChar(c)) {
          value(path :+ s"[$k]", id, define)
          k = k + 1
          expectValue = F
        } else if (c == '}' || c == '=') {
          // (an inline table's `}`, or a key's `=`: the array ends without its `]`)
          err(Span(i, 1), "Unclosed array")
          vals.data(id) = vals.data(id)(span = Span(b, i - b), uncertain = T)
          regions.append(Region(RegionKind.Uncertain, Span(b, i - b), "array not closed"))
          done = T
        } else {
          // (what cannot start a value: reported and skipped up to the next `,`, `]`, `}`, comment, or line end)
          var e = i + 1
          while (e < n && cs(e) != ',' && cs(e) != ']' && cs(e) != '}' && cs(e) != '#' && !isNewlineAt(e)) {
            e = e + 1
          }
          err(Span(i, e - i), "Expected a value in the array")
          regions.append(Region(RegionKind.Recovered, Span(i, e - i), "not a value"))
          tok(TomlTokenKind.Bad, e)
          expectValue = F
        }
      }
    }
  }

  def inlineTable(path: ISZ[String], parent: Z, define: B, id: Z): Unit = {
    val b = i
    vals.append(TomlValue(id = id, kind = TomlValueKind.InlineTable, parent = parent, span = Span(b, 1), uncertain = F))
    tok(TomlTokenKind.LBrace, i + 1)
    ws()
    if (i < n && cs(i) == '}') {
      tok(TomlTokenKind.RBrace, i + 1)
      vals.data(id) = vals.data(id)(span = Span(b, i - b))
      return
    }
    var done = F
    while (!done) {
      ws()
      if (i >= n || isNewlineAt(i) || cs(i) == '#') {
        err(Span(b, 1), "Unclosed inline table (it must end on its line)")
        vals.data(id) = vals.data(id)(span = Span(b, i - b), uncertain = T)
        regions.append(Region(RegionKind.Uncertain, Span(b, i - b), "inline table not closed"))
        done = T
      } else if (cs(i) == '}') {
        err(Span(i, 1), "A trailing comma in an inline table (TOML 1.0)")
        tok(TomlTokenKind.RBrace, i + 1)
        vals.data(id) = vals.data(id)(span = Span(b, i - b))
        done = T
      } else {
        val keysBefore = keys.size
        val keyStart = i
        keyValIn(path, id, define)
        if (keys.size == keysBefore && i == keyStart) {
          // (nothing could be read: skip a character so the loop goes on)
          err(Span(i, 1), "Expected a key in an inline table")
          tok(TomlTokenKind.Bad, i + 1)
        }
        ws()
        if (i < n && cs(i) == ',') {
          tok(TomlTokenKind.Comma, i + 1)
        } else if (i < n && cs(i) == '}') {
          tok(TomlTokenKind.RBrace, i + 1)
          vals.data(id) = vals.data(id)(span = Span(b, i - b))
          done = T
        } else if (!(i >= n || isNewlineAt(i) || cs(i) == '#')) {
          err(Span(i, 1), "Expected ',' or '}' in an inline table")
        }
      }
    }
  }

  /** a key/value pair inside inline table `id`, whose key path is `path` */
  def keyValIn(path: ISZ[String], id: Z, define: B): Unit = {
    dottedKey() match {
      case Some((names, spans, keySpan)) =>
        ws()
        if (i < n && cs(i) == '=') {
          tok(TomlTokenKind.Eq, i + 1)
        } else {
          err(Span(i, if (i < n) 1 else 0), "Expected '='")
          return
        }
        ws()
        // (a dotted key inside the inline table goes through its tables, as at table level: `x=1, x.y=2` is reported)
        val prefix: ISZ[String] =
          if (define) walk(path, spans, ops.ISZOps(names).dropRight(1), TomlSyntax.defDottedTable, keySpan)
          else path ++ ops.ISZOps(names).dropRight(1)
        val full = prefix :+ names(names.size - 1)
        val key = TomlSyntax.pathKey(full)
        if (define) {
          defs.get(key) match {
            case Some((_, _)) => err(keySpan, s"The key '${st"${(names, ".")}".render}' is defined twice")
            case _ =>
          }
        }
        val v = value(full, id, define)
        if (define) {
          val dk: Z = if (vals.data(v).kind == TomlValueKind.InlineTable) TomlSyntax.defInline else TomlSyntax.defValue
          defs.put(key, (dk, keySpan))
        }
        keys.append(TomlKey(id = keys.size, path = full, keySpan = keySpan, segmentSpans = spans, value = v,
          header = header, inline = id))
      case _ =>
    }
  }
}
