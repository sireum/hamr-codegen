// #Sireum
package org.sireum.hamr.codegen.common.parsers.python

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, CommentMetadata, LineComment, ParserLimits, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

@enum object PyTokenKind {
  /** an identifier or keyword (keywords, soft keywords included, are told apart by the parser: `match`, `case`, `type`,
    * and `_` are names as well) */
  "Name"
  "Number"
  /** a string or bytes literal with its prefix, one token: a triple-quoted one, and an f-string with its replacement
    * fields (nested strings, brackets, conversions, and format specs, PEP 701 nesting included) */
  "Str"
  "Op"
  /** the end of a logical line (its line break; empty at the end of the input) */
  "Newline"
  /** an indentation increase, before the first token of its line (empty) */
  "Indent"
  /** an indentation decrease, before the first token of its line or at the end of the input (empty) */
  "Dedent"
  "Eof"
}

/** A token of Python 3.12 (`RobustParsers-requirements.md` §7.3). `text` is the spelling as written; the trivia before
  * the token are `triviaStart until triviaEnd`. */
@datatype class PyToken(val kind: PyTokenKind.Type,
                        val span: Span,
                        val text: String,
                        val triviaStart: Z,
                        val triviaEnd: Z) {

  @strictpure def isOp(o: String): B = kind == PyTokenKind.Op && text == o

  @strictpure def isName(w: String): B = kind == PyTokenKind.Name && text == w
}

/** The tokens and trivia of one Python source: lossless (every code point is in exactly one token or trivia; the
  * `Newline` at the end of the input when the last line has no line break, `Indent`, `Dedent`, and `Eof` are empty) */
@datatype class PyTokens(val source: SourceText,
                         val tokens: ISZ[PyToken],
                         val trivia: ISZ[Trivia],
                         val errorCount: Z,
                         /** the extents of damage the lexer cannot bound to its line (Codex p7a #5): an unclosed
                           * bracket to the end of the input, an unterminated triple-quoted string to the end of the
                           * input, an indentation error (from the last token before its line, which ends the blocks
                           * its dedents close) to the next logical line at column 0, a mismatched closer
                           * from the openers it leaves unclosed; the parser marks the declarations they overlap
                           * uncertain */
                         val damage: ISZ[Span])

/** The Python lexer (§7.3), as CPython 3.12's tokenizer:
  *  - **lines:** a logical line ends at a line break (`\n`, `\r\n`, or `\r`) outside brackets (a `Newline` token);
  *    inside `(`, `[`, `{` line breaks are white space (implicit line joining); a `\` before a line break joins the next
  *    line (`Splice` trivia); a line holding only white space and a comment is no logical line;
  *  - **indentation:** at the start of a logical line, the column of its first token (a tab to the next multiple of 8,
  *    a form feed resetting the count) is compared with the stack of open levels: deeper gives an `Indent`, shallower
  *    one `Dedent` per level closed; a column matching no open level, and a tab/space mix that orders the line
  *    differently with tabs as 1 than with tabs as 8 (CPython's `TabError`), are reported, the line taking the level
  *    of the nearest open one below it;
  *  - **tokens:** names (a letter, `_`, or any non-ASCII character, then also digits), numbers (decimal, `0x`, `0o`,
  *    `0b`, with `_` separators, fractions, exponents, and the imaginary `j`; a digit the base does not have and a
  *    decimal integer with leading zeros reported, as CPython does), strings with one of the prefixes `r u f b br rb fr
  *    rf` in any case (another letter pair, `ur` say, is a name and then a string, as in `tokenize`), single- or
  *    triple-quoted, and the operators (longest first); brackets are matched by kind: a closer of another kind than the
  *    innermost opener is reported, closing the opener it matches further out (whose inner openers it leaves unclosed),
  *    or, matching none, ignored; CPython's limits of 100 indentation levels and 200 nested brackets are reported;
  *  - **f-strings:** a replacement field `{…}` (not `{{`) is scanned as tokens to its `}`: brackets nest, strings
  *    nest (any quote, PEP 701), `!r`/`!s`/`!a` and a format spec after a `:` at the field's bracket depth (`:=` too: a
  *    walrus needs parentheses there), with its own nested fields and escapes; a `}` alone in the literal text is
  *    reported; nesting is bounded by `limits.maxNesting`;
  *  - **trivia:** white space, `#` comments, the shebang `#!` on the first line, a byte-order mark;
  *  - **damage:** an unterminated single-quoted string ends at its line break, a triple-quoted one at the end of the
  *    input, an unclosed bracket is reported at the end of the input, a stray closer is reported and kept, and any other
  *    character is reported and kept as `Unknown` trivia. Never halts; linear. */
object PythonLexer {

  val kind: String = "PythonLexer"

  @strictpure def isNameStart(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_' || c > '\u007F'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  @strictpure def isNameChar(c: C): B = isNameStart(c) || isDigit(c)

  @strictpure def isHexDigit(c: C): B = isDigit(c) || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

  @strictpure def isLineBreak(c: C): B = c == '\n' || c == '\r'

  @strictpure def isPrefixChar(c: C): B =
    c == 'r' || c == 'R' || c == 'u' || c == 'U' || c == 'f' || c == 'F' || c == 'b' || c == 'B'

  /** the operators, longest first */
  val ops3: ISZ[String] = ISZ("**=", "//=", ">>=", "<<=", "...")
  val ops2: ISZ[String] = ISZ("**", "//", ">>", "<<", "<=", ">=", "==", "->", ":=", "+=", "-=", "*=", "/=", "%=", "&=",
    "|=", "^=", "@=")

  @strictpure def isSingleOp(c: C): B =
    c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' || c == ',' || c == ':' || c == ';' ||
      c == '.' || c == '@' || c == '=' || c == '+' || c == '-' || c == '*' || c == '/' || c == '%' || c == '&' ||
      c == '|' || c == '^' || c == '~' || c == '<' || c == '>'

  def lex(source: SourceText, limits: ParserLimits, reporter: Reporter): PyTokens = {
    val cs = source.cis
    val n = cs.size
    val toks = Buffer.create[PyToken]()
    val trivia = Buffer.create[Trivia]()
    var errors: Z = 0
    var i: Z = 0
    var triviaStart: Z = 0
    // the open brackets (offsets), for implicit line joining
    val brackets = Buffer.create[Z]()
    // damage the lexer cannot bound to its line
    val damage = Buffer.create[Span]()
    // the start of an indentation error's damage not yet closed by a line at column 0 (-1: none)
    var indentDamage: Z = -1
    // where a logical line's indentation stops: a `\` continuation before its first token (Codex p7a #10; -1: none)
    var indentStop: Z = -1
    // the open indentation levels: columns with tabs as 8 and as 1
    val levels8 = Buffer.create[Z]()
    val levels1 = Buffer.create[Z]()
    levels8.append(0)
    levels1.append(0)
    // whether the next token is the first of a logical line
    var atLineStart: B = T
    // whether the current logical line has a token (a line of only trivia is no logical line)
    var lineHasToken: B = F

    def error(span: Span, msg: String): Unit = {
      if (errors < limits.maxReported) {
        reporter.error(Some(source.pos(span)), kind, msg)
      }
      errors = errors + 1
    }

    def token(k: PyTokenKind.Type, b: Z, e: Z): Unit = {
      val text: String = if (e > b) conversions.String.fromCis(ops.ISZOps(cs).slice(b, e)) else ""
      toks.append(PyToken(kind = k, span = Span(b, e - b), text = text, triviaStart = triviaStart, triviaEnd = trivia.size))
      triviaStart = trivia.size
    }

    /** whether `cs(b until e)` is a string prefix: `r`, `u`, `f`, `b`, or `br`, `rb`, `fr`, `rf`, in any case */
    def validPrefix(b: Z, e: Z): B = {
      @strictpure def low(c: C): C = if ('A' <= c && c <= 'Z') conversions.U32.toC(conversions.Z.toU32(c.toZ + 32)) else c
      if (e - b == 1) {
        val c = low(cs(b))
        return c == 'r' || c == 'u' || c == 'f' || c == 'b'
      }
      if (e - b == 2) {
        val c1 = low(cs(b))
        val c2 = low(cs(b + 1))
        return (c1 == 'b' && c2 == 'r') || (c1 == 'r' && c2 == 'b') || (c1 == 'f' && c2 == 'r') || (c1 == 'r' && c2 == 'f')
      }
      return F
    }

    def at(k: Z, s: String): B = {
      val sc = conversions.String.toCis(s)
      if (k + sc.size > n) {
        return F
      }
      var j: Z = 0
      while (j < sc.size) {
        if (cs(k + j) != sc(j)) {
          return F
        }
        j = j + 1
      }
      return T
    }

    /** the end of the line break at `k` */
    def lineBreakEnd(k: Z): Z = {
      if (cs(k) == '\r' && k + 1 < n && cs(k + 1) == '\n') {
        return k + 2
      }
      return k + 1
    }

    /** The end of a string literal whose quotes start at `q` (its prefix before it; `isF` an f-string, `isRaw` a raw
      * one), `depth` the f-string nesting so far. An unterminated single-quoted string ends at its line break, a
      * triple-quoted one at the end of the input; both are reported (at `b`, the literal's start). */
    def stringEnd(b: Z, q: Z, isF: B, isRaw: B, depth: Z): Z = {
      val quote = cs(q)
      val triple = q + 2 < n && cs(q + 1) == quote && cs(q + 2) == quote
      var k: Z = if (triple) q + 3 else q + 1
      while (k < n) {
        val c = cs(k)
        if (c == '\\' && k + 1 < n) {
          // (an escape, also in a raw string, keeps the next character from closing it; in an f-string it never takes
          // a brace, which stays a brace: `rf"\{{"` is a backslash and a literal `{`)
          k = if (isLineBreak(cs(k + 1))) lineBreakEnd(k + 1) else if (isF && (cs(k + 1) == '{' || cs(k + 1) == '}')) k + 1 else k + 2
        } else if (c == quote && (!triple || (k + 2 < n && cs(k + 1) == quote && cs(k + 2) == quote))) {
          return if (triple) k + 3 else k + 1
        } else if (!triple && isLineBreak(c)) {
          error(Span(b, k - b), "Unterminated string literal")
          return k
        } else if (isF && c == '{') {
          if (k + 1 < n && cs(k + 1) == '{') {
            k = k + 2
          } else {
            k = fieldEnd(b, k + 1, quote, triple, depth + 1)
          }
        } else if (isF && c == '}') {
          if (k + 1 < n && cs(k + 1) == '}') {
            k = k + 2
          } else {
            error(Span(k, 1), "f-string: single '}' is not allowed")
            k = k + 1
          }
        } else {
          k = k + 1
        }
      }
      error(Span(b, n - b), if (triple) "Unterminated triple-quoted string literal" else "Unterminated string literal")
      damage.append(Span(b, n - b))
      return n
    }

    /** The end of an f-string replacement field whose expression starts at `k` (after its `{`), in a string of quote
      * `quote` (`triple` or not): past its `}`. As in Python 3.12 (PEP 701): inside the expression, brackets nest, any
      * quote starts a nested string (the enclosing string's own quote too), a `#` comment runs to its line break, and
      * line breaks are allowed in any f-string; at the field's own bracket depth a `!` (not `!=`) starts the conversion
      * and a `:` (`:=` included) the format spec, literal text with nested fields, escapes, and line breaks, which the
      * enclosing string's own quote ends unclosed (reported). A field unclosed at the end of the input is reported. */
    def fieldEnd(b: Z, k0: Z, quote: C, triple: B, depth: Z): Z = {
      if (depth > limits.maxNesting) {
        error(Span(b, k0 - b), s"f-string nested deeper than ${limits.maxNesting} levels")
        // (skip to the closing brace, without nesting)
        var j = k0
        while (j < n && cs(j) != '}') {
          j = j + 1
        }
        return if (j < n) j + 1 else n
      }
      var k = k0
      var d: Z = 0
      var inSpec = F
      def closesString(j: Z): B = {
        return cs(j) == quote && (!triple || (j + 2 < n && cs(j + 1) == quote && cs(j + 2) == quote))
      }
      while (k < n) {
        val c = cs(k)
        if (inSpec) {
          if (c == '{') {
            if (k + 1 < n && cs(k + 1) == '{') {
              k = k + 2
            } else {
              k = fieldEnd(b, k + 1, quote, triple, depth + 1)
            }
          } else if (c == '}') {
            return k + 1
          } else if (c == '\\' && k + 1 < n && cs(k + 1) != '{' && cs(k + 1) != '}') {
            // (an escape in the format spec, which is literal text: it keeps the next character, a quote say)
            k = if (isLineBreak(cs(k + 1))) lineBreakEnd(k + 1) else k + 2
          } else if (closesString(k)) {
            error(Span(b, k - b), "f-string: unterminated replacement field")
            return k
          } else {
            // (a line break too: CPython 3.12 takes it in a format spec)
            k = k + 1
          }
        } else if (c == '\'' || c == '"') {
          // (a nested string, any quote: PEP 701; its prefix, one or two prefix letters making up the whole name before
          // the quote, was scanned as expression text before it)
          var p = k
          while (p > k0 && isNameChar(cs(p - 1))) {
            p = p - 1
          }
          val pb: Z = if (k > p && validPrefix(p, k)) p else k
          var isF2 = F
          var isRaw2 = F
          var j = pb
          while (j < k) {
            if (cs(j) == 'f' || cs(j) == 'F') {
              isF2 = T
            }
            if (cs(j) == 'r' || cs(j) == 'R') {
              isRaw2 = T
            }
            j = j + 1
          }
          k = stringEnd(pb, k, isF2, isRaw2, depth)
        } else if (c == '(' || c == '[' || c == '{') {
          d = d + 1
          k = k + 1
        } else if (c == ')' || c == ']') {
          if (d > 0) {
            d = d - 1
          }
          k = k + 1
        } else if (c == '}') {
          if (d == 0) {
            return k + 1
          }
          d = d - 1
          k = k + 1
        } else if (c == '#') {
          // (a comment inside a replacement field, PEP 701: to the line break)
          while (k < n && !isLineBreak(cs(k))) {
            k = k + 1
          }
        } else if (d == 0 && c == ':') {
          // (`:=` too starts the format spec at the field's own depth: a walrus there needs parentheses)
          inSpec = T
          k = k + 1
        } else if (d == 0 && c == '!' && !(k + 1 < n && cs(k + 1) == '=')) {
          k = k + 1
        } else {
          // (a line break too: a replacement field may span lines in any f-string, PEP 701)
          k = k + 1
        }
      }
      error(Span(b, n - b), "f-string: unterminated replacement field")
      return n
    }

    /** the end of a number starting at `k` (a digit, or `.` and a digit) */
    def numberEnd(k0: Z): Z = {
      var k = k0
      if (cs(k) == '0' && k + 1 < n && (cs(k + 1) == 'x' || cs(k + 1) == 'X' || cs(k + 1) == 'o' || cs(k + 1) == 'O' ||
        cs(k + 1) == 'b' || cs(k + 1) == 'B')) {
        val base = cs(k + 1)
        k = k + 2
        var digits: Z = 0
        while (k < n && (isHexDigit(cs(k)) || cs(k) == '_')) {
          val d = cs(k)
          val ok: B =
            if (d == '_') T
            else if (base == 'x' || base == 'X') T
            else if (base == 'o' || base == 'O') '0' <= d && d <= '7'
            else d == '0' || d == '1'
          if (!ok) {
            error(Span(k, 1), st"Invalid digit '${conversions.String.fromCis(ISZ(d))}' in a base-${if (base == 'o' || base == 'O') "8" else if (base == 'b' || base == 'B') "2" else "16"} literal".render)
          }
          if (d != '_') {
            digits = digits + 1
          }
          k = k + 1
        }
        if (digits == 0) {
          error(Span(k0, k - k0), "A literal with a base prefix and no digits")
        }
        return k
      }
      while (k < n && (isDigit(cs(k)) || cs(k) == '_')) {
        k = k + 1
      }
      val intEnd = k
      if (k < n && cs(k) == '.') {
        k = k + 1
        while (k < n && (isDigit(cs(k)) || cs(k) == '_')) {
          k = k + 1
        }
      }
      if (k < n && (cs(k) == 'e' || cs(k) == 'E')) {
        var j = k + 1
        if (j < n && (cs(j) == '+' || cs(j) == '-')) {
          j = j + 1
        }
        if (j < n && isDigit(cs(j))) {
          while (j < n && (isDigit(cs(j)) || cs(j) == '_')) {
            j = j + 1
          }
          k = j
        }
      }
      if (k < n && (cs(k) == 'j' || cs(k) == 'J')) {
        k = k + 1
      }
      // (a decimal integer, with no fraction, exponent, or `j`, may not start with a zero unless it is all zeros)
      if (k == intEnd && cs(k0) == '0') {
        var j = k0
        var nonZero = F
        while (j < k) {
          if (cs(j) != '0' && cs(j) != '_') {
            nonZero = T
          }
          j = j + 1
        }
        if (nonZero) {
          error(Span(k0, k - k0), "Leading zeros in a decimal integer literal are not permitted (use an 0o prefix)")
        }
      }
      return k
    }

    /** At the start of a logical line whose first token is at `k` (after its indentation from `lineStart`): the
      * `Indent` or `Dedent` tokens it needs. */
    def indentation(lineStart: Z, k0: Z): Unit = {
      // (the indentation of a line whose first physical line ends in a `\` continuation: up to the `\`)
      val k: Z = if (indentStop >= 0) indentStop else k0
      var col8: Z = 0
      var col1: Z = 0
      var j = lineStart
      while (j < k) {
        val c = cs(j)
        if (c == '\t') {
          col8 = (col8 / 8 + 1) * 8
          col1 = col1 + 1
        } else if (c == '\f') {
          col8 = 0
          col1 = 0
        } else {
          col8 = col8 + 1
          col1 = col1 + 1
        }
        j = j + 1
      }
      // (a line at column 0 ends the damage of an earlier indentation error: its nesting is certain again)
      if (col8 == 0 && indentDamage >= 0) {
        damage.append(Span(indentDamage, lineStart - indentDamage))
        indentDamage = -1
      }
      def indentError(msg: String): Unit = {
        error(Span(lineStart, k - lineStart), msg)
        if (indentDamage < 0) {
          // (from the last token before the line: the declarations whose blocks the line's dedents closed end there, and
          // their extent is what the damage leaves uncertain)
          var t = toks.size - 1
          while (t >= 0 && (toks.data(t).kind == PyTokenKind.Newline || toks.data(t).kind == PyTokenKind.Indent ||
            toks.data(t).kind == PyTokenKind.Dedent)) {
            t = t - 1
          }
          indentDamage = if (t >= 0 && toks.data(t).span.offset < lineStart) toks.data(t).span.offset else lineStart
        }
      }
      val top8 = levels8.data(levels8.size - 1)
      val top1 = levels1.data(levels1.size - 1)
      // (the Indent and Dedent tokens sit before the line's first token)
      if (col8 > top8) {
        if (col1 <= top1) {
          indentError("Inconsistent use of tabs and spaces in indentation")
        }
        levels8.append(col8)
        levels1.append(col1)
        if (levels8.size == 101) {
          error(Span(lineStart, k - lineStart), "Too many levels of indentation (CPython's limit is 100)")
        }
        token(PyTokenKind.Indent, k0, k0)
      } else if (col8 < top8) {
        while (levels8.size > 1 && levels8.data(levels8.size - 1) > col8) {
          levels8.len = levels8.len - 1
          levels1.len = levels1.len - 1
          token(PyTokenKind.Dedent, k0, k0)
        }
        if (levels8.data(levels8.size - 1) != col8) {
          indentError("Unindent does not match any outer indentation level")
        } else if (levels1.data(levels1.size - 1) != col1) {
          indentError("Inconsistent use of tabs and spaces in indentation")
        }
      } else if (col1 != top1) {
        indentError("Inconsistent use of tabs and spaces in indentation")
      }
    }

    if (n > 0 && cs(0) == '﻿') {
      trivia.append(Trivia(TriviaKind.Bom, Span(0, 1)))
      i = 1
    }
    if (i + 1 < n && cs(i) == '#' && cs(i + 1) == '!') {
      val b = i
      while (i < n && !isLineBreak(cs(i))) {
        i = i + 1
      }
      trivia.append(Trivia(TriviaKind.Shebang, Span(b, i - b)))
    }
    var lineStart: Z = i
    while (i < n) {
      val c = cs(i)
      val b = i
      if (c == ' ' || c == '\t' || c == '\f') {
        while (i < n && (cs(i) == ' ' || cs(i) == '\t' || cs(i) == '\f')) {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.Whitespace, Span(b, i - b)))
      } else if (isLineBreak(c)) {
        i = lineBreakEnd(i)
        if (brackets.size == 0 && lineHasToken) {
          token(PyTokenKind.Newline, b, i)
          lineHasToken = F
        } else {
          trivia.append(Trivia(TriviaKind.Whitespace, Span(b, i - b)))
        }
        if (brackets.size == 0) {
          atLineStart = T
          lineStart = i
          indentStop = -1
        }
      } else if (c == '#') {
        while (i < n && !isLineBreak(cs(i))) {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.LineComment, Span(b, i - b)))
      } else if (c == '\\' && i + 1 < n && isLineBreak(cs(i + 1))) {
        if (atLineStart && indentStop < 0) {
          indentStop = b
        }
        i = lineBreakEnd(i + 1)
        trivia.append(Trivia(TriviaKind.Splice, Span(b, i - b)))
      } else {
        if (atLineStart) {
          indentation(lineStart, b)
          atLineStart = F
          indentStop = -1
        }
        lineHasToken = T
        if (isNameStart(c)) {
          while (i < n && isNameChar(cs(i))) {
            i = i + 1
          }
          // a string prefix: one or two prefix letters directly before a quote
          if (i < n && (cs(i) == '\'' || cs(i) == '"') && i - b <= 2) {
            var isPrefix = validPrefix(b, i)
            var isF = F
            var isRaw = F
            var j = b
            while (j < i) {
              if (cs(j) == 'f' || cs(j) == 'F') {
                isF = T
              }
              if (cs(j) == 'r' || cs(j) == 'R') {
                isRaw = T
              }
              j = j + 1
            }
            if (isPrefix) {
              i = stringEnd(b, i, isF, isRaw, 0)
              token(PyTokenKind.Str, b, i)
            } else {
              token(PyTokenKind.Name, b, i)
            }
          } else {
            token(PyTokenKind.Name, b, i)
          }
        } else if (c == '\'' || c == '"') {
          i = stringEnd(b, i, F, F, 0)
          token(PyTokenKind.Str, b, i)
        } else if (isDigit(c) || (c == '.' && i + 1 < n && isDigit(cs(i + 1)))) {
          i = numberEnd(i)
          token(PyTokenKind.Number, b, i)
        } else {
          var len: Z = 0
          for (o <- ops3 if len == 0 && at(i, o)) {
            len = 3
          }
          if (len == 0 && at(i, "!=")) {
            len = 2
          }
          for (o <- ops2 if len == 0 && at(i, o)) {
            len = 2
          }
          if (len == 0 && isSingleOp(c)) {
            len = 1
          }
          if (len > 0) {
            i = i + len
            if (c == '(' || c == '[' || c == '{') {
              brackets.append(b)
              if (brackets.size == 201) {
                error(Span(b, 1), "Too many nested brackets (CPython's limit is 200)")
              }
            } else if (c == ')' || c == ']' || c == '}') {
              val opener: C = if (c == ')') '(' else if (c == ']') '[' else '{'
              if (brackets.size == 0) {
                error(Span(b, 1), st"Unmatched '${conversions.String.fromCis(ISZ(c))}'".render)
              } else if (cs(brackets.data(brackets.size - 1)) == opener) {
                brackets.len = brackets.len - 1
              } else {
                // (a closer of another kind: it closes the opener it matches further out, leaving the ones inside it
                // unclosed, or, matching none within the search limit, is ignored; either way reported, and the extent
                // from the innermost unclosed opener to it is damage, Codex p7a #7)
                val top = brackets.data(brackets.size - 1)
                error(Span(b, 1), st"Closing '${conversions.String.fromCis(ISZ(c))}' does not match opening '${conversions.String.fromCis(ISZ(cs(top)))}'".render)
                var j = brackets.size - 2
                var tries: Z = 0
                while (j >= 0 && cs(brackets.data(j)) != opener && tries < limits.maxSearch) {
                  j = j - 1
                  tries = tries + 1
                }
                if (j >= 0 && cs(brackets.data(j)) == opener) {
                  damage.append(Span(brackets.data(j + 1), b + 1 - brackets.data(j + 1)))
                  brackets.len = j
                } else {
                  damage.append(Span(top, b + 1 - top))
                }
              }
            }
            token(PyTokenKind.Op, b, i)
          } else {
            i = i + 1
            trivia.append(Trivia(TriviaKind.Unknown, Span(b, 1)))
            error(Span(b, 1), st"Unexpected character '${conversions.String.fromCis(ISZ(c))}'".render)
          }
        }
      }
    }
    for (k <- brackets.toIS) {
      error(Span(k, 1), "Unclosed bracket at the end of the input")
    }
    if (brackets.size > 0) {
      damage.append(Span(brackets.data(0), n - brackets.data(0)))
    }
    if (indentDamage >= 0) {
      damage.append(Span(indentDamage, n - indentDamage))
    }
    if (lineHasToken) {
      token(PyTokenKind.Newline, n, n)
    }
    while (levels8.size > 1) {
      levels8.len = levels8.len - 1
      levels1.len = levels1.len - 1
      token(PyTokenKind.Dedent, n, n)
    }
    token(PyTokenKind.Eof, n, n)
    return PyTokens(source = source, tokens = toks.toIS, trivia = trivia.toIS, errorCount = errors, damage = damage.toIS)
  }
}

object PythonMeta {
  /** Markers, placeholders, and edit-policy headers from the `#` comments (§4, shared scanner): Microkit's
    * `# BEGIN <id>` / `# END <id>` and ROS 2's identical positional lines, indented and inside brackets alike */
  def scan(toks: PyTokens, limits: ParserLimits, reporter: Reporter): CommentMetadata = {
    val cs = Buffer.create[LineComment]()
    for (tr <- toks.trivia if tr.kind == TriviaKind.LineComment) {
      val c = LineComment(tr.span, toks.source.text(Span(tr.span.offset + 1, tr.span.length - 1)))
      if (CommentMeta.mayBeMetaAt(toks.source, c, 1)) {
        cs.append(c)
      }
    }
    return CommentMeta.scanWith(source = toks.source, comments = cs.toIS, openerLength = 1, limits = limits, reporter = reporter)
  }
}
