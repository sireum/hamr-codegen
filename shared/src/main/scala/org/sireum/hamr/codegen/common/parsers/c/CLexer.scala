// #Sireum
package org.sireum.hamr.codegen.common.parsers.c

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, CommentMetadata, LineComment, ParserLimits, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

@enum object CTokenKind {
  "Ident"
  "Number"
  "Char"
  "Str"
  "Punct"
  "Eof"
}

/** A C token. `text` is the logical spelling (line splices removed) of identifiers and
  * punctuation, and empty for literals; `span` is the physical slice, splices included
  * (RobustParsers-requirements.md §4, §6.1). Leading trivia are `trivia(triviaStart until triviaEnd)`. */
@datatype class CToken(val kind: CTokenKind.Type,
                       val span: Span,
                       val text: String,
                       val triviaStart: Z,
                       val triviaEnd: Z) {

  @strictpure def isPunct(p: String): B = kind == CTokenKind.Punct && text == p

  @strictpure def isIdent(name: String): B = kind == CTokenKind.Ident && text == name
}

@datatype class CTokens(val source: SourceText,
                        val tokens: ISZ[CToken],
                        val trivia: ISZ[Trivia],
                        val errorCount: Z)

/** A lossless C17 lexer with the GNU extensions of §6.2 (§6.1). Line splices are removed logically (tokens and comments
  * are recognized across them) while spans stay physical. Directive lines become `Directive` trivia; `_Pragma(…)`
  * becomes `Pragma` trivia; digraphs lex as punctuation. An identifier may hold universal character names (`\u00e9`,
  * `\U0001F600`); its logical spelling has the characters they name, so that both spellings are one identifier.
  * Dialect: trigraphs are not replaced (as GCC's default GNU modes; C23 removed them), and one outside a comment gives a
  * warning. Never halts; linear. */
object CLexer {

  val kind: String = "CLexer"

  @pure def hexValue(c: C): Z = {
    if ('0' <= c && c <= '9') {
      return c.toZ - '0'.toZ
    } else if ('a' <= c && c <= 'f') {
      return c.toZ - 'a'.toZ + 10
    } else if ('A' <= c && c <= 'F') {
      return c.toZ - 'A'.toZ + 10
    }
    return -1
  }

  /** a universal character name may name `v`: a Unicode scalar value (not a surrogate, at most 0x10FFFF) */
  @strictpure def isUcnValue(v: Z): B = 0 <= v && v <= 0x10FFFF && !(0xD800 <= v && v <= 0xDFFF)

  /** `s` with each universal character name (`\uXXXX`, `\UXXXXXXXX`) replaced by the character it names; one that names
    * no Unicode scalar value keeps its spelling (the lexer reports it) */
  @pure def decodeUcns(s: String): String = {
    val cs = conversions.String.toCis(s)
    if (!ops.ISZOps(cs).contains('\\')) {
      return s
    }
    val r = Buffer.create[C]()
    var k: Z = 0
    while (k < cs.size) {
      val len: Z = if (cs(k) == '\\' && k + 1 < cs.size && cs(k + 1) == 'u') 4 else if (cs(k) == '\\' && k + 1 < cs.size && cs(k + 1) == 'U') 8 else 0
      if (len > 0 && k + 2 + len <= cs.size) {
        var v: Z = 0
        var j: Z = 0
        while (j < len) {
          v = v * 16 + hexValue(cs(k + 2 + j))
          j = j + 1
        }
        if (isUcnValue(v)) {
          r.append(conversions.U32.toC(conversions.Z.toU32(v)))
        } else {
          var q: Z = 0
          while (q < 2 + len) {
            r.append(cs(k + q))
            q = q + 1
          }
        }
        k = k + 2 + len
      } else {
        r.append(cs(k))
        k = k + 1
      }
    }
    return conversions.String.fromCis(r.toIS)
  }

  @pure def isIdentStart(c: C): B = {
    return ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_' || c == '$' || c > '\u007F'
  }

  @pure def isIdentContinue(c: C): B = {
    return isIdentStart(c) || ('0' <= c && c <= '9')
  }

  def lex(source: SourceText, reporter: Reporter): CTokens = {
    return lexWith(source, reporter, T)
  }

  /** As `lex`; with `directives` false a `#` at a line start is punctuation (to lex the inside of one directive line). */
  def lexWith(source: SourceText, reporter: Reporter, directives: B): CTokens = {
    val cis = source.cis
    val n = cis.size
    val tokens = Buffer.createWithCapacity[CToken](n / 4 + 8,
      CToken(kind = CTokenKind.Eof, span = Span(0, 0), text = "", triviaStart = 0, triviaEnd = 0))
    val trivia = Buffer.createWithCapacity[Trivia](n / 4 + 8, Trivia(TriviaKind.Whitespace, Span(0, 0)))
    var i: Z = 0
    var triviaStart: Z = 0
    var errors: Z = 0
    var atLineStart: B = T

    /** length of a backslash-newline splice at `k` (`\` LF or `\` CR LF), 0 if none */
    def spliceLen(k: Z): Z = {
      if (k < n && cis(k) == '\\') {
        if (k + 1 < n && cis(k + 1) == '\n') {
          return 2
        }
        if (k + 2 < n && cis(k + 1) == '\r' && cis(k + 2) == '\n') {
          return 3
        }
      }
      return 0
    }

    /** the index of the next logical character at or after `k` (skipping splices) */
    def logical(k: Z): Z = {
      var j = k
      var s = spliceLen(j)
      while (s > 0) {
        j = j + s
        s = spliceLen(j)
      }
      return j
    }

    /** logical character at physical index `k` (after skipping splices), NUL past the end */
    def lc(k: Z): C = {
      val j = logical(k)
      return if (j < n) cis(j) else '\u0000'
    }

    /** advance `i` past the next logical character: splices before it are consumed (they join it
      * to the token being scanned), a splice after it is not (it becomes leading trivia of the next
      * token unless that token continues across it, §4) */
    def adv(): Unit = {
      i = logical(i)
      if (i < n) {
        i = i + 1
      }
    }

    /** the index of the first character at or after `k` that is not whitespace, a splice, or inside
      * a comment (`n` when an unterminated block comment runs to the end) */
    def skipTriviaFrom(k: Z): Z = {
      var j = k
      var more = T
      while (more) {
        j = logical(j)
        if (j < n && cis(j).isWhitespace) {
          j = j + 1
        } else if (j < n && cis(j) == '/' && lc(j + 1) == '*') {
          j = logical(j + 1) + 1
          while (j < n && !(cis(j) == '*' && lc(j + 1) == '/')) {
            j = j + 1
          }
          j = if (j < n) logical(j + 1) + 1 else n
        } else if (j < n && cis(j) == '/' && lc(j + 1) == '/') {
          while (j < n && cis(j) != '\n') {
            val s = spliceLen(j)
            j = if (s > 0) j + s else j + 1
          }
        } else {
          more = F
        }
      }
      return j
    }

    /** the index after the string literal (with an optional encoding prefix) at `k`, or -1 when
      * there is none or it is unterminated */
    def pragmaOperandEnd(k: Z): Z = {
      var j = k
      if (lc(j) == 'u' && lc(logical(j) + 1) == '8') {
        j = logical(logical(j) + 1) + 1
      } else if (lc(j) == 'L' || lc(j) == 'u' || lc(j) == 'U') {
        j = logical(j) + 1
      }
      if (lc(j) != '"') {
        return -1
      }
      j = logical(logical(j) + 1)
      while (j < n && cis(j) != '"' && cis(j) != '\n') {
        if (cis(j) == '\\') {
          // an escape: the next logical character is literal
          j = logical(j + 1)
        }
        j = logical(j + 1)
      }
      return if (j < n && cis(j) == '"') j + 1 else -1
    }

    /** the number of logical characters of a universal character name at `k` (`\u` and 4 hex digits, `\U` and 8), 0 if
      * none */
    def ucnLen(k: Z): Z = {
      if (lc(k) != '\\') {
        return 0
      }
      val u = logical(k) + 1
      val len: Z = if (lc(u) == 'u') 4 else if (lc(u) == 'U') 8 else 0
      if (len == 0) {
        return 0
      }
      var j = logical(u) + 1
      var m: Z = 0
      while (m < len) {
        if (hexValue(lc(j)) < 0) {
          return 0
        }
        j = logical(j) + 1
        m = m + 1
      }
      return len + 2
    }

    /** the universal character name at `k` (`ucnLen(k) > 0`) names a Unicode scalar value */
    def ucnValid(k: Z): B = {
      val u = logical(k) + 1
      val len: Z = if (lc(u) == 'u') 4 else 8
      var j = logical(u) + 1
      var v: Z = 0
      var m: Z = 0
      while (m < len) {
        v = v * 16 + hexValue(lc(j))
        j = logical(j) + 1
        m = m + 1
      }
      return isUcnValue(v)
    }

    def logicalText(a: Z, b: Z): String = {
      val sb = Buffer.createWithCapacity[C](b - a + 1, ' ')
      var k = a
      while (k < b) {
        val s = spliceLen(k)
        if (s > 0) {
          k = k + s
        } else {
          sb.append(cis(k))
          k = k + 1
        }
      }
      return conversions.String.fromCis(sb.toIS)
    }

    def error(span: Span, msg: String): Unit = {
      // all are counted and the first ones reported: a reporter copies its list on each report
      errors = errors + 1
      val max = ParserLimits.default.maxReported
      if (errors <= max) {
        reporter.error(Some(source.pos(span)), kind, msg)
      } else if (errors == max + 1) {
        reporter.error(Some(source.pos(span)), kind, s"More than $max errors; the rest are only counted")
      }
    }

    def addTrivia(k: TriviaKind.Type, start: Z): Unit = {
      trivia.append(Trivia(k, Span(start, i - start)))
    }

    def addToken(k: CTokenKind.Type, start: Z, text: String): Unit = {
      tokens.append(CToken(kind = k, span = Span(start, i - start), text = text,
        triviaStart = triviaStart, triviaEnd = trivia.size))
      triviaStart = trivia.size
      atLineStart = F
    }

    def quoted(start: Z, quote: C): Unit = {
      adv()
      while (i < n && lc(i) != quote && lc(i) != '\n') {
        if (lc(i) == '\\') {
          adv()
        }
        if (i < n) {
          adv()
        }
      }
      if (i < n && lc(i) == quote) {
        adv()
      } else {
        error(Span(start, i - start), "Unterminated literal")
      }
    }

    /** length of the punctuator at logical position `i`, as (logical chars) */
    def punct(): Z = {
      val c0 = lc(i)
      val c1 = lc(logical(i) + 1)
      val c2 = lc(logical(logical(i) + 1) + 1)
      val c3 = lc(logical(logical(logical(i) + 1) + 1) + 1)
      // digraph `%:%:` and `%:`
      if (c0 == '%' && c1 == ':' && c2 == '%' && c3 == ':') { return 4 }
      if ((c0 == '<' && c1 == '<' && c2 == '=') || (c0 == '>' && c1 == '>' && c2 == '=') || (c0 == '.' && c1 == '.' && c2 == '.')) { return 3 }
      if ((c0 == '-' && (c1 == '>' || c1 == '-' || c1 == '=')) || (c0 == '+' && (c1 == '+' || c1 == '=')) ||
        (c0 == '<' && (c1 == '<' || c1 == '=' || c1 == ':' || c1 == '%')) || (c0 == '>' && (c1 == '>' || c1 == '=')) ||
        (c0 == '=' && c1 == '=') || (c0 == '!' && c1 == '=') || (c0 == '&' && (c1 == '&' || c1 == '=')) ||
        (c0 == '|' && (c1 == '|' || c1 == '=')) || ((c0 == '*' || c0 == '/' || c0 == '%' || c0 == '^') && c1 == '=') ||
        (c0 == '#' && c1 == '#') || (c0 == ':' && c1 == '>') || (c0 == '%' && (c1 == '>' || c1 == ':'))) {
        return 2
      }
      c0 match {
        case '[' => return 1
        case ']' => return 1
        case '(' => return 1
        case ')' => return 1
        case '{' => return 1
        case '}' => return 1
        case '.' => return 1
        case '&' => return 1
        case '*' => return 1
        case '+' => return 1
        case '-' => return 1
        case '~' => return 1
        case '!' => return 1
        case '/' => return 1
        case '%' => return 1
        case '<' => return 1
        case '>' => return 1
        case '^' => return 1
        case '|' => return 1
        case '?' => return 1
        case ':' => return 1
        case ';' => return 1
        case '=' => return 1
        case ',' => return 1
        case '#' => return 1
        case '@' => return 1
        case _ => return 0
      }
    }

    if (n >= 1 && cis(0) == '\uFEFF') {
      i = 1
      addTrivia(TriviaKind.Bom, 0)
    }
    while (i < n) {
      val start = i
      val c = cis(i)
      val sl = spliceLen(i)
      if (sl > 0) {
        i = i + sl
        addTrivia(TriviaKind.Splice, start)
      } else if (c.isWhitespace) {
        while (i < n && cis(i).isWhitespace) {
          if (cis(i) == '\n') {
            atLineStart = T
          }
          i = i + 1
        }
        addTrivia(TriviaKind.Whitespace, start)
      } else if (directives && atLineStart && ((c == '#' && lc(i + 1) != '#') ||
        (c == '%' && lc(i + 1) == ':' && !(lc(logical(i + 1) + 1) == '%' && lc(logical(logical(i + 1) + 1) + 1) == ':')))) {
        // a directive starts with `#` or its digraph `%:` (not with `##` or `%:%:`)
        // directive line: to the end of the logical line (comments inside are part of it;
        // a block comment may continue it across lines)
        var done = F
        while (!done && i < n) {
          val s = spliceLen(i)
          if (s > 0) {
            i = i + s
          } else if (cis(i) == '\n') {
            done = T
          } else if (cis(i) == '"' || cis(i) == '\'') {
            // a string or character literal in a directive (`#define X "*/*"`): comment
            // delimiters inside it are literal text
            val q = cis(i)
            i = i + 1
            while (i < n && cis(i) != q && cis(i) != '\n') {
              val s3 = spliceLen(i)
              i = if (s3 > 0) i + s3 else if (cis(i) == '\\' && i + 1 < n) i + 2 else i + 1
            }
            if (i < n && cis(i) == q) {
              i = i + 1
            }
          } else if (cis(i) == '/' && lc(i + 1) == '*') {
            i = i + 2
            while (i < n && !(cis(i) == '*' && lc(i + 1) == '/')) {
              i = i + 1
            }
            i = if (i < n) logical(i + 1) + 1 else n
          } else if (cis(i) == '/' && lc(i + 1) == '/') {
            // a line comment ends the directive at the newline (a splice continues it)
            while (i < n && cis(i) != '\n') {
              val s2 = spliceLen(i)
              i = if (s2 > 0) i + s2 else i + 1
            }
            done = T
          } else {
            i = i + 1
          }
        }
        addTrivia(TriviaKind.Directive, start)
      } else if (c == '/' && lc(i + 1) == '/') {
        // line comment; a splice continues it
        while (i < n && cis(i) != '\n') {
          val s = spliceLen(i)
          i = if (s > 0) i + s else i + 1
        }
        addTrivia(TriviaKind.LineComment, start)
      } else if (c == '/' && lc(i + 1) == '*') {
        i = logical(i + 1) + 1
        var closed = F
        while (!closed && i < n) {
          if (cis(i) == '*' && lc(i + 1) == '/') {
            i = logical(i + 1) + 1
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(start, i - start), "Unterminated block comment")
        }
        addTrivia(TriviaKind.BlockComment, start)
      } else if (isIdentStart(c) || ucnLen(i) > 0) {
        var more = T
        while (more && i < n) {
          val u = ucnLen(i)
          if (u > 0 && !ucnValid(i)) {
            error(Span(i, 1), "Invalid universal character name: it names no Unicode scalar value")
          }
          if (u > 0) {
            var m: Z = 0
            while (m < u) {
              adv()
              m = m + 1
            }
          } else if (isIdentContinue(lc(i))) {
            adv()
          } else {
            more = F
          }
        }
        // encoding prefixes before a string/char literal: u8"", u"", U"", L"", L''
        val word = decodeUcns(logicalText(start, i))
        if ((word == "u8" || word == "u" || word == "U" || word == "L") && (lc(i) == '"' || lc(i) == '\'')) {
          val q = lc(i)
          quoted(start, q)
          addToken(if (q == '\'') CTokenKind.Char else CTokenKind.Str, start, "")
        } else if (word == "_Pragma" && lc(skipTriviaFrom(i)) == '(') {
          // `_Pragma ( string-literal )` is an operator: consume only the invocation (§6.1). Its
          // parts are separated by any trivia and may contain splices; a malformed one is
          // diagnosed and ends after its last well-formed part, so later declarations survive
          i = skipTriviaFrom(i) + 1
          val s0 = skipTriviaFrom(i)
          val strEnd = pragmaOperandEnd(s0)
          if (strEnd < 0) {
            error(Span(start, i - start), "Expected a string literal in _Pragma")
          } else {
            i = strEnd
            val c0 = skipTriviaFrom(i)
            if (c0 < n && cis(c0) == ')') {
              i = c0 + 1
            } else {
              error(Span(start, i - start), "Unterminated _Pragma invocation: missing ')'")
            }
          }
          addTrivia(TriviaKind.Pragma, start)
          atLineStart = F
        } else {
          addToken(CTokenKind.Ident, start, word)
        }
      } else if (('0' <= c && c <= '9') || (c == '.' && '0' <= lc(i + 1) && lc(i + 1) <= '9')) {
        // pp-number: digits, letters, `.`, `'`, and exponent signs
        adv()
        var more = T
        while (more && i < n) {
          val d = lc(i)
          if (isIdentContinue(d) || d == '.' || d == '\'') {
            adv()
          } else if ((d == '+' || d == '-') && i > start &&
            (cis(i - 1) == 'e' || cis(i - 1) == 'E' || cis(i - 1) == 'p' || cis(i - 1) == 'P')) {
            adv()
          } else {
            more = F
          }
        }
        addToken(CTokenKind.Number, start, "")
      } else if (c == '"') {
        quoted(start, '"')
        addToken(CTokenKind.Str, start, "")
      } else if (c == '\'') {
        quoted(start, '\'')
        addToken(CTokenKind.Char, start, "")
      } else {
        val len = punct()
        if (len > 0) {
          var k: Z = 0
          while (k < len) {
            adv()
            k = k + 1
          }
          addToken(CTokenKind.Punct, start, logicalText(start, i))
        } else {
          i = i + 1
          addTrivia(TriviaKind.Unknown, start)
          error(Span(start, 1), s"Unexpected character '${conversions.String.fromCis(ISZ(c))}'")
        }
      }
    }
    addToken(CTokenKind.Eof, n, "")
    // a trigraph outside a comment: not replaced (the dialect above), so warned about; the comments are in source order
    val comments: ISZ[Span] = for (tr <- trivia.toIS if tr.kind == TriviaKind.LineComment || tr.kind == TriviaKind.BlockComment) yield tr.span
    var ci: Z = 0
    var k: Z = 0
    while (k + 2 < n) {
      while (ci < comments.size && comments(ci).end <= k) {
        ci = ci + 1
      }
      if (ci < comments.size && comments(ci).offset <= k) {
        k = comments(ci).end
      } else {
        if (cis(k) == '?' && cis(k + 1) == '?') {
          val t = cis(k + 2)
          if (t == '=' || t == '/' || t == '\'' || t == '(' || t == ')' || t == '!' || t == '<' || t == '>' || t == '-') {
            reporter.warn(Some(source.pos(Span(k, 3))), kind, s"Trigraph '??${conversions.String.fromCis(ISZ(t))}' is not replaced")
          }
        }
        k = k + 1
      }
    }
    return CTokens(source = source, tokens = tokens.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}

object CMeta {
  /** Markers, placeholders, and edit-policy headers from the `//` comments (§4, shared scanner). */
  def scan(toks: CTokens, reporter: Reporter): CommentMetadata = {
    val cs: ISZ[LineComment] = for (tr <- toks.trivia if tr.kind == TriviaKind.LineComment)
      yield LineComment(tr.span, toks.source.text(Span(tr.span.offset + 2, tr.span.length - 2)))
    return CommentMeta.scan(toks.source, cs, ParserLimits.default, reporter)
  }

  @pure def body(t: String): String = {
    return ops.StringOps(t).substring(2, ops.StringOps(t).size)
  }
}

/** A top-level C declaration found by the feasibility scan. */
@datatype class CDecl(val isFunction: B,
                      val isDefinition: B,
                      val name: String,
                      val nameSpan: Span,
                      val span: Span)

/** Phase 0 feasibility sample: top-level declaration scan over C tokens. Splits the file at
  * top-level `;` and function bodies, and takes each declaration's name as the last identifier
  * before its first top-level `(` (functions) or before `=`/`[`/`;` (objects). Typedefs, tags, and
  * macros-as-syntax are not resolved here (§6.2 does that in Phase 4). */
object CTopLevel {

  def scan(toks: CTokens): ISZ[CDecl] = {
    // tokens only up to Eof (guards below rely on `start < ts.size`)
    val ts = toks.tokens
    val decls = Buffer.create[CDecl]()
    var i: Z = 0
    while (i < ts.size && ts(i).kind != CTokenKind.Eof) {
      // `extern "C" {` is transparent; a stray top-level `}` (its closer, often in a separate
      // `#ifdef __cplusplus` group) is skipped
      while (i + 2 < ts.size && ts(i).isIdent("extern") && ts(i + 1).kind == CTokenKind.Str && ts(i + 2).isPunct("{")) {
        i = i + 3
      }
      while (i < ts.size && (ts(i).isPunct("}") || ts(i).isPunct(";"))) {
        i = i + 1
      }
      // a bare macro invocation used as a statement, without `;` (§6.2, macros used as syntax):
      // `NAME(…)` whose next token starts on a later line and cannot continue a declaration
      var macroSkipped = T
      while (macroSkipped) {
        macroSkipped = F
        if (i + 1 < ts.size && ts(i).kind == CTokenKind.Ident && ts(i + 1).isPunct("(")) {
          var d: Z = 0
          var k = i + 1
          var closed = F
          while (!closed && k < ts.size && ts(k).kind != CTokenKind.Eof) {
            if (ts(k).isPunct("(")) {
              d = d + 1
            } else if (ts(k).isPunct(")")) {
              d = d - 1
              if (d == 0) {
                closed = T
              }
            }
            if (!closed) {
              k = k + 1
            }
          }
          if (closed && k + 1 < ts.size) {
            val nt = ts(k + 1)
            val newLine = toks.source.lineOf(nt.span.offset) > toks.source.lineOf(ts(k).span.offset)
            if (newLine && (nt.kind == CTokenKind.Ident || nt.kind == CTokenKind.Eof)) {
              i = k + 1
              macroSkipped = T
            }
          }
        }
      }
      val start = i
      var depth: Z = 0
      var firstParen: Z = -1
      var lastIdentBeforeParen: Z = -1
      var lastIdent: Z = -1
      var eqOrBracket: Z = -1
      var done = F
      var isDef = F
      var isTypedefOrTag = F
      while (!done && i < ts.size && ts(i).kind != CTokenKind.Eof) {
        val t = ts(i)
        if (depth == 0 && (t.isIdent("typedef") || ((t.isIdent("struct") || t.isIdent("union") || t.isIdent("enum")) && i == start))) {
          isTypedefOrTag = T
        }
        if (t.kind == CTokenKind.Punct && (t.text == "(" || t.text == "[" || t.text == "<:")) {
          if (depth == 0 && t.text == "(" && firstParen < 0) {
            firstParen = i
            lastIdentBeforeParen = lastIdent
          }
          if (depth == 0 && t.text != "(" && eqOrBracket < 0) {
            eqOrBracket = i
          }
          depth = depth + 1
        } else if (t.kind == CTokenKind.Punct && (t.text == ")" || t.text == "]" || t.text == ":>")) {
          depth = if (depth > 0) depth - 1 else 0
        } else if (depth == 0 && t.isPunct("=") && eqOrBracket < 0) {
          eqOrBracket = i
        } else if (depth == 0 && t.isPunct(";")) {
          done = T
        } else if (depth == 0 && (t.isPunct("{") || t.isPunct("<%"))) {
          // a function body or an aggregate/initializer: skip the braces
          var d: Z = 0
          var k = i
          var closed = F
          while (!closed && k < ts.size && ts(k).kind != CTokenKind.Eof) {
            if (ts(k).isPunct("{") || ts(k).isPunct("<%")) {
              d = d + 1
            } else if (ts(k).isPunct("}") || ts(k).isPunct("%>")) {
              d = d - 1
              if (d == 0) {
                closed = T
              }
            }
            k = k + 1
          }
          if (firstParen >= 0 && eqOrBracket < 0 && !isTypedefOrTag) {
            isDef = T
            done = T
            i = k - 1
          } else {
            i = k - 1
          }
        } else if (depth == 0 && t.kind == CTokenKind.Ident) {
          lastIdent = i
        }
        i = i + 1
      }
      if (start < ts.size && ts(start).kind != CTokenKind.Eof && i > start && !isTypedefOrTag) {
        if (firstParen >= 0 && lastIdentBeforeParen >= 0 && (eqOrBracket < 0 || eqOrBracket > firstParen)) {
          val nt = ts(lastIdentBeforeParen)
          decls.append(CDecl(isFunction = T, isDefinition = isDef, name = nt.text, nameSpan = nt.span,
            span = Span(ts(start).span.offset, ts(i - 1).span.end - ts(start).span.offset)))
        } else if (firstParen < 0 && lastIdent >= 0) {
          val nameIdx: Z = if (eqOrBracket >= 0) {
            var k = eqOrBracket - 1
            while (k > start && ts(k).kind != CTokenKind.Ident) {
              k = k - 1
            }
            k
          } else {
            lastIdent
          }
          // guard: `= x;` or `[0] y;` at a declaration's start has no name before `=`/`[`
          if (nameIdx >= start && nameIdx < ts.size && ts(nameIdx).kind == CTokenKind.Ident) {
            val nt = ts(nameIdx)
            decls.append(CDecl(isFunction = F, isDefinition = T, name = nt.text, nameSpan = nt.span,
              span = Span(ts(start).span.offset, ts(i - 1).span.end - ts(start).span.offset)))
          }
        }
      }
      if (i <= start) {
        i = start + 1
      }
    }
    return decls.toIS
  }
}
