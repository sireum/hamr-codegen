// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter
import org.sireum.ops.COps

@enum object RustTokenKind {
  "Ident"
  /** `r#name`; the token's text is `name` */
  "RawIdent"
  "Lifetime"
  "Int"
  "Float"
  "Char"
  "Byte"
  "Str"
  "ByteStr"
  "CStr"
  "RawStr"
  "RawByteStr"
  "RawCStr"
  "Punct"
  /** end of input; its leading trivia is the file's trailing trivia */
  "Eof"
}

/** A token. `text` is the identifier (without `r#`) or punctuation text, and empty for literals
  * and lifetimes (use the span). Its leading trivia are `trivia(triviaStart until triviaEnd)`.
  * Multi-character `>` tokens (`>>`, `>=`, `>>=`) are split by the parser when they close generic
  * argument lists (RobustParsers-requirements.md §5.1). */
@datatype class RustToken(val kind: RustTokenKind.Type,
                          val span: Span,
                          val text: String,
                          val triviaStart: Z,
                          val triviaEnd: Z) {

  @strictpure def isPunct(p: String): B = kind == RustTokenKind.Punct && text == p

  @strictpure def isIdent(name: String): B = kind == RustTokenKind.Ident && text == name

  @strictpure def isIdentLike: B = kind == RustTokenKind.Ident || kind == RustTokenKind.RawIdent
}

/** The lexed file: tokens (ending with one `Eof`) and trivia. Concatenating every token's and
  * trivia's text in offset order reproduces the source exactly (§4). */
@datatype class RustTokens(val source: SourceText,
                           val tokens: ISZ[RustToken],
                           val trivia: ISZ[Trivia],
                           val errorCount: Z)

/** Lossless Rust 2021 lexer (plus the Verus literal suffixes `int`, `nat`, `real`, which lex as
  * ordinary literal suffixes). It never halts: an unterminated literal or comment runs to the end
  * of the input with a diagnostic, and a character no token can start with becomes `Unknown`
  * trivia with a diagnostic. Verus operators (`==>`, `&&&`, …) are not lexed as single tokens;
  * the Verus expression parser recombines adjacent punctuation (§5.1). `>` is always its own
  * token (`>>`, `>=`, `>>=` are recombined the same way), so generic closers split without
  * duplicating source. Linear in the input. */
object RustLexer {

  val kind: String = "RustLexer"

  /** Rust whitespace: Unicode `Pattern_White_Space` (Rust Reference, *Whitespace*) */
  @strictpure def isRustWhitespace(c: C): B =
    ('\u0009' <= c && c <= '\u000D') || c == ' ' || c == '\u0085' || c == '\u200E' || c == '\u200F' ||
      c == '\u2028' || c == '\u2029'

  @pure def isIdentStart(c: C): B = {
    if (('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_') {
      return T
    }
    if (c <= '\u007F') {
      return F
    }
    val cat = COps(c).category
    return cat == COps.Category.Lu || cat == COps.Category.Ll || cat == COps.Category.Lt ||
      cat == COps.Category.Lm || cat == COps.Category.Lo || cat == COps.Category.Nl
  }

  @pure def isIdentContinue(c: C): B = {
    if (('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_') {
      return T
    }
    if (c <= '\u007F') {
      return F
    }
    val cat = COps(c).category
    return cat == COps.Category.Lu || cat == COps.Category.Ll || cat == COps.Category.Lt ||
      cat == COps.Category.Lm || cat == COps.Category.Lo || cat == COps.Category.Nl ||
      cat == COps.Category.Mn || cat == COps.Category.Mc || cat == COps.Category.Nd ||
      cat == COps.Category.Pc
  }

  @pure def isDigit(c: C): B = {
    return '0' <= c && c <= '9'
  }

  @pure def isHexDigit(c: C): B = {
    return ('0' <= c && c <= '9') || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')
  }

  def lex(source: SourceText, reporter: Reporter): RustTokens = {
    val cis = source.cis
    val n = cis.size
    val tokens = Buffer.createWithCapacity[RustToken](n / 4 + 8,
      RustToken(kind = RustTokenKind.Eof, span = Span(0, 0), text = "", triviaStart = 0, triviaEnd = 0))
    val trivia = Buffer.createWithCapacity[Trivia](n / 4 + 8, Trivia(TriviaKind.Whitespace, Span(0, 0)))
    var i: Z = 0
    var triviaStart: Z = 0
    var errors: Z = 0

    def at(k: Z): C = {
      return if (k < n) cis(k) else '\u0000'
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

    def addToken(k: RustTokenKind.Type, start: Z, text: String): Unit = {
      tokens.append(RustToken(kind = k, span = Span(start, i - start), text = text,
        triviaStart = triviaStart, triviaEnd = trivia.size))
      triviaStart = trivia.size
    }

    def skipIdentContinue(): Unit = {
      while (i < n && isIdentContinue(cis(i))) {
        i = i + 1
      }
    }

    /** consumes a quoted body after the opening quote, honoring backslash escapes (if `escapes`) */
    def quoted(start: Z, quote: C, escapes: B, multiLine: B, what: String): Unit = {
      while (i < n && cis(i) != quote && (multiLine || cis(i) != '\n')) {
        if (escapes && cis(i) == '\\' && i + 1 < n) {
          i = i + 2
        } else {
          i = i + 1
        }
      }
      if (i < n && cis(i) == quote) {
        i = i + 1
      } else {
        error(Span(start, i - start), s"Unterminated $what")
      }
    }

    /** consumes a raw string starting at `i` = the first `#` or `"` after the prefix */
    def rawString(start: Z): Unit = {
      var hashes: Z = 0
      while (i < n && cis(i) == '#') {
        hashes = hashes + 1
        i = i + 1
      }
      if (i >= n || cis(i) != '"') {
        error(Span(start, i - start), "Malformed raw string literal")
        return
      }
      i = i + 1
      var done = F
      while (!done && i < n) {
        if (cis(i) == '"') {
          var k: Z = 0
          while (k < hashes && i + 1 + k < n && cis(i + 1 + k) == '#') {
            k = k + 1
          }
          if (k == hashes) {
            i = i + 1 + hashes
            done = T
          } else {
            i = i + 1
          }
        } else {
          i = i + 1
        }
      }
      if (!done) {
        error(Span(start, i - start), "Unterminated raw string literal")
      }
    }

    def number(start: Z): RustTokenKind.Type = {
      var isFloat = F
      if (cis(i) == '0' && (at(i + 1) == 'x' || at(i + 1) == 'o' || at(i + 1) == 'b')) {
        i = i + 2
        while (i < n && (isHexDigit(cis(i)) || cis(i) == '_')) {
          i = i + 1
        }
      } else {
        while (i < n && (isDigit(cis(i)) || cis(i) == '_')) {
          i = i + 1
        }
        if (at(i) == '.' && at(i + 1) != '.' && !isIdentStart(at(i + 1))) {
          isFloat = T
          i = i + 1
          while (i < n && (isDigit(cis(i)) || cis(i) == '_')) {
            i = i + 1
          }
        }
        if ((at(i) == 'e' || at(i) == 'E') &&
          (isDigit(at(i + 1)) || ((at(i + 1) == '+' || at(i + 1) == '-') && isDigit(at(i + 2))))) {
          isFloat = T
          i = i + 2
          while (i < n && (isDigit(cis(i)) || cis(i) == '_')) {
            i = i + 1
          }
        } else if (at(i) == 'e' || at(i) == 'E') {
          // `1e_5` has a digit; `1e`, `1e+`, and `1else` do not
          var j: Z = if (at(i + 1) == '+' || at(i + 1) == '-') i + 2 else i + 1
          while (at(j) == '_') {
            j = j + 1
          }
          isFloat = T
          if (isDigit(at(j))) {
            i = j
            while (i < n && (isDigit(cis(i)) || cis(i) == '_')) {
              i = i + 1
            }
          } else {
            error(Span(start, i + 1 - start), "Expected a digit in the exponent")
          }
        }
      }
      // suffix (`u8`, `f64`, Verus `int`/`nat`/`real`)
      if (isIdentStart(at(i))) {
        skipIdentContinue()
      }
      return if (isFloat) RustTokenKind.Float else RustTokenKind.Int
    }

    /** length of the punctuation token at `i` (longest match), 0 if none */
    def punctLen(): Z = {
      val c0 = cis(i)
      val c1 = at(i + 1)
      val c2 = at(i + 2)
      c0 match {
        case '<' =>
          if (c1 == '<' && c2 == '=') { return 3 }
          if (c1 == '<' || c1 == '=') { return 2 }
          return 1
        case '>' =>
          // always one character: `>>`, `>=`, and `>>=` are recombined by the expression parser
          // from adjacent `>` and `=` tokens, so a generic closer never swallows an operator (§4)
          return 1
        case '.' =>
          if (c1 == '.' && (c2 == '.' || c2 == '=')) { return 3 }
          if (c1 == '.') { return 2 }
          return 1
        case ':' => return if (c1 == ':') 2 else 1
        case '-' => return if (c1 == '>' || c1 == '=') 2 else 1
        case '=' => return if (c1 == '>' || c1 == '=') 2 else 1
        case '!' => return if (c1 == '=') 2 else 1
        case '&' => return if (c1 == '&' || c1 == '=') 2 else 1
        case '|' => return if (c1 == '|' || c1 == '=') 2 else 1
        case '+' => return if (c1 == '=') 2 else 1
        case '*' => return if (c1 == '=') 2 else 1
        case '/' => return if (c1 == '=') 2 else 1
        case '%' => return if (c1 == '=') 2 else 1
        case '^' => return if (c1 == '=') 2 else 1
        case '@' => return 1
        case ',' => return 1
        case ';' => return 1
        case '#' => return 1
        case '$' => return 1
        case '?' => return 1
        case '~' => return 1
        case '{' => return 1
        case '}' => return 1
        case '[' => return 1
        case ']' => return 1
        case '(' => return 1
        case ')' => return 1
        case _ => return 0
      }
    }

    // byte-order mark
    if (n >= 1 && cis(0) == '\uFEFF') {
      i = 1
      addTrivia(TriviaKind.Bom, 0)
    }
    // shebang (not an inner attribute `#![`)
    if (n >= i + 2 && cis(i) == '#' && cis(i + 1) == '!') {
      val shebangStart = i
      var k: Z = i + 2
      while (k < n && (cis(k) == ' ' || cis(k) == '\t')) {
        k = k + 1
      }
      if (k >= n || cis(k) != '[') {
        while (i < n && cis(i) != '\n') {
          i = i + 1
        }
        addTrivia(TriviaKind.Shebang, shebangStart)
      }
    }

    while (i < n) {
      val start = i
      val c = cis(i)
      if (RustLexer.isRustWhitespace(c)) {
        while (i < n && RustLexer.isRustWhitespace(cis(i))) {
          i = i + 1
        }
        addTrivia(TriviaKind.Whitespace, start)
      } else if (c == '/' && at(i + 1) == '/') {
        val isDoc = (at(i + 2) == '/' && at(i + 3) != '/') || at(i + 2) == '!'
        while (i < n && cis(i) != '\n') {
          i = i + 1
        }
        addTrivia(if (isDoc) TriviaKind.DocLineComment else TriviaKind.LineComment, start)
      } else if (c == '/' && at(i + 1) == '*') {
        val isDoc = (at(i + 2) == '*' && at(i + 3) != '*' && at(i + 3) != '/') || at(i + 2) == '!'
        i = i + 2
        var depth: Z = 1
        while (depth > 0 && i < n) {
          if (cis(i) == '/' && at(i + 1) == '*') {
            depth = depth + 1
            i = i + 2
          } else if (cis(i) == '*' && at(i + 1) == '/') {
            depth = depth - 1
            i = i + 2
          } else {
            i = i + 1
          }
        }
        if (depth > 0) {
          error(Span(start, i - start), "Unterminated block comment")
        }
        addTrivia(if (isDoc) TriviaKind.DocBlockComment else TriviaKind.BlockComment, start)
      } else if (c == 'r' && at(i + 1) == '#' && isIdentStart(at(i + 2))) {
        i = i + 2
        val nameStart = i
        skipIdentContinue()
        addToken(RustTokenKind.RawIdent, start, source.text(Span(nameStart, i - nameStart)))
      } else if (c == 'r' && (at(i + 1) == '"' || (at(i + 1) == '#' && (at(i + 2) == '"' || at(i + 2) == '#')))) {
        i = i + 1
        rawString(start)
        addToken(RustTokenKind.RawStr, start, "")
      } else if ((c == 'b' || c == 'c') && at(i + 1) == 'r' &&
        (at(i + 2) == '"' || (at(i + 2) == '#' && (at(i + 3) == '"' || at(i + 3) == '#')))) {
        i = i + 2
        rawString(start)
        addToken(if (c == 'b') RustTokenKind.RawByteStr else RustTokenKind.RawCStr, start, "")
      } else if ((c == 'b' || c == 'c') && at(i + 1) == '"') {
        i = i + 2
        quoted(start, '"', T, T, "string literal")
        if (isIdentStart(at(i))) {
          skipIdentContinue()
        }
        addToken(if (c == 'b') RustTokenKind.ByteStr else RustTokenKind.CStr, start, "")
      } else if (c == 'b' && at(i + 1) == '\'') {
        i = i + 2
        quoted(start, '\'', T, F, "byte literal")
        addToken(RustTokenKind.Byte, start, "")
      } else if (isIdentStart(c)) {
        skipIdentContinue()
        addToken(RustTokenKind.Ident, start, source.text(Span(start, i - start)))
      } else if (isDigit(c)) {
        val k = number(start)
        addToken(k, start, "")
      } else if (c == '"') {
        i = i + 1
        quoted(start, '"', T, T, "string literal")
        if (isIdentStart(at(i))) {
          skipIdentContinue()
        }
        addToken(RustTokenKind.Str, start, "")
      } else if (c == '\'') {
        val c1 = at(i + 1)
        if (c1 != '\\' && at(i + 2) != '\'' && isIdentStart(c1)) {
          // lifetime or label: 'a, 'static, 'r#raw
          i = i + 1
          if (c1 == 'r' && at(i + 1) == '#' && isIdentStart(at(i + 2))) {
            i = i + 2
          }
          skipIdentContinue()
          addToken(RustTokenKind.Lifetime, start, "")
        } else {
          i = i + 1
          quoted(start, '\'', T, F, "character literal")
          if (isIdentStart(at(i))) {
            skipIdentContinue()
          }
          addToken(RustTokenKind.Char, start, "")
        }
      } else {
        val len = punctLen()
        if (len > 0) {
          i = i + len
          addToken(RustTokenKind.Punct, start, source.text(Span(start, len)))
        } else {
          i = i + 1
          addTrivia(TriviaKind.Unknown, start)
          error(Span(start, 1), s"Unexpected character '${conversions.String.fromCis(ISZ(c))}'")
        }
      }
    }
    addToken(RustTokenKind.Eof, n, "")
    return RustTokens(source = source, tokens = tokens.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}
