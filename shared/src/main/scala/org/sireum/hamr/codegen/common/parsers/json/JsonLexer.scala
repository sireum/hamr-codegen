// #Sireum
package org.sireum.hamr.codegen.common.parsers.json

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{SourceText, Span, Trivia, TriviaKind}

@enum object JsonMode {
  /** RFC 8259: comments and trailing commas are reported (and recovered) */
  "Strict"
  /** RFC 8259 with `#` line comments (micro-ROS `colcon.meta`, whose comments carry markers) */
  "HashComment"
  /** JSONC: `//` and `/* … */` comments and trailing commas */
  "Jsonc"
}

@enum object JsonTokenKind {
  "LBrace"
  "RBrace"
  "LBracket"
  "RBracket"
  "Colon"
  "Comma"
  /** a string, its quotes included */
  "Str"
  "Num"
  "True"
  "False"
  "Null"
  /** a word or character no token can start with (reported) */
  "Bad"
  /** the end of the input (empty) */
  "Eof"
}

@datatype class JsonToken(val kind: JsonTokenKind.Type, val span: Span)

/** The tokens and trivia of one JSON source: lossless (every code point is in exactly one token or trivia) */
@datatype class JsonTokens(val source: SourceText,
                           val tokens: ISZ[JsonToken],
                           val trivia: ISZ[Trivia],
                           val errorCount: Z)

/** The JSON lexer (§7.5): the six punctuators; strings with the escapes `\" \\ \/ \b \f \n \r \t \uXXXX`; numbers
  * `-? (0 | [1-9][0-9]*) (. [0-9]+)? ([eE] [+-]? [0-9]+)?`; `true`, `false`, `null`; whitespace (space, tab, CR, LF)
  * and, by mode, comments (`#` to the end of the line in `HashComment`, `//` and `/* … */` in `Jsonc`) as trivia. In
  * `Strict` mode a `#`, `//`, or `/* … */` comment is lexed as trivia and reported. Reported and recovered: a string
  * without its closing quote (it ends at the end of its line, as a raw line end may not occur in one), a quote inside a
  * string followed by what cannot follow a string (taken as an unescaped quote, the string going on), a control
  * character or an invalid escape in a string, a malformed number (lexed as one `Num`), an unknown word (`Bad`, letters,
  * digits, `_`, and `$`), a stray character (`Bad`), an unterminated block comment (to the end of the input). Never
  * halts; linear. */
object JsonLexer {

  val kind: String = "JsonLexer"

  @strictpure def isSpace(c: C): B = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  @strictpure def isHex(c: C): B = isDigit(c) || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

  @strictpure def isWordChar(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || isDigit(c) || c == '_' ||
    c == '$'

  /** whether `cs(b until e)` is a number as RFC 8259 has it */
  @pure def isNumber(cs: ISZ[C], b: Z, e: Z): B = {
    var i = b
    if (i < e && cs(i) == '-') {
      i = i + 1
    }
    if (i >= e || !isDigit(cs(i))) {
      return F
    }
    if (cs(i) == '0') {
      i = i + 1
    } else {
      while (i < e && isDigit(cs(i))) {
        i = i + 1
      }
    }
    if (i < e && cs(i) == '.') {
      i = i + 1
      val d = i
      while (i < e && isDigit(cs(i))) {
        i = i + 1
      }
      if (i == d) {
        return F
      }
    }
    if (i < e && (cs(i) == 'e' || cs(i) == 'E')) {
      i = i + 1
      if (i < e && (cs(i) == '+' || cs(i) == '-')) {
        i = i + 1
      }
      val d = i
      while (i < e && isDigit(cs(i))) {
        i = i + 1
      }
      if (i == d) {
        return F
      }
    }
    return i == e
  }

  def lex(source: SourceText, mode: JsonMode.Type, reporter: Reporter): JsonTokens = {
    val cs = source.cis
    val n = cs.size
    val toks = Buffer.create[JsonToken]()
    val trivia = Buffer.create[Trivia]()
    var errors: Z = 0
    var i: Z = 0

    def error(at: Z, len: Z, msg: String): Unit = {
      errors = errors + 1
      reporter.error(Some(source.pos(Span(at, len))), kind, msg)
    }

    def tok(k: JsonTokenKind.Type, e: Z): Unit = {
      toks.append(JsonToken(k, Span(i, e - i)))
      i = e
    }

    def lineComment(open: Z, allowed: B, what: String): Unit = {
      var e = i + open
      while (e < n && cs(e) != '\n' && cs(e) != '\r') {
        e = e + 1
      }
      if (!allowed) {
        error(i, e - i, s"A $what comment (not allowed in strict JSON)")
      }
      trivia.append(Trivia(TriviaKind.LineComment, Span(i, e - i)))
      i = e
    }

    if (n > 0 && cs(0) == '﻿') {
      trivia.append(Trivia(TriviaKind.Bom, Span(0, 1)))
      i = 1
    }
    while (i < n) {
      val c = cs(i)
      if (isSpace(c)) {
        var e = i + 1
        while (e < n && isSpace(cs(e))) {
          e = e + 1
        }
        trivia.append(Trivia(TriviaKind.Whitespace, Span(i, e - i)))
        i = e
      } else if (c == '{') {
        tok(JsonTokenKind.LBrace, i + 1)
      } else if (c == '}') {
        tok(JsonTokenKind.RBrace, i + 1)
      } else if (c == '[') {
        tok(JsonTokenKind.LBracket, i + 1)
      } else if (c == ']') {
        tok(JsonTokenKind.RBracket, i + 1)
      } else if (c == ':') {
        tok(JsonTokenKind.Colon, i + 1)
      } else if (c == ',') {
        tok(JsonTokenKind.Comma, i + 1)
      } else if (c == '"') {
        var e = i + 1
        var closed = F
        var reported = F
        while (!closed && e < n && cs(e) != '\n' && cs(e) != '\r') {
          val d = cs(e)
          if (d == '"') {
            // (a quote followed by a word is taken as an unescaped quote inside the string: codegen builds some
            // JSON from templates without escaping, `"say "hi" now"`; any other quote ends it, so that damage after a
            // string stays outside it: a missing ',' before a string, number, or literal, `"x""b":2`, `"x"42`,
            // `"x"true`, or a stray `!`)
            val f: C = if (e + 1 < n) cs(e + 1) else ' '
            var w = e + 1
            while (w < n && (('a' <= cs(w) && cs(w) <= 'z') || ('A' <= cs(w) && cs(w) <= 'Z') || cs(w) == '_' ||
              cs(w) > '\u007F')) {
              w = w + 1
            }
            val word = conversions.String.fromCis(ops.ISZOps(cs).slice(e + 1, w))
            val inner = w > e + 1 && word != "true" && word != "false" && word != "null"
            if (e + 1 >= n || !inner || isDigit(f)) {
              closed = T
            } else if (!reported) {
              error(e, 1, "An unescaped quote in a string")
              reported = T
            }
            e = e + 1
          } else if (d == '\\') {
            val x: C = if (e + 1 < n) cs(e + 1) else ' '
            if (x == 'u') {
              val ok = e + 5 < n && isHex(cs(e + 2)) && isHex(cs(e + 3)) && isHex(cs(e + 4)) && isHex(cs(e + 5))
              if (!ok && !reported) {
                error(e, 2, "An invalid \\u escape")
                reported = T
              }
              e = if (ok) e + 6 else e + 2
            } else {
              if (!(x == '"' || x == '\\' || x == '/' || x == 'b' || x == 'f' || x == 'n' || x == 'r' || x == 't') &&
                !reported) {
                error(e, 2, s"An invalid escape '\\$x'")
                reported = T
              }
              e = if (e + 1 < n && cs(e + 1) != '\n' && cs(e + 1) != '\r') e + 2 else e + 1
            }
          } else {
            if (d < ' ' && !reported) {
              error(e, 1, "A control character in a string")
              reported = T
            }
            e = e + 1
          }
        }
        if (!closed) {
          error(i, e - i, "Unterminated string")
        }
        tok(JsonTokenKind.Str, e)
      } else if (c == '-' || isDigit(c)) {
        var e = i + 1
        while (e < n && (isDigit(cs(e)) || cs(e) == '.' || cs(e) == 'e' || cs(e) == 'E' || cs(e) == '+' || cs(e) == '-')) {
          e = e + 1
        }
        if (!isNumber(cs, i, e)) {
          error(i, e - i, "A malformed number")
        }
        tok(JsonTokenKind.Num, e)
      } else if (c == '#') {
        lineComment(1, mode == JsonMode.HashComment, "'#'")
      } else if (c == '/' && i + 1 < n && cs(i + 1) == '/') {
        lineComment(2, mode == JsonMode.Jsonc, "'//'")
      } else if (c == '/' && i + 1 < n && cs(i + 1) == '*') {
        var e = i + 2
        while (e + 1 < n && !(cs(e) == '*' && cs(e + 1) == '/')) {
          e = e + 1
        }
        val end: Z = if (e + 1 < n) e + 2 else n
        if (e + 1 >= n) {
          error(i, n - i, "Unterminated block comment")
        } else if (mode != JsonMode.Jsonc) {
          error(i, end - i, "A block comment (not allowed in this JSON mode)")
        }
        trivia.append(Trivia(TriviaKind.BlockComment, Span(i, end - i)))
        i = end
      } else if (isWordChar(c)) {
        var e = i + 1
        while (e < n && isWordChar(cs(e))) {
          e = e + 1
        }
        val w = conversions.String.fromCis(ops.ISZOps(cs).slice(i, e))
        if (w == "true") {
          tok(JsonTokenKind.True, e)
        } else if (w == "false") {
          tok(JsonTokenKind.False, e)
        } else if (w == "null") {
          tok(JsonTokenKind.Null, e)
        } else {
          error(i, e - i, s"Unexpected word '$w'")
          tok(JsonTokenKind.Bad, e)
        }
      } else {
        error(i, 1, s"Unexpected character '$c'")
        tok(JsonTokenKind.Bad, i + 1)
      }
    }
    toks.append(JsonToken(JsonTokenKind.Eof, Span(n, 0)))
    return JsonTokens(source = source, tokens = toks.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}
