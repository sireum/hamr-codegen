// #Sireum
package org.sireum.hamr.codegen.common.parsers.aadl

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, CommentMetadata, LineComment, ParserLimits, SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

@enum object AadlTokenKind {
  "Ident"
  "Number"
  "Str"
  "Punct"
  /** an annex body `{** … **}`, raw (its text is the annex's own language) */
  "Annex"
  "Eof"
}

/** A token of AADL (`RobustParsers-requirements.md` §7.1). `text` is the spelling as written; `lower` is the
  * case-folded spelling of an identifier (AADL keywords and identifiers are case-insensitive; lookups compare `lower`
  * and keep `text` and `span`), and `text` for the other kinds. The trivia before the token are
  * `triviaStart until triviaEnd`. */
@datatype class AadlToken(val kind: AadlTokenKind.Type,
                          val span: Span,
                          val text: String,
                          val lower: String,
                          val triviaStart: Z,
                          val triviaEnd: Z) {

  @strictpure def isPunct(p: String): B = kind == AadlTokenKind.Punct && text == p

  /** an identifier spelled `k` in any case (`k` in lower case) */
  @strictpure def isWord(k: String): B = kind == AadlTokenKind.Ident && lower == k
}

/** The tokens and trivia of one AADL source: lossless (every code point is in exactly one token or trivia, the end of
  * file token is empty) */
@datatype class AadlTokens(val source: SourceText,
                           val tokens: ISZ[AadlToken],
                           val trivia: ISZ[Trivia],
                           val errorCount: Z)

/** The AADL lexer (§7.1): identifiers (a letter or `_`, then letters, digits, and `_`, as one token; any case; one that
  * is not an identifier as OSATE's `ID` has it, an ASCII letter and then letters and digits with single underscores
  * between them, is reported), numbers (decimal with `_` separators, a fraction and an exponent, and based numerals
  * `16#FF#`), strings `"…"` or `'…'` (with `\` escapes; they may span lines, and are scanned before comments, so a `--`
  * inside one is text), `--` line comments, annex bodies `{** … **}` as one raw token, and the punctuators `+=>`,
  * `<->`, `::`, `->`, `=>`, `..`, and the single characters `( ) [ ] { } ; : , . * + - = < > ! #`. Any other character
  * is reported and kept as `Unknown` trivia. An unterminated string or annex body is reported and runs to the end of
  * the file. Never halts; linear. */
object AadlLexer {

  val kind: String = "AadlLexer"

  @strictpure def isLetter(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_' || c > '\u007F'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  @strictpure def isAsciiLetter(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')

  /** whether `cs(b until e)` is an identifier as OSATE's `ID` has it: an ASCII letter, then ASCII letters and digits,
    * an underscore only between two of them */
  @pure def isAadlIdentifier(cs: ISZ[C], b: Z, e: Z): B = {
    if (!isAsciiLetter(cs(b))) {
      return F
    }
    var k = b + 1
    var under = F
    while (k < e) {
      val c = cs(k)
      if (c == '_') {
        if (under) {
          return F
        }
        under = T
      } else if (isAsciiLetter(c) || isDigit(c)) {
        under = F
      } else {
        return F
      }
      k = k + 1
    }
    return !under
  }

  @strictpure def isSpace(c: C): B = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\u000B'

  @strictpure def isSinglePunct(c: C): B =
    c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' || c == ';' || c == ':' || c == ',' ||
      c == '.' || c == '*' || c == '+' || c == '-' || c == '=' || c == '<' || c == '>' || c == '!' || c == '#'

  /** `s` with ASCII letters in lower case (AADL identifiers are case-insensitive) */
  @pure def lowerAscii(s: String): String = {
    var changed = F
    for (c <- conversions.String.toCis(s)) {
      if ('A' <= c && c <= 'Z') {
        changed = T
      }
    }
    if (!changed) {
      return s
    }
    val r: ISZ[C] = for (c <- conversions.String.toCis(s)) yield
      (if ('A' <= c && c <= 'Z') conversions.U32.toC(conversions.Z.toU32(c.toZ + 32)) else c)
    return conversions.String.fromCis(r)
  }

  def lex(source: SourceText, reporter: Reporter): AadlTokens = {
    val cs = source.cis
    val n = cs.size
    val toks = Buffer.create[AadlToken]()
    val trivia = Buffer.create[Trivia]()
    var errors: Z = 0
    var i: Z = 0
    var triviaStart: Z = 0

    def error(span: Span, msg: String): Unit = {
      reporter.error(Some(source.pos(span)), kind, msg)
      errors = errors + 1
    }

    def token(k: AadlTokenKind.Type, b: Z, e: Z): Unit = {
      val text = conversions.String.fromCis(ops.ISZOps(cs).slice(b, e))
      toks.append(AadlToken(kind = k, span = Span(b, e - b), text = text,
        lower = if (k == AadlTokenKind.Ident) lowerAscii(text) else text, triviaStart = triviaStart, triviaEnd = trivia.size))
      triviaStart = trivia.size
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

    if (n > 0 && cs(0) == '﻿') {
      trivia.append(Trivia(TriviaKind.Bom, Span(0, 1)))
      i = 1
    }
    while (i < n) {
      val c = cs(i)
      val b = i
      if (isSpace(c)) {
        while (i < n && isSpace(cs(i))) {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.Whitespace, Span(b, i - b)))
      } else if (c == '-' && i + 1 < n && cs(i + 1) == '-') {
        while (i < n && cs(i) != '\n' && cs(i) != '\r') {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.LineComment, Span(b, i - b)))
      } else if (c == '"' || c == '\'') {
        // (OSATE's STRING takes both quotes)
        i = i + 1
        var closed = F
        while (i < n && !closed) {
          if (cs(i) == '\\' && i + 1 < n) {
            i = i + 2
          } else if (cs(i) == c) {
            i = i + 1
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(b, 1), "Unterminated string literal")
        }
        token(AadlTokenKind.Str, b, i)
      } else if (at(i, "{**")) {
        i = i + 3
        var closed = F
        while (i < n && !closed) {
          if (at(i, "**}")) {
            i = i + 3
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(b, 3), "Unterminated annex body: '{**' without '**}'")
        }
        token(AadlTokenKind.Annex, b, i)
      } else if (isLetter(c)) {
        while (i < n && (isLetter(cs(i)) || isDigit(cs(i)))) {
          i = i + 1
        }
        if (!isAadlIdentifier(cs, b, i)) {
          val text = conversions.String.fromCis(ops.ISZOps(cs).slice(b, i))
          error(Span(b, i - b),
            s"Not an AADL identifier: '$text' (an ASCII letter first, then letters and digits, single underscores between them)")
        }
        token(AadlTokenKind.Ident, b, i)
      } else if (isDigit(c)) {
        while (i < n && (isDigit(cs(i)) || cs(i) == '_')) {
          i = i + 1
        }
        if (i < n && cs(i) == '#') {
          // a based numeral `16#FF_FF#`
          var j = i + 1
          while (j < n && (isDigit(cs(j)) || isLetter(cs(j)))) {
            j = j + 1
          }
          if (j < n && cs(j) == '#') {
            i = j + 1
          }
        }
        if (i + 1 < n && cs(i) == '.' && isDigit(cs(i + 1))) {
          i = i + 1
          while (i < n && (isDigit(cs(i)) || cs(i) == '_')) {
            i = i + 1
          }
        }
        if (i < n && (cs(i) == 'e' || cs(i) == 'E')) {
          var j = i + 1
          if (j < n && (cs(j) == '+' || cs(j) == '-')) {
            j = j + 1
          }
          if (j < n && isDigit(cs(j))) {
            while (j < n && (isDigit(cs(j)) || cs(j) == '_')) {
              j = j + 1
            }
            i = j
          }
        }
        token(AadlTokenKind.Number, b, i)
      } else if (at(i, "+=>") || at(i, "<->")) {
        i = i + 3
        token(AadlTokenKind.Punct, b, i)
      } else if (at(i, "::") || at(i, "->") || at(i, "=>") || at(i, "..")) {
        i = i + 2
        token(AadlTokenKind.Punct, b, i)
      } else if (isSinglePunct(c)) {
        i = i + 1
        token(AadlTokenKind.Punct, b, i)
      } else {
        i = i + 1
        trivia.append(Trivia(TriviaKind.Unknown, Span(b, 1)))
        error(Span(b, 1), st"Unexpected character '${conversions.String.fromCis(ISZ(c))}'".render)
      }
    }
    toks.append(AadlToken(kind = AadlTokenKind.Eof, span = Span(n, 0), text = "", lower = "", triviaStart = triviaStart,
      triviaEnd = trivia.size))
    return AadlTokens(source = source, tokens = toks.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}

object AadlMeta {
  /** Markers, placeholders, and edit-policy headers from the `--` comments (§4, shared scanner) */
  def scan(toks: AadlTokens, reporter: Reporter): CommentMetadata = {
    val cs: ISZ[LineComment] = for (tr <- toks.trivia if tr.kind == TriviaKind.LineComment)
      yield LineComment(tr.span, toks.source.text(Span(tr.span.offset + 2, tr.span.length - 2)))
    return CommentMeta.scan(source = toks.source, comments = cs, limits = ParserLimits.default, reporter = reporter)
  }
}
