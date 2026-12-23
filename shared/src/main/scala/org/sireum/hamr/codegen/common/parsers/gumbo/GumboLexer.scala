// #Sireum
package org.sireum.hamr.codegen.common.parsers.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{SourceText, Span, Trivia, TriviaKind}
import org.sireum.message.Reporter

/** The host language of a GUMBO annex (`RobustParsers-requirements.md` §7.1, §7.11): AADL (`annex GUMBO {** … **};`:
  * `--` comments, keywords in any case) or SysML (`language "GUMBO" /*{ … }*/`: `//` and `//* … */` comments, a plain
  * `/* … */` an error, keywords case-sensitive, `'…'` unrestricted names). */
@enum object GumboDialect {
  "Aadl"
  "Sysml"
}

@enum object GumboTokenKind {
  "Ident"
  "Number"
  "Str"
  /** a SysML unrestricted name `'…'` */
  "Quoted"
  "Punct"
  "Eof"
}

/** A token of a GUMBO annex: `key` is what keywords are compared with (the case-folded spelling in the AADL dialect, the
  * spelling in the SysML dialect) */
@datatype class GumboToken(val kind: GumboTokenKind.Type, val span: Span, val text: String, val key: String) {

  @strictpure def isPunct(p: String): B = kind == GumboTokenKind.Punct && text == p

  @strictpure def isKw(k: String): B = kind == GumboTokenKind.Ident && key == k
}

@datatype class GumboTokens(val tokens: ISZ[GumboToken], val trivia: ISZ[Trivia], val errorCount: Z)

/** The GUMBO lexer over the annex body `body` of `source` (spans are the file's): identifiers, numbers, strings `"…"`
  * (they may span lines and are scanned before comments), the dialect's comments and names, and punctuation (`:=`,
  * `::`, `:>`, and single characters; expression operators stay single characters, since expressions are kept as
  * opaque spans). The SysML dialect follows the pinned SysML grammar's lexer (hamr-sysml-parser `6320233`): its
  * identifiers (`RULE_ID`, ASCII, `_` anywhere), its unrestricted names (which may span lines), and its `//` note (the
  * character after `//` is part of it, so `//` before a line feed takes the next line). Unknown characters, a plain
  * `/* … */` in the SysML dialect, and unterminated strings or comments are reported (kind `GumboLexer`). Never halts;
  * linear. */
object GumboLexer {

  val kind: String = "GumboLexer"

  @strictpure def isLetter(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_' || c > '\u007F'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  /** a letter or `_`, ASCII only, as SysML's `RULE_ID` starts */
  @strictpure def isSysmlIdStart(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_'

  @strictpure def isSpace(c: C): B = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\u000B'

  @strictpure def isPunctChar(c: C): B =
    c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' || c == ';' || c == ':' || c == ',' ||
      c == '.' || c == '*' || c == '+' || c == '-' || c == '=' || c == '<' || c == '>' || c == '!' || c == '#' ||
      c == '@' || c == '&' || c == '|' || c == '^' || c == '~' || c == '%' || c == '/' || c == '?' || c == '_' ||
      c == '$' || c == '\\'

  @pure def lowerAscii(s: String): String = {
    val r: ISZ[C] = for (c <- conversions.String.toCis(s)) yield
      (if ('A' <= c && c <= 'Z') conversions.U32.toC(conversions.Z.toU32(c.toZ + 32)) else c)
    return conversions.String.fromCis(r)
  }

  def lex(source: SourceText, body: Span, dialect: GumboDialect.Type, reporter: Reporter): GumboTokens = {
    val cs = source.cis
    val n: Z = if (body.end <= cs.size) body.end else cs.size
    val toks = Buffer.create[GumboToken]()
    val trivia = Buffer.create[Trivia]()
    var errors: Z = 0
    var i = body.offset

    def error(span: Span, msg: String): Unit = {
      reporter.error(Some(source.pos(span)), kind, msg)
      errors = errors + 1
    }

    def token(k: GumboTokenKind.Type, b: Z, e: Z): Unit = {
      val text = conversions.String.fromCis(ops.ISZOps(cs).slice(b, e))
      val key: String = if (k == GumboTokenKind.Ident && dialect == GumboDialect.Aadl) lowerAscii(text) else text
      toks.append(GumboToken(kind = k, span = Span(b, e - b), text = text, key = key))
    }

    while (i < n) {
      val c = cs(i)
      val b = i
      if (isSpace(c)) {
        while (i < n && isSpace(cs(i))) {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.Whitespace, Span(b, i - b)))
      } else if (dialect == GumboDialect.Aadl && c == '-' && i + 1 < n && cs(i + 1) == '-') {
        while (i < n && cs(i) != '\n' && cs(i) != '\r') {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.LineComment, Span(b, i - b)))
      } else if (dialect == GumboDialect.Sysml && c == '/' && i + 2 < n && cs(i + 1) == '/' && cs(i + 2) == '*') {
        // `//* … */`
        i = i + 3
        var closed = F
        while (i < n && !closed) {
          if (cs(i) == '*' && i + 1 < n && cs(i + 1) == '/') {
            i = i + 2
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(b, 3), "Unterminated comment '//*' (it swallows the end of the annex)")
        }
        trivia.append(Trivia(TriviaKind.BlockComment, Span(b, i - b)))
      } else if (dialect == GumboDialect.Sysml && c == '/' && i + 1 < n && cs(i + 1) == '/') {
        // `RULE_SL_NOTE: '//' ~'*' (~('\n' | '\r') ~('\n' | '\r')*)? ('\r'? '\n')?`: the character after `//` is taken
        // whatever it is, so `//` right before a line feed takes the next line too (`//` before `\r\n` does not)
        i = if (i + 2 < n) i + 3 else i + 2
        while (i < n && cs(i) != '\n' && cs(i) != '\r') {
          i = i + 1
        }
        if (i + 1 < n && cs(i) == '\r' && cs(i + 1) == '\n') {
          i = i + 2
        } else if (i < n && cs(i) == '\n') {
          i = i + 1
        }
        trivia.append(Trivia(TriviaKind.LineComment, Span(b, i - b)))
      } else if (dialect == GumboDialect.Sysml && c == '/' && i + 1 < n && cs(i + 1) == '*') {
        // a plain block comment is a syntax error inside a SysML GUMBO annex
        i = i + 2
        var closed = F
        while (i < n && !closed) {
          if (cs(i) == '*' && i + 1 < n && cs(i + 1) == '/') {
            i = i + 2
            closed = T
          } else {
            i = i + 1
          }
        }
        trivia.append(Trivia(TriviaKind.BlockComment, Span(b, i - b)))
        error(Span(b, i - b), "A '/* … */' comment is not allowed inside a GUMBO annex (use '//' or '//* … */')")
      } else if (c == '"') {
        i = i + 1
        var closed = F
        while (i < n && !closed) {
          if (cs(i) == '\\' && i + 1 < n) {
            i = i + 2
          } else if (cs(i) == '"') {
            i = i + 1
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(b, 1), "Unterminated string literal")
        }
        token(GumboTokenKind.Str, b, i)
      } else if (dialect == GumboDialect.Sysml && c == '\'') {
        i = i + 1
        var closed = F
        // (`RULE_UNRESTRICTED_NAME` may span lines)
        while (i < n && !closed) {
          if (cs(i) == '\\' && i + 1 < n) {
            i = i + 2
          } else if (cs(i) == '\'') {
            i = i + 1
            closed = T
          } else {
            i = i + 1
          }
        }
        if (!closed) {
          error(Span(b, 1), "Unterminated name '…'")
        }
        token(GumboTokenKind.Quoted, b, i)
      } else if (dialect == GumboDialect.Sysml && isSysmlIdStart(c)) {
        // `RULE_ID: ('a'..'z' | 'A'..'Z' | '_') ('a'..'z' | 'A'..'Z' | '_' | '0'..'9')*` (`__s` is one name)
        while (i < n && (isSysmlIdStart(cs(i)) || isDigit(cs(i)))) {
          i = i + 1
        }
        token(GumboTokenKind.Ident, b, i)
      } else if (dialect == GumboDialect.Aadl && (isLetter(c) && c != '_' || (c == '_' && i + 1 < n && (isLetter(cs(i + 1)) || isDigit(cs(i + 1))) && cs(i + 1) != '_'))) {
        while (i < n && (isLetter(cs(i)) || isDigit(cs(i)))) {
          i = i + 1
        }
        token(GumboTokenKind.Ident, b, i)
      } else if (isDigit(c)) {
        while (i < n && (isDigit(cs(i)) || isLetter(cs(i)) || cs(i) == '_' ||
          (cs(i) == '.' && i + 1 < n && isDigit(cs(i + 1))))) {
          i = i + 1
        }
        token(GumboTokenKind.Number, b, i)
      } else if (c == ':' && i + 1 < n && (cs(i + 1) == '=' || cs(i + 1) == ':' || cs(i + 1) == '>')) {
        i = i + 2
        token(GumboTokenKind.Punct, b, i)
      } else if (dialect == GumboDialect.Aadl && c == '\'' ) {
        // (a character literal in a Slang expression: kept as one token)
        i = i + 1
        while (i < n && cs(i) != '\'' && cs(i) != '\n') {
          i = i + 1
        }
        if (i < n && cs(i) == '\'') {
          i = i + 1
        }
        token(GumboTokenKind.Str, b, i)
      } else if (isPunctChar(c)) {
        i = i + 1
        token(GumboTokenKind.Punct, b, i)
      } else {
        i = i + 1
        trivia.append(Trivia(TriviaKind.Unknown, Span(b, 1)))
        error(Span(b, 1), st"Unexpected character '${conversions.String.fromCis(ISZ(c))}'".render)
      }
    }
    toks.append(GumboToken(kind = GumboTokenKind.Eof, span = Span(n, 0), text = "", key = ""))
    return GumboTokens(tokens = toks.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}
