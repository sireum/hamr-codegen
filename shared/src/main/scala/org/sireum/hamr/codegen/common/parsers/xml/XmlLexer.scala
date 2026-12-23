// #Sireum
package org.sireum.hamr.codegen.common.parsers.xml

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{SourceText, Span, Trivia, TriviaKind}

@enum object XmlTokenKind {
  /** `<?xml … ?>` */
  "XmlDecl"
  /** a processing instruction `<?target … ?>` other than the declaration */
  "PI"
  /** `<!-- … -->` */
  "Comment"
  /** `<![CDATA[ … ]]>` */
  "CData"
  /** `<!DOCTYPE … >`, its internal subset `[ … ]` included (kept opaque) */
  "Doctype"
  /** `<` opening a start tag */
  "TagOpen"
  /** `</` opening an end tag */
  "EndTagOpen"
  /** `>` closing a tag */
  "TagClose"
  /** `/>` closing an empty-element tag */
  "EmptyTagClose"
  /** a name in a tag (an element's or an attribute's, a prefix and `:` included) */
  "Name"
  /** `=` in a tag */
  "Eq"
  /** a quoted attribute value, its quotes included */
  "Value"
  /** an attribute value without quotes (reported, recovered) */
  "UnquotedValue"
  /** character data between markup (whitespace included) */
  "Text"
  /** `&name;` */
  "EntityRef"
  /** `&#n;` or `&#xh;` */
  "CharRef"
  /** a character no token can start with where it stands (a bare `<` or `&` in content, a stray character in a tag),
    * reported; in content its text is character data */
  "Bad"
  /** the end of the input (empty) */
  "Eof"
}

@datatype class XmlToken(val kind: XmlTokenKind.Type, val span: Span)

/** The tokens and trivia of one XML source: lossless (every code point is in exactly one token or trivia; the trivia
  * are a byte-order mark and the whitespace inside tags) */
@datatype class XmlTokens(val source: SourceText,
                          val tokens: ISZ[XmlToken],
                          val trivia: ISZ[Trivia],
                          val errorCount: Z)

/** The XML lexer (§7.4, XML 1.0 fifth edition): two modes, content and tag. In content: comments, CDATA sections,
  * DOCTYPE (with its internal subset and quoted strings, to its `>`), processing instructions (the XML declaration
  * when the target is exactly `xml`), start and end tag openers, character and entity references, and character data
  * up to the next `<` or `&`. In a tag: names (XML's NameStartChar and NameChar ranges), `=`, quoted values (in either quote, any characters but the quote, newlines included), `>` and `/>`;
  * whitespace there is trivia. Reported and recovered: an unterminated comment, CDATA, DOCTYPE, PI, or quoted value
  * (each runs to the end of the input); `--` inside a comment, `]]>` in character data, `<` in a value, a literal
  * character XML does not allow (NUL, most C0 controls, U+FFFE, U+FFFF); a bare `<` or
  * `&` in content (kept as `Bad`, character data); a value without quotes (`UnquotedValue`, to the next whitespace,
  * `>`, `/>`, or `<`); a stray character in a tag (`Bad`); a `<` in a tag ends the tag unclosed (content resumes
  * there, the parser reports the missing `>`). Schema-agnostic: no DTD or entity processing. Never halts; linear. */
object XmlLexer {

  val kind: String = "XmlLexer"

  val commentOpen: ISZ[C] = conversions.String.toCis("<!--")
  val commentClose: ISZ[C] = conversions.String.toCis("-->")
  val doubleDash: ISZ[C] = conversions.String.toCis("--")
  val cdataOpen: ISZ[C] = conversions.String.toCis("<![CDATA[")
  val cdataClose: ISZ[C] = conversions.String.toCis("]]>")
  val doctypeOpen: ISZ[C] = conversions.String.toCis("<!DOCTYPE")
  val piOpen: ISZ[C] = conversions.String.toCis("<?")
  val piClose: ISZ[C] = conversions.String.toCis("?>")
  val endTagOpen: ISZ[C] = conversions.String.toCis("</")

  @strictpure def isSpace(c: C): B = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  /** a name's first character (XML 1.0 fifth edition's NameStartChar) */
  @strictpure def isNameStart(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_' || c == ':' ||
    (c > '\u007F' && isNameStartCode(c.toZ))

  @strictpure def isNameStartCode(v: Z): B = (0xC0 <= v && v <= 0xD6) || (0xD8 <= v && v <= 0xF6) ||
    (0xF8 <= v && v <= 0x2FF) || (0x370 <= v && v <= 0x37D) || (0x37F <= v && v <= 0x1FFF) ||
    (0x200C <= v && v <= 0x200D) || (0x2070 <= v && v <= 0x218F) || (0x2C00 <= v && v <= 0x2FEF) ||
    (0x3001 <= v && v <= 0xD7FF) || (0xF900 <= v && v <= 0xFDCF) || (0xFDF0 <= v && v <= 0xFFFD) ||
    (0x10000 <= v && v <= 0xEFFFF)

  /** a name's later character (NameChar) */
  @strictpure def isNameChar(c: C): B = isNameStart(c) || ('0' <= c && c <= '9') || c == '-' || c == '.' ||
    (c > '\u007F' && (c.toZ == 0xB7 || (0x300 <= c.toZ && c.toZ <= 0x36F) || (0x203F <= c.toZ && c.toZ <= 0x2040)))

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  @strictpure def isHexDigit(c: C): B = isDigit(c) || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

  /** the offset of `s` in `source` at or after `from`, or -1 */
  @pure def find(source: SourceText, s: ISZ[C], from: Z): Z = {
    var j = from
    val last = source.size - s.size
    while (j <= last) {
      if (source.cis(j) == s(0) && source.startsWith(j, s)) {
        return j
      }
      j = j + 1
    }
    return -1
  }

  def lex(source: SourceText, reporter: Reporter): XmlTokens = {
    val cs = source.cis
    val n = cs.size
    val toks = Buffer.create[XmlToken]()
    val trivia = Buffer.create[Trivia]()
    var errors: Z = 0
    var i: Z = 0
    var inTag = F
    var afterEq = F

    def error(at: Z, len: Z, msg: String): Unit = {
      errors = errors + 1
      reporter.error(Some(source.pos(Span(at, len))), kind, msg)
    }

    def tok(k: XmlTokenKind.Type, e: Z): Unit = {
      toks.append(XmlToken(k, Span(i, e - i)))
      i = e
    }

    /** a construct from `i` that ends after `close` (searched from `from`), or at the end of the input, reported */
    def until(k: XmlTokenKind.Type, close: ISZ[C], from: Z, what: String): Unit = {
      val e = find(source, close, from)
      if (e < 0) {
        error(i, n - i, s"Unterminated $what")
        tok(k, n)
      } else {
        tok(k, e + close.size)
      }
    }

    if (n > 0 && cs(0) == '﻿') {
      trivia.append(Trivia(TriviaKind.Bom, Span(0, 1)))
      i = 1
    }
    while (i < n) {
      val c = cs(i)
      if (inTag) {
        if (isSpace(c)) {
          var e = i + 1
          while (e < n && isSpace(cs(e))) {
            e = e + 1
          }
          trivia.append(Trivia(TriviaKind.Whitespace, Span(i, e - i)))
          i = e
        } else if (c == '>') {
          tok(XmlTokenKind.TagClose, i + 1)
          inTag = F
          afterEq = F
        } else if (c == '/' && i + 1 < n && cs(i + 1) == '>') {
          tok(XmlTokenKind.EmptyTagClose, i + 2)
          inTag = F
          afterEq = F
        } else if (c == '"' || c == '\'') {
          var e = i + 1
          var lt: Z = -1
          while (e < n && cs(e) != c) {
            if (cs(e) == '<' && lt < 0) {
              lt = e
            }
            e = e + 1
          }
          if (lt >= 0) {
            error(lt, 1, "'<' in an attribute value")
          }
          if (e >= n) {
            error(i, n - i, "Unterminated attribute value")
            tok(XmlTokenKind.Value, n)
          } else {
            tok(XmlTokenKind.Value, e + 1)
          }
          afterEq = F
        } else if (c == '=') {
          tok(XmlTokenKind.Eq, i + 1)
          afterEq = T
        } else if (c == '<') {
          // (the tag ends without its `>`: content resumes here, and the parser reports it)
          inTag = F
          afterEq = F
        } else if (afterEq) {
          var e = i + 1
          while (e < n && !isSpace(cs(e)) && cs(e) != '>' && cs(e) != '<' && !(cs(e) == '/' && e + 1 < n && cs(e + 1) == '>')) {
            e = e + 1
          }
          error(i, e - i, "An attribute value without quotes")
          tok(XmlTokenKind.UnquotedValue, e)
          afterEq = F
        } else if (isNameStart(c)) {
          var e = i + 1
          while (e < n && isNameChar(cs(e))) {
            e = e + 1
          }
          tok(XmlTokenKind.Name, e)
        } else {
          error(i, 1, s"Unexpected character '${c}' in a tag")
          tok(XmlTokenKind.Bad, i + 1)
        }
      } else if (c == '<') {
        if (source.startsWith(i, commentOpen)) {
          val e = find(source, commentClose, i + 4)
          if (e < 0) {
            error(i, n - i, "Unterminated comment")
            tok(XmlTokenKind.Comment, n)
          } else {
            val dd = find(source, doubleDash, i + 4)
            if (dd >= 0 && dd < e) {
              error(dd, 2, "'--' inside a comment")
            }
            tok(XmlTokenKind.Comment, e + 3)
          }
        } else if (source.startsWith(i, cdataOpen)) {
          until(XmlTokenKind.CData, cdataClose, i + 9, "CDATA section")
        } else if (source.startsWith(i, doctypeOpen)) {
          // (to its `>` outside the internal subset `[ … ]` and quoted strings; a comment or PI in the subset is
          // skipped by its own delimiters, so a bracket or quote in it does not count)
          var e = i + 9
          var depth: Z = 0
          var q: C = ' '
          var done = F
          while (!done && e < n) {
            val d = cs(e)
            if (q == ' ' && depth > 0 && d == '<' && (source.startsWith(e, commentOpen) || source.startsWith(e, piOpen))) {
              val isComment = source.startsWith(e, commentOpen)
              val close = find(source, if (isComment) commentClose else piClose, e + (if (isComment) 4 else 2))
              // (`e` ends on the closer's last character, which the step below passes)
              e = if (close < 0) n - 1 else close + (if (isComment) 2 else 1)
            } else if (q != ' ') {
              if (d == q) {
                q = ' '
              }
            } else if (d == '"' || d == '\'') {
              q = d
            } else if (d == '[') {
              depth = depth + 1
            } else if (d == ']') {
              depth = depth - 1
            } else if (d == '>' && depth <= 0) {
              done = T
            }
            e = e + 1
          }
          if (!done) {
            error(i, n - i, "Unterminated DOCTYPE")
          }
          tok(XmlTokenKind.Doctype, e)
        } else if (source.startsWith(i, piOpen)) {
          var t = i + 2
          while (t < n && isNameChar(cs(t))) {
            t = t + 1
          }
          val isDecl = t == i + 5 && cs(i + 2) == 'x' && cs(i + 3) == 'm' && cs(i + 4) == 'l' &&
            (t >= n || isSpace(cs(t)) || cs(t) == '?')
          until(if (isDecl) XmlTokenKind.XmlDecl else XmlTokenKind.PI, piClose, i + 2, "processing instruction")
        } else if (source.startsWith(i, endTagOpen)) {
          tok(XmlTokenKind.EndTagOpen, i + 2)
          inTag = T
        } else if (i + 1 < n && isNameStart(cs(i + 1))) {
          tok(XmlTokenKind.TagOpen, i + 1)
          inTag = T
        } else {
          error(i, 1, "A bare '<' in text (write '&lt;')")
          tok(XmlTokenKind.Bad, i + 1)
        }
      } else if (c == '&') {
        var ok = F
        var e = i + 1
        if (e < n && cs(e) == '#') {
          e = e + 1
          val hex = e < n && cs(e) == 'x'
          if (hex) {
            e = e + 1
          }
          val d0 = e
          while (e < n && (if (hex) isHexDigit(cs(e)) else isDigit(cs(e)))) {
            e = e + 1
          }
          ok = e > d0 && e < n && cs(e) == ';'
          if (ok) {
            tok(XmlTokenKind.CharRef, e + 1)
          }
        } else if (e < n && isNameStart(cs(e))) {
          e = e + 1
          while (e < n && isNameChar(cs(e))) {
            e = e + 1
          }
          ok = e < n && cs(e) == ';'
          if (ok) {
            tok(XmlTokenKind.EntityRef, e + 1)
          }
        }
        if (!ok) {
          error(i, 1, "A bare '&' in text (write '&amp;')")
          tok(XmlTokenKind.Bad, i + 1)
        }
      } else {
        var e = i + 1
        var reported = F
        while (e < n && cs(e) != '<' && cs(e) != '&') {
          if (!reported && cs(e) == '>' && e >= i + 2 && cs(e - 1) == ']' && cs(e - 2) == ']') {
            error(e - 2, 3, "']]>' in character data")
            reported = T
          }
          e = e + 1
        }
        tok(XmlTokenKind.Text, e)
      }
    }
    // (literal characters XML does not allow, such as NUL, anywhere: each run reported once)
    var k: Z = 0
    while (k < n) {
      if (!XmlSyntax.isXmlChar(cs(k).toZ)) {
        val b = k
        while (k < n && !XmlSyntax.isXmlChar(cs(k).toZ)) {
          k = k + 1
        }
        error(b, k - b, s"A character XML does not allow (code point ${cs(b).toZ})")
      } else {
        k = k + 1
      }
    }
    toks.append(XmlToken(XmlTokenKind.Eof, Span(n, 0)))
    return XmlTokens(source = source, tokens = toks.toIS, trivia = trivia.toIS, errorCount = errors)
  }
}
