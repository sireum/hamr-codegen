// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.c.{CDirectiveKind, CIndex, CSymbol, CSymbolKind, CTokenKind}
import org.sireum.hamr.codegen.microkit.plugins.reporting.CContainers.{CField, CFile, CItem, CMethod}
import org.sireum.message.{FlatPos, Position}

/** The robust C index (`CIndex`) projected onto the reporter's `CContainers.CFile` (`RobustParsers-phase4-plan.md`, step 9;
  * the compatibility matrix rows C1–C4). Every function definition and every variable at file scope, in source order
  * (the old scanner records only `bool` and `void` functions after the first `#define`, and `volatile` variables, the
  * variable after each, and `bool` variables: C4, the projection gives more). Positions are the old scanner's extents
  * computed from the index (DC1). The old scanner reads variables up to the first `#define` (`defineAt`) and functions
  * and `bool` variables after it:
  *  - a function: from the first `bool` or `void` of its declaration before its name that the old scanner would match
  *    (after whitespace or at the start of the file, and before whitespace or a comment: not `ATTR(void)`), whatever
  *    qualifiers come before it (otherwise: its first type word), through its body; the end line and column are the closing `}`'s,
  *    and the length stops before it;
  *  - before the first `#define`, a `volatile` variable: from `volatile` (matched the same way) to its `;` (the end the `;`'s, the length
  *    before it); after it, a `bool` variable likewise from `bool`, and a `volatile` one from `volatile`;
  *  - another variable (before the first `#define`, the queue variable after a `volatile` one, whatever its type): from
  *    its first type word through its name (the end just after the name). */
object CLegacyProjection {

  /** the projection of `idx`. The declarators of one declaration share its prefix: the words before each name are
    * scanned once for the whole declaration, so a declaration of many variables is projected in linear time, however
    * long its prefix */
  @pure def project(idx: CIndex, uriOpt: Option[String]): CFile = {
    val p = Projector(idx, uriOpt, defineAt(idx))
    val ts = idx.tokens.tokens
    val items = Buffer.create[CItem]()
    var declStart: Z = -1
    var scan: Z = 0
    var firstVolatile: Z = -1
    var firstBool: Z = -1
    var fallback: Z = 0
    for (s <- idx.items) {
      if (s.kind == CSymbolKind.Function && s.isDefinition && s.bodySpanOpt.nonEmpty) {
        items.append(p.method(s))
      } else if (s.kind == CSymbolKind.Global) {
        if (s.span.offset != declStart) {
          declStart = s.span.offset
          scan = p.tokenAt(declStart)
          firstVolatile = -1
          firstBool = -1
          fallback = p.legacyBegin(s, "")
        }
        // (the words before this declarator's name not yet seen)
        while (scan < ts.size && ts(scan).span.offset < s.nameSpan.offset) {
          if (p.legacyWord(scan, "volatile") && firstVolatile < 0) {
            firstVolatile = scan
          } else if (p.legacyWord(scan, "bool") && firstBool < 0) {
            firstBool = scan
          }
          scan = scan + 1
        }
        items.append(p.field(s, firstVolatile, firstBool, fallback))
      }
    }
    return CFile(items = items.toIS)
  }

  /** where the old scanner stops reading variables: the first `#define` as it recognizes one (`#define` with no space
    * after `#`, at the start of the file or after whitespace, and followed by whitespace or a comment); the file's
    * size when there is none */
  @pure def defineAt(idx: CIndex): Z = {
    val cs = idx.source.cis
    for (d <- idx.directives.directives if d.kind == CDirectiveKind.Define) {
      val o = d.span.offset
      if (o + 7 < cs.size && (o == 0 || cs(o - 1) == ' ' || cs(o - 1) == '\t' || cs(o - 1) == '\n' || cs(o - 1) == '\r' ||
        cs(o - 1) == '\f') && cs(o) == '#' && cs(o + 1) == 'd' && cs(o + 2) == 'e' && cs(o + 3) == 'f' && cs(o + 4) == 'i' &&
        cs(o + 5) == 'n' && cs(o + 6) == 'e' && (cs(o + 7) == ' ' || cs(o + 7) == '\t' || cs(o + 7) == '\n' ||
        cs(o + 7) == '\r' || cs(o + 7) == '\f' || cs(o + 7) == '/')) {
        return o
      }
    }
    return cs.size
  }

  @datatype class Projector(val idx: CIndex, val uriOpt: Option[String], val defineAt: Z) {

    @strictpure def storageOrQualifier(t: String): B =
      t == "static" || t == "extern" || t == "inline" || t == "__inline" || t == "__inline__" || t == "_Noreturn" ||
        t == "register" || t == "_Thread_local" || t == "__thread" || t == "const" || t == "__extension__"

    /** the index of the first token at or after `offset` */
    @pure def tokenAt(offset: Z): Z = {
      val ts = idx.tokens.tokens
      var lo: Z = 0
      var hi: Z = ts.size
      while (lo < hi) {
        val mid = (lo + hi) / 2
        if (ts(mid).span.offset < offset) {
          lo = mid + 1
        } else {
          hi = mid
        }
      }
      return lo
    }

    @strictpure def isSpace(c: C): B = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\u000B'

    /** token `k` is `word` as the old scanner matches it: after whitespace or at the start of the file, and before
      * whitespace or a comment */
    @pure def legacyWord(k: Z, word: String): B = {
      val t = idx.tokens.tokens(k)
      if (t.kind != CTokenKind.Ident || t.text != word) {
        return F
      }
      val cs = idx.source.cis
      val b = t.span.offset
      val e = t.span.end
      return (b == 0 || isSpace(cs(b - 1))) && e < cs.size &&
        (isSpace(cs(e)) || (cs(e) == '/' && e + 1 < cs.size && (cs(e + 1) == '/' || cs(e + 1) == '*')))
    }

    /** the first token in the declaration of `s` before its name that is one of `words` as the old scanner matches it
      * (`legacyWord`), -1 if none */
    @pure def wordBefore(s: CSymbol, words: ISZ[String]): Z = {
      val ts = idx.tokens.tokens
      val until = s.nameSpan.offset
      var k = tokenAt(s.span.offset)
      while (k < ts.size && ts(k).span.offset < until) {
        for (w <- words) {
          if (legacyWord(k, w)) {
            return k
          }
        }
        k = k + 1
      }
      return -1
    }

    /** where the old scanner starts `s`: the first token in its declaration before the name that is `word` (when `word`
      * is not empty), else the first one that is no storage class, function specifier, `const`, or attribute
      * (`__attribute__((…))` skipped). Without `word` it looks at the declaration's first words only, so a declaration
      * of many variables is projected in linear time */
    @pure def legacyBegin(s: CSymbol, word: String): Z = {
      val ts = idx.tokens.tokens
      val until = s.nameSpan.offset
      if (word != "") {
        val w = wordBefore(s, ISZ(word))
        if (w >= 0) {
          return ts(w).span.offset
        }
      }
      var k = tokenAt(s.span.offset)
      var d: Z = 0
      while (k < ts.size && ts(k).span.offset < until) {
        val t = ts(k)
        if (t.kind == CTokenKind.Punct && t.text == "(") {
          d = d + 1
        } else if (t.kind == CTokenKind.Punct && t.text == ")") {
          d = d - 1
        } else if (d == 0 && !(t.kind == CTokenKind.Ident && (storageOrQualifier(t.text) || t.text == "__attribute__" ||
          t.text == "__attribute"))) {
          return t.span.offset
        }
        k = k + 1
      }
      return s.span.offset
    }

    /** from `begin` to the delimiter at `close` (`}` or `;`): the end line and column are the delimiter's, and the length
      * stops before it */
    @pure def toClose(begin: Z, close: Z): Position = {
      return FlatPos(uriOpt = uriOpt,
        beginLine32 = conversions.Z.toU32(idx.source.lineOf(begin)), beginColumn32 = conversions.Z.toU32(idx.source.columnOf(begin)),
        endLine32 = conversions.Z.toU32(idx.source.lineOf(close)), endColumn32 = conversions.Z.toU32(idx.source.columnOf(close)),
        offset32 = conversions.Z.toU32(begin), length32 = conversions.Z.toU32(close - begin))
    }

    @pure def isWord(text: String, w: String): B = {
      return text == w || ops.StringOps(text).startsWith(st"$w ".render)
    }

    @pure def method(s: CSymbol): CItem = {
      val body = s.bodySpanOpt.get
      val w = wordBefore(s, ISZ("bool", "void"))
      if (w >= 0) {
        val t = idx.tokens.tokens(w)
        return CMethod(identifier = s.name, returnType = t.text, pos = toClose(t.span.offset, body.end - 1))
      }
      return CMethod(identifier = s.name, returnType = s.typeText, pos = toClose(legacyBegin(s, ""), body.end - 1))
    }

    /** variable `s` with the first `volatile` and `bool` before its name (`legacyWord`; -1 if none) and the
      * declaration's first type word (`legacyBegin` without a word) */
    @pure def field(s: CSymbol, firstVolatile: Z, firstBool: Z, fallback: Z): CItem = {
      val isVolatile = ops.ISZOps(s.qualifiers).contains("volatile")
      val isBool = isWord(s.typeText, "bool") || isWord(s.typeText, "volatile bool")
      // (the declaration's `;`: its last character)
      val semi = s.span.end - 1
      val endsAtSemi = semi >= 0 && semi < idx.source.size && idx.source.cis(semi) == ';'
      val globalsPhase: B = s.span.offset < defineAt
      if (endsAtSemi && ((globalsPhase && isVolatile) || (!globalsPhase && (isBool || isVolatile)))) {
        val w: Z = if (!globalsPhase && isBool) firstBool else firstVolatile
        return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile,
          pos = toClose(if (w >= 0) idx.tokens.tokens(w).span.offset else fallback, semi))
      }
      // just after the name: the end is the next character's line and column
      return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile, pos = toClose(fallback, s.nameSpan.end))
    }
  }
}
