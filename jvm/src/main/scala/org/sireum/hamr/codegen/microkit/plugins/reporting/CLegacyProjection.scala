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
  *  - a function: from the first `bool` or `void` of its declaration before its name, whatever qualifiers come before
  *    it (another return type: its first type word), through its body; the end line and column are the closing `}`'s,
  *    and the length stops before it;
  *  - before the first `#define`, a `volatile` variable: from `volatile` to its `;` (the end the `;`'s, the length
  *    before it); after it, a `bool` variable likewise from `bool`, and a `volatile` one from `volatile`;
  *  - another variable (before the first `#define`, the queue variable after a `volatile` one, whatever its type): from
  *    its first type word through its name (the end just after the name). */
object CLegacyProjection {

  @pure def project(idx: CIndex, uriOpt: Option[String]): CFile = {
    val p = Projector(idx, uriOpt, defineAt(idx))
    val items = Buffer.create[CItem]()
    for (s <- idx.items) {
      if (s.kind == CSymbolKind.Function && s.isDefinition && s.bodySpanOpt.nonEmpty) {
        items.append(p.method(s))
      } else if (s.kind == CSymbolKind.Global) {
        items.append(p.field(s))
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

    /** the first token in the declaration of `s` before its name that is one of `words`, -1 if none */
    @pure def wordBefore(s: CSymbol, words: ISZ[String]): Z = {
      val ts = idx.tokens.tokens
      val until = s.nameSpan.offset
      var k = tokenAt(s.span.offset)
      while (k < ts.size && ts(k).span.offset < until) {
        if (ts(k).kind == CTokenKind.Ident && ops.ISZOps(words).contains(ts(k).text)) {
          return k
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

    @pure def field(s: CSymbol): CItem = {
      val isVolatile = ops.ISZOps(s.qualifiers).contains("volatile")
      val isBool = isWord(s.typeText, "bool") || isWord(s.typeText, "volatile bool")
      // (the declaration's `;`: its last character)
      val semi = s.span.end - 1
      val endsAtSemi = semi >= 0 && semi < idx.source.size && idx.source.cis(semi) == ';'
      val globalsPhase: B = s.span.offset < defineAt
      if (endsAtSemi && ((globalsPhase && isVolatile) || (!globalsPhase && (isBool || isVolatile)))) {
        return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile,
          pos = toClose(legacyBegin(s, if (!globalsPhase && isBool) "bool" else "volatile"), semi))
      }
      // just after the name: the end is the next character's line and column
      return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile,
        pos = toClose(legacyBegin(s, ""), s.nameSpan.end))
    }
  }
}
