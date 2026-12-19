// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.c.{CIndex, CSymbol, CSymbolKind, CTokenKind}
import org.sireum.hamr.codegen.microkit.plugins.reporting.CContainers.{CField, CFile, CItem, CMethod}
import org.sireum.message.{FlatPos, Position}

/** The robust C index (`CIndex`) projected onto the reporter's `CContainers.CFile` (`RobustParsers-phase4-plan.md`, step 9;
  * the compatibility matrix rows C1–C4). Every function definition and every variable at file scope, in source order
  * (the old scanner records only `bool` and `void` functions after the first `#define`, and `volatile` variables, the
  * variable after each, and `bool` variables: C4, the projection gives more). Positions are the old scanner's extents
  * computed from the index (DC1):
  *  - a function: from its `bool` or `void` (another return type: its first type word) through its body; the end line
  *    and column are the closing `}`'s, and the length stops before it;
  *  - a `volatile` variable: from `volatile` to its `;` (the end the `;`'s, the length before it); a `bool` variable
  *    likewise from `bool`;
  *  - another variable (the queue variable after a `volatile` one): from its first type word through its name (the end
  *    just after the name). */
object CLegacyProjection {

  @pure def project(idx: CIndex, uriOpt: Option[String]): CFile = {
    val p = Projector(idx, uriOpt)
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

  @datatype class Projector(val idx: CIndex, val uriOpt: Option[String]) {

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

    /** where the old scanner starts `s`: the first token in its declaration before the name that is `word`, else the
      * first one that is no storage class, function specifier, `const`, or attribute (`__attribute__((…))` skipped) */
    @pure def legacyBegin(s: CSymbol, word: String): Z = {
      val ts = idx.tokens.tokens
      val until = s.nameSpan.offset
      var k = tokenAt(s.span.offset)
      while (k < ts.size && ts(k).span.offset < until) {
        if (ts(k).kind == CTokenKind.Ident && ts(k).text == word) {
          return ts(k).span.offset
        }
        k = k + 1
      }
      k = tokenAt(s.span.offset)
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
      val ret: String = if (isWord(s.typeText, "bool")) "bool" else if (isWord(s.typeText, "void")) "void" else s.typeText
      val body = s.bodySpanOpt.get
      return CMethod(identifier = s.name, returnType = ret, pos = toClose(legacyBegin(s, ret), body.end - 1))
    }

    @pure def field(s: CSymbol): CItem = {
      val isVolatile = ops.ISZOps(s.qualifiers).contains("volatile")
      val isBool = isWord(s.typeText, "bool") || isWord(s.typeText, "volatile bool")
      // (the declaration's `;`: its last character)
      val semi = s.span.end - 1
      val endsAtSemi = semi >= 0 && semi < idx.source.size && idx.source.cis(semi) == ';'
      if ((isVolatile || isBool) && endsAtSemi) {
        return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile,
          pos = toClose(legacyBegin(s, if (isVolatile) "volatile" else "bool"), semi))
      }
      // just after the name: the end is the next character's line and column
      return CField(identifier = s.name, typ = s.typeText, isVolatile = isVolatile,
        pos = toClose(legacyBegin(s, "\u0000"), s.nameSpan.end))
    }
  }
}
