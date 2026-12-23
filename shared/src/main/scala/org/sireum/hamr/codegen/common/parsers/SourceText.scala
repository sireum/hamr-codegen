// #Sireum
package org.sireum.hamr.codegen.common.parsers

import org.sireum._
import org.sireum.message.{FlatPos, Position}

/** A half-open source range: `length` code points starting at the 0-based code-point `offset`.
  * Spans index the decoded text exactly as the existing reporting parsers do
  * (`conversions.String.toCis`), not UTF-8 bytes (RobustParsers-requirements.md §4). */
@datatype class Span(val offset: Z, val length: Z) {

  @strictpure def end: Z = offset + length

  @strictpure def contains(o: Z): B = offset <= o && o < offset + length

  /** The span from this span's start to `other`'s end (`other` must not start before this one). */
  @strictpure def to(other: Span): Span = Span(offset, other.offset + other.length - offset)
}

/** Decoded source text plus a line-start table, built on the first need (a position for a message), for
  * O(log n) span-to-position conversion. `lineStarts(i)` is the offset of the first character of line i+1;
  * lines end at `\n` (a preceding `\r` stays part of the line, as in the existing reporting parsers). */
@datatype class SourceText(val uriOpt: Option[String],
                           val cis: ISZ[C]) {

  @strictpure def size: Z = cis.size

  @memoize def lineStarts: ISZ[Z] = {
    val starts = Buffer.createWithCapacity[Z](cis.size / 32 + 1, 0)
    starts.append(0)
    var i: Z = 0
    while (i < cis.size) {
      if (cis(i) == '\n') {
        starts.append(i + 1)
      }
      i = i + 1
    }
    return starts.toIS
  }

  /** 1-based line containing `offset` (an offset at or past the end maps to the last line). */
  @pure def lineOf(offset: Z): Z = {
    var lo: Z = 0
    var hi: Z = lineStarts.size - 1
    while (lo < hi) {
      val mid = (lo + hi + 1) / 2
      if (lineStarts(mid) <= offset) {
        lo = mid
      } else {
        hi = mid - 1
      }
    }
    return lo + 1
  }

  /** offset of the first character of the line containing `offset` */
  @pure def lineStartOf(offset: Z): Z = {
    return lineStarts(lineOf(offset) - 1)
  }

  /** whether only spaces and tabs precede `offset` on its line (a byte-order mark at the start of the input is not
    * part of the first line) */
  @pure def onlyIndentBefore(offset: Z): B = {
    var k = offset - 1
    while (k >= 0 && cis(k) != '\n') {
      if (!(cis(k) == ' ' || cis(k) == '\t' || (k == 0 && cis(k) == '\ufeff'))) {
        return F
      }
      k = k - 1
    }
    return T
  }

  /** whether only spaces and tabs (and a carriage return) follow `offset` on its line */
  @pure def onlyIndentAfter(offset: Z): B = {
    var k = offset
    while (k < cis.size && cis(k) != '\n') {
      if (!(cis(k) == ' ' || cis(k) == '\t' || cis(k) == '\r')) {
        return F
      }
      k = k + 1
    }
    return T
  }

  /** 1-based column of `offset` on its line. */
  @pure def columnOf(offset: Z): Z = {
    return offset - lineStarts(lineOf(offset) - 1) + 1
  }

  /** The position of `span`: 1-based lines and columns, the end column inclusive (that of the
    * span's last character; for an empty span, its start). */
  @pure def pos(span: Span): Position = {
    val last: Z = if (span.length > 0) span.offset + span.length - 1 else span.offset
    val beginLine = lineOf(span.offset)
    val endLine = lineOf(last)
    return FlatPos(
      uriOpt = uriOpt,
      beginLine32 = conversions.Z.toU32(beginLine),
      beginColumn32 = conversions.Z.toU32(span.offset - lineStarts(beginLine - 1) + 1),
      endLine32 = conversions.Z.toU32(endLine),
      endColumn32 = conversions.Z.toU32(last - lineStarts(endLine - 1) + 1),
      offset32 = conversions.Z.toU32(span.offset),
      length32 = conversions.Z.toU32(span.length))
  }

  /** The text of `span`, clipped to the source. */
  @pure def text(span: Span): String = {
    val b: Z = if (span.offset < 0) 0 else if (span.offset > cis.size) cis.size else span.offset
    val e0: Z = span.offset + span.length
    val e: Z = if (e0 < b) b else if (e0 > cis.size) cis.size else e0
    return ops.StringOps.Ext.nativeSubstring(cis, b, e)
  }

  /** Whether the text at `offset` starts with `s` (given as code points). */
  @pure def startsWith(offset: Z, s: ISZ[C]): B = {
    if (offset < 0 || offset + s.size > cis.size) {
      return F
    }
    var i: Z = 0
    while (i < s.size) {
      if (cis(offset + i) != s(i)) {
        return F
      }
      i = i + 1
    }
    return T
  }
}

object SourceText {

  @pure def create(uriOpt: Option[String], text: String): SourceText = {
    return SourceText(uriOpt = uriOpt, cis = conversions.String.toCis(text))
  }
}

/** Kinds of trivia: source text that is not a token (§4, lossless lexer). */
@enum object TriviaKind {
  "Whitespace"
  "LineComment"
  "DocLineComment"
  "BlockComment"
  "DocBlockComment"
  "Shebang"
  /** a character no token can start with, kept so the token stream stays lossless */
  "Unknown"
  /** a byte-order mark at the start of the input */
  "Bom"
  /** C/C++/CAmkES: a whole preprocessor directive line, continuations included */
  "Directive"
  /** C/C++: a `_Pragma ( string-literal )` operator invocation */
  "Pragma"
  /** C/C++: a backslash-newline between tokens */
  "Splice"
}

@datatype class Trivia(val kind: TriviaKind.Type, val span: Span)

/** Region classes for coverage reporting and the recovery envelope (§4, §10 criterion 2). */
@enum object RegionKind {
  /** kept as a token tree on purpose (bodies at the structural tier, macro invocations) */
  "Opaque"
  /** skipped by error recovery */
  "Recovered"
  /** parsed, but its extent or nesting depends on damage (e.g. an unclosed delimiter) */
  "Uncertain"
}

@datatype class Region(val kind: RegionKind.Type, val span: Span, val reason: String)

/** Per-parse limits (§4: documented and configurable). `maxNesting` bounds item, statement,
  * expression, pattern, and type nesting together; deeper input is reported and kept as one opaque
  * region, never a stack overflow. `maxSearch` is how far down the delimiter or marker stack a
  * mismatched closer is matched, bounding those passes to O(n · maxSearch). `maxReported` is how many
  * parse errors of a file go to the reporter; all are counted. `maxDataNesting` bounds the nesting of XML elements and
  * JSON containers (their parsers keep explicit stacks, and real data nests deeper: the AIR models reach 105 levels);
  * an element or container beyond it is reported and its content skipped to its matching closer as one recovered
  * region (owner, 2026-12-23, Phase 6 option (a)). */
@datatype class ParserLimits(val maxNesting: Z, val maxSearch: Z, val maxReported: Z, val maxDataNesting: Z)

object ParserLimits {
  val default: ParserLimits = ParserLimits(maxNesting = 128, maxSearch = 256, maxReported = 10000, maxDataNesting = 10000)
}
