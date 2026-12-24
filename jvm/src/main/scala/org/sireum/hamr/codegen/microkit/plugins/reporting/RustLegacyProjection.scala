// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.Span
import org.sireum.hamr.codegen.common.parsers.rust.{RustIndex, RustItemKind, RustToken}
import org.sireum.hamr.codegen.microkit.plugins.reporting.RustContainers.{GenericParam, GumboClause, RustConst, RustExtern, RustField, RustFile, RustFn,
  RustFnKind, RustImpl, RustReportFile, RustStruct, RustTrait, Visibility, VerusBlock}
import org.sireum.message.{FlatPos, Position}

/** The legacy reporting containers (`RustContainers.RustFile`) projected from the robust parser's index, by the rules of
  * the compatibility matrix (`doc/RobustParsers-phase3-plan.md`): the items the old scanner indexes (outside modules and
  * function bodies), its names and map orders, its position extents (D1, computed from the index, so without the old
  * scanner's drift), and corrected GUMBO clause positions (D2). The index itself stays available for guarded lookups. */
object RustLegacyProjection {

  /** The projection for the reporter, with the keys of the uncertain and the ambiguous artifacts (`RustReportFile`). */
  @pure def projectReport(idx: RustIndex, uriOpt: Option[String], userModifable: B): RustReportFile = {
    val p = Projector(idx, uriOpt, userModifable)
    val file = project(idx, uriOpt, userModifable)
    val uncertain = Buffer.create[String]()
    val ambiguous = Buffer.create[String]()
    // (the keys of one level, each item's with its own; a key seen twice there is ambiguous)
    def level(xs: ISZ[(String, org.sireum.hamr.codegen.common.parsers.rust.RustItem)]): Unit = {
      var seen = HashSet.empty[String]
      var twice = HashSet.empty[String]
      for (x <- xs) {
        if (seen.contains(x._1) && !twice.contains(x._1)) {
          twice = twice + x._1
          ambiguous.append(x._1)
        }
        seen = seen + x._1
        if (x._2.uncertain) {
          uncertain.append(x._1)
        }
      }
    }
    val top = Buffer.create[(String, org.sireum.hamr.codegen.common.parsers.rust.RustItem)]()
    for (i <- p.visibleItems) {
      val k = p.keyOf(i)
      if (k != "") {
        top.append((k, i))
        if (i.kind == RustItemKind.Impl || i.kind == RustItemKind.Trait || i.kind == RustItemKind.ExternBlock) {
          level(for (c <- p.memberItems(i)) yield (st"$k::${c.name}".render, c))
        } else if (i.kind == RustItemKind.Struct) {
          var seen = HashSet.empty[String]
          for (f <- i.fields) {
            val fk = st"$k::${f.name}".render
            if (seen.contains(fk)) {
              ambiguous.append(fk)
            }
            seen = seen + fk
            if (i.uncertain) {
              uncertain.append(fk)
            }
          }
        }
      }
    }
    level(top.toIS)
    return RustReportFile(file = file, uncertain = uncertain.toIS, ambiguous = ambiguous.toIS)
  }

  @pure def project(idx: RustIndex, uriOpt: Option[String], userModifable: B): RustFile = {
    val p = Projector(idx, uriOpt, userModifable)
    val items = Buffer.create[RustContainers.RustItem]()
    for (i <- p.visibleItems) {
      p.item(i) match {
        case Some(x) => items.append(x)
        case _ =>
      }
    }
    return RustFile(items.toIS)
  }

  @datatype class Projector(val idx: RustIndex, val uriOpt: Option[String], val userModifable: B) {

    /** whether the old scanner reads the keyword whose token starts at `offset` and ends at `end`: white space (or the
      * start of the file) before it, and white space or a comment after it (the deleted `RustParser.isH`) */
    @pure def isLegacyKeyword(offset: Z, end: Z): B = {
      val cis = idx.source.cis
      val before = offset == 0 || cis(offset - 1).isWhitespace
      val after = end < cis.size && (cis(end).isWhitespace || (end + 1 < cis.size && cis(end) == '/' && (cis(end + 1) == '/' || cis(end + 1) == '*')))
      return before && after
    }

    /** The bodies of the `verus!` invocations that the old scanner does not read as such (it needs white space before
      * `verus!` and the brace after it, so `vstd::prelude::verus! { … }` is not one), whose braces it skips with all in
      * them: their offsets, from the opening brace through the closing one. */
    @memoize def hiddenBodies: ISZ[(Z, Z)] = {
      val ts = idx.tokens.tokens
      val cis = idx.source.cis
      // each `{` token's matching `}` (-1 when unclosed), in one pass
      val closeOf = MSZ.create[Z](ts.size, -1)
      val open = MSZ.create[Z](ts.size + 1, 0)
      var n: Z = 0
      var q: Z = 0
      while (q < ts.size) {
        if (ts(q).text == "{") {
          open(n) = q
          n = n + 1
        } else if (ts(q).text == "}" && n > 0) {
          n = n - 1
          closeOf(open(n)) = q
        }
        q = q + 1
      }
      val r = Buffer.create[(Z, Z)]()
      var k: Z = 0
      while (k + 2 < ts.size) {
        if (ts(k).text == "verus" && ts(k + 1).text == "!" && ts(k + 2).text == "{") {
          val o = ts(k).span.offset
          val e = ts(k + 1).span.end
          val recognized = (o == 0 || cis(o - 1).isWhitespace) && (e < cis.size && (cis(e).isWhitespace || cis(e) == '{' ||
            (e + 1 < cis.size && cis(e) == '/' && (cis(e + 1) == '/' || cis(e + 1) == '*'))))
          val close = closeOf(k + 2)
          val end: Z = if (close >= 0) ts(close).span.end else cis.size
          if (!recognized) {
            r.append((ts(k + 2).span.offset, end))
          }
          k = k + 3
        } else {
          k = k + 1
        }
      }
      return r.toIS
    }

    /** the top-level items the old scanner sees: not those inside a `verus!` it does not recognize (the hidden bodies,
      * merged where they nest, and the items, both in source order, are swept together) */
    @memoize def visibleItems: ISZ[org.sireum.hamr.codegen.common.parsers.rust.RustItem] = {
      val merged = Buffer.create[(Z, Z)]()
      for (h <- hiddenBodies) {
        if (merged.size > 0 && h._1 < merged.data(merged.size - 1)._2) {
          val m = merged.data(merged.size - 1)
          merged.data(merged.size - 1) = (m._1, if (h._2 > m._2) h._2 else m._2)
        } else {
          merged.append(h)
        }
      }
      val r = Buffer.create[org.sireum.hamr.codegen.common.parsers.rust.RustItem]()
      var h: Z = 0
      for (i <- idx.items) {
        while (h < merged.size && merged.data(h)._2 <= i.span.offset) {
          h = h + 1
        }
        if (!(h < merged.size && merged.data(h)._1 <= i.span.offset && i.span.end <= merged.data(h)._2)) {
          r.append(i)
        }
      }
      return r.toIS
    }

    /** the position from the offset `begin` to the delimiter at `close` (a closing brace or `;`), as the old scanner
      * gives it: the end line and column are the delimiter's, and the length stops before it */
    @pure def toClose(begin: Z, close: Z): Position = {
      return FlatPos(uriOpt = uriOpt,
        beginLine32 = conversions.Z.toU32(idx.source.lineOf(begin)), beginColumn32 = conversions.Z.toU32(idx.source.columnOf(begin)),
        endLine32 = conversions.Z.toU32(idx.source.lineOf(close)), endColumn32 = conversions.Z.toU32(idx.source.columnOf(close)),
        offset32 = conversions.Z.toU32(begin), length32 = conversions.Z.toU32(close - begin))
    }

    /** the position from `begin` through the character at `last` (inclusive), with the given offset and length */
    @pure def through(begin: Z, last: Z, offset: Z, length: Z): Position = {
      return FlatPos(uriOpt = uriOpt,
        beginLine32 = conversions.Z.toU32(idx.source.lineOf(begin)), beginColumn32 = conversions.Z.toU32(idx.source.columnOf(begin)),
        endLine32 = conversions.Z.toU32(idx.source.lineOf(last)), endColumn32 = conversions.Z.toU32(idx.source.columnOf(last)),
        offset32 = conversions.Z.toU32(offset), length32 = conversions.Z.toU32(length))
    }

    /** the index of the first token that starts at or after `offset` */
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

    @pure def tok(k: Z): RustToken = {
      return idx.tokens.tokens(k)
    }

    /** the first token from `from` whose text is `word` and that starts before `limit`, or -1 */
    @pure def findWord(from: Z, limit: Z, word: String): Z = {
      var k = tokenAt(from)
      while (k < idx.tokens.tokens.size && tok(k).span.offset < limit) {
        if (tok(k).text == word) {
          return k
        }
        k = k + 1
      }
      return -1
    }

    /** Where the old scanner starts an item: at its first `pub`, `open`, `spec`, `const`, or `exec` before the keyword
      * `kw` (for a function), or at the keyword (for a container: its `pub` is dropped when it closes). */
    @pure def legacyBegin(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem, kw: String, withQualifiers: B): Z = {
      val k = findWord(i.headSpan.offset, i.span.end, kw)
      val kwOffset: Z = if (k >= 0) tok(k).span.offset else i.headSpan.offset
      if (withQualifiers) {
        var j = tokenAt(i.headSpan.offset)
        while (j < idx.tokens.tokens.size && tok(j).span.offset < kwOffset) {
          val t = tok(j).text
          // (a word that the old scanner reads as a keyword: `pub(crate)` is not its `pub`, `pub (crate)` is)
          if ((t == "pub" || t == "open" || t == "spec" || t == "const" || t == "exec") && isLegacyKeyword(tok(j).span.offset, tok(j).span.end)) {
            return tok(j).span.offset
          }
          j = j + 1
        }
      }
      return kwOffset
    }

    /** the closing brace of the item's body, or its final `;` */
    @pure def closeOf(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): Z = {
      i.bodySpanOpt match {
        case Some(b) => return b.end - 1
        case _ => return i.span.end - 1
      }
    }

    /** the leading identifier characters of `s` (the old scanner's `consumeName`) */
    @pure def leadingName(s: String): String = {
      val cs = conversions.String.toCis(s)
      var n: Z = 0
      while (n < cs.size && (('a' <= cs(n) && cs(n) <= 'z') || ('A' <= cs(n) && cs(n) <= 'Z') || ('0' <= cs(n) && cs(n) <= '9') || cs(n) == '_')) {
        n = n + 1
      }
      return ops.StringOps(s).substring(0, n)
    }

    @pure def item(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): Option[RustContainers.RustItem] = {
      i.kind match {
        case RustItemKind.Fn => return Some(fn(i))
        case RustItemKind.Const =>
          return Some(RustConst(name = i.name, visibility = vis(i), pos = toClose(legacyBegin(i, "const", T), i.span.end - 1)))
        case RustItemKind.Struct =>
          var fields = Map.empty[String, RustField]
          for (f <- i.fields) {
            fields = fields + f.name ~> field(f)
          }
          return Some(RustStruct(name = i.name, fields = fields, constants = Map.empty, pos = toClose(legacyBegin(i, "struct", F), closeOf(i))))
        case RustItemKind.Impl =>
          val (methods, constants) = members(i)
          val named: String = i.traitOpt match {
            case Some(t) => t
            case _ => i.selfType
          }
          val gp: Option[GenericParam] =
            if (i.generics.size == 1 && ops.StringOps(i.generics(0).text).contains(":")) {
              val text = i.generics(0).text
              val bound = ops.StringOps(ops.StringOps(text).substring(ops.StringOps(text).indexOf(':') + 1, text.size)).trim
              Some(GenericParam(paramId = i.generics(0).name, traitId = leadingName(bound)))
            } else {
              None()
            }
          return Some(RustImpl(genericParam = gp, name = leadingName(named), methods = methods, constants = constants,
            pos = toClose(legacyBegin(i, "impl", F), closeOf(i))))
        case RustItemKind.Trait =>
          val (methods, constants) = members(i)
          return Some(RustTrait(name = i.name, methods = methods, constants = constants, pos = toClose(legacyBegin(i, "trait", F), closeOf(i))))
        case RustItemKind.ExternBlock =>
          val (methods, constants) = members(i)
          return Some(RustExtern(name = "", methods = methods, constants = constants, pos = toClose(legacyBegin(i, "extern", F), closeOf(i))))
        case _ => return None()
      }
    }

    /** the reporter's key of a top-level item (see `RustReportFile`), or empty for a kind the old scanner skips */
    @pure def keyOf(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): String = {
      item(i) match {
        case Some(x: RustFn) => return st"fn ${x.name}".render
        case Some(x: RustStruct) => return st"struct ${x.name}".render
        case Some(x: RustImpl) =>
          x.genericParam match {
            case Some(g) => return st"impl ${x.name}<${g.paramId}: ${g.traitId}>".render
            case _ => return st"impl ${x.name}".render
          }
        case Some(x: RustTrait) => return st"trait ${x.name}".render
        case Some(_: RustExtern) => return "extern"
        case Some(x: RustConst) => return st"const ${x.name}".render
        case _ => return ""
      }
    }

    /** the functions directly in a container, in source order */
    @pure def memberItems(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): ISZ[org.sireum.hamr.codegen.common.parsers.rust.RustItem] = {
      val body: Span = i.bodySpanOpt match {
        case Some(b) => b
        case _ => i.span
      }
      return for (c <- i.children if c.kind == RustItemKind.Fn && body.offset <= c.span.offset && c.span.end <= body.end) yield c
    }

    @pure def vis(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): Visibility.Type = {
      return if (i.vis != "") Visibility.Public else Visibility.Private
    }

    /** the functions and constants directly in a container, by name: a repeated name keeps its first place and takes
      * the last value, as the old scanner's maps do */
    @pure def members(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): (Map[String, RustFn], Map[String, RustConst]) = {
      var methods = Map.empty[String, RustFn]
      var constants = Map.empty[String, RustConst]
      val body: Span = i.bodySpanOpt match {
        case Some(b) => b
        case _ => i.span
      }
      for (c <- i.children if body.offset <= c.span.offset && c.span.end <= body.end) {
        if (c.kind == RustItemKind.Fn) {
          methods = methods + c.name ~> fn(c)
        } else if (c.kind == RustItemKind.Const) {
          constants = constants + c.name ~> RustConst(name = c.name, visibility = vis(c), pos = toClose(legacyBegin(c, "const", T), c.span.end - 1))
        }
      }
      return (methods, constants)
    }

    /** A field as the old scanner extends it (the deleted `RustParser.scanToChar` with `,` and the line end): from its visibility (or
      * name) to the first `,` or line end after its name, skipping block comments and running a line comment to its end,
      * with a length that stops one character before that. */
    @pure def field(f: org.sireum.hamr.codegen.common.parsers.rust.RustField): RustField = {
      // (after the field's attributes)
      val k = findWord(f.span.offset, f.nameSpan.offset, "pub")
      val begin: Z = if (f.vis != "" && k >= 0) tok(k).span.offset else f.nameSpan.offset
      val cis = idx.source.cis
      var stop = f.nameSpan.end
      var done = F
      while (!done && stop < cis.size) {
        if (cis(stop) == ',' || cis(stop) == '\n') {
          done = T
        } else {
          stop = stop + 1
          // (then white space but line ends, and comments: a block comment is passed, a line comment runs to the line end)
          var skipping = T
          while (skipping && stop < cis.size) {
            if (cis(stop) != '\n' && cis(stop).isWhitespace) {
              stop = stop + 1
            } else if (stop + 1 < cis.size && cis(stop) == '/' && cis(stop + 1) == '/') {
              while (stop < cis.size && cis(stop) != '\n') {
                stop = stop + 1
              }
            } else if (stop + 1 < cis.size && cis(stop) == '/' && cis(stop + 1) == '*') {
              stop = stop + 2
              while (stop + 1 < cis.size && !(cis(stop) == '*' && cis(stop + 1) == '/')) {
                stop = stop + 1
              }
              stop = stop + 2
            } else {
              skipping = F
            }
          }
        }
      }
      return RustField(name = f.name, visibility = if (f.vis != "") Visibility.Public else Visibility.Private, isGhost = f.mode == "ghost",
        pos = through(begin, stop - 1, begin, stop - begin - 1))
    }

    @pure def fn(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem): RustFn = {
      val kind: RustFnKind.Type = if (i.mode == "spec") RustFnKind.Spec else if (i.mode == "exec") RustFnKind.Exec else RustFnKind.Rust
      return RustFn(name = i.name, visibility = vis(i), isConst = ops.ISZOps(i.qualifiers).contains("const"), isOpen = i.publish == "open",
        kind = kind, requires = block(i, "requires", T), ensures = block(i, "ensures", F), pos = toClose(legacyBegin(i, "fn", T), closeOf(i)))
    }

    /** The GUMBO clauses of the function's `keyword` clauses (macro and attribute form), one per id comment (a
      * synthetic id labels several entries; the old scanner records the first), inside markers in a user-modifiable
      * file. Position (D2): from the id comment's text (after `//`) through the entry's last character. */
    @pure def block(i: org.sireum.hamr.codegen.common.parsers.rust.RustItem, keyword: String, isRequires: B): Option[VerusBlock] = {
      var found = F
      var clauses = ISZ[GumboClause]()
      var lastId: Z = -1
      for (c <- i.clauses if c.keyword == keyword) {
        found = T
        for (e <- c.entries) {
          e.gumboOpt match {
            case Some(g) if (!userModifable || e.markerOpt.nonEmpty) && g.idSpan.offset != lastId =>
              lastId = g.idSpan.offset
              val begin = g.idSpan.offset + 2
              clauses = clauses :+ GumboClause(id = g.id, pos = through(begin, e.span.end - 1, begin, e.span.end - begin))
            case _ =>
          }
        }
      }
      return if (found) Some(VerusBlock(isRequiresBlock = isRequires, gumboClauses = clauses)) else None()
    }
  }
}
