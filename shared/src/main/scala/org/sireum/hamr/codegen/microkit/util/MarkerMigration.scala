// #Sireum

package org.sireum.hamr.codegen.microkit.util

import org.sireum._
import org.sireum.hamr.codegen.common.StringUtil
import org.sireum.hamr.codegen.common.containers.{BlockMarker, Marker, PlaceholderMarker, RelocateMove}
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustUtil
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.message.Reporter

// Adds the regions an existing, user-editable file lacks (GumboVerusInvariants-design.md §7
// step 7, O9).  A file generated before a region existed, or whose owner deleted its
// placeholder, has no marker for it, so the writer can't fill it in; it used to write the
// generated file next to it as <name>_fixme for the user to copy from.  The writer now first
// asks `migrate` to insert the missing regions, and falls back to the _fixme when migrate isn't
// sure.  Only an allowlist of regions is migrated (`slotKind`), each in one of two kinds of slot,
// both read off the generated content:
// - a TOML table entry (the component Cargo.toml's GUMBO CARGO DEPENDENCIES): appended to the
//   table, provided the manifest has none of the TOML forms a line scan can misread (multiline
//   strings, quoted table names, the table's subtables or dotted keys in any spacing, a repeated
//   header, quoted keys with escapes or dots) and doesn't declare the region's keys by hand
//   (bare or quoted; that is an error naming the line, not a fallback) -- except exactly as the
//   region declares them, spacing aside (an entry an older codegen wrote outside the region,
//   such as a library crate's callee libraries before plan step 8), which moves into the region.
//   The table's keys must be unique afterwards;
// - a Rust fn contract clause (compute, initialize and notify requires/ensures): inserted into
//   the fn's contract in the file's own syntax, `verus! { fn f(..) requires .. ensures .. {`
//   or `#[verus_spec(requires .. ensures ..)]`, reusing a `requires`/`ensures` keyword the file
//   already has.  The fn must occur once, be Verus code (inside `verus!`, with a
//   `#[verus_spec]`, or under a `#[verus_verify]` on the fn or on an item enclosing it), have a
//   simple signature (balanced generics, no `where`), a body `{` that nothing in the contract
//   could be (what follows its `}` must end the item), and a contract with nothing but
//   requires/ensures.  Comments, string and char literals and the existing marker blocks are
//   masked out before scanning, and nothing is inserted at a line that starts inside a block
//   comment or a literal.
// Every other byte of the file is kept.  The result must collect cleanly, with every expected
// region exactly once, or nothing is migrated.
//
// Plan step 8 adds `relocate`: it moves the developer functions out of a GUMBO library crate's
// lib.rs generated before that step, into the preserved files they now have (see its comment).
object MarkerMigration {

  @enum object SlotKind {
    "TomlEntry"
    "RustClause"
  }

  // what `migrate` produced: the new text and a note per region added, or why it didn't
  @datatype class Result(val textOpt: Option[String],
                         val notes: ISZ[String],
                         val reasons: ISZ[String],
                         // the reason is something the user must fix; no _fixme helps
                         val fatal: B)

  // a region's slot in the generated content
  @datatype class Slot(val id: String,
                       val kind: SlotKind.Type,
                       // the TOML table, or the Rust clause keyword (requires / ensures)
                       val keyword: String,
                       val fnName: String,
                       val fnIndent: Z,
                       val kwIndent: Z,
                       val blockIndent: Z,
                       val blockLines: ISZ[String])

  // one insertion: the text after it and the (1-based) line of the region's first line, or why not
  @datatype class Step(val textOpt: Option[String],
                       val line: Z,
                       val reason: String,
                       val fatal: B)

  @pure def failStep(reason: String): Step = {
    return Step(textOpt = None(), line = 0, reason = reason, fatal = F)
  }

  // the regions migrate may add, and their kind and clause keyword
  @pure def slotKind(id: String): Option[(SlotKind.Type, String)] = {
    if (id == CRustComponentPlugin.MarkerGumboCargoDeps) {
      return Some((SlotKind.TomlEntry, ""))
    } else if (id == GumboRustUtil.GumboMarkers.timeTriggeredRequires || id == GumboRustUtil.GumboMarkers.notifyRequires) {
      return Some((SlotKind.RustClause, "requires"))
    } else if (id == GumboRustUtil.GumboMarkers.timeTriggeredEnsures || id == GumboRustUtil.GumboMarkers.notifyEnsures ||
      id == GumboRustUtil.GumboMarkers.initializationEnsures) {
      return Some((SlotKind.RustClause, "ensures"))
    }
    return None()
  }

  // Whether a Rust file is plain Rust: no `verus!` block, `#[verus_verify]` or `#[verus_spec]`
  // outside comments and literals, i.e. a component written from a template older than the Verus
  // one, which nothing verifies (e.g. isolate-ethernet's ArduPilot)
  @pure def isPlainRust(existing: String): B = {
    val code = codeMask(conversions.String.toCis(existing))
    for (v <- wordsAt(code = code, w = "verus", from = 0, until = code.size)) {
      val bang = skipWs(code, v + 5)
      if (bang < code.size && code(bang) == '!') {
        return F
      }
    }
    return !containsWord(code = code, w = "verus_verify", from = 0, until = code.size) &&
      !containsWord(code = code, w = "verus_spec", from = 0, until = code.size)
  }

  // The ids of the regions `missing` a plain-Rust file can do without, if it can do without all
  // of them: Verus contract clauses (`slotKind` RustClause, e.g. the D-Inv `requires` that a model
  // with data invariants gives compute), which would constrain nothing in code no one verifies.
  // The writer then leaves them out with a warning instead of a _fixme and an error.
  @pure def plainRustSkippable(fileName: String, existing: String, missing: ISZ[Marker]): Option[ISZ[String]] = {
    if (!ops.StringOps(fileName).endsWith(".rs") || !isPlainRust(existing)) {
      return None()
    }
    var ids: ISZ[String] = ISZ()
    for (m <- missing) {
      m match {
        case b: BlockMarker =>
          slotKind(b.id) match {
            case Some((kind, _)) if kind == SlotKind.RustClause => ids = ids :+ b.id
            case _ => return None()
          }
        case _ =>
      }
    }
    return if (ids.isEmpty) None() else Some(ids)
  }

  // Regions codegen emits only in models with data invariants (G5): a model that drops its last
  // invariant no longer mentions them, so the section collector, which only knows the current
  // markers, would keep their blocks without a word.  The writer looks for them itself.
  val retirableIds: ISZ[String] = ISZ(
    GumboRustUtil.GumboMarkers.notifyRequires,
    GumboRustUtil.GumboMarkers.notifyEnsures,
    CRustComponentPlugin.MarkerGumboCargoDeps)

  // The blocks of retirable regions `markers` no longer has: (id, 1-based begin line, end line)
  @pure def retiredBlocks(existing: String, markers: ISZ[Marker]): ISZ[(String, Z, Z)] = {
    val ls = splitLines(existing)
    var r: ISZ[(String, Z, Z)] = ISZ()
    for (id <- retirableIds if !ops.ISZOps(markers).exists((m: Marker) => m.id == id)) {
      for (b <- ISZ(Marker.createSlashMarker(id), Marker.createHashMarker(id))) {
        var i: Z = 0
        while (i < ls.size) {
          if (trim(ls(i)) == b.beginMarker) {
            var j = i + 1
            while (j < ls.size && trim(ls(j)) != b.endMarker) {
              j = j + 1
            }
            r = r :+ ((id, i + 1, j + 1))
          }
          i = i + 1
        }
      }
    }
    return r
  }

  @pure def migrate(fileName: String,
                    existing: String,
                    generated: String,
                    markers: ISZ[Marker],
                    missing: ISZ[Marker]): Result = {
    if (ops.StringOps(existing).contains("\r") || ops.StringOps(generated).contains("\r")) {
      return Result(textOpt = None(), notes = ISZ(), reasons = ISZ("the file has CRLF line endings"), fatal = F)
    }
    val isToml = fileName == "Cargo.toml"
    val isRust = ops.StringOps(fileName).endsWith(".rs")
    val genLines = splitLines(generated)
    // the missing regions in the order the generated content has them
    var ordered: ISZ[(Z, BlockMarker)] = ISZ()
    for (m <- missing) {
      m match {
        case b: BlockMarker =>
          val l = lineOf(genLines, b.beginMarker, 0)
          if (l < 0) {
            return Result(textOpt = None(), notes = ISZ(), reasons = ISZ(s"the generated content has no '${b.beginMarker}'"), fatal = F)
          }
          ordered = ordered :+ ((l, b))
        case _ =>
      }
    }
    ordered = ops.ISZOps(ordered).sortWith((a: (Z, BlockMarker), b: (Z, BlockMarker)) => a._1 < b._1)

    var text = existing
    var notes: ISZ[String] = ISZ()
    for (e <- ordered) {
      val b = e._2
      var slotOpt: Option[Slot] = None()
      slotKind(b.id) match {
        case Some((kind, kw)) =>
          if (kind == SlotKind.TomlEntry && isToml) {
            slotOpt = tomlSlot(genLines, e._1, b)
          } else if (kind == SlotKind.RustClause && isRust) {
            slotOpt = rustSlot(generated = generated, genLines = genLines, begin = e._1, b = b, keyword = kw)
          }
        case _ =>
      }
      slotOpt match {
        case Some(slot) =>
          val step: Step =
            if (slot.kind == SlotKind.TomlEntry) tomlInsert(text, slot)
            else rustInsert(text, slot)
          step.textOpt match {
            case Some(t) =>
              text = t
              notes = notes :+ s"${b.id} (line ${step.line})"
            case _ =>
              return Result(textOpt = None(), notes = ISZ(), reasons = ISZ(s"${b.id}: ${step.reason}"), fatal = step.fatal)
          }
        case _ =>
          return Result(textOpt = None(), notes = ISZ(),
            reasons = ISZ(s"${b.id} is not a region codegen adds to an existing file by itself"), fatal = F)
      }
    }

    // the result must collect cleanly, with every expected region exactly once
    val check = Reporter.create
    val textCis = conversions.String.toCis(text)
    val sections = StringUtil.collectSectionsR(uriOpt = None(), content = textCis, errorKind = "MarkerMigration", markers = markers,
      reporter = check)
    if (check.hasError) {
      return Result(textOpt = None(), notes = ISZ(), reasons = ISZ("the migrated file doesn't collect cleanly"), fatal = F)
    }
    val textLines = splitLines(text)
    for (m <- markers) {
      var count: Z = 0
      var needed: B = F
      m match {
        case b: BlockMarker =>
          count = countLines(textLines, b.beginMarker)
          needed = T
        case p: PlaceholderMarker =>
          count = countLines(textLines, p.marker)
      }
      if (count > 1 || (needed && !sections.contains(m.id))) {
        return Result(textOpt = None(), notes = ISZ(), reasons = ISZ(s"the migrated file has ${m.id} $count times"), fatal = F)
      }
    }
    return Result(textOpt = Some(text), notes = notes, reasons = ISZ(), fatal = F)
  }

  // ---- generated side ----

  @pure def tomlSlot(genLines: ISZ[String], begin: Z, b: BlockMarker): Option[Slot] = {
    val end = lineOf(genLines, b.endMarker, begin + 1)
    if (end < 0) {
      return None()
    }
    var h = begin - 1
    while (h >= 0 && !ops.StringOps(trim(genLines(h))).startsWith("[")) {
      h = h - 1
    }
    if (h < 0) {
      return None()
    }
    val header = trim(genLines(h))
    return Some(Slot(
      id = b.id, kind = SlotKind.TomlEntry, keyword = ops.StringOps(header).substring(1, header.size - 1),
      fnName = "", fnIndent = 0, kwIndent = 0, blockIndent = indentOf(genLines(begin)),
      blockLines = ops.ISZOps(genLines).slice(begin, end + 1)))
  }

  @pure def rustSlot(generated: String, genLines: ISZ[String], begin: Z, b: BlockMarker, keyword: String): Option[Slot] = {
    val end = lineOf(genLines, b.endMarker, begin + 1)
    var k = begin - 1
    while (k >= 0 && trim(genLines(k)) == "") {
      k = k - 1
    }
    if (end < 0 || k < 0 || trim(genLines(k)) != keyword) {
      return None()
    }
    val cis = conversions.String.toCis(generated)
    val code = codeMask(cis)
    val starts = lineStarts(cis)
    val beginOff = starts(begin)
    // attribute syntax: the region is inside a #[verus_spec(..)], the fn follows it;
    // otherwise (verus! syntax) the fn is the last one before the region
    val attrOpt = enclosingVerusSpec(code, beginOff)
    val fnOff: Z = attrOpt match {
      case Some((_, close)) => nextFn(code, close)
      case _ => prevFn(code, beginOff)
    }
    if (fnOff < 0) {
      return None()
    }
    val fnLine = lineAt(starts, fnOff)
    return Some(Slot(
      id = b.id, kind = SlotKind.RustClause, keyword = keyword, fnName = identAt(code, skipWs(code, fnOff + 2)),
      fnIndent = indentOf(genLines(fnLine)), kwIndent = indentOf(genLines(k)), blockIndent = indentOf(genLines(begin)),
      blockLines = ops.ISZOps(genLines).slice(begin, end + 1)))
  }

  // ---- existing side: TOML ----

  @pure def tomlInsert(existing: String, slot: Slot): Step = {
    var ls = splitLines(existing)
    val table = slot.keyword
    var header: Z = -1
    var i: Z = 0
    while (i < ls.size) {
      val t = trim(ls(i))
      if (ops.StringOps(ls(i)).contains("\"\"\"") || ops.StringOps(ls(i)).contains("'''")) {
        return failStep(s"the manifest has a multiline string (line ${i + 1})")
      }
      if (ops.StringOps(t).startsWith("[")) {
        // a header, without the spaces TOML allows around its brackets and dots
        val h = noBlanks(headerOf(t))
        if (ops.StringOps(h).startsWith("[\"") || ops.StringOps(h).startsWith("['") ||
          ops.StringOps(h).startsWith("[[\"") || ops.StringOps(h).startsWith("[['")) {
          return failStep(s"the manifest has a quoted table name (line ${i + 1})")
        }
        if (h == s"[$table]") {
          if (header >= 0) {
            return failStep(s"the manifest has [$table] twice (lines ${header + 1} and ${i + 1})")
          }
          header = i
        } else if (ops.StringOps(h).startsWith(s"[$table.") || ops.StringOps(h).startsWith(s"[[$table")) {
          return failStep(s"the manifest declares a [$table] entry as a subtable (line ${i + 1})")
        }
      } else {
        val k = tomlKey(ls(i))
        if (k._3) {
          return failStep(s"the manifest has a key migration doesn't read (line ${i + 1})")
        }
        if (k._1 == table && k._2) {
          return failStep(s"the manifest declares a [$table] entry as a dotted key (line ${i + 1})")
        }
      }
      i = i + 1
    }
    if (header < 0) {
      return failStep(s"the manifest has no [$table] table")
    }
    var tableEnd = header + 1
    while (tableEnd < ls.size && !ops.StringOps(trim(ls(tableEnd))).startsWith("[")) {
      tableEnd = tableEnd + 1
    }
    // the region's keys must not be declared by hand already, except exactly as the region
    // declares them (an entry an older codegen wrote outside the region, e.g. a library crate's
    // callee libraries before plan step 8): such a line moves into the region
    var adopted: ISZ[Z] = ISZ()
    for (bl <- slot.blockLines) {
      val key = tomlKey(bl)._1
      if (key != "") {
        var j = header + 1
        while (j < tableEnd) {
          if (tomlKey(ls(j))._1 == key) {
            if (noBlanksOutsideQuotes(trim(ls(j))) == noBlanksOutsideQuotes(trim(bl))) {
              adopted = adopted :+ j
            } else {
              return Step(textOpt = None(), line = 0, fatal = T,
                reason = s"line ${j + 1} declares `$key` by hand; delete it so that codegen declares it in the region")
            }
          }
          j = j + 1
        }
      }
    }
    if (adopted.nonEmpty) {
      ls = for (j <- ls.indices if !ops.ISZOps(adopted).contains(j)) yield ls(j)
      tableEnd = tableEnd - adopted.size
    }
    var last = tableEnd - 1
    while (last > header && trim(ls(last)) == "") {
      last = last - 1
    }
    val inserted: ISZ[String] = for (bl <- slot.blockLines) yield reindent(bl, slot.blockIndent, 0)
    val newLines: ISZ[String] = ops.ISZOps(ls).slice(0, last + 1) ++ inserted ++ ops.ISZOps(ls).slice(last + 1, ls.size)
    // the table's keys must be unique afterwards (dotted keys of one entry share their first key)
    var seen: HashSMap[String, (Z, B)] = HashSMap.empty
    var j = header + 1
    while (j < tableEnd + inserted.size) {
      val k = tomlKey(newLines(j))
      if (k._1 != "") {
        seen.get(k._1) match {
          case Some((prev, prevDotted)) =>
            if (!(prevDotted && k._2)) {
              return failStep(s"the migrated manifest would declare `${k._1}` twice (lines ${prev + 1} and ${j + 1})")
            }
          case _ => seen = seen + k._1 ~> ((j, k._2))
        }
      }
      j = j + 1
    }
    return Step(textOpt = Some(joinLines(newLines)), line = last + 2, reason = "", fatal = F)
  }

  // `s` without the blanks outside its TOML strings (a quoted path keeps its spaces; Codex
  // implementation review, P2)
  @pure def noBlanksOutsideQuotes(s: String): String = {
    val cis = conversions.String.toCis(s)
    var r: ISZ[C] = ISZ()
    var quote: C = ' '
    var i: Z = 0
    while (i < cis.size) {
      val c = cis(i)
      if (quote == ' ') {
        if (c == '"' || c == '\'') {
          quote = c
          r = r :+ c
        } else if (!(c == ' ' || c == '\t')) {
          r = r :+ c
        }
      } else {
        r = r :+ c
        if (c == '\\' && quote == '"' && i + 1 < cis.size) {
          r = r :+ cis(i + 1)
          i = i + 1
        } else if (c == quote) {
          quote = ' '
        }
      }
      i = i + 1
    }
    return conversions.String.fromCis(r)
  }

  // the `[..]` or `[[..]]` part of a header line (without a trailing comment)
  @pure def headerOf(t: String): String = {
    val cis = conversions.String.toCis(t)
    var i: Z = 0
    while (i < cis.size && cis(i) != '#') {
      i = i + 1
    }
    return trim(ops.StringOps.substring(cis, 0, i))
  }

  @pure def noBlanks(s: String): String = {
    return conversions.String.fromCis(for (c <- conversions.String.toCis(s) if c != ' ' && c != '\t') yield c)
  }

  // The first key a TOML line declares (`key = ..`, `key.x = ..`, `"key" = ..`, `'key' = ..`), or
  // "" for none; whether the key is dotted; and whether the line has a key spelling migration
  // doesn't read (a quoted key with an escape or a dot, an unterminated quote)
  @pure def tomlKey(line: String): (String, B, B) = {
    val t = trim(line)
    if (t == "" || ops.StringOps(t).startsWith("#") || ops.StringOps(t).startsWith("[")) {
      return ("", F, F)
    }
    val cis = conversions.String.toCis(t)
    var key: String = ""
    var odd = F
    var i: Z = 0
    if (cis(0) == '"' || cis(0) == '\'') {
      val q = cis(0)
      i = 1
      while (i < cis.size && cis(i) != q) {
        if (cis(i) == '\\' || cis(i) == '.') {
          odd = T
        }
        i = i + (if (cis(i) == '\\' && q == '"') 2 else 1)
      }
      if (i >= cis.size) {
        // not a key (a string value on a line of its own, e.g. in a multiline array)
        return ("", F, F)
      }
      key = ops.StringOps.substring(cis, 1, i)
      i = i + 1
    } else {
      while (i < cis.size && cis(i) != '=' && cis(i) != '.' && cis(i) != ' ' && cis(i) != '\t') {
        i = i + 1
      }
      key = ops.StringOps.substring(cis, 0, i)
    }
    while (i < cis.size && (cis(i) == ' ' || cis(i) == '\t')) {
      i = i + 1
    }
    if (i >= cis.size) {
      // not a key/value line (e.g. inside a multiline array)
      return ("", F, F)
    }
    if (cis(i) != '.' && cis(i) != '=') {
      // not a key (e.g. a string value in a multiline array)
      return ("", F, F)
    }
    if (odd) {
      return ("", F, T)
    }
    return (key, cis(i) == '.', F)
  }

  // ---- existing side: Rust ----

  @pure def rustInsert(existing: String, slot: Slot): Step = {
    val cis = conversions.String.toCis(existing)
    val ls = splitLines(existing)
    val starts = lineStarts(cis)
    // the existing marker blocks hold clauses (code), which may contain braces: mask them too
    val code = maskBlocks(codeMask(cis), ls, starts)
    val inert = inertLines(cis, starts)
    val fns = fnDecls(code, slot.fnName)
    if (fns.size != 1) {
      return failStep(s"the file declares fn ${slot.fnName} ${fns.size} times")
    }
    val fnOff = fns(0)
    val fnLine = lineAt(starts, fnOff)
    if (!modifiersOnly(ops.StringOps.substring(code, starts(fnLine), fnOff))) {
      return failStep(s"fn ${slot.fnName}'s line (${fnLine + 1}) starts with something other than modifiers")
    }
    val sigEnd = signatureEnd(code, fnOff)
    if (sigEnd < 0) {
      return failStep(s"fn ${slot.fnName}'s signature isn't one migration reads (generics with `->`, or no parameter list)")
    }
    val fnIndent = indentOf(ls(fnLine))
    val kwIndent = fnIndent + (slot.kwIndent - slot.fnIndent)
    val blockRel = slot.blockIndent - slot.kwIndent

    @pure def block(kwIndentHere: Z): ISZ[String] = {
      return for (bl <- slot.blockLines) yield reindent(bl, slot.blockIndent, kwIndentHere + blockRel)
    }

    @pure def insertAt(line: Z, newLines: ISZ[String], firstBlockLine: Z): Step = {
      if (line < inert.size && inert(line)) {
        return failStep(s"the place for the region in fn ${slot.fnName} (before line ${line + 1}) is inside a comment or string literal")
      }
      val r = ops.ISZOps(ls).slice(0, line) ++ newLines ++ ops.ISZOps(ls).slice(line, ls.size)
      return Step(textOpt = Some(joinLines(r)), line = line + firstBlockLine + 1, reason = "", fatal = F)
    }

    // the contract's span and the line its new clauses go before (the body's `{`, or `)]`)
    val inVerusBlock = insideVerusMacro(code, fnOff)
    var spanStart: Z = 0
    var spanEnd: Z = 0
    var anchorLine: Z = 0
    if (inVerusBlock) {
      val body = bodyBrace(code, sigEnd)
      if (body < 0) {
        return failStep(s"fn ${slot.fnName} has no body")
      }
      val bl = lineAt(starts, body)
      if (trim(lineCode(code, starts, bl)) != "{") {
        return failStep(s"fn ${slot.fnName}'s body `{` (line ${bl + 1}) isn't on a line of its own")
      }
      if (!endsItem(code, body)) {
        return failStep(s"the `{` block at line ${bl + 1} may be part of fn ${slot.fnName}'s contract, not its body")
      }
      spanStart = sigEnd
      spanEnd = body
      anchorLine = bl
    } else {
      verusSpecOf(code, starts(fnLine) + indentOf(ls(fnLine))) match {
        case Some((open, close)) =>
          val cl = lineAt(starts, close)
          if (trim(lineCode(code, starts, cl)) != ")]") {
            return failStep(s"fn ${slot.fnName}'s #[verus_spec(..)] doesn't end with `)]` on a line of its own (line ${cl + 1})")
          }
          spanStart = open + 1
          spanEnd = close
          anchorLine = cl
        case _ =>
          if (!verusVerifyOwns(code, starts(fnLine) + indentOf(ls(fnLine)), fnOff)) {
            return failStep(s"fn ${slot.fnName} is not Verus code (no verus! block or #[verus_verify]); move the component to a Verus template first")
          }
          // a new #[verus_spec] right above the fn, after its doc comments and attributes
          val newKw = fnIndent + 2
          val newLines: ISZ[String] =
            ISZ[String](s"${spaces(fnIndent)}#[verus_spec(", s"${spaces(newKw)}${slot.keyword}") ++ block(newKw) :+ s"${spaces(fnIndent)})]"
          return insertAt(fnLine, newLines, 2)
      }
    }

    for (w <- ISZ[String]("recommends", "decreases", "returns", "opens_invariants", "no_unwind", "where", "invariant")) {
      if (containsWord(code = code, w = w, from = spanStart, until = spanEnd)) {
        return failStep(s"fn ${slot.fnName}'s contract has `$w`")
      }
    }
    val reqs = wordsAt(code = code, w = "requires", from = spanStart, until = spanEnd)
    val enss = wordsAt(code = code, w = "ensures", from = spanStart, until = spanEnd)
    if (reqs.size > 1 || enss.size > 1) {
      return failStep(s"fn ${slot.fnName}'s contract repeats requires or ensures")
    }
    for (o <- reqs ++ enss) {
      val l = lineAt(starts, o)
      val t = trim(lineCode(code, starts, l))
      if (t != "requires" && t != "ensures") {
        return failStep(s"a requires/ensures keyword of fn ${slot.fnName} shares its line (${l + 1}) with something else")
      }
    }
    if (reqs.nonEmpty && enss.nonEmpty && reqs(0) > enss(0)) {
      return failStep(s"fn ${slot.fnName}'s contract has ensures before requires")
    }
    val own: ISZ[Z] = if (slot.keyword == "requires") reqs else enss
    if (own.nonEmpty) {
      // reuse the keyword: the block goes right after it, before any handwritten clauses
      val kl = lineAt(starts, own(0))
      return insertAt(kl + 1, block(indentOf(ls(kl))), 0)
    }
    val before: Z =
      if (slot.keyword == "requires" && enss.nonEmpty) lineAt(starts, enss(0))
      else anchorLine
    return insertAt(before, s"${spaces(kwIndent)}${slot.keyword}" +: block(kwIndent), 1)
  }

  // ---- relocating developer functions (plan step 8, O9) ----

  // what relocate produced: the source's new text (when something moved) and each new file's
  // path and content, or why nothing may move
  @datatype class Relocation(val sourceOpt: Option[String],
                             val created: ISZ[(String, String)],
                             val errors: ISZ[String])

  // where an item to move is: its first and past-its-last offset, and the line of its `fn`
  @datatype class ItemSpan(val start: Z,
                           val end: Z,
                           val fnLine: Z,
                           val error: String)

  @pure def spanError(why: String): ItemSpan = {
    return ItemSpan(start = 0, end = 0, fnLine = 0, error = why)
  }

  // the words before `fn` that a developer function's signature may have
  @pure def fnModifiersOnly(prefix: String): B = {
    val allowed: ISZ[String] = ISZ("pub", "pub(crate)", "pub(super)", "pub(self)", "const", "unsafe",
      "open", "closed", "exec", "spec", "proof")
    for (t <- ops.StringOps(prefix).split((c: C) => c == ' ' || c == '\t')) {
      if (t != "" && !ops.ISZOps(allowed).contains(t)) {
        return F
      }
    }
    return T
  }

  // The developer functions of `moves` that are still in `source` (a library crate's lib.rs
  // generated before plan step 8), moved into new files of their own, and what replaces each in
  // `source`: a comment naming its new file (`dstShown`).  `dstExists`: whether a move's
  // destination exists already.  A function is moved only if all of these hold, otherwise nothing
  // moves and `errors` says why:
  // - the file has no CRLF line endings and no unterminated comment or literal;
  // - the function is defined once outside the marker regions (comments and literals masked), in
  //   the file's `verus! { .. }`, with a signature that starts its line and a body whose `}`
  //   ends the item and its line; its `///` docs and one-line `#[..]` attributes go with it;
  // - its destination doesn't exist yet (a function defined in both is an error, so the two
  //   can't drift apart);
  // - for a move into another crate: the function names nothing that the file defines or imports
  //   outside the regions (fns, consts, statics, types, traits, modules, macros, `use`d names;
  //   the other functions moving there excepted), no `crate::`, `self::` or `super::` path, no
  //   `::<crate>` path but to the crates data_inv depends on (`dataInvCrates`), no call of a
  //   library function through its library crate's path (`<Lib>::f_spec`, for each of
  //   `libraries`), and the file has no glob `use` but the generated `use data::*;` and
  //   `use vstd::prelude::*;`.
  // A function that isn't in `source` doesn't move; its destination gets its default stub.
  @pure def relocate(source: String, moves: ISZ[RelocateMove], libraries: ISZ[String], dstExists: ISZ[B],
                       dstShown: ISZ[String]): Relocation = {
    if (ops.StringOps(source).contains("\r")) {
      return Relocation(sourceOpt = None(), created = ISZ(), errors = ISZ("the file has CRLF line endings"))
    }
    val cis = conversions.String.toCis(source)
    val masked = codeMaskChecked(cis, '\n')
    if (!masked._2) {
      return Relocation(sourceOpt = None(), created = ISZ(), errors = ISZ("the file has an unterminated comment or string literal"))
    }
    val ls = splitLines(source)
    val starts = lineStarts(cis)
    // the code outside the marker regions
    val code = maskBlocks(code = masked._1, ls = ls, starts = starts)

    var errors: ISZ[String] = ISZ()
    // (span, index of its move)
    var spans: ISZ[(ItemSpan, Z)] = ISZ()
    var k: Z = 0
    while (k < moves.size) {
      val mv = moves(k)
      val decls = fnDecls(code, mv.fnName)
      if (decls.size > 1) {
        errors = errors :+ st"${mv.fnName} is defined ${decls.size} times (lines ${(for (d <- decls) yield lineAt(starts, d) + 1, ", ")})".render
      } else if (decls.size == 1 && dstExists(k)) {
        errors = errors :+ s"${mv.fnName} is defined both here (line ${lineAt(starts, decls(0)) + 1}) and in ${dstShown(k)}; delete the one here"
      } else if (decls.size == 1) {
        val span = itemSpan(code = code, ls = ls, starts = starts, fnOff = decls(0))
        if (span.error != "") {
          errors = errors :+ s"${mv.fnName} (line ${lineAt(starts, decls(0)) + 1}): ${span.error}"
        } else {
          spans = spans :+ ((span, k))
        }
      }
      k = k + 1
    }
    if (errors.nonEmpty) {
      return Relocation(sourceOpt = None(), created = ISZ(), errors = errors)
    }

    // a function moving into another crate takes nothing of this file along
    val crossMoves: ISZ[(ItemSpan, Z)] = for (s <- spans if moves(s._2).otherCrate) yield s
    if (crossMoves.nonEmpty) {
      val movingNames: ISZ[String] = for (s <- crossMoves) yield moves(s._2).fnName
      val defs = definedNames(code = code, starts = starts)
      errors = errors ++ defs._2
      for (s <- crossMoves) {
        val mv = moves(s._2)
        val itemCode = noBlanks(ops.StringOps.substring(code, s._1.start, s._1.end))
        for (p <- ISZ[String]("crate::", "self::", "super::") if ops.StringOps(itemCode).contains(p)) {
          errors = errors :+ s"${mv.fnName} has a `$p` path, which means something else in ${dstShown(s._2)}"
        }
        for (a <- absolutePaths(code = code, from = s._1.start, until = s._1.end) if !ops.ISZOps(dataInvCrates).contains(a)) {
          errors = errors :+ s"${mv.fnName} names the crate `::$a`, which ${dstShown(s._2)}'s crate doesn't depend on"
        }
        for (lib <- libraries) {
          for (o <- wordsAt(code = code, w = lib, from = s._1.start, until = s._1.end)) {
            val sep = skipWs(code, o + lib.size)
            if (sep + 1 < code.size && code(sep) == ':' && code(sep + 1) == ':') {
              val f = identAt(code, skipWs(code, sep + 2))
              if (ops.StringOps(f).endsWith("_spec") || ops.StringOps(f).contains("__developer_")) {
                errors = errors :+ s"${mv.fnName} calls `$lib::$f` through the library crate, which ${dstShown(s._2)} can't see; write `crate::libraries::$lib::$f` there"
              }
            }
          }
        }
        for (n <- defs._1 if n != mv.fnName && !ops.ISZOps(movingNames).contains(n) &&
          containsWord(code = code, w = n, from = s._1.start, until = s._1.end)) {
          errors = errors :+ s"${mv.fnName} uses `$n`, which this file defines or imports; move `$n` to the library's helpers.rs in data_inv first"
        }
      }
      if (errors.nonEmpty) {
        return Relocation(sourceOpt = None(), created = ISZ(), errors = errors)
      }
    }

    if (spans.isEmpty) {
      return Relocation(sourceOpt = None(), created = ISZ(), errors = ISZ())
    }
    var created: ISZ[(String, String)] = ISZ()
    var text = cis
    for (s <- ops.ISZOps(spans).sortWith((a: (ItemSpan, Z), b: (ItemSpan, Z)) => a._1.start > b._1.start)) {
      val mv = moves(s._2)
      val item = ops.StringOps.substring(cis, s._1.start, s._1.end)
      created = created :+ ((mv.dstPath,
        st"""${mv.header}
            |
            |verus! {
            |
            |$item}
            |""".render))
      val note = conversions.String.toCis(
        s"${spaces(indentOf(ls(s._1.fnLine)))}// ${mv.fnName} moved to ${dstShown(s._2)} by HAMR codegen\n")
      text = ops.ISZOps(text).slice(0, s._1.start) ++ note ++ ops.ISZOps(text).slice(s._1.end, text.size)
    }
    return Relocation(sourceOpt = Some(conversions.String.fromCis(text)), created = created, errors = ISZ())
  }

  // the crates data_inv depends on, which an absolute path in a function moved there may name
  val dataInvCrates: ISZ[String] = ISZ("data", "vstd", "verus_builtin", "verus_builtin_macros", "core", "alloc")

  // the crates named by absolute paths (`::name`) in code[from, until)
  @pure def absolutePaths(code: ISZ[C], from: Z, until: Z): ISZ[String] = {
    var r: ISZ[String] = ISZ()
    var i = from
    while (i + 1 < until) {
      if (code(i) == ':' && code(i + 1) == ':') {
        var p = i - 1
        while (p >= from && code(p).isWhitespace) {
          p = p - 1
        }
        // a path that continues a name, a generic argument list (`>::`) or a `::<`
        if (!(p >= from && (isIdentChar(code(p)) || code(p) == '>'))) {
          val n = identAt(code, skipWs(code, i + 2))
          if (n != "" && !ops.ISZOps(r).contains(n)) {
            r = r :+ n
          }
        }
        i = i + 2
      } else {
        i = i + 1
      }
    }
    return r
  }

  // the item whose `fn` keyword is at `fnOff` in `code` (comments, literals and regions masked)
  @pure def itemSpan(code: ISZ[C], ls: ISZ[String], starts: ISZ[Z], fnOff: Z): ItemSpan = {
    val fnLine = lineAt(starts, fnOff)
    if (!fnModifiersOnly(ops.StringOps.substring(code, starts(fnLine), fnOff))) {
      return spanError("its signature doesn't start its line")
    }
    if (!insideVerusMacro(code, fnOff)) {
      return spanError("it isn't inside the file's verus! block")
    }
    val sigEnd = signatureEnd(code, fnOff)
    if (sigEnd < 0) {
      return spanError("its signature is unusual (generics or parameters)")
    }
    val open = bodyBrace(code, sigEnd)
    if (open < 0) {
      return spanError("it has no body")
    }
    if (!endsItem(code, open)) {
      return spanError(s"the `{` at line ${lineAt(starts, open) + 1} may be part of its contract, not its body")
    }
    val close = matching(code = code, open = open, o = '{', c = '}')
    val closeLine = lineAt(starts, close)
    val lineEnd: Z = if (closeLine + 1 < starts.size) starts(closeLine + 1) - 1 else code.size
    if (trim(ops.StringOps.substring(code, close + 1, lineEnd)) != "") {
      return spanError(s"something follows its `}` on line ${closeLine + 1}")
    }
    var l = fnLine
    while (l > 0 && (ops.StringOps(trim(ls(l - 1))).startsWith("///") ||
      (ops.StringOps(trim(ls(l - 1))).startsWith("#[") && ops.StringOps(trim(ls(l - 1))).endsWith("]")))) {
      l = l - 1
    }
    // An attribute or doc comment belongs to the item that follows it even across blank lines and
    // comments, and an attribute may span lines: what comes before the moved lines must end the
    // previous item, or the item would lose an attribute (e.g. a trust attribute such as
    // #[verifier::external_body] would pass to the next item; Codex implementation review, P1)
    var above = l - 1
    while (above >= 0 && (trim(ls(above)) == "" || (ops.StringOps(trim(ls(above))).startsWith("//") &&
      !ops.StringOps(trim(ls(above))).startsWith("///") && !ops.StringOps(trim(ls(above))).startsWith("//!")))) {
      above = above - 1
    }
    if (above >= 0 && (ops.StringOps(trim(ls(above))).startsWith("///") || ops.StringOps(trim(ls(above))).startsWith("#[") ||
      ops.StringOps(trim(ls(above))).startsWith("/**"))) {
      return spanError(s"an attribute or doc comment at line ${above + 1} is separated from it by blank lines or comments")
    }
    var prev = starts(l) - 1
    while (prev >= 0 && code(prev).isWhitespace) {
      prev = prev - 1
    }
    if (prev >= 0 && code(prev) != '}' && code(prev) != ';' && code(prev) != '{') {
      return spanError(s"line ${lineAt(starts, prev) + 1} doesn't end the item before it (an attribute spanning lines?)")
    }
    var m = l
    while (m <= closeLine) {
      if (ops.StringOps(trim(ls(m))).startsWith("// BEGIN ") || ops.StringOps(trim(ls(m))).startsWith("// END ")) {
        return spanError(s"a marker region is inside it (line ${m + 1})")
      }
      m = m + 1
    }
    val end: Z = if (closeLine + 1 < starts.size) starts(closeLine + 1) else code.size
    return ItemSpan(start = starts(l), end = end, fnLine = fnLine, error = "")
  }

  // The names `code` (masked) defines or imports outside the regions, and why a move can't tell
  // (a glob `use` other than the generated ones)
  @pure def definedNames(code: ISZ[C], starts: ISZ[Z]): (ISZ[String], ISZ[String]) = {
    var names: ISZ[String] = ISZ()
    var errors: ISZ[String] = ISZ()
    for (kw <- ISZ[String]("fn", "const", "static", "struct", "enum", "type", "trait", "mod", "union")) {
      for (o <- wordsAt(code = code, w = kw, from = 0, until = code.size)) {
        val n = identAt(code, skipWs(code, o + kw.size))
        if (n != "" && !ops.ISZOps(names).contains(n)) {
          names = names :+ n
        }
      }
    }
    for (o <- wordsAt(code = code, w = "macro_rules", from = 0, until = code.size)) {
      val bang = skipWs(code, o + 11)
      if (bang < code.size && code(bang) == '!') {
        val n = identAt(code, skipWs(code, bang + 1))
        if (n != "" && !ops.ISZOps(names).contains(n)) {
          names = names :+ n
        }
      }
    }
    for (o <- wordsAt(code = code, w = "use", from = 0, until = code.size)) {
      var e = o + 3
      while (e < code.size && code(e) != ';') {
        e = e + 1
      }
      val tree = noBlanks(ops.StringOps.substring(code, o + 3, e))
      if (tree != "data::*" && tree != "vstd::prelude::*") {
        if (ops.StringOps(tree).contains("*")) {
          errors = errors :+ s"line ${lineAt(starts, o) + 1} has `use $tree;`, so relocation can't tell what a developer function takes from it"
        } else {
          // tokens of the tree as written (an alias `T as A` imports `A`)
          val raw = ops.StringOps.substring(code, o + 3, e)
          for (n <- ops.StringOps(raw).split((c: C) => !isIdentChar(c)) if n != "" && n != "crate" && n != "self" &&
            n != "super" && n != "as" && !ops.ISZOps(names).contains(n)) {
            names = names :+ n
          }
        }
      }
    }
    return (names, errors)
  }

  // ---- scanning ----

  // `text` with every character that isn't Rust code (comments, string, char and raw string
  // literals) replaced by a space; newlines are kept, so offsets and lines stay the same
  @pure def codeMask(text: ISZ[C]): ISZ[C] = {
    return codeMaskWith(text, '\n')
  }

  // the character written for a newline inside a block comment or a literal by `inertLines`
  val inertNewline: C = '\u0001'

  // per line of `text`: whether it starts inside a block comment or a string literal, where
  // nothing may be inserted
  @pure def inertLines(text: ISZ[C], starts: ISZ[Z]): ISZ[B] = {
    val m = codeMaskWith(text, inertNewline)
    return for (l <- starts.indices) yield l > 0 && m(starts(l) - 1) == inertNewline
  }

  // codeMask, writing `nl` for the newlines inside block comments and literals
  @pure def codeMaskWith(text: ISZ[C], nl: C): ISZ[C] = {
    return codeMaskChecked(text, nl)._1
  }

  // codeMaskWith, and whether every comment and literal ends (F: `text` isn't lexically valid
  // Rust, and the mask is no guide to it)
  @pure def codeMaskChecked(text: ISZ[C], nl: C): (ISZ[C], B) = {
    val n = text.size
    val r = MSZ.create(n, ' ')
    var ok: B = T
    var i: Z = 0
    while (i < n) {
      val c = text(i)
      if (c == '\n') {
        r(i) = '\n'
        i = i + 1
      } else if (c == '/' && i + 1 < n && text(i + 1) == '/') {
        while (i < n && text(i) != '\n') {
          i = i + 1
        }
      } else if (c == '/' && i + 1 < n && text(i + 1) == '*') {
        var depth: Z = 1
        i = i + 2
        while (i < n && depth > 0) {
          if (text(i) == '\n') {
            r(i) = nl
            i = i + 1
          } else if (text(i) == '/' && i + 1 < n && text(i + 1) == '*') {
            depth = depth + 1
            i = i + 2
          } else if (text(i) == '*' && i + 1 < n && text(i + 1) == '/') {
            depth = depth - 1
            i = i + 2
          } else {
            i = i + 1
          }
        }
        if (depth > 0) {
          ok = F
        }
      } else if (c == 'r' && i + 1 < n && (text(i + 1) == '"' || text(i + 1) == '#') &&
        !(i > 0 && isIdentChar(text(i - 1)) && text(i - 1) != 'b')) {
        var j = i + 1
        var hashes: Z = 0
        while (j < n && text(j) == '#') {
          hashes = hashes + 1
          j = j + 1
        }
        if (j < n && text(j) == '"') {
          // a raw string: up to a quote followed by as many #
          j = j + 1
          var done = F
          while (j < n && !done) {
            if (text(j) == '\n') {
              r(j) = nl
            }
            if (text(j) == '"' && hashesFollow(text, j + 1, hashes)) {
              done = T
              j = j + 1 + hashes
            } else {
              j = j + 1
            }
          }
          if (!done) {
            ok = F
          }
          i = j
        } else {
          // a raw identifier r#name
          r(i) = c
          i = i + 1
        }
      } else if (c == '"') {
        i = i + 1
        var done = F
        while (i < n && !done) {
          if (text(i) == '\\') {
            if (i + 1 < n && text(i + 1) == '\n') {
              r(i + 1) = nl
            }
            i = i + 2
          } else if (text(i) == '"') {
            done = T
            i = i + 1
          } else {
            if (text(i) == '\n') {
              r(i) = nl
            }
            i = i + 1
          }
        }
        if (!done) {
          ok = F
        }
      } else if (c == '\'') {
        if (i + 1 < n && text(i + 1) == '\\') {
          var j = i + 3
          while (j < n && text(j) != '\'' && text(j) != '\n') {
            j = j + 1
          }
          i = j + 1
        } else if (i + 2 < n && text(i + 2) == '\'' && text(i + 1) != '\n') {
          i = i + 3
        } else {
          // a lifetime
          r(i) = c
          i = i + 1
        }
      } else {
        r(i) = c
        i = i + 1
      }
    }
    return (r.toIS, ok)
  }

  @pure def hashesFollow(text: ISZ[C], from: Z, hashes: Z): B = {
    var k: Z = 0
    while (k < hashes) {
      if (from + k >= text.size || text(from + k) != '#') {
        return F
      }
      k = k + 1
    }
    return T
  }

  // blanks every line from a `// BEGIN <id>` to its `// END <id>`
  @pure def maskBlocks(code: ISZ[C], ls: ISZ[String], starts: ISZ[Z]): ISZ[C] = {
    val r = MSZ.create(code.size, ' ')
    var k: Z = 0
    while (k < code.size) {
      r(k) = code(k)
      k = k + 1
    }
    var i: Z = 0
    while (i < ls.size) {
      val t = trim(ls(i))
      if (ops.StringOps(t).startsWith("// BEGIN ")) {
        val endMarker = s"// END ${ops.StringOps(t).substring(9, t.size)}"
        var j = i + 1
        while (j < ls.size && trim(ls(j)) != endMarker) {
          j = j + 1
        }
        if (j < ls.size) {
          var o = starts(i)
          val stop: Z = if (j + 1 < starts.size) starts(j + 1) else code.size
          while (o < stop) {
            if (r(o) != '\n') {
              r(o) = ' '
            }
            o = o + 1
          }
          i = j
        }
      }
      i = i + 1
    }
    return r.toIS
  }

  @pure def isIdentChar(c: C): B = {
    return StringUtil.isLetter(c) || StringUtil.isNumber(c) || c == '_'
  }

  @pure def skipWs(code: ISZ[C], from: Z): Z = {
    var i = from
    while (i < code.size && code(i).isWhitespace) {
      i = i + 1
    }
    return i
  }

  @pure def identAt(code: ISZ[C], from: Z): String = {
    var i = from
    while (i < code.size && isIdentChar(code(i))) {
      i = i + 1
    }
    return ops.StringOps.substring(code, from, i)
  }

  // offsets of the whole word `w` in code[from, until)
  @pure def wordsAt(code: ISZ[C], w: String, from: Z, until: Z): ISZ[Z] = {
    val wc = conversions.String.toCis(w)
    var r: ISZ[Z] = ISZ()
    var i = from
    while (i + wc.size <= until) {
      var k: Z = 0
      while (k < wc.size && code(i + k) == wc(k)) {
        k = k + 1
      }
      if (k == wc.size && !(i > 0 && isIdentChar(code(i - 1))) && !(i + k < code.size && isIdentChar(code(i + k)))) {
        r = r :+ i
      }
      i = i + 1
    }
    return r
  }

  @pure def containsWord(code: ISZ[C], w: String, from: Z, until: Z): B = {
    return wordsAt(code = code, w = w, from = from, until = until).nonEmpty
  }

  // offsets of `fn <name>` declarations
  @pure def fnDecls(code: ISZ[C], name: String): ISZ[Z] = {
    var r: ISZ[Z] = ISZ()
    for (o <- wordsAt(code = code, w = "fn", from = 0, until = code.size)) {
      val n = skipWs(code, o + 2)
      if (n > o + 2 && identAt(code, n) == name) {
        r = r :+ o
      }
    }
    return r
  }

  @pure def prevFn(code: ISZ[C], before: Z): Z = {
    val fs = wordsAt(code = code, w = "fn", from = 0, until = before)
    return if (fs.isEmpty) -1 else fs(fs.size - 1)
  }

  @pure def nextFn(code: ISZ[C], after: Z): Z = {
    val fs = wordsAt(code = code, w = "fn", from = after, until = code.size)
    return if (fs.isEmpty) -1 else fs(0)
  }

  // the offset of the bracket matching code(open), or -1
  @pure def matching(code: ISZ[C], open: Z, o: C, c: C): Z = {
    var depth: Z = 0
    var i = open
    while (i < code.size) {
      if (code(i) == o) {
        depth = depth + 1
      } else if (code(i) == c) {
        depth = depth - 1
        if (depth == 0) {
          return i
        }
      }
      i = i + 1
    }
    return -1
  }

  // just past the `)` of the fn's parameter list; -1 when the signature is unusual
  @pure def signatureEnd(code: ISZ[C], fnOff: Z): Z = {
    var i = skipWs(code, fnOff + 2)
    i = i + identAt(code, i).size
    i = skipWs(code, i)
    if (i < code.size && code(i) == '<') {
      var depth: Z = 0
      var done = F
      while (i < code.size && !done) {
        if (code(i) == '<') {
          depth = depth + 1
        } else if (code(i) == '>') {
          if (code(i - 1) == '-') {
            return -1
          }
          depth = depth - 1
          if (depth == 0) {
            done = T
          }
        }
        i = i + 1
      }
      if (!done) {
        return -1
      }
      i = skipWs(code, i)
    }
    if (i >= code.size || code(i) != '(') {
      return -1
    }
    val close = matching(code = code, open = i, o = '(', c = ')')
    return if (close < 0) -1 else close + 1
  }

  // the body's `{`: the first one outside parentheses and brackets after the signature, or -1
  // (a `;` first: no body)
  @pure def bodyBrace(code: ISZ[C], from: Z): Z = {
    var depth: Z = 0
    var i = from
    while (i < code.size) {
      val c = code(i)
      if (c == '(' || c == '[') {
        depth = depth + 1
      } else if (c == ')' || c == ']') {
        depth = depth - 1
      } else if (depth == 0 && c == '{') {
        return i
      } else if (depth == 0 && c == ';') {
        return -1
      }
      i = i + 1
    }
    return -1
  }

  // whether `off` is inside a `verus! { .. }`
  @pure def insideVerusMacro(code: ISZ[C], off: Z): B = {
    for (v <- wordsAt(code = code, w = "verus", from = 0, until = off)) {
      val bang = v + 5
      if (bang < code.size && code(bang) == '!') {
        val open = skipWs(code, bang + 1)
        if (open < code.size && code(open) == '{') {
          val close = matching(code = code, open = open, o = '{', c = '}')
          if (open < off && (close < 0 || off < close)) {
            return T
          }
        }
      }
    }
    return F
  }

  // whether the block opened at `open` ends an item: what follows its `}` can't continue an
  // expression or a contract (a block in a contract is followed by `,`, `{`, an operator or a
  // keyword)
  @pure def endsItem(code: ISZ[C], open: Z): B = {
    val close = matching(code = code, open = open, o = '{', c = '}')
    if (close < 0) {
      return F
    }
    val next = skipWs(code, close + 1)
    if (next >= code.size) {
      return T
    }
    val c = code(next)
    if (c == '}' || c == '#') {
      return T
    }
    if (isIdentChar(c)) {
      val w = identAt(code, next)
      return !ops.ISZOps(ISZ[String]("requires", "ensures", "recommends", "decreases", "returns", "opens_invariants",
        "no_unwind", "invariant", "as", "else", "is", "has", "matches")).contains(w)
    }
    return F
  }

  // the end of the item that starts at `from`: where only whitespace and attributes come first
  @pure def skipAttributes(code: ISZ[C], from: Z): Z = {
    var i = skipWs(code, from)
    while (i < code.size && code(i) == '#') {
      val sq = skipWs(code, i + 1)
      if (sq >= code.size || code(sq) != '[') {
        return i
      }
      val e = matching(code = code, open = sq, o = '[', c = ']')
      if (e < 0) {
        return i
      }
      i = skipWs(code, e + 1)
    }
    return i
  }

  // Whether a `#[verus_verify]` attribute (or `#[<path>::verus_verify]`) makes Verus check the fn
  // whose item starts at `fnItemStart` (its `fn` keyword at `fnOff`): the attribute is on the fn
  // itself or on an item (an impl, a mod) whose `{ .. }` encloses the fn
  @pure def verusVerifyOwns(code: ISZ[C], fnItemStart: Z, fnOff: Z): B = {
    for (w <- wordsAt(code = code, w = "verus_verify", from = 0, until = fnItemStart)) {
      var i = w - 1
      while (i >= 0 && (code(i).isWhitespace || isIdentChar(code(i)) || code(i) == ':')) {
        i = i - 1
      }
      val hash: Z = if (i >= 0 && code(i) == '[') skipBackWs(code, i - 1) else -1
      val after = skipWs(code, w + 12)
      // `#[verus_verify(..)]` (e.g. external) doesn't count
      if (hash >= 0 && code(hash) == '#' && after < code.size && code(after) == ']') {
        val e = matching(code = code, open = i, o = '[', c = ']')
        if (e > 0) {
          val item = skipAttributes(code, e + 1)
          if (item == fnItemStart) {
            return T
          }
          // the item's body: the first `{` before any `;`
          var k = item
          var done = F
          while (k < code.size && !done) {
            if (code(k) == ';') {
              done = T
            } else if (code(k) == '{') {
              val close = matching(code = code, open = k, o = '{', c = '}')
              if (k < fnOff && (close < 0 || fnOff < close)) {
                return T
              }
              done = T
            } else {
              k = k + 1
            }
          }
        }
      }
    }
    return F
  }

  // the last offset at or before `from` that isn't whitespace, or -1
  @pure def skipBackWs(code: ISZ[C], from: Z): Z = {
    var i = from
    while (i >= 0 && code(i).isWhitespace) {
      i = i - 1
    }
    return i
  }

  // the `(` and `)` of a `#[verus_spec(..)]` whose `]` only whitespace and other attributes
  // separate from the item starting at `itemStart`
  @pure def verusSpecOf(code: ISZ[C], itemStart: Z): Option[(Z, Z)] = {
    val specs = wordsAt(code = code, w = "verus_spec", from = 0, until = itemStart)
    if (specs.isEmpty) {
      return None()
    }
    val s = specs(specs.size - 1)
    val open = skipWs(code, s + 10)
    if (open >= code.size || code(open) != '(') {
      return None()
    }
    val close = matching(code = code, open = open, o = '(', c = ')')
    if (close < 0) {
      return None()
    }
    val bracket = skipWs(code, close + 1)
    if (bracket >= code.size || code(bracket) != ']') {
      return None()
    }
    var i = skipWs(code, bracket + 1)
    while (i < itemStart) {
      if (code(i) == '#') {
        val sq = skipWs(code, i + 1)
        if (sq >= code.size || code(sq) != '[') {
          return None()
        }
        val e = matching(code = code, open = sq, o = '[', c = ']')
        if (e < 0) {
          return None()
        }
        i = skipWs(code, e + 1)
      } else {
        return None()
      }
    }
    return if (i == itemStart) Some((open, close)) else None()
  }

  // the `(` and `)` of the #[verus_spec(..)] around `off`, if any
  @pure def enclosingVerusSpec(code: ISZ[C], off: Z): Option[(Z, Z)] = {
    val specs = wordsAt(code = code, w = "verus_spec", from = 0, until = off)
    if (specs.isEmpty) {
      return None()
    }
    val open = skipWs(code, specs(specs.size - 1) + 10)
    if (open >= code.size || code(open) != '(') {
      return None()
    }
    val close = matching(code = code, open = open, o = '(', c = ')')
    return if (open < off && off < close) Some((open, close)) else None()
  }

  @pure def modifiersOnly(prefix: String): B = {
    val allowed: ISZ[String] = ISZ("pub", "pub(crate)", "pub(super)", "pub(self)", "const", "unsafe", "async",
      "open", "closed", "exec", "default")
    for (t <- ops.StringOps(prefix).split((c: C) => c == ' ' || c == '\t')) {
      if (t != "" && !ops.ISZOps(allowed).contains(t)) {
        return F
      }
    }
    return T
  }

  // ---- lines ----

  @pure def splitLines(s: String): ISZ[String] = {
    val cis = conversions.String.toCis(s)
    var r: ISZ[String] = ISZ()
    var last: Z = 0
    var i: Z = 0
    while (i < cis.size) {
      if (cis(i) == '\n') {
        r = r :+ ops.StringOps.substring(cis, last, i)
        last = i + 1
      }
      i = i + 1
    }
    return r :+ ops.StringOps.substring(cis, last, cis.size)
  }

  @pure def joinLines(ls: ISZ[String]): String = {
    return st"${(ls, "\n")}".render
  }

  @pure def lineStarts(cis: ISZ[C]): ISZ[Z] = {
    var r: ISZ[Z] = ISZ(0)
    var i: Z = 0
    while (i < cis.size) {
      if (cis(i) == '\n') {
        r = r :+ (i + 1)
      }
      i = i + 1
    }
    return r
  }

  // the line (0-based) holding offset `off`
  @pure def lineAt(starts: ISZ[Z], off: Z): Z = {
    var l: Z = 0
    while (l + 1 < starts.size && starts(l + 1) <= off) {
      l = l + 1
    }
    return l
  }

  @pure def lineCode(code: ISZ[C], starts: ISZ[Z], l: Z): String = {
    val end: Z = if (l + 1 < starts.size) starts(l + 1) - 1 else code.size
    return ops.StringOps.substring(code, starts(l), end)
  }

  @pure def lineOf(ls: ISZ[String], text: String, from: Z): Z = {
    var i = from
    while (i < ls.size) {
      if (trim(ls(i)) == text) {
        return i
      }
      i = i + 1
    }
    return -1
  }

  @pure def countLines(ls: ISZ[String], text: String): Z = {
    var n: Z = 0
    for (l <- ls if trim(l) == text) {
      n = n + 1
    }
    return n
  }

  @strictpure def trim(s: String): String = ops.StringOps(s).trim

  @pure def indentOf(s: String): Z = {
    val cis = conversions.String.toCis(s)
    var i: Z = 0
    while (i < cis.size && (cis(i) == ' ' || cis(i) == '\t')) {
      i = i + 1
    }
    return i
  }

  @pure def spaces(n: Z): String = {
    return conversions.String.fromCis(ISZ.create(n, ' '))
  }

  // `line` moved from indentation `from` to `to`, keeping what it has beyond `from`
  @pure def reindent(line: String, from: Z, to: Z): String = {
    val t = trim(line)
    if (t == "") {
      return ""
    }
    val extra = indentOf(line) - from
    return s"${spaces(to + (if (extra > 0) extra else 0))}${ops.StringOps(line).substring(indentOf(line), line.size)}"
  }
}
