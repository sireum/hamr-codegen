// #Sireum
package org.sireum.hamr.codegen.common.parsers.rosmsg

import org.sireum._
import org.sireum.message.Reporter
import org.sireum.hamr.codegen.common.parsers.{CommentMeta, EditPolicyHeader, LineComment, ParserLimits, Region,
  RegionKind, SourceText, Span, StrIndex, Trivia, TriviaKind}

@enum object RosInterfaceKind {
  /** `.msg`: one section */
  "Message"
  /** `.srv`: request `---` response */
  "Service"
  /** `.action`: goal `---` result `---` feedback */
  "Action"
}

@enum object RosArrayKind {
  "None"
  /** `T[]` */
  "Unbounded"
  /** `T[N]` */
  "Fixed"
  /** `T[<=N]` */
  "Bounded"
}

@enum object RosTokenKind {
  /** a field's or constant's type, with its bounds and array suffix (`string<=10[<=5]`, `pkg/Type[]`) */
  "Type"
  "Name"
  "Eq"
  /** a default or a constant's value, to the line's comment or end */
  "Value"
  /** `---` between sections */
  "Separator"
  "Newline"
  /** what cannot stand where it is (reported) */
  "Bad"
  "Eof"
}

@datatype class RosToken(val kind: RosTokenKind.Type, val span: Span)

/** A field `type name [default]` or a constant `TYPE NAME=value` (`isConstant`; `id` is its index) in section
  * `section` (0 for a message; a service's request 0 and response 1; an action's goal, result, and feedback 0–2): its
  * type as written and its span, the type's package (`pkg/Type`; empty if none) and base name, its string bound
  * (`string<=N`, -1 if none), its array kind and size (-1 if none), its name and the name's span, the default's or
  * value's span (none for a field without a default), the whole line's span, and its documentation: the comment lines
  * right above it and its trailing comment, in order. */
@datatype class RosEntry(val id: Z,
                         val isConstant: B,
                         val section: Z,
                         val typeText: String,
                         val typeSpan: Span,
                         val pkg: String,
                         val baseType: String,
                         val stringBound: Z,
                         val arrayKind: RosArrayKind.Type,
                         val arraySize: Z,
                         val name: String,
                         val nameSpan: Span,
                         val valueSpanOpt: Option[Span],
                         val lineSpan: Span,
                         val docSpans: ISZ[Span])

/** The index of one ROS 2 interface file (§7.9): its fields and constants in order, the sections' spans (from the
  * start, or a `---` line, to the next one), the regions recovery skipped, and the edit-policy headers among its
  * comments. Lookups return candidates (a name may repeat across sections). */
@datatype class RosInterfaceIndex(val source: SourceText,
                                  val kind: RosInterfaceKind.Type,
                                  val tokens: ISZ[RosToken],
                                  val trivia: ISZ[Trivia],
                                  val entries: ISZ[RosEntry],
                                  val sections: ISZ[Span],
                                  val regions: ISZ[Region],
                                  val headers: ISZ[EditPolicyHeader],
                                  val errorCount: Z) {

  /** the fields of section `section` */
  @pure def fields(section: Z): ISZ[RosEntry] = {
    val r = Buffer.create[RosEntry]()
    for (e <- entries if !e.isConstant && e.section == section) {
      r.append(e)
    }
    return r.toIS
  }

  /** the fields named `name`, in any section, in order (through an index built once) */
  @pure def field(name: String): ISZ[RosEntry] = {
    return for (id <- byFieldName.lookup(name)) yield entries(id)
  }

  /** the fields by name */
  @memoize def byFieldName: StrIndex = {
    return StrIndex.build(for (e <- entries) yield if (e.isConstant) None[String]() else Some(e.name))
  }

  /** the constants, in every section */
  @pure def constants: ISZ[RosEntry] = {
    val r = Buffer.create[RosEntry]()
    for (e <- entries if e.isConstant) {
      r.append(e)
    }
    return r.toIS
  }
}

/** The ROS 2 interface parser (§7.9, the rosidl format of Humble and Jazzy, line by line as rosidl's own parser
  * reads it): `#` comments (from the first `#` on a line to its end, a `#` inside a quoted string included, as rosidl
  * splits); `---` section separators (exactly the kind's number: none in a message, one in a service, two in an
  * action); fields `type name [default]`; constants `TYPE NAME=value` (spaces allowed around `=`; a string constant
  * may be empty). Types: a primitive or `pkg/Type` or `Type`, a string bound `string<=N` or `wstring<=N`, and an
  * array suffix `[]`, `[N]`, or `[<=N]` (N positive). Checked and reported, the entry kept: a field or package name
  * not of rosidl's form (a lower-case letter, then lower-case letters, digits, and single underscores, not ending in
  * one), a type name not of its form (an upper-case letter, then letters and digits), a constant name not of its form
  * (upper case, digits, single underscores, not ending in one), a constant of a non-primitive or array type, a
  * non-string constant without a value, an unescaped inner quote in a quoted string constant, a malformed type or
  * bound, a separator line that is not exactly `---`, too many or too few separators. A line that cannot be read (a
  * type without a name) is reported and skipped (a recovered region). Empty files, comment-only files, and a missing
  * final newline are fine. Never halts; linear. */
object RosInterface {

  val kind: String = "RosInterfaceParser"

  val primitives: ISZ[String] = ISZ("bool", "byte", "char", "float32", "float64", "int8", "uint8", "int16", "uint16",
    "int32", "uint32", "int64", "uint64", "string", "wstring")

  @strictpure def isSpace(c: C): B = c == ' ' || c == '\t'

  @strictpure def isLower(c: C): B = 'a' <= c && c <= 'z'

  @strictpure def isUpper(c: C): B = 'A' <= c && c <= 'Z'

  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  /** whether `s` is a field name as rosidl has it */
  @pure def isFieldName(s: String): B = {
    val cs = conversions.String.toCis(s)
    if (cs.isEmpty || !isLower(cs(0)) || cs(cs.size - 1) == '_') {
      return F
    }
    var under = F
    for (c <- cs) {
      if (c == '_') {
        if (under) {
          return F
        }
        under = T
      } else if (isLower(c) || isDigit(c)) {
        under = F
      } else {
        return F
      }
    }
    return T
  }

  /** whether `s` is a constant name as rosidl has it (`^[A-Z]([A-Z0-9_]?[A-Z0-9]+)*$`): an upper-case letter, then
    * upper-case letters, digits, and single underscores, not ending with one */
  @pure def isConstantName(s: String): B = {
    val cs = conversions.String.toCis(s)
    if (cs.isEmpty || !isUpper(cs(0)) || cs(cs.size - 1) == '_') {
      return F
    }
    var under = F
    for (c <- cs) {
      if (c == '_') {
        if (under) {
          return F
        }
        under = T
      } else if (isUpper(c) || isDigit(c)) {
        under = F
      } else {
        return F
      }
    }
    return T
  }

  /** whether `s` is a package name as rosidl has it: a field name's rule (`^(?!.*__)(?!.*_$)[a-z][a-z0-9_]*$`) */
  @pure def isPackageName(s: String): B = {
    return isFieldName(s)
  }

  /** whether `s` is a message type name as rosidl has it (`is_valid_message_name`): less an optional `Sample_`
    * prefix and one `_Request`, `_Response`, `_Goal`, `_Result`, or `_Feedback` suffix, an upper-case letter, then
    * letters and digits */
  @pure def isMessageName(s: String): B = {
    var t = s
    if (ops.StringOps(t).startsWith("Sample_")) {
      t = ops.StringOps(t).substring(7, ops.StringOps(t).size)
    }
    for (suffix <- ISZ[String]("_Request", "_Response", "_Goal", "_Result", "_Feedback")) {
      if (ops.StringOps(t).endsWith(suffix)) {
        t = ops.StringOps(t).substring(0, ops.StringOps(t).size - suffix.size)
      }
    }
    val cs = conversions.String.toCis(t)
    if (cs.isEmpty || !isUpper(cs(0))) {
      return F
    }
    for (c <- cs) {
      if (!(isUpper(c) || isLower(c) || isDigit(c))) {
        return F
      }
    }
    return T
  }

  /** a decimal number in `cs(b until e)`, or -1 */
  @pure def number(cs: ISZ[C], b: Z, e: Z): Z = {
    if (b >= e) {
      return -1
    }
    var v: Z = 0
    var k = b
    while (k < e) {
      if (!isDigit(cs(k))) {
        return -1
      }
      v = v * 10 + (cs(k).toZ - '0'.toZ)
      k = k + 1
    }
    return v
  }

  def parse(source: SourceText, kind: RosInterfaceKind.Type, reporter: Reporter): RosInterfaceIndex = {
    val cs = source.cis
    val n = cs.size
    val toks = Buffer.create[RosToken]()
    val trivia = Buffer.create[Trivia]()
    val entries = Buffer.create[RosEntry]()
    val regions = Buffer.create[Region]()
    val comments = Buffer.create[LineComment]()
    var errors: Z = 0
    val sections = Buffer.create[Span]()
    var sectionStart: Z = 0
    var section: Z = 0
    // the comment lines right above the next entry (cleared by a blank line or an entry)
    val pendingDocs = Buffer.create[Span]()
    val maxSeparators: Z = if (kind == RosInterfaceKind.Message) 0 else if (kind == RosInterfaceKind.Service) 1 else 2
    var i: Z = 0

    def error(span: Span, msg: String): Unit = {
      errors = errors + 1
      reporter.error(Some(source.pos(span)), RosInterface.kind, msg)
    }

    def tok(k: RosTokenKind.Type, b: Z, e: Z): Unit = {
      toks.append(RosToken(k, Span(b, e - b)))
    }

    def space(b: Z, e: Z): Unit = {
      if (e > b) {
        trivia.append(Trivia(TriviaKind.Whitespace, Span(b, e - b)))
      }
    }

    if (n > 0 && cs(0) == '﻿') {
      trivia.append(Trivia(TriviaKind.Bom, Span(0, 1)))
      i = 1
    }
    while (i < n) {
      // one line: [b, le) its content, then its newline
      val b = i
      var le = i
      while (le < n && cs(le) != '\n') {
        le = le + 1
      }
      // (a `\r` before the newline belongs to the newline)
      val ce: Z = if (le > b && cs(le - 1) == '\r') le - 1 else le
      // its comment: from the first `#`, even inside a quoted string constant (as rosidl splits a line)
      var h: Z = -1
      var k = b
      while (k < ce && h < 0) {
        if (cs(k) == '#') {
          h = k
        }
        k = k + 1
      }
      val codeEnd: Z = if (h >= 0) h else ce
      var s = b
      while (s < codeEnd && isSpace(cs(s))) {
        s = s + 1
      }
      var t = codeEnd
      while (t > s && isSpace(cs(t - 1))) {
        t = t - 1
      }
      space(b, s)
      if (s == t) {
        // a blank or comment-only line
        if (h < 0) {
          pendingDocs.len = 0
        }
      } else if (t - s == 3 && cs(s) == '-' && cs(s + 1) == '-' && cs(s + 2) == '-') {
        tok(RosTokenKind.Separator, s, t)
        if (s != b || t != ce) {
          // (rosidl takes only a line that is exactly `---`)
          error(Span(b, ce - b), "A section separator must be exactly '---' on its line")
        }
        if (section >= maxSeparators) {
          error(Span(s, 3), s"A section separator too many for a ${if (kind == RosInterfaceKind.Message) "message" else if (kind == RosInterfaceKind.Service) "service" else "action"}")
        }
        sections.append(Span(sectionStart, b - sectionStart))
        section = section + 1
        sectionStart = le
        pendingDocs.len = 0
      } else {
        // a field or a constant: its type
        var te = s
        while (te < t && !isSpace(cs(te))) {
          te = te + 1
        }
        val typeSpan = Span(s, te - s)
        tok(RosTokenKind.Type, s, te)
        var ns = te
        while (ns < t && isSpace(cs(ns))) {
          ns = ns + 1
        }
        space(te, ns)
        if (ns >= t) {
          error(typeSpan, "Expected a name after the type")
          regions.append(Region(RegionKind.Recovered, Span(s, t - s), "line without a name"))
        } else {
          var ne = ns
          while (ne < t && !isSpace(cs(ne)) && cs(ne) != '=') {
            ne = ne + 1
          }
          tok(RosTokenKind.Name, ns, ne)
          val nameSpan = Span(ns, ne - ns)
          var r = ne
          while (r < t && isSpace(cs(r))) {
            r = r + 1
          }
          space(ne, r)
          val isConstant = r < t && cs(r) == '='
          var valueOpt: Option[Span] = None()
          if (isConstant) {
            tok(RosTokenKind.Eq, r, r + 1)
            var vs = r + 1
            while (vs < t && isSpace(cs(vs))) {
              vs = vs + 1
            }
            space(r + 1, vs)
            if (vs < t) {
              tok(RosTokenKind.Value, vs, t)
              valueOpt = Some(Span(vs, t - vs))
            } else {
              // (an empty value: a string constant's is the empty string; any other type's is reported below)
              valueOpt = Some(Span(vs, 0))
            }
          } else if (r < t) {
            tok(RosTokenKind.Value, r, t)
            valueOpt = Some(Span(r, t - r))
          }
          // the type's parts: pkg/Base, <=bound, [array]
          val tcs = ops.ISZOps(cs).slice(typeSpan.offset, typeSpan.end)
          var a = tcs.size
          var arrayKind: RosArrayKind.Type = RosArrayKind.None
          var arraySize: Z = -1
          var typeOk = T
          var lb: Z = 0
          while (lb < tcs.size && tcs(lb) != '[') {
            lb = lb + 1
          }
          if (lb < tcs.size) {
            a = lb
            if (tcs(tcs.size - 1) != ']') {
              typeOk = F
            } else if (lb + 2 == tcs.size) {
              arrayKind = RosArrayKind.Unbounded
            } else if (lb + 3 < tcs.size && tcs(lb + 1) == '<' && tcs(lb + 2) == '=') {
              arrayKind = RosArrayKind.Bounded
              arraySize = number(tcs, lb + 3, tcs.size - 1)
              typeOk = arraySize > 0
            } else {
              arrayKind = RosArrayKind.Fixed
              arraySize = number(tcs, lb + 1, tcs.size - 1)
              typeOk = arraySize > 0
            }
          }
          var be = a
          var stringBound: Z = -1
          var lt: Z = 0
          while (lt < a && tcs(lt) != '<') {
            lt = lt + 1
          }
          if (lt < a) {
            be = lt
            if (lt + 2 < a && tcs(lt + 1) == '=') {
              stringBound = number(tcs, lt + 2, a)
              typeOk = typeOk && stringBound > 0
            } else {
              typeOk = F
            }
          }
          var slash: Z = -1
          var k2: Z = 0
          while (k2 < be) {
            if (tcs(k2) == '/') {
              slash = k2
            }
            k2 = k2 + 1
          }
          val pkg: String = if (slash >= 0) conversions.String.fromCis(ops.ISZOps(tcs).slice(0, slash)) else ""
          val base = conversions.String.fromCis(ops.ISZOps(tcs).slice(slash + 1, be))
          val isPrimitive = slash < 0 && ops.ISZOps(primitives).contains(base)
          if (base == "" || (slash >= 0 && !isPackageName(pkg)) || (!isPrimitive && !isMessageName(base))) {
            typeOk = F
          }
          if (stringBound >= 0 && !(base == "string" || base == "wstring")) {
            typeOk = F
          }
          if (!typeOk) {
            error(typeSpan, s"A malformed type '${source.text(typeSpan)}'")
          }
          val name = source.text(nameSpan)
          if (isConstant) {
            if (!isConstantName(name)) {
              error(nameSpan, s"A constant's name must be upper case: '$name'")
            }
            if (!isPrimitive || arrayKind != RosArrayKind.None) {
              error(typeSpan, s"A constant's type must be a primitive, not an array: '${source.text(typeSpan)}'")
            }
            valueOpt match {
              case Some(v) if v.length == 0 && !(base == "string" || base == "wstring") =>
                error(nameSpan, "A constant without a value")
              case Some(v) if v.length >= 2 && (base == "string" || base == "wstring") &&
                (cs(v.offset) == '"' || cs(v.offset) == '\'') && cs(v.end - 1) == cs(v.offset) =>
                // (rosidl: an unescaped quote like the outer ones inside a quoted string constant)
                var j = v.offset + 1
                var bad = F
                while (j < v.end - 1 && !bad) {
                  if (cs(j) == cs(v.offset) && cs(j - 1) != '\\') {
                    bad = T
                  }
                  j = j + 1
                }
                if (bad) {
                  error(v, "A quote inside a string constant that is not escaped")
                }
              case _ =>
            }
          } else if (!isFieldName(name)) {
            error(nameSpan, s"A field name must be lower case letters, digits, and single underscores: '$name'")
          }
          val docs: ISZ[Span] = if (h >= 0) pendingDocs.toIS :+ Span(h, ce - h) else pendingDocs.toIS
          entries.append(RosEntry(id = entries.size, isConstant = isConstant, section = section,
            typeText = source.text(typeSpan), typeSpan = typeSpan, pkg = pkg, baseType = base,
            stringBound = stringBound, arrayKind = arrayKind, arraySize = arraySize, name = name, nameSpan = nameSpan,
            valueSpanOpt = valueOpt, lineSpan = Span(s, t - s), docSpans = docs))
          pendingDocs.len = 0
        }
      }
      space(t, codeEnd)
      if (h >= 0) {
        trivia.append(Trivia(TriviaKind.LineComment, Span(h, ce - h)))
        comments.append(LineComment(Span(h, ce - h), source.text(Span(h + 1, ce - h - 1))))
        if (s == t) {
          pendingDocs.append(Span(h, ce - h))
        }
      }
      if (le < n) {
        tok(RosTokenKind.Newline, ce, le + 1)
        i = le + 1
      } else {
        if (ce < le) {
          // (a final `\r` without a newline)
          tok(RosTokenKind.Newline, ce, le)
        }
        i = le
      }
    }
    sections.append(Span(sectionStart, n - sectionStart))
    if (section < maxSeparators) {
      error(Span(n, 0),
        if (kind == RosInterfaceKind.Service) "A service needs a '---' separator between its request and response"
        else s"An action needs two '---' separators (goal, result, feedback); it has $section")
    }
    toks.append(RosToken(RosTokenKind.Eof, Span(n, 0)))
    val meta = CommentMeta.scanWith(source = source, comments = comments.toIS, openerLength = 1,
      limits = ParserLimits.default, reporter = reporter)
    return RosInterfaceIndex(source = source, kind = kind, tokens = toks.toIS, trivia = trivia.toIS,
      entries = entries.toIS, sections = sections.toIS, regions = regions.toIS, headers = meta.headers, errorCount = errors)
  }
}
