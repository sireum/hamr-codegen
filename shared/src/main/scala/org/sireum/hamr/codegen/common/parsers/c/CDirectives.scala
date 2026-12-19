// #Sireum
package org.sireum.hamr.codegen.common.parsers.c

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{SourceText, Span, TriviaKind}
import org.sireum.message.Reporter

@enum object CDirectiveKind {
  "If"
  "Ifdef"
  "Ifndef"
  "Elif"
  "Elifdef"
  "Elifndef"
  "Else"
  "Endif"
  "Include"
  "Define"
  "Undef"
  "Pragma"
  "Diagnostic"
  "Line"
  "Null"
  "Other"
}

/** The conditional branch something is in: branch `branch` of group `group` (`RobustParsers-requirements.md` §6.2,
  * conditional compilation); `group` < 0 for none (unconditional). The enclosing branches follow from the groups'
  * `parent`s. */
@datatype class CCond(val group: Z, val branch: Z) {
  @strictpure def isNone: B = group < 0
}

object CCond {
  val none: CCond = CCond(-1, -1)
}

/** A directive line (§6.1). `keyword` is its logical spelling (`include_next`, `elifdef`, …; empty for the null
  * directive, the line number for a line marker `# 12 "f.c"`). By kind, `name` is the macro name (`#define`,
  * `#undef`, `#ifdef`, `#ifndef`, `#elifdef`, `#elifndef`) or the target as written (`#include`: `<a/b.h>`,
  * `"x.h"`, or the macro text of a computed include), at `nameSpan`; `text` is the condition (`#if`, `#elif`), the
  * replacement list (`#define`), or the rest of the line, rendered from its tokens (comments and splices removed,
  * runs of whitespace as one space). `params` are a function-like macro's parameters (`...` for a variadic one).
  * `encl` is the conditional branch the directive is in (for a group's own directives, the one around the group). */
@datatype class CDirective(val kind: CDirectiveKind.Type,
                           val span: Span,
                           val keyword: String,
                           val name: String,
                           val nameSpan: Span,
                           val isFunctionLike: B,
                           val params: ISZ[String],
                           val text: String,
                           val encl: CCond) {

  @strictpure def isSystemInclude: B = kind == CDirectiveKind.Include && ops.StringOps(name).startsWith("<")
}

/** A branch of a conditional group: introduced by directive `directive` (`#if`, `#ifdef`, `#ifndef`, `#elif…`,
  * `#else`), with its own condition `own` (`defined(X)` for `#ifdef X`; empty for `#else`) and its condition within
  * the group, `condition`, which includes the preceding alternatives negated (`!(A) && B` for `#elif B` after `#if A`;
  * past `CDirectives.maxWrittenAlternatives` of them, they are named by count).
  * `region` runs from the end of its directive line to the start of the group's next directive; its tokens are
  * `tokStart until tokEnd` (indices into the file's tokens). */
@datatype class CBranch(val directive: Z,
                        val own: String,
                        val condition: String,
                        val region: Span,
                        val tokStart: Z,
                        val tokEnd: Z)

/** A conditional group `#if…` / `#elif…` / `#else` / `#endif`, in `parent` (the branch around it). `endif` is the index
  * of its `#endif` directive, -1 when the file ends first. `tokEnd` is the first token after the group. Without an
  * `#else`, a group also has the path where no branch is taken (`noneCondition`). */
@datatype class CGroup(val parent: CCond,
                       val branches: ISZ[CBranch],
                       val endif: Z,
                       val span: Span,
                       val tokEnd: Z,
                       val hasElse: B,
                       val noneCondition: String)

/** The directive structure of a file: the directive lines in source order and the conditional groups, numbered in
  * the order their `#if` lines occur (so an enclosing group comes before the groups inside it). */
@datatype class CDirectives(val directives: ISZ[CDirective], val groups: ISZ[CGroup]) {

  /** the full condition of `c`: the conditions of its enclosing branches, outermost first, joined with `&&`; empty
    * when unconditional */
  @pure def conditionOf(c: CCond): String = {
    var parts = ISZ[String]()
    var k = c
    while (!k.isNone) {
      val g = groups(k.group)
      val cond: String = if (k.branch < 0) g.noneCondition else g.branches(k.branch).condition
      parts = cond +: parts
      k = g.parent
    }
    return st"${(for (p <- parts) yield if (parts.size > 1 && ops.StringOps(p).contains("&&")) st"($p)" else st"$p", " && ")}".render
  }

  /** the `#include` directives */
  @strictpure def includes: ISZ[CDirective] = for (d <- directives if d.kind == CDirectiveKind.Include) yield d

  /** the `#define` directives */
  @strictpure def macros: ISZ[CDirective] = for (d <- directives if d.kind == CDirectiveKind.Define) yield d
}

object CDirectives {

  val kind: String = "CDirectives"

  /** `!(c)`, written without the parentheses for `defined(X)` and `!defined(X)` */
  @pure def negate(c: String): String = {
    val so = ops.StringOps(c)
    if (so.startsWith("!defined(") && so.endsWith(")") && !so.contains(" ")) {
      return so.substring(1, so.size)
    }
    if (so.startsWith("defined(") && so.endsWith(")") && !so.contains(" ")) {
      return st"!$c".render
    }
    return st"!($c)".render
  }

  /** at most this many preceding alternatives are written out in a branch's condition; beyond, they are named by count
    * (the condition text stays linear in the chain's length; a symbol's `CCond` keeps the branch exactly) */
  val maxWrittenAlternatives: Z = 16

  /** the negated conditions of the branches before one: written out, or for a long `#elif` chain, named by count */
  @pure def alternatives(prev: ISZ[CBranch], line: Z): ISZ[String] = {
    if (prev.size <= maxWrittenAlternatives) {
      return for (b <- prev) yield negate(b.own)
    }
    return ISZ(st"none of the ${prev.size} earlier alternatives of the #if on line $line".render)
  }

  @pure def conj(parts: ISZ[String]): String = {
    return st"${(parts, " && ")}".render
  }

  /** the text of `toks(from until until)`, a space where trivia separate two tokens */
  @pure def render(sub: CTokens, from: Z, until: Z): String = {
    val r = Buffer.create[ST]()
    var k = from
    while (k < until) {
      val t = sub.tokens(k)
      if (k > from && t.triviaEnd > t.triviaStart) {
        r.append(st" ")
      }
      r.append(if (t.kind == CTokenKind.Ident || t.kind == CTokenKind.Punct) st"${t.text}" else st"${sub.source.text(t.span)}")
      k = k + 1
    }
    return st"${r.toIS}".render
  }

  @pure def kindOf(keyword: String): CDirectiveKind.Type = {
    keyword match {
      case "if" => return CDirectiveKind.If
      case "ifdef" => return CDirectiveKind.Ifdef
      case "ifndef" => return CDirectiveKind.Ifndef
      case "elif" => return CDirectiveKind.Elif
      case "elifdef" => return CDirectiveKind.Elifdef
      case "elifndef" => return CDirectiveKind.Elifndef
      case "else" => return CDirectiveKind.Else
      case "endif" => return CDirectiveKind.Endif
      case "include" => return CDirectiveKind.Include
      case "include_next" => return CDirectiveKind.Include
      case "import" => return CDirectiveKind.Include
      case "define" => return CDirectiveKind.Define
      case "undef" => return CDirectiveKind.Undef
      case "pragma" => return CDirectiveKind.Pragma
      case "error" => return CDirectiveKind.Diagnostic
      case "warning" => return CDirectiveKind.Diagnostic
      case "line" => return CDirectiveKind.Line
      case _ => return CDirectiveKind.Other
    }
  }

  /** One directive line at `span`, read from its own tokens (the line lexed without directive recognition, so its
    * `#` is punctuation). */
  def directive(source: SourceText, span: Span, encl: CCond): CDirective = {
    val sub = CLexer.lexWith(SourceText.create(None(), source.text(span)), Reporter.create, F)
    val ts = sub.tokens
    val n = ts.size - 1 // without Eof
    @strictpure def at(s: Span): Span = Span(span.offset + s.offset, s.length)
    if (n < 2) {
      return CDirective(kind = CDirectiveKind.Null, span = span, keyword = "", name = "", nameSpan = Span(span.offset, 0),
        isFunctionLike = F, params = ISZ(), text = "", encl = encl)
    }
    val kw = ts(1)
    if (kw.kind == CTokenKind.Number) {
      return CDirective(kind = CDirectiveKind.Line, span = span, keyword = sub.source.text(kw.span), name = "",
        nameSpan = Span(span.offset, 0), isFunctionLike = F, params = ISZ(), text = render(sub, 2, n), encl = encl)
    }
    val keyword: String = if (kw.kind == CTokenKind.Ident) kw.text else sub.source.text(kw.span)
    val k = kindOf(keyword)
    @strictpure def hasName: B = n > 2 && ts(2).kind == CTokenKind.Ident
    k match {
      case CDirectiveKind.Ifdef =>
        val nm: String = if (hasName) ts(2).text else ""
        return CDirective(kind = k, span = span, keyword = keyword, name = nm,
          nameSpan = if (hasName) at(ts(2).span) else Span(span.end, 0), isFunctionLike = F, params = ISZ(),
          text = st"defined($nm)".render, encl = encl)
      case CDirectiveKind.Ifndef =>
        val nm: String = if (hasName) ts(2).text else ""
        return CDirective(kind = k, span = span, keyword = keyword, name = nm,
          nameSpan = if (hasName) at(ts(2).span) else Span(span.end, 0), isFunctionLike = F, params = ISZ(),
          text = st"!defined($nm)".render, encl = encl)
      case CDirectiveKind.Elifdef =>
        val nm: String = if (hasName) ts(2).text else ""
        return CDirective(kind = k, span = span, keyword = keyword, name = nm,
          nameSpan = if (hasName) at(ts(2).span) else Span(span.end, 0), isFunctionLike = F, params = ISZ(),
          text = st"defined($nm)".render, encl = encl)
      case CDirectiveKind.Elifndef =>
        val nm: String = if (hasName) ts(2).text else ""
        return CDirective(kind = k, span = span, keyword = keyword, name = nm,
          nameSpan = if (hasName) at(ts(2).span) else Span(span.end, 0), isFunctionLike = F, params = ISZ(),
          text = st"!defined($nm)".render, encl = encl)
      case CDirectiveKind.Undef =>
        return CDirective(kind = k, span = span, keyword = keyword, name = if (hasName) ts(2).text else "",
          nameSpan = if (hasName) at(ts(2).span) else Span(span.end, 0), isFunctionLike = F, params = ISZ(),
          text = render(sub, 3, n), encl = encl)
      case CDirectiveKind.Include =>
        // `<a/b.h>` lexes as several tokens: the target is the text from `<` to the matching `>`
        val target: (String, Span) =
          if (n > 2 && ts(2).isPunct("<")) {
            var e: Z = 3
            while (e < n && !ts(e).isPunct(">")) {
              e = e + 1
            }
            val last: Z = if (e < n) e else n - 1
            val sp = Span(ts(2).span.offset, ts(last).span.end - ts(2).span.offset)
            (sub.source.text(sp), at(sp))
          } else if (n > 2) {
            (render(sub, 2, n), at(Span(ts(2).span.offset, ts(n - 1).span.end - ts(2).span.offset)))
          } else {
            ("", Span(span.end, 0))
          }
        return CDirective(kind = k, span = span, keyword = keyword, name = target._1, nameSpan = target._2,
          isFunctionLike = F, params = ISZ(), text = "", encl = encl)
      case CDirectiveKind.Define =>
        if (!hasName) {
          return CDirective(kind = k, span = span, keyword = keyword, name = "", nameSpan = Span(span.end, 0),
            isFunctionLike = F, params = ISZ(), text = render(sub, 2, n), encl = encl)
        }
        val nm = ts(2)
        // function-like when `(` follows the name with nothing between
        val fnLike: B = n > 3 && ts(3).isPunct("(") && ts(3).span.offset == nm.span.end
        var params = ISZ[String]()
        var bodyStart: Z = 3
        if (fnLike) {
          var e: Z = 4
          while (e < n && !ts(e).isPunct(")")) {
            if (ts(e).kind == CTokenKind.Ident || ts(e).isPunct("...")) {
              params = params :+ ts(e).text
            }
            e = e + 1
          }
          bodyStart = if (e < n) e + 1 else n
        }
        return CDirective(kind = k, span = span, keyword = keyword, name = nm.text, nameSpan = at(nm.span),
          isFunctionLike = fnLike, params = params, text = render(sub, bodyStart, n), encl = encl)
      case _ =>
        return CDirective(kind = k, span = span, keyword = keyword, name = "", nameSpan = Span(span.end, 0),
          isFunctionLike = F, params = ISZ(), text = render(sub, 2, n), encl = encl)
    }
  }

  /** The directive structure of `toks` (§6.1, §6.2 conditional compilation). Never halts: an `#elif`, `#else`, or
    * `#endif` without its `#if` is an error and stays an `Other`-like line outside any group; a group the file does
    * not close is an error and runs to the end of the file. */
  def build(toks: CTokens, reporter: Reporter): CDirectives = {
    val src = toks.source
    val ts = toks.tokens
    val ds = Buffer.create[CDirective]()
    // groups under construction and done (by number)
    val gParent = Buffer.create[CCond]()
    val gStart = Buffer.create[Z]()
    val gBranches = Buffer.create[ISZ[CBranch]]()
    val gEndif = Buffer.create[Z]()
    val gEnd = Buffer.create[Z]()
    val gTokEnd = Buffer.create[Z]()
    val gElse = Buffer.create[B]()
    // the open groups (innermost last) and, for each, its current branch: (directive, own, region start, token start)
    val open = Buffer.create[Z]()
    val pDir = Buffer.create[Z]()
    val pOwn = Buffer.create[String]()
    val pStart = Buffer.create[Z]()
    val pTok = Buffer.create[Z]()
    var tp: Z = 0

    def enclosing(): CCond = {
      return if (open.size == 0) CCond.none else CCond(open.data(open.size - 1), gBranches.data(open.data(open.size - 1)).size)
    }

    def closeBranch(atOffset: Z, atTok: Z): Unit = {
      val top = open.size - 1
      val g = open.data(top)
      val prev = gBranches.data(g)
      val own = pOwn.data(top)
      val earlier = alternatives(prev, src.lineOf(gStart.data(g)))
      val condition: String = if (own == "") conj(earlier) else conj(earlier :+ own)
      gBranches.data(g) = prev :+ CBranch(directive = pDir.data(top), own = own, condition = condition,
        region = Span(pStart.data(top), atOffset - pStart.data(top)), tokStart = pTok.data(top), tokEnd = atTok)
    }

    def popOpen(): Unit = {
      open.len = open.len - 1
      pDir.len = pDir.len - 1
      pOwn.len = pOwn.len - 1
      pStart.len = pStart.len - 1
      pTok.len = pTok.len - 1
    }

    for (tr <- toks.trivia if tr.kind == TriviaKind.Directive) {
      while (tp < ts.size && ts(tp).kind != CTokenKind.Eof && ts(tp).span.offset < tr.span.offset) {
        tp = tp + 1
      }
      // the line's own conditional role decides which branch it is in: a group's directives are in the enclosing one
      val probe = directive(src, tr.span, CCond.none)
      val k = probe.kind
      val isOpen = k == CDirectiveKind.If || k == CDirectiveKind.Ifdef || k == CDirectiveKind.Ifndef
      val isAlt = k == CDirectiveKind.Elif || k == CDirectiveKind.Elifdef || k == CDirectiveKind.Elifndef || k == CDirectiveKind.Else
      val isEnd = k == CDirectiveKind.Endif
      if ((isAlt || isEnd) && open.size == 0) {
        reporter.error(Some(src.pos(tr.span)), kind, s"#${probe.keyword} without #if")
        ds.append(probe(kind = CDirectiveKind.Other, encl = CCond.none))
      } else if (isOpen) {
        val d = ds.size
        ds.append(probe(encl = enclosing()))
        val g = gParent.size
        gParent.append(enclosing())
        gStart.append(tr.span.offset)
        gBranches.append(ISZ())
        gEndif.append(-1)
        gEnd.append(src.size)
        gTokEnd.append(ts.size - 1)
        gElse.append(F)
        open.append(g)
        pDir.append(d)
        pOwn.append(probe.text)
        pStart.append(tr.span.end)
        pTok.append(tp)
      } else if (isAlt) {
        val top = open.size - 1
        val g = open.data(top)
        val d = ds.size
        ds.append(probe(encl = gParent.data(g)))
        if (gElse.data(g)) {
          reporter.error(Some(src.pos(tr.span)), kind, s"#${probe.keyword} after #else")
        }
        closeBranch(tr.span.offset, tp)
        if (k == CDirectiveKind.Else) {
          gElse.data(g) = T
        }
        pDir.data(top) = d
        pOwn.data(top) = if (k == CDirectiveKind.Else) "" else probe.text
        pStart.data(top) = tr.span.end
        pTok.data(top) = tp
      } else if (isEnd) {
        val g = open.data(open.size - 1)
        val d = ds.size
        ds.append(probe(encl = gParent.data(g)))
        closeBranch(tr.span.offset, tp)
        gEndif.data(g) = d
        gEnd.data(g) = tr.span.end
        gTokEnd.data(g) = tp
        popOpen()
      } else {
        ds.append(probe(encl = enclosing()))
      }
    }
    // groups the file does not close run to its end
    while (open.size > 0) {
      val g = open.data(open.size - 1)
      reporter.error(Some(src.pos(Span(gStart.data(g), 1))), kind, "Unterminated conditional group: no #endif")
      closeBranch(src.size, ts.size - 1)
      popOpen()
    }
    val groups = Buffer.create[CGroup]()
    var g: Z = 0
    while (g < gParent.size) {
      val bs = gBranches.data(g)
      groups.append(CGroup(parent = gParent.data(g), branches = bs, endif = gEndif.data(g),
        span = Span(gStart.data(g), gEnd.data(g) - gStart.data(g)), tokEnd = gTokEnd.data(g), hasElse = gElse.data(g),
        noneCondition = if (gElse.data(g)) "" else conj(alternatives(bs, src.lineOf(gStart.data(g))))))
      g = g + 1
    }
    return CDirectives(directives = ds.toIS, groups = groups.toIS)
  }
}
