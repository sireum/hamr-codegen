// #Sireum
package org.sireum.hamr.codegen.common.parsers.python

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span}
import org.sireum.message.Reporter

/** The Python structural parser (`RobustParsers-requirements.md` §7.3): the statement structure (simple and compound
  * statements, nesting by the lexer's `Indent` and `Dedent`, `match`/`case` and `type` as soft keywords) and the index
  * of declarations; expressions stay opaque, as balanced token spans (`Opaque` regions), read with the real lexer, so a
  * string or comment never makes a declaration.
  *
  * **Recovery envelope.** A logical line is the recovery unit: the lexer ends every one with a `Newline` outside
  * brackets, so damage inside a line is bounded by it. A compound statement whose header is damaged (a missing `:`, a
  * `def` or `class` without its name or parameter list) is reported, kept as an `Error` statement and symbol, and its
  * indented block, if any, is still read, its declarations marked uncertain; so is a block indented unexpectedly. A
  * header `:` with no indented block after it is reported and the body is empty. Damage the lexer cannot bound (an
  * unclosed bracket, which joins every later line into one, an unterminated triple-quoted string) is outside the
  * envelope: what it swallows is opaque, and nothing in it is indexed; the lexer passes such damage on (`damage`: an
  * unclosed bracket, an unterminated triple-quoted string, an indentation error to the next line at column 0, a
  * mismatched closer), and every declaration it overlaps is uncertain. A block nested deeper than `limits.maxNesting`
  * (an indented one, an unexpected indent, or a damaged header's) is reported and skipped as one recovered region; so
  * are assignment targets nested deeper. Never halts; linear. */
object PythonSyntax {

  val kind: String = "PythonParser"

  def parse(source: SourceText, reporter: Reporter): PyIndex = {
    return parseWith(source, ParserLimits.default, reporter)
  }

  def parseWith(source: SourceText, limits: ParserLimits, reporter: Reporter): PyIndex = {
    val lr = Reporter.create
    val toks = PythonLexer.lex(source, limits, lr)
    reporter.reports(lr.messages)
    val p = PyParser(cis = source.cis, ts = toks.tokens, limits = limits, pos = 0, lastEnd = 0, syms = Buffer.create[PySymbol](),
      stmts = Buffer.create[PyStmt](), errs = Buffer.create[(Span, String)](), regions = Buffer.create[Region](),
      moduleDoc = None())
    p.module()
    var k: Z = 0
    while (k < p.errs.size && k < limits.maxReported) {
      reporter.error(Some(source.pos(p.errs.data(k)._1)), kind, p.errs.data(k)._2)
      k = k + 1
    }
    if (p.errs.size > limits.maxReported) {
      reporter.error(None(), kind, s"More than ${limits.maxReported} parse errors; the rest are only counted")
    }
    // (declarations that damage the lexer cannot bound overlaps are uncertain, Codex p7a #5)
    val damage = ops.ISZOps(toks.damage).sortWith((x: Span, y: Span) => x.offset < y.offset)
    val maxEnd = Buffer.create[Z]()
    var m: Z = -1
    for (d <- damage) {
      if (d.end > m) {
        m = d.end
      }
      maxEnd.append(m)
    }
    if (damage.nonEmpty) {
      var q: Z = 0
      while (q < p.syms.size) {
        val sp = p.syms.data(q).span
        // (the damages starting before the symbol's end: does one of them reach into it?)
        var lo: Z = 0
        var hi: Z = damage.size
        while (lo < hi) {
          val mid = (lo + hi) / 2
          if (damage(mid).offset < sp.end || (sp.length == 0 && damage(mid).offset <= sp.offset)) {
            lo = mid + 1
          } else {
            hi = mid
          }
        }
        if (lo > 0 && maxEnd.data(lo - 1) > sp.offset) {
          p.syms.data(q) = p.syms.data(q)(uncertain = T)
        }
        q = q + 1
      }
    }
    val meta = PythonMeta.scan(toks, limits, reporter)
    return PyIndex(source = source, tokens = toks, symbols = p.syms.toIS, statements = p.stmts.toIS,
      moduleDocSpanOpt = p.moduleDoc, regions = p.regions.toIS, markers = meta.markers, placeholders = meta.placeholders,
      headers = meta.headers, lexErrors = toks.errorCount, parseErrors = p.errs.size)
  }
}

/** Where a statement is: `owner` the class or function it is in (-1: the module), `parent` the statement whose body
  * holds it (-1: the module), `depth` the block nesting, `method` the method whose `self` attributes are recorded (-1
  * outside a method's own body), `inFunction` whether assignments bind locals (not indexed), `uncertain` whether
  * recovery touched the enclosing block. */
@datatype class PyCtx(val owner: Z, val parent: Z, val depth: Z, val method: Z, val inFunction: B, val uncertain: B)

@record class PyParser(val cis: ISZ[C],
                       val ts: ISZ[PyToken],
                       val limits: ParserLimits,
                       var pos: Z,
                       var lastEnd: Z,
                       val syms: Buffer[PySymbol],
                       val stmts: Buffer[PyStmt],
                       val errs: Buffer[(Span, String)],
                       val regions: Buffer[Region],
                       var moduleDoc: Option[Span]) {

  // ------------------------------------------------------------------------------------------------ cursor

  def cur(): PyToken = {
    return ts(pos)
  }

  def la(k: Z): PyToken = {
    val i = pos + k
    return if (i < ts.size) ts(i) else ts(ts.size - 1)
  }

  def isEnd(t: PyToken): B = {
    return t.kind == PyTokenKind.Eof
  }

  /** whether `t` has source text (not `Newline`, `Indent`, `Dedent`, or `Eof`) */
  def isReal(t: PyToken): B = {
    return t.kind == PyTokenKind.Name || t.kind == PyTokenKind.Number || t.kind == PyTokenKind.Str ||
      t.kind == PyTokenKind.Op
  }

  def advance(): Unit = {
    if (!isEnd(ts(pos))) {
      if (isReal(ts(pos))) {
        lastEnd = ts(pos).span.end
      }
      pos = pos + 1
    }
  }

  /** the position of the `Newline` (or `Eof`) that ends the logical line at `from` */
  def lineEnd(from: Z): Z = {
    var k = from
    while (k < ts.size && ts(k).kind != PyTokenKind.Newline && ts(k).kind != PyTokenKind.Eof) {
      k = k + 1
    }
    return if (k < ts.size) k else ts.size - 1
  }

  /** the span of tokens `from until to` (empty at `from`'s offset when `to <= from`) */
  def spanOf(from: Z, to: Z): Span = {
    if (to <= from) {
      return Span(ts(from).span.offset, 0)
    }
    return Span(ts(from).span.offset, ts(to - 1).span.end - ts(from).span.offset)
  }

  /** the source text of tokens `from until to` as written */
  def textOf(from: Z, to: Z): String = {
    if (to <= from) {
      return ""
    }
    return conversions.String.fromCis(ops.ISZOps(cis).slice(ts(from).span.offset, ts(to - 1).span.end))
  }

  def err(span: Span, msg: String): Unit = {
    errs.append((span, msg))
  }

  def opaque(from: Z, to: Z, reason: String): Unit = {
    if (to > from) {
      regions.append(Region(RegionKind.Opaque, spanOf(from, to), reason))
    }
  }

  // ------------------------------------------------------------------------------------------------ token scans

  @strictpure def isOpen(t: PyToken): B = t.isOp("(") || t.isOp("[") || t.isOp("{")

  @strictpure def isClose(t: PyToken): B = t.isOp(")") || t.isOp("]") || t.isOp("}")

  /** The positions in `from until to` of the tokens at bracket depth 0 that `pick` selects, skipping what belongs to a
    * `lambda` (its parameters, through its own `:`): its commas, `=`, and `:` are not the enclosing construct's. */
  def topLevel(from: Z, to: Z, pick: PyToken => B @pure): ISZ[Z] = {
    val r = Buffer.create[Z]()
    var depth: Z = 0
    var lambdas: Z = 0
    var k = from
    while (k < to) {
      val t = ts(k)
      if (isOpen(t)) {
        depth = depth + 1
      } else if (isClose(t)) {
        if (depth > 0) {
          depth = depth - 1
        }
      } else if (depth == 0 && t.isName("lambda")) {
        lambdas = lambdas + 1
      } else if (depth == 0 && lambdas > 0 && t.isOp(":")) {
        lambdas = lambdas - 1
      } else if (depth == 0 && lambdas == 0 && pick(t)) {
        r.append(k)
      }
      k = k + 1
    }
    return r.toIS
  }

  /** `from until to` split at the top-level operators `sep`: the parts as (from, until), empty ones included */
  def split(from: Z, to: Z, sep: String): ISZ[(Z, Z)] = {
    val cuts = topLevel(from, to, (t: PyToken) => t.isOp(sep))
    val r = Buffer.create[(Z, Z)]()
    var b = from
    for (c <- cuts) {
      r.append((b, c))
      b = c + 1
    }
    r.append((b, to))
    return r.toIS
  }

  /** the position of the bracket closing the one at `k`, before `to`, or -1 */
  def closer(k: Z, to: Z): Z = {
    var depth: Z = 0
    var j = k
    while (j < to) {
      if (isOpen(ts(j))) {
        depth = depth + 1
      } else if (isClose(ts(j))) {
        depth = depth - 1
        if (depth == 0) {
          return j
        }
      }
      j = j + 1
    }
    return -1
  }

  /** the position of the `:` ending the compound statement header that starts at `from` (on its logical line, before
    * `to`), or -1 */
  def headerColon(from: Z, to: Z): Z = {
    val cs = topLevel(from, to, (t: PyToken) => t.isOp(":"))
    return if (cs.isEmpty) -1 else cs(0)
  }

  /** whether the logical line at `from` ends with a top-level `:` (a `match` or `case` header: an expression statement
    * never ends with one) */
  def endsWithColon(from: Z): B = {
    val e = lineEnd(from)
    return e > from + 1 && ts(e - 1).isOp(":") && headerColon(from, e) == e - 1
  }

  // ------------------------------------------------------------------------------------------------ records

  def add(kind: PySymbolKind.Type, name: String, nameSpan: Span, span: Span, ctx: PyCtx): Z = {
    val id = syms.size
    syms.append(PySymbol(id = id, kind = kind, name = name, nameSpan = nameSpan, span = span, headerSpan = span,
      owner = ctx.owner, decorators = ISZ(), bases = ISZ(), keywords = ISZ(), module = "", target = "",
      paramKind = PyParamKind.Normal, annotation = "", default = "", returns = "", isAsync = F, docSpanOpt = None(),
      uncertain = ctx.uncertain))
    return id
  }

  def setSym(id: Z, s: PySymbol): Unit = {
    syms.data(id) = s
  }

  def addStmt(kind: PyStmtKind.Type, span: Span, ctx: PyCtx, symbol: Z): Z = {
    val k = stmts.size
    stmts.append(PyStmt(kind = kind, span = span, headerSpan = span, parent = ctx.parent, symbol = symbol))
    return k
  }

  def setStmt(k: Z, s: PyStmt): Unit = {
    stmts.data(k) = s
  }

  // ------------------------------------------------------------------------------------------------ blocks

  def module(): Unit = {
    val ctx = PyCtx(owner = -1, parent = -1, depth = 0, method = -1, inFunction = F, uncertain = F)
    moduleDoc = docstringAt(pos)
    block(ctx)
    while (!isEnd(cur())) {
      // (a stray `Dedent` at module level cannot happen, but the loop must advance)
      if (cur().kind == PyTokenKind.Dedent || cur().kind == PyTokenKind.Newline) {
        advance()
      } else {
        block(ctx)
      }
    }
  }

  /** the statements of a block, up to its `Dedent` (not consumed) or the end of the input */
  def block(ctx: PyCtx): Unit = {
    while (cur().kind != PyTokenKind.Dedent && !isEnd(cur())) {
      val before = pos
      statement(ctx)
      if (pos == before) {
        advance()
      }
    }
  }

  /** the docstring at `k`: a first statement (up to the line's first top-level `;`) of only string tokens, none an
    * f-string or bytes, in any number of enclosing parentheses (Codex p7a #12) */
  def docstringAt(k0: Z): Option[Span] = {
    val le = lineEnd(k0)
    val semis = topLevel(k0, le, (x: PyToken) => x.isOp(";"))
    var k = k0
    var e: Z = if (semis.nonEmpty) semis(0) else le
    while (e > k + 1 && ts(k).isOp("(") && closer(k, e) == e - 1) {
      k = k + 1
      e = e - 1
    }
    if (e <= k) {
      return None()
    }
    var j = k
    while (j < e) {
      val t = ts(j)
      if (t.kind != PyTokenKind.Str) {
        return None()
      }
      // (the prefix, before the first quote, holds no `f` or `b`)
      val tc = conversions.String.toCis(t.text)
      var q: Z = 0
      while (q < tc.size && tc(q) != '\'' && tc(q) != '"') {
        if (tc(q) == 'f' || tc(q) == 'F' || tc(q) == 'b' || tc(q) == 'B') {
          return None()
        }
        q = q + 1
      }
      j = j + 1
    }
    return Some(spanOf(k, e))
  }

  /** The body after a compound header's `:` (the cursor after it): an indented block, or the simple statements on the
    * rest of the line. Returns the docstring it starts with. */
  def suite(ctx: PyCtx, headerStart: Z): Option[Span] = {
    if (cur().kind == PyTokenKind.Newline) {
      advance()
      if (cur().kind == PyTokenKind.Indent) {
        advance()
        val doc = docstringAt(pos)
        if (ctx.depth > limits.maxNesting) {
          err(spanOf(headerStart, headerStart + 1), s"Blocks nested deeper than ${limits.maxNesting} levels")
          skipBlock()
        } else {
          block(ctx)
        }
        if (cur().kind == PyTokenKind.Dedent) {
          advance()
        }
        return doc
      }
      err(spanOf(headerStart, headerStart + 1), "Expected an indented block")
      return None()
    }
    val doc = docstringAt(pos)
    simpleLine(ctx)
    return doc
  }

  /** skips an indented block (the cursor inside it) to its `Dedent`, as one recovered region */
  def skipBlock(): Unit = {
    val b = pos
    var depth: Z = 1
    while (!isEnd(cur()) && depth > 0) {
      if (cur().kind == PyTokenKind.Indent) {
        depth = depth + 1
      } else if (cur().kind == PyTokenKind.Dedent) {
        depth = depth - 1
      }
      if (depth > 0) {
        advance()
      }
    }
    if (pos > b) {
      regions.append(Region(RegionKind.Recovered, spanOf(b, pos), "block nested too deep"))
    }
  }

  // ------------------------------------------------------------------------------------------------ statements

  def statement(ctx: PyCtx): Unit = {
    val t = cur()
    if (t.kind == PyTokenKind.Indent) {
      err(t.span, "Unexpected indent")
      val headerStart = pos
      advance()
      if (ctx.depth + 1 > limits.maxNesting) {
        err(t.span, s"Blocks nested deeper than ${limits.maxNesting} levels")
        skipBlock()
      } else {
        block(ctx(uncertain = T, depth = ctx.depth + 1))
      }
      if (cur().kind == PyTokenKind.Dedent) {
        advance()
      }
      return
    }
    if (t.kind == PyTokenKind.Newline) {
      advance()
      return
    }
    if (t.isOp("@")) {
      decorated(ctx)
      return
    }
    if (t.kind == PyTokenKind.Name) {
      val w = t.text
      if (w == "def") {
        funcDef(ctx, ISZ(), pos, F)
        return
      }
      if (w == "async" && la(1).isName("def")) {
        funcDef(ctx, ISZ(), pos, T)
        return
      }
      if (w == "class") {
        classDef(ctx, ISZ())
        return
      }
      if (w == "async" && (la(1).isName("for") || la(1).isName("with"))) {
        compound(if (la(1).isName("for")) PyStmtKind.For else PyStmtKind.With, ctx)
        return
      }
      if (w == "if" || w == "while" || w == "for" || w == "try" || w == "with" || w == "elif" || w == "else" ||
        w == "except" || w == "finally") {
        val k: PyStmtKind.Type =
          if (w == "if") PyStmtKind.If else if (w == "while") PyStmtKind.While else if (w == "for") PyStmtKind.For
          else if (w == "try") PyStmtKind.Try else if (w == "with") PyStmtKind.With else if (w == "elif") PyStmtKind.Elif
          else if (w == "else") PyStmtKind.Else else if (w == "except") PyStmtKind.Except else PyStmtKind.Finally
        compound(k, ctx)
        return
      }
      if ((w == "match" || w == "case") && endsWithColon(pos)) {
        compound(if (w == "match") PyStmtKind.Match else PyStmtKind.Case, ctx)
        return
      }
      // (a `case` with its body on its own line, in a `match` block: Codex p7a #4)
      if (w == "case" && ctx.parent >= 0 && stmts.data(ctx.parent).kind == PyStmtKind.Match &&
        headerColon(pos, lineEnd(pos)) >= 0) {
        compound(PyStmtKind.Case, ctx)
        return
      }
    }
    simpleLine(ctx)
  }

  /** a compound statement other than `def` and `class`, the cursor at its keyword */
  def compound(kind: PyStmtKind.Type, ctx: PyCtx): Unit = {
    val start = pos
    val e = lineEnd(pos)
    val colon = headerColon(pos, e)
    if (colon < 0) {
      damagedHeader(ctx, "Expected ':'", 0)
      return
    }
    // (the header's expression: after the keyword, `async` included)
    val kw: Z = if (cur().isName("async")) 2 else 1
    opaque(start + kw, colon, "expression")
    val k = addStmt(kind, spanOf(start, colon + 1), ctx, -1)
    while (pos <= colon) {
      advance()
    }
    suite(ctx(parent = k, depth = ctx.depth + 1), start)
    setStmt(k, stmts.data(k)(span = Span(ts(start).span.offset, lastEnd - ts(start).span.offset),
      headerSpan = spanOf(start, colon + 1)))
  }

  /** A compound header that cannot be read (the cursor at its first token): reported, kept as an `Error` statement and
    * symbol (named by the function's or class's name when it has one), the rest of its line recovered, and its
    * indented block, if any, read with its declarations uncertain, as what the header was: `body` 1 a function's body
    * (its locals not indexed, owned by the error symbol), 2 a class's (owned by the error symbol), 0 another
    * statement's (in the enclosing context): so a damaged method's nested functions and locals never become the
    * class's (Codex p7a #6). */
  def damagedHeader(ctx: PyCtx, msg: String, body: Z): Unit = {
    val start = pos
    val e = lineEnd(pos)
    err(spanOf(start, e), msg)
    regions.append(Region(RegionKind.Recovered, spanOf(start, e), msg))
    // (the name: after `def`, `async def`, or `class`)
    val nameAt: Z = if (cur().isName("async")) start + 2 else start + 1
    val named = body != 0 && nameAt < e && ts(nameAt).kind == PyTokenKind.Name
    val sym = add(PySymbolKind.Error, if (named) ts(nameAt).text else cur().text, if (named) ts(nameAt).span else cur().span,
      spanOf(start, e), ctx)
    val k = addStmt(PyStmtKind.Error, spanOf(start, e), ctx, sym)
    while (pos < e) {
      advance()
    }
    if (cur().kind == PyTokenKind.Newline) {
      advance()
      if (cur().kind == PyTokenKind.Indent) {
        advance()
        val inner: PyCtx =
          if (body == 1) PyCtx(owner = sym, parent = k, depth = ctx.depth + 1, method = -1, inFunction = T, uncertain = T)
          else if (body == 2) PyCtx(owner = sym, parent = k, depth = ctx.depth + 1, method = -1, inFunction = F, uncertain = T)
          else ctx(parent = k, depth = ctx.depth + 1, uncertain = T)
        if (inner.depth > limits.maxNesting) {
          err(spanOf(start, start + 1), s"Blocks nested deeper than ${limits.maxNesting} levels")
          skipBlock()
        } else {
          block(inner)
        }
        if (cur().kind == PyTokenKind.Dedent) {
          advance()
        }
      }
    }
    val span = Span(ts(start).span.offset, lastEnd - ts(start).span.offset)
    setSym(sym, syms.data(sym)(span = span))
    setStmt(k, stmts.data(k)(span = span))
  }

  /** decorators (`@` and an expression, one per line), then the `def`, `async def`, or `class` they decorate */
  def decorated(ctx: PyCtx): Unit = {
    val decos = Buffer.create[Span]()
    while (cur().isOp("@")) {
      val e = lineEnd(pos)
      decos.append(spanOf(pos + 1, e))
      opaque(pos + 1, e, "decorator")
      if (e <= pos + 1) {
        err(cur().span, "Expected a decorator expression")
      }
      while (pos < e) {
        advance()
      }
      if (cur().kind == PyTokenKind.Newline) {
        advance()
      }
    }
    if (cur().isName("def")) {
      funcDef(ctx, decos.toIS, pos, F)
    } else if (cur().isName("async") && la(1).isName("def")) {
      funcDef(ctx, decos.toIS, pos, T)
    } else if (cur().isName("class")) {
      classDef(ctx, decos.toIS)
    } else {
      err(cur().span, "Expected 'def' or 'class' after decorators")
    }
  }

  /** `def` or `async def` (the cursor at `def` or `async`) */
  def funcDef(ctx: PyCtx, decos: ISZ[Span], start: Z, isAsync: B): Unit = {
    val e = lineEnd(pos)
    val defAt: Z = if (isAsync) start + 1 else start
    val nameAt = defAt + 1
    if (nameAt >= e || ts(nameAt).kind != PyTokenKind.Name) {
      damagedHeader(ctx, "Expected a function name", 1)
      return
    }
    var k = nameAt + 1
    // (type parameters, 3.12: kept as text, not indexed)
    if (k < e && ts(k).isOp("[")) {
      val c = closer(k, e)
      if (c < 0) {
        damagedHeader(ctx, "Unclosed '[' of type parameters", 1)
        return
      }
      opaque(k + 1, c, "type parameters")
      k = c + 1
    }
    if (k >= e || !ts(k).isOp("(")) {
      damagedHeader(ctx, "Expected '(' and the parameters", 1)
      return
    }
    val close = closer(k, e)
    if (close < 0) {
      damagedHeader(ctx, "Unclosed '(' of the parameters", 1)
      return
    }
    val colon = headerColon(close + 1, e)
    if (colon < 0) {
      damagedHeader(ctx, "Expected ':'", 1)
      return
    }
    var returns: String = ""
    if (close + 1 < colon && ts(close + 1).isOp("->")) {
      returns = textOf(close + 2, colon)
      opaque(close + 2, colon, "return annotation")
    }
    val nameTok = ts(nameAt)
    val fid = add(PySymbolKind.Function, nameTok.text, nameTok.span, spanOf(start, colon + 1), ctx)
    setSym(fid, syms.data(fid)(decorators = decos, returns = returns, isAsync = isAsync, headerSpan = spanOf(start, colon + 1)))
    val st = addStmt(PyStmtKind.FunctionDef, spanOf(start, colon + 1), ctx, fid)
    val inner = PyCtx(owner = fid, parent = st, depth = ctx.depth + 1,
      method = if (ctx.owner >= 0 && syms.data(ctx.owner).kind == PySymbolKind.Class) fid else -1, inFunction = T,
      uncertain = ctx.uncertain)
    params(k + 1, close, inner)
    while (pos <= colon) {
      advance()
    }
    val doc = suite(inner, start)
    val span = Span(ts(start).span.offset, lastEnd - ts(start).span.offset)
    setSym(fid, syms.data(fid)(span = span, docSpanOpt = doc))
    setStmt(st, stmts.data(st)(span = span, headerSpan = spanOf(start, colon + 1)))
  }

  /** the parameters in `from until to` (inside the parentheses) of function `ctx.owner` */
  def params(from: Z, to: Z, ctx: PyCtx): Unit = {
    var kwOnly = F
    val normals = Buffer.create[Z]()
    for (part <- split(from, to, ",") if part._2 > part._1) {
      val b = part._1
      val e = part._2
      val t = ts(b)
      if (t.isOp("/") && e == b + 1) {
        for (id <- normals.toIS) {
          setSym(id, syms.data(id)(paramKind = PyParamKind.PositionalOnly))
        }
      } else if (t.isOp("*") && e == b + 1) {
        kwOnly = T
      } else {
        val star: Z = if (t.isOp("*") || t.isOp("**")) 1 else 0
        if (b + star < e && ts(b + star).kind == PyTokenKind.Name) {
          val nameTok = ts(b + star)
          val colons = topLevel(b + star + 1, e, (x: PyToken) => x.isOp(":"))
          val eqs = topLevel(b + star + 1, e, (x: PyToken) => x.isOp("="))
          val annEnd: Z = if (eqs.nonEmpty) eqs(0) else e
          val annotation: String = if (colons.nonEmpty && colons(0) < annEnd) textOf(colons(0) + 1, annEnd) else ""
          val default: String = if (eqs.nonEmpty) textOf(eqs(0) + 1, e) else ""
          if (colons.nonEmpty && colons(0) < annEnd) {
            opaque(colons(0) + 1, annEnd, "parameter annotation")
          }
          if (eqs.nonEmpty) {
            opaque(eqs(0) + 1, e, "parameter default")
          }
          val kind: PyParamKind.Type =
            if (t.isOp("*")) PyParamKind.VarPositional else if (t.isOp("**")) PyParamKind.VarKeyword
            else if (kwOnly) PyParamKind.KeywordOnly else PyParamKind.Normal
          val id = add(PySymbolKind.Parameter, nameTok.text, nameTok.span, spanOf(b, e), ctx)
          setSym(id, syms.data(id)(paramKind = kind, annotation = annotation, default = default))
          if (t.isOp("*")) {
            kwOnly = T
          }
          if (kind == PyParamKind.Normal) {
            normals.append(id)
          }
        } else {
          err(spanOf(b, e), "Expected a parameter")
        }
      }
    }
  }

  /** the texts of tokens `from until to` joined without what lies between them (a dotted module name) */
  def dotted(from: Z, to: Z): String = {
    return st"${(for (k <- from until to) yield ts(k).text, "")}".render
  }

  /** `class` (the cursor at it) */
  def classDef(ctx: PyCtx, decos: ISZ[Span]): Unit = {
    val start = pos
    val e = lineEnd(pos)
    val nameAt = start + 1
    if (nameAt >= e || ts(nameAt).kind != PyTokenKind.Name) {
      damagedHeader(ctx, "Expected a class name", 2)
      return
    }
    var k = nameAt + 1
    if (k < e && ts(k).isOp("[")) {
      val c = closer(k, e)
      if (c < 0) {
        damagedHeader(ctx, "Unclosed '[' of type parameters", 2)
        return
      }
      opaque(k + 1, c, "type parameters")
      k = c + 1
    }
    val bases = Buffer.create[String]()
    val keywords = Buffer.create[String]()
    if (k < e && ts(k).isOp("(")) {
      val close = closer(k, e)
      if (close < 0) {
        damagedHeader(ctx, "Unclosed '(' of the class arguments", 2)
        return
      }
      for (part <- split(k + 1, close, ",") if part._2 > part._1) {
        val b = part._1
        val isKeyword = ts(b).isOp("**") || (part._2 > b + 1 && ts(b).kind == PyTokenKind.Name && ts(b + 1).isOp("="))
        if (isKeyword) {
          keywords.append(textOf(b, part._2))
        } else {
          bases.append(textOf(b, part._2))
        }
      }
      opaque(k + 1, close, "class arguments")
      k = close + 1
    }
    if (k >= e || !ts(k).isOp(":")) {
      damagedHeader(ctx, "Expected ':'", 2)
      return
    }
    val colon = k
    val nameTok = ts(nameAt)
    val cid = add(PySymbolKind.Class, nameTok.text, nameTok.span, spanOf(start, colon + 1), ctx)
    setSym(cid, syms.data(cid)(decorators = decos, bases = bases.toIS, keywords = keywords.toIS,
      headerSpan = spanOf(start, colon + 1)))
    val st = addStmt(PyStmtKind.ClassDef, spanOf(start, colon + 1), ctx, cid)
    while (pos <= colon) {
      advance()
    }
    val inner = PyCtx(owner = cid, parent = st, depth = ctx.depth + 1, method = -1, inFunction = F,
      uncertain = ctx.uncertain)
    val doc = suite(inner, start)
    val span = Span(ts(start).span.offset, lastEnd - ts(start).span.offset)
    setSym(cid, syms.data(cid)(span = span, docSpanOpt = doc))
    setStmt(st, stmts.data(st)(span = span, headerSpan = spanOf(start, colon + 1)))
  }

  /** the simple statements of the logical line at the cursor, separated by `;`, and its `Newline` */
  def simpleLine(ctx: PyCtx): Unit = {
    val e = lineEnd(pos)
    for (part <- split(pos, e, ";") if part._2 > part._1) {
      simple(part._1, part._2, ctx)
    }
    while (pos < e) {
      advance()
    }
    if (cur().kind == PyTokenKind.Newline) {
      advance()
    }
  }

  /** one simple statement, tokens `b until e` */
  def simple(b: Z, e: Z, ctx: PyCtx): Unit = {
    val t = ts(b)
    val span = spanOf(b, e)
    if (t.kind == PyTokenKind.Name) {
      val w = t.text
      if (w == "import") {
        importNames(b + 1, e, ctx, span)
        addStmt(PyStmtKind.Import, span, ctx, -1)
        return
      }
      if (w == "from") {
        fromImport(b, e, ctx, span)
        addStmt(PyStmtKind.ImportFrom, span, ctx, -1)
        return
      }
      if (w == "global" || w == "nonlocal") {
        for (part <- split(b + 1, e, ",")) {
          if (part._2 == part._1 + 1 && ts(part._1).kind == PyTokenKind.Name) {
            add(if (w == "global") PySymbolKind.Global else PySymbolKind.Nonlocal, ts(part._1).text, ts(part._1).span,
              span, ctx)
          } else {
            err(spanOf(part._1, part._2), "Expected a name")
          }
        }
        addStmt(if (w == "global") PyStmtKind.Global else PyStmtKind.Nonlocal, span, ctx, -1)
        return
      }
      if ((w == "pass" || w == "break" || w == "continue") && e == b + 1) {
        addStmt(if (w == "pass") PyStmtKind.Pass else if (w == "break") PyStmtKind.Break else PyStmtKind.Continue, span,
          ctx, -1)
        return
      }
      if (w == "return" || w == "raise" || w == "del" || w == "assert") {
        opaque(b + 1, e, "expression")
        addStmt(if (w == "return") PyStmtKind.Return else if (w == "raise") PyStmtKind.Raise
        else if (w == "del") PyStmtKind.Del else PyStmtKind.Assert, span, ctx, -1)
        return
      }
      if (w == "type" && e >= b + 3 && ts(b + 1).kind == PyTokenKind.Name && (ts(b + 2).isOp("=") || ts(b + 2).isOp("["))) {
        val eqs = topLevel(b + 2, e, (x: PyToken) => x.isOp("="))
        if (eqs.nonEmpty) {
          add(PySymbolKind.TypeAlias, ts(b + 1).text, ts(b + 1).span, span, ctx)
          opaque(eqs(0) + 1, e, "expression")
          addStmt(PyStmtKind.TypeAlias, span, ctx, -1)
          return
        }
      }
    }
    assignmentOrExpression(b, e, ctx, span)
  }

  /** `import a.b as c, d` (tokens after `import`) */
  def importNames(from: Z, to: Z, ctx: PyCtx, span: Span): Unit = {
    for (part <- split(from, to, ",")) {
      val b = part._1
      val e = part._2
      val asAt = topLevel(b, e, (x: PyToken) => x.isName("as"))
      val nameEnd: Z = if (asAt.nonEmpty) asAt(0) else e
      if (nameEnd > b && ts(b).kind == PyTokenKind.Name) {
        val name = dotted(b, nameEnd)
        val (bound, boundSpan): (String, Span) =
          if (asAt.nonEmpty && asAt(0) + 1 < e && ts(asAt(0) + 1).kind == PyTokenKind.Name) (ts(asAt(0) + 1).text, ts(asAt(0) + 1).span)
          else (ts(b).text, ts(b).span)
        val id = add(PySymbolKind.Import, bound, boundSpan, span, ctx)
        setSym(id, syms.data(id)(module = name, target = name))
      } else {
        err(spanOf(b, e), "Expected a module name")
      }
    }
  }

  /** `from .x import y as z, w` / `from x import (y, z)` / `from x import *` (tokens from `from`) */
  def fromImport(b: Z, e: Z, ctx: PyCtx, span: Span): Unit = {
    val imp = topLevel(b + 1, e, (x: PyToken) => x.isName("import"))
    if (imp.isEmpty) {
      err(span, "Expected 'import'")
      return
    }
    val module = dotted(b + 1, imp(0))
    var nb = imp(0) + 1
    var ne = e
    if (nb < e && ts(nb).isOp("(")) {
      val c = closer(nb, e)
      ne = if (c < 0) e else c
      nb = nb + 1
    }
    for (part <- split(nb, ne, ",") if part._2 > part._1) {
      val pb = part._1
      val pe = part._2
      val t = ts(pb)
      if (t.isOp("*") || t.kind == PyTokenKind.Name) {
        val asAt = topLevel(pb, pe, (x: PyToken) => x.isName("as"))
        val (bound, boundSpan): (String, Span) =
          if (asAt.nonEmpty && asAt(0) + 1 < pe && ts(asAt(0) + 1).kind == PyTokenKind.Name) (ts(asAt(0) + 1).text, ts(asAt(0) + 1).span)
          else (t.text, t.span)
        val id = add(PySymbolKind.ImportFrom, bound, boundSpan, span, ctx)
        setSym(id, syms.data(id)(module = module, target = t.text))
      } else {
        err(spanOf(pb, pe), "Expected a name to import")
      }
    }
  }

  /** an assignment (plain, chained, annotated, or augmented) or an expression statement, tokens `b until e` */
  def assignmentOrExpression(b: Z, e: Z, ctx: PyCtx, span: Span): Unit = {
    val eqs = topLevel(b, e, (x: PyToken) => x.isOp("="))
    val colons = topLevel(b, e, (x: PyToken) => x.isOp(":"))
    val augs = topLevel(b, e, (x: PyToken) => x.kind == PyTokenKind.Op && x.text != "==" && x.text != "<=" &&
      x.text != ">=" && x.text != "!=" && ops.StringOps(x.text).endsWith("=") && x.text != "=" && x.text != ":=")
    val firstEq: Z = if (eqs.nonEmpty) eqs(0) else e
    if (augs.nonEmpty && augs(0) < firstEq && (colons.isEmpty || augs(0) < colons(0))) {
      opaque(augs(0) + 1, e, "expression")
      addStmt(PyStmtKind.AugAssign, span, ctx, -1)
      return
    }
    if (colons.nonEmpty && colons(0) < firstEq) {
      // (an annotated assignment: one target)
      val annotation = textOf(colons(0) + 1, firstEq)
      opaque(colons(0) + 1, firstEq, "annotation")
      if (eqs.nonEmpty) {
        opaque(firstEq + 1, e, "expression")
      }
      targets(b, colons(0), ctx, span, annotation)
      addStmt(PyStmtKind.AnnAssign, span, ctx, -1)
      return
    }
    if (eqs.nonEmpty) {
      var tb = b
      for (q <- eqs) {
        targets(tb, q, ctx, span, "")
        tb = q + 1
      }
      opaque(tb, e, "expression")
      addStmt(PyStmtKind.Assign, span, ctx, -1)
      return
    }
    opaque(b, e, "expression")
    addStmt(PyStmtKind.Expr, span, ctx, -1)
  }

  /** the names bound by the assignment target `b until e`: names (also starred, in tuples and lists, parenthesized),
    * recorded at module and class level; `self.<name>` recorded as an attribute of the enclosing method */
  def targets(b: Z, e: Z, ctx: PyCtx, span: Span, annotation: String): Unit = {
    if (e <= b) {
      return
    }
    if (ctx.depth > limits.maxNesting) {
      err(spanOf(b, e), s"Assignment target nested deeper than ${limits.maxNesting} levels")
      regions.append(Region(RegionKind.Recovered, spanOf(b, e), "target nested too deep"))
      return
    }
    if ((ts(b).isOp("(") || ts(b).isOp("[")) && closer(b, e) == e - 1) {
      targets(b + 1, e - 1, ctx(depth = ctx.depth + 1), span, annotation)
      return
    }
    val parts = split(b, e, ",")
    if (parts.size > 1) {
      for (part <- parts) {
        targets(part._1, part._2, ctx(depth = ctx.depth + 1), span, annotation)
      }
      return
    }
    val star: Z = if (ts(b).isOp("*")) 1 else 0
    if (e == b + star + 1 && ts(b + star).kind == PyTokenKind.Name) {
      if (!ctx.inFunction) {
        val id = add(PySymbolKind.Assignment, ts(b + star).text, ts(b + star).span, span, ctx)
        setSym(id, syms.data(id)(annotation = annotation))
      }
      return
    }
    // (`self.<name>`, starred too: Codex p7a #11)
    val s0 = b + star
    if (e == s0 + 3 && ts(s0).isName("self") && ts(s0 + 1).isOp(".") && ts(s0 + 2).kind == PyTokenKind.Name) {
      if (ctx.method >= 0) {
        val id = add(PySymbolKind.Attribute, ts(s0 + 2).text, ts(s0 + 2).span, span, ctx(owner = ctx.method))
        setSym(id, syms.data(id)(annotation = annotation))
      }
      return
    }
    // (another target, `a[i]`, `obj.attr`, binds no name: its expressions are opaque, Codex p7a #16)
    opaque(b, e, "assignment target")
  }
}
