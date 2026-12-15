// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, Span, SyntaxNode}

/* Phase 1: Rust function bodies (RobustParsers-requirements.md §5.2): statements, expressions
 * (Pratt), patterns, and types, with scopes and bindings (§5.5). Items inside bodies are left as
 * `ItemStmt` ranges for the item parser. Verus operators are recombined from adjacent
 * punctuation in Verus mode (§5.1); the rest of Verus body syntax is Phase 2.
 *
 * Recovery envelope (§4): the delimiter pre-pass fixes every group's extent before this parser
 * runs, so a damaged statement, element, field, or arm is skipped to the next separator inside
 * its own group (`,`, `;`, or the group's closer) with a diagnostic and a `Recovered` region;
 * nothing outside the group is affected. Nesting deeper than `limits.maxNesting` (counted
 * together with the enclosing item nesting) is one `Opaque` region with a diagnostic. Every loop
 * advances its cursor. */

@enum object RustNodeKind {
  "Block"
  "LetStmt"
  "ExprStmt"
  "ItemStmt"
  "EmptyStmt"
  // expressions
  "Literal"
  "PathExpr"
  "Paren"
  "Tuple"
  "Array"
  "Call"
  "MethodCall"
  "Field"
  "Index"
  "Try"
  "Unary"
  "Binary"
  "Assign"
  "Cast"
  "Range"
  "Closure"
  "Quantifier"
  "If"
  "Let"
  "Match"
  "MatchArm"
  "While"
  "Loop"
  "For"
  "Break"
  "Continue"
  "Return"
  "BlockExpr"
  "StructLit"
  "MacroCall"
  "Await"
  "View"
  /** a Verus `&&& a &&& b` or `||| a ||| b` list */
  "BulletList"
  // patterns
  "PatIdent"
  "PatWild"
  "PatRest"
  "PatLit"
  "PatRange"
  "PatTuple"
  "PatSlice"
  "PatRef"
  "PatPath"
  "PatTupleStruct"
  "PatStruct"
  "PatOr"
  "PatMacro"
  // types
  "Type"
  "Error"
}

@enum object ScopeKind {
  "Function"
  "Block"
  "Closure"
  "MatchArm"
  "Loop"
}

@enum object BindingKind {
  "Param"
  "Let"
  "ClosureParam"
  "IfLet"
  "WhileLet"
  "For"
  "MatchArm"
}

@datatype class Scope(val id: Z, val kind: ScopeKind.Type, val span: Span, val parent: Z)

/** A binding identifier (§5.5): `maybeConstant` marks an upper-case single-identifier pattern,
  * which may instead name a constant or unit variant (not resolved here). `mutable` is the
  * binding's own `mut` (not a `&mut` reference pattern's, and not `ref mut`). */
@datatype class Binding(val name: String,
                        val nameSpan: Span,
                        val patternSpan: Span,
                        val scope: Z,
                        val kind: BindingKind.Type,
                        val mutable: B,
                        val mode: String,
                        val maybeConstant: B)

/** The parse of one function: its parameter bindings and scopes, and its body when it has one
  * (`nodeOpt` is None for a `;`-terminated function). */
@datatype class BodyResult(val nodeOpt: Option[SyntaxNode[RustNodeKind.Type]],
                           val scopes: ISZ[Scope],
                           val bindings: ISZ[Binding],
                           /** nested items: token range and the nesting depth around it, so item
                             * parsing continues the same nesting budget (§4) */
                           val itemRanges: ISZ[(Z, Z, Z)],
                           val regions: ISZ[Region],
                           /** diagnostics (span, message); the caller reports them, so a stored
                             * reporter is never deep-copied into this record */
                           val diagnostics: ISZ[(Span, String)])

object RustBodyParser {

  val kind: String = "RustBodyParser"

  def create(stream: RustStream, verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): RustBodyParser = {
    return RustBodyParser(stream = stream, verus = verus, depth = depth0, limits = limits,
      diagnostics = Buffer.create[(Span, String)](), scopes = Buffer.create[Scope](), bindings = Buffer.create[Binding](),
      scopeStack = Buffer.create[Z](), itemRanges = Buffer.create[(Z, Z, Z)](), regions = Buffer.create[Region](),
      scopeBase = scopeBase, initNode = None())
  }

  /** Parse a function: the parameters `params` (token ranges of whole parameters inside the
    * parentheses at `sigOpen`) in a function scope that covers the signature and the body, and the
    * body whose `{` is token `bodyOpen` (closer `bodyClose`, or the limit when unclosed); a
    * bodyless function passes `bodyOpen = -1` and `sigEnd`, the index after its signature. */
  def parseFn(stream: RustStream, sigOpen: Z, params: ISZ[(Z, Z)], bodyOpen: Z, bodyClose: Z,
              sigEnd: Z, verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): BodyResult = {
    val p = create(stream = stream, verus = verus, scopeBase = scopeBase, depth0 = depth0, limits = limits)
    val scopeEnd: Z = if (bodyOpen >= 0) bodyClose + 1 else sigEnd
    p.pushScope(ScopeKind.Function, sigOpen, scopeEnd)
    for (r <- params) {
      p.param(r._1, r._2)
    }
    if (bodyOpen >= 0) {
      val (bodyNode, afterBody) = p.block(bodyOpen, bodyClose + 1)
      p.popScope(afterBody)
      return BodyResult(nodeOpt = Some(bodyNode), scopes = p.scopes.toIS, bindings = p.bindings.toIS,
        itemRanges = p.itemRanges.toIS, regions = p.regions.toIS, diagnostics = p.diagnostics.toIS)
    }
    p.popScope(sigEnd)
    return BodyResult(nodeOpt = None(), scopes = p.scopes.toIS, bindings = p.bindings.toIS,
      itemRanges = p.itemRanges.toIS, regions = p.regions.toIS, diagnostics = p.diagnostics.toIS)
  }

  /** The header and extent of the item starting at `i`; for the item parser. The result's
    * diagnostics and regions are the header's, and for a `const` or `static` its node, scopes,
    * bindings, and nested items are the initializer's. */
  def itemHeadAt(stream: RustStream, i: Z, end: Z, verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): (ItemHead, BodyResult) = {
    val p = create(stream = stream, verus = verus, scopeBase = scopeBase, depth0 = depth0, limits = limits)
    val h = p.itemHead(i, end)
    return (h, BodyResult(nodeOpt = p.initNode, scopes = p.scopes.toIS, bindings = p.bindings.toIS, itemRanges = p.itemRanges.toIS,
      regions = p.regions.toIS, diagnostics = p.diagnostics.toIS))
  }

  /** Split the parameters or named fields between `open` and `close` at their commas, and where one
    * is missing before another member (which is diagnosed), so it does not hide that member. The
    * range between two adjacent commas is kept, empty, for the caller to diagnose. */
  def membersAt(stream: RustStream, open: Z, close: Z, verus: B, depth0: Z, limits: ParserLimits): (ISZ[(Z, Z)], ISZ[(Span, String)], ISZ[Region]) = {
    val p = create(stream = stream, verus = verus, scopeBase = 0, depth0 = depth0, limits = limits)
    val r = Buffer.create[(Z, Z)]()
    for (m <- stream.splitTop(open + 1, close, ",")) {
      var s = m._1
      if (m._2 <= m._1) {
        r.append(m)
      }
      while (s < m._2) {
        val (e, next) = p.memberEnd(s, m._2)
        r.append((s, e))
        if (next < m._2) {
          p.error(e, s"Expected ',', found '${p.tok(e).text}'")
          p.regions.append(Region(RegionKind.Recovered, if (next > e) stream.spanOf(e, next) else stream.spanOf(e - 1, e), "missing comma"))
        }
        s = next
      }
    }
    return (r.toIS, p.diagnostics.toIS, p.regions.toIS)
  }

  /** Diagnostics and regions for the member list at `open` (see `memberTypes`); for the item parser. */
  def memberTypesAt(stream: RustStream, open: Z, end: Z, isEnum: B, verus: B, depth0: Z, limits: ParserLimits): (ISZ[(Span, String)], ISZ[Region]) = {
    val p = create(stream = stream, verus = verus, scopeBase = 0, depth0 = depth0, limits = limits)
    p.memberTypes(open, end, isEnum)
    return (p.diagnostics.toIS, p.regions.toIS)
  }

  /** The clauses of a `#[verus_spec(…)]` attribute whose `(` is at `open`, with diagnostics and
    * regions; for the item parser. */
  def attrClausesAt(stream: RustStream, open: Z, attrClose: Z, depth0: Z, limits: ParserLimits): (ISZ[ClauseHead], ISZ[(Span, String)], ISZ[Region]) = {
    val p = create(stream = stream, verus = T, scopeBase = 0, depth0 = depth0, limits = limits)
    // the attribute's own `]` bounds the list, so an unbalanced `(` cannot run past it and an extra
    // `)` does not end it early
    val m = stream.matchIdx(open)
    val close: Z = if (m >= 0 && m + 1 == attrClose) m else attrClose
    var k = open + 1
    // named return `r =>`, or typed `r: T =>`
    if (p.tok(k).isIdentLike && p.isP(k + 1, "=>")) {
      k = k + 2
    } else if (p.tok(k).isIdentLike && p.isP(k + 1, ":")) {
      k = p.typeEnd(k + 2, close, T)
      if (p.isP(k, "=>")) {
        k = k + 1
      } else {
        p.error(k, "Expected '=>' after the named return of verus_spec")
        k = p.resync(k, close, ISZ("=>"), "verus_spec")
        k = if (k < close && p.isP(k, "=>")) k + 1 else k
      }
    }
    val (cs, _) = p.contract(k, close, F)
    return (cs, p.diagnostics.toIS, p.regions.toIS)
  }
}

@record class RustBodyParser(val stream: RustStream,
                             val verus: B,
                             var depth: Z,
                             val limits: ParserLimits,
                             val diagnostics: Buffer[(Span, String)],
                             val scopes: Buffer[Scope],
                             val bindings: Buffer[Binding],
                             val scopeStack: Buffer[Z],
                             val itemRanges: Buffer[(Z, Z, Z)],
                             val regions: Buffer[Region],
                             val scopeBase: Z,
                             /** the last `const`/`static` initializer parsed by `constHead` */
                             var initNode: Option[SyntaxNode[RustNodeKind.Type]]) {

  // ------------------------------------------------------------------ tokens

  @pure def tok(i: Z): RustToken = {
    return stream.tok(i)
  }

  @pure def isP(i: Z, s: String): B = {
    return stream.isP(i, s)
  }

  @pure def isId(i: Z, s: String): B = {
    return stream.isId(i, s)
  }

  /** `a` and `b` are adjacent (no trivia between) */
  @pure def adjacent(a: Z, b: Z): B = {
    return tok(a).span.end == tok(b).span.offset
  }

  @pure def spanOf(a: Z, b: Z): Span = {
    return stream.spanOf(a, b)
  }

  @pure def node(k: RustNodeKind.Type, a: Z, b: Z, children: ISZ[SyntaxNode[RustNodeKind.Type]]): SyntaxNode[RustNodeKind.Type] = {
    return SyntaxNode[RustNodeKind.Type](kind = k, span = spanOf(a, b), firstToken = a, endToken = b, children = children)
  }

  @pure def isOpener(i: Z): B = {
    return stream.isOpener(i)
  }

  @pure def skipTree(i: Z, limit: Z): Z = {
    return stream.skipTree(i, limit)
  }

  @pure def closeOf(i: Z, limit: Z): Z = {
    return stream.closeOf(i, limit)
  }

  @pure def isAngleOpen(k: Z): B = {
    return stream.isAngleOpen(k)
  }

  def error(i: Z, msg: String): Unit = {
    diagnostics.append((tok(i).span, msg))
  }

  /** Enter one nesting level at token `i`; false (with a diagnostic and an opaque region over the
    * token tree at `i`) when that would exceed `limits.maxNesting` (§4). */
  def enter(i: Z, end: Z): B = {
    if (depth >= limits.maxNesting) {
      error(i, s"Nesting deeper than ${limits.maxNesting}")
      regions.append(Region(RegionKind.Opaque, spanOf(i, skipTree(i, end)), "nesting limit"))
      return F
    }
    depth = depth + 1
    return T
  }

  def leave(): Unit = {
    depth = depth - 1
  }

  /** the error node returned when `enter(i, end)` refuses */
  @pure def tooDeep(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val e = skipTree(i, end)
    return (node(RustNodeKind.Error, i, e, ISZ()), e)
  }

  /** Skip from `m` to the next `,` (or `;` when `semi`) before `cl`. Skipped tokens get a
    * diagnostic (unless `quiet`: the element before them already reported one) and a recovered
    * region. */
  def skipToSep(m: Z, cl: Z, semi: B, quiet: B, what: String): Z = {
    var k = m
    while (k < cl && !isP(k, ",") && !(semi && isP(k, ";"))) {
      k = skipTree(k, cl)
    }
    if (k > m) {
      if (!quiet) {
        val sep: String = if (semi) "',' or ';'" else "','"
        error(m, s"Expected $sep in $what, found '${tok(m).text}'")
      }
      regions.append(Region(RegionKind.Recovered, spanOf(m, k), what))
    }
    return k
  }

  /** Operator spelled by adjacent punctuation starting at `i`, with its token count: `>`-led
    * operators (`>=`, `>>`, `>>=`) in every mode (the lexer splits `>`), Verus operators in Verus
    * mode; otherwise the token's own punctuation (count 1). */
  @pure def op(i: Z): (String, Z) = {
    val t = tok(i)
    if (t.kind != RustTokenKind.Punct) {
      return ("", 0)
    }
    val t1 = tok(i + 1)
    val adj1 = t1.kind == RustTokenKind.Punct && adjacent(i, i + 1)
    val t2 = tok(i + 2)
    val adj2 = adj1 && t2.kind == RustTokenKind.Punct && adjacent(i + 1, i + 2)
    if (t.text == ">") {
      if (adj1 && t1.text == ">" && adj2 && t2.text == "=") {
        return (">>=", 3)
      }
      if (adj1 && t1.text == ">") {
        return (">>", 2)
      }
      if (adj1 && t1.text == "=") {
        return (">=", 2)
      }
      return (">", 1)
    }
    if (verus) {
      if (t.text == "<=" && adj1 && t1.text == "=>") {
        return ("<==>", 2)
      }
      if (t.text == "<=" && adj1 && t1.text == "=") {
        return ("<==", 2)
      }
      if (t.text == "==" && adj1 && t1.text == ">") {
        return ("==>", 2)
      }
      if (t.text == "==" && adj1 && t1.text == "=") {
        return ("===", 2)
      }
      if (t.text == "!=" && adj1 && t1.text == "=") {
        return ("!==", 2)
      }
      if (t.text == "&&" && adj1 && t1.text == "&") {
        return ("&&&", 2)
      }
      if (t.text == "||" && adj1 && t1.text == "|") {
        return ("|||", 2)
      }
      if (t.text == "=" && adj1 && t1.text == "~" && adj2 && t2.text == "=") {
        return ("=~=", 3)
      }
      if (t.text == "!" && adj1 && t1.text == "~" && adj2 && t2.text == "=") {
        return ("!~=", 3)
      }
    }
    return (t.text, 1)
  }

  // ------------------------------------------------------------------ scopes and bindings

  def pushScope(k: ScopeKind.Type, a: Z, b: Z): Unit = {
    val id = scopeBase + scopes.size
    val parent: Z = if (scopeStack.size > 0) scopeStack.data(scopeStack.size - 1) else -1
    scopes.append(Scope(id = id, kind = k, span = spanOf(a, b), parent = parent))
    scopeStack.append(id)
  }

  /** close the current scope, extending its span to just before token `endTok` */
  def popScope(endTok: Z): Unit = {
    if (scopeStack.size > 0) {
      val id = scopeStack.data(scopeStack.size - 1)
      val ix = id - scopeBase
      if (0 <= ix && ix < scopes.size) {
        val sc = scopes.data(ix)
        val endOff: Z = if (endTok > 0) tok(endTok - 1).span.end else sc.span.end
        if (endOff > sc.span.offset) {
          scopes.data(ix) = sc(span = Span(sc.span.offset, endOff - sc.span.offset))
        }
      }
      scopeStack.len = scopeStack.size - 1
    }
  }

  @pure def currentScope: Z = {
    return if (scopeStack.size > 0) scopeStack.data(scopeStack.size - 1) else -1
  }

  /** Record the bindings of pattern node `pat` (§5.5): one per identifier pattern, walked
    * iteratively. The binding's own `mut` and a Verus `ghost`/`tracked` prefix are read from the
    * identifier pattern; `mode` applies otherwise. `self` binds only as a parameter. */
  def bindNode(pat: SyntaxNode[RustNodeKind.Type], k: BindingKind.Type, mode: String): Unit = {
    val stack = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    stack.append(pat)
    while (stack.size > 0) {
      val n = stack.data(stack.size - 1)
      stack.len = stack.size - 1
      if (n.kind == RustNodeKind.PatIdent) {
        var j = n.firstToken
        var sawRef = F
        var mutable = F
        var m = mode
        while (j < n.endToken && isPrefixWord(j) && (tok(j + 1).isIdentLike)) {
          if (isId(j, "ref")) {
            sawRef = T
          } else if (isId(j, "mut")) {
            mutable = !sawRef
          } else if (isId(j, "ghost") || isId(j, "tracked")) {
            m = tok(j).text
          }
          j = j + 1
        }
        val t = tok(j)
        if (t.isIdentLike && (t.text != "self" || k == BindingKind.Param)) {
          val c0 = conversions.String.toCis(t.text)
          val upper = c0.size > 0 && 'A' <= c0(0) && c0(0) <= 'Z'
          bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = pat.span, scope = currentScope,
            kind = k, mutable = mutable, mode = m, maybeConstant = upper && n.children.isEmpty))
        }
      }
      // children in reverse, so they are visited (and bound) in source order
      var c = n.children.size - 1
      while (c >= 0) {
        stack.append(n.children(c))
        c = c - 1
      }
    }
  }

  /** a prefix word of an identifier pattern: `ref`, `mut`, and Verus `ghost`/`tracked` */
  @pure def isPrefixWord(j: Z): B = {
    return isId(j, "ref") || isId(j, "mut") || (verus && (isId(j, "ghost") || isId(j, "tracked")))
  }

  /** A function parameter `[a, b)`: attributes, an optional Verus `tracked`, then a `self`
    * receiver (`self`, `mut self`, `&'a mut self`, `self: T`) or `pattern: type`. */
  def param(a: Z, b: Z): Unit = {
    var k = a
    while (k < b && isP(k, "#") && isP(k + 1, "[")) {
      k = skipTree(k + 1, b)
    }
    var mode: String = ""
    if (verus && (isId(k, "tracked") || isId(k, "ghost")) && k + 1 < b && !isP(k + 1, ":")) {
      mode = tok(k).text
      k = k + 1
    }
    if (isP(k, "...")) {
      // C-variadic `...` in an extern block
      return
    }
    // `&self`, `&'a self`, `&mut self`, `&'a mut self`
    var r = k
    if (isP(r, "&")) {
      r = r + 1
      if (tok(r).kind == RustTokenKind.Lifetime) {
        r = r + 1
      }
      if (isId(r, "mut")) {
        r = r + 1
      }
      if (isId(r, "self") && r + 1 == b) {
        val t = tok(r)
        bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = spanOf(k, b), scope = currentScope,
          kind = BindingKind.Param, mutable = F, mode = mode, maybeConstant = F))
        return
      }
    }
    val (pat, afterPat) = pattern(k, b, F)
    bindNode(pat, BindingKind.Param, mode)
    var m = afterPat
    if (isP(m, ":") && isP(m + 1, "...")) {
      // a named C-variadic `args: ...`
      m = m + 2
    } else if (isP(m, ":")) {
      m = requiredTypeEnd(m + 1, b)
    } else if (m >= b && pat.kind != RustNodeKind.Error && !isId(m - 1, "self")) {
      error(m, s"Expected ':' and a type after the parameter, found '${tok(m).text}'")
    }
    if (m < b && pat.kind != RustNodeKind.Error) {
      error(m, s"Unexpected '${tok(m).text}' in parameter")
      regions.append(Region(RegionKind.Recovered, spanOf(m, b), "parameter"))
    }
  }

  // ------------------------------------------------------------------ recovery

  /** skip to the end of the current statement: after a top-level `;`, or before the block's `}` or
    * the next item */
  def recoverStmt(i: Z, end: Z): Z = {
    if (i >= end) {
      return i
    }
    var k = i
    while (k < end && !isP(k, ";") && !isP(k, "}") && !startsStmt(k)) {
      k = skipTree(k, end)
    }
    if (k < end && isP(k, ";")) {
      k = k + 1
    }
    if (k <= i) {
      if (startsStmt(i)) {
        return i
      }
      k = i + 1
    }
    regions.append(Region(RegionKind.Recovered, spanOf(i, k), "statement recovery"))
    return k
  }

  /** an item or a `let` statement (not a `let` condition) starts at `k` */
  @pure def startsStmt(k: Z): B = {
    return stream.beginsItem(k, verus) || stream.beginsLet(k)
  }

  // ------------------------------------------------------------------ blocks and statements

  /** `{ stmt* }` starting at `open`, ending before `end` (one past the closer, or the limit) */
  def block(open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!enter(open, end)) {
      return tooDeep(open, end)
    }
    val close = closeOf(open, end)
    pushScope(ScopeKind.Block, open, close + 1)
    val stmts = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var i = open + 1
    while (i < close) {
      if (isP(i, "}")) {
        // the closer an unclosed struct literal in here had taken (see `structLit`)
        i = i + 1
      } else {
        val (s, next) = stmt(i, close)
        stmts.append(s)
        i = if (next > i) next else i + 1
      }
    }
    val after: Z = if (close < end) close + 1 else end
    popScope(after)
    leave()
    return (node(RustNodeKind.Block, open, after, stmts.toIS), after)
  }

  /** index past the item starting at `i`, without keeping anything else of it: the item parser
    * parses (and diagnoses) the item again from the returned range */
  def itemExtent(i: Z, end: Z): Z = {
    val (nd, ns, nb, ni, nr) = (diagnostics.len, scopes.len, bindings.len, itemRanges.len, regions.len)
    val h = itemHead(i, end)
    diagnostics.len = nd
    scopes.len = ns
    bindings.len = nb
    itemRanges.len = ni
    regions.len = nr
    return h.end
  }

  /** Recovery inside an item header (§4): skip from `k` to the next top-level token in `puncts`, a
    * `;`, or the start of the next item or statement, whichever is first; what is skipped is
    * recorded as recovered. */
  def resync(k: Z, end: Z, puncts: ISZ[String], what: String): Z = {
    var r = k
    while (r < end && !isP(r, ";") && !(tok(r).kind == RustTokenKind.Punct && ops.ISZOps(puncts).contains(tok(r).text)) &&
      !isId(r, "let") && !stream.beginsItemOrMacro(r, verus)) {
      r = skipTree(r, end)
    }
    if (r > k) {
      regions.append(Region(RegionKind.Recovered, spanOf(k, r), what))
    }
    return r
  }

  /** The index of the token in `puncts` that must be at `k`. When it is not, that is diagnosed and
    * the header resynchronizes; the result is then such a token, a `;`, or where the damaged item
    * ends. */
  def expect(k: Z, end: Z, puncts: ISZ[String], what: String): Z = {
    if (k < end && tok(k).kind == RustTokenKind.Punct && ops.ISZOps(puncts).contains(tok(k).text)) {
      return k
    }
    error(k, st"Expected ${(for (p <- puncts) yield st"'$p'", " or ")} in $what, found '${tok(k).text}'".render)
    val r = resync(k, end, puncts, what)
    if (r == k && k > 0) {
      // nothing to skip: mark the place where something is missing
      regions.append(Region(RegionKind.Recovered, spanOf(k - 1, k), what))
    }
    return r
  }

  /** index past the block at `k`, or past the `;` there, or `k` */
  @pure def pastBlockOrSemi(k: Z, end: Z): Z = {
    if (k < end && isP(k, "{")) {
      return skipTree(k, end)
    }
    return if (k < end && isP(k, ";")) k + 1 else k
  }

  @pure def pastSemi(k: Z, end: Z): Z = {
    return if (k < end && isP(k, ";")) k + 1 else k
  }

  /** index past the where clause at `k`, or `k` when there is none */
  def whereEnd(k0: Z, end: Z): Z = {
    if (!isId(k0, "where")) {
      return k0
    }
    var k = k0 + 1
    var more = T
    while (more && k < end && !isP(k, "{") && !isP(k, ";") && !isP(k, "=") && !(verus && stream.isSpecKeyword(k)) &&
      !stream.beginsItem(k, verus)) {
      val p = k
      k = stream.attrsEnd(k, end)
      k = typeEnd(k, end, F)
      if (isP(k, ":")) {
        k = boundsEnd(k + 1, end, T)
      }
      if (isP(k, ",")) {
        k = k + 1
      } else {
        more = F
      }
      if (k <= p) {
        more = F
      }
    }
    return k
  }

  /** index past the generic parameters at `k`, or `k` when there are none */
  def genericsEnd(k: Z, end: Z): Z = {
    return if (isAngleOpen(k)) genericArgs(k, end) else k
  }

  /** index past a use path `a::{b, c::*} as d` (comma-separated ones when `list`) */
  def usePathEnd(k0: Z, end: Z, list: B): Z = {
    var k = k0
    var more = T
    while (more) {
      if (isP(k, "::")) {
        k = k + 1
      }
      while (k < end && stream.namesHere(k, verus) && isP(k + 1, "::")) {
        k = k + 2
      }
      if (k < end && (stream.namesHere(k, verus) || isP(k, "*") || isP(k, "{"))) {
        if (isP(k, "{")) {
          useGroup(k, end)
        }
        k = skipTree(k, end)
      } else {
        return k
      }
      if (isId(k, "as") && stream.nameable(k + 1)) {
        k = k + 2
      }
      if (list && k < end && isP(k, ",")) {
        k = k + 1
        more = k < end && !isP(k, ";")
      } else {
        more = F
      }
    }
    return k
  }

  /** `usePathEnd` of a path that must be there; only its absence before the `;` is diagnosed here */
  def requiredUsePath(k: Z, end: Z, list: B): Z = {
    val e = usePathEnd(k, end, list)
    if ((e <= k || isP(e - 1, "::")) && isP(e, ";")) {
      error(e, "Expected a path, found ';'")
    }
    return e
  }

  /** check the elements of the closed use group `{…}` at `open` */
  def useGroup(open: Z, end: Z): Unit = {
    val close = stream.matchIdx(open)
    if (close < 0 || close >= end || !enter(open, end)) {
      return
    }
    for (r <- stream.splitTop(open + 1, close, ",")) {
      val e = usePathEnd(r._1, r._2, F)
      val missing = e <= r._1 || isP(e - 1, "::")
      if (missing || e < r._2) {
        val expected: String = if (missing) "a path" else "','"
        error(e, s"Expected $expected in a use group, found '${tok(e).text}'")
        if (e < r._2) {
          regions.append(Region(RegionKind.Recovered, spanOf(e, r._2), "use group"))
        }
      }
    }
    leave()
  }

  /** The clauses of a signature or constant (`macroForm`) or of a `#[verus_spec(…)]` attribute, and
    * the index after them. Where something else precedes a clause keyword (a misspelled or missing
    * first one), that is diagnosed and the clauses continue there, so one bad word does not drop the
    * rest of the contract. An attribute holds nothing but clauses. */
  def contract(k0: Z, limit: Z, macroForm: B): (ISZ[ClauseHead], Z) = {
    val r = Buffer.create[ClauseHead]()
    var k = k0
    var more = T
    while (more) {
      val (cs, e) = clauseHeads(k, limit, macroForm, macroForm)
      for (c <- cs) {
        r.append(c)
      }
      k = e
      var j = k
      while (j < limit && !stream.isSpecKeyword(j) &&
        !(macroForm && (isP(j, "{") || isP(j, ";") || isP(j, "=") || isId(j, "let") || stream.beginsItem(j, verus)))) {
        j = skipTree(j, limit)
      }
      more = j > k && j < limit && stream.isSpecKeyword(j)
      if (j > k && (more || !macroForm)) {
        val what: String = if (macroForm) "contract" else "verus_spec"
        error(k, s"Unexpected '${tok(k).text}' in $what")
        regions.append(Region(RegionKind.Recovered, spanOf(k, j), what))
        k = j
      }
    }
    return (r.toIS, k)
  }

  /** The first token after `i`, before `limit` and the end of its clause, that starts another entry
    * because a GUMBO id comment precedes it, or `limit`. A label after a comma counts inside
    * parentheses and unclosed groups too: a closer is missing there, and the entry must not take the
    * labelled ones after it along. So does a clause keyword after a comma, unless a closure, which may
    * have a contract, is before it. */
  @pure def nextLabel(i: Z, limit: Z): Z = {
    // open parentheses, and unclosed openers of any kind
    var parens: Z = 0
    var unclosed: Z = 0
    var sawClosure = F
    var j = i
    while (j < limit) {
      if (j > i) {
        if (stream.isSpecKeyword(j)) {
          return if (parens + unclosed > 0 && !sawClosure && isP(j - 1, ",")) j else limit
        }
        if (isP(j, ";") || itemInClause(j)) {
          return limit
        }
        if (stream.gumboLabel(j) && (if (parens + unclosed > 0) isP(j - 1, ",") else !labelContinues(j))) {
          return j
        }
      }
      if ((isId(j, "forall") || isId(j, "exists") || isId(j, "choose")) && isP(j + 1, "|")) {
        // the bound variables of a quantifier
        j = j + 2
        while (j < limit && !isP(j, "|") && !isP(j, ";") && !stream.gumboLabel(j) && !stream.isSpecKeyword(j) && !itemInClause(j)) {
          j = j + 1
        }
        j = if (j < limit && isP(j, "|")) j else j - 1
      } else if (isP(j, "|") || isP(j, "||")) {
        sawClosure = T
      }
      if (isOpener(j) && stream.matchIdx(j) < 0) {
        unclosed = unclosed + 1
        j = j + 1
      } else if (isP(j, "(")) {
        parens = parens + 1
        j = j + 1
      } else if (isP(j, ")")) {
        parens = if (parens > 0) parens - 1 else 0
        j = j + 1
      } else {
        j = if (isOpener(j)) skipTree(j, limit) else j + 1
      }
    }
    return limit
  }

  /** a `)` or `]`: at the level of a clause list, its opener is missing or an earlier one took it */
  @pure def straysInClause(k: Z): B = {
    return isP(k, ")") || isP(k, "]")
  }

  /** Whether the labelled token `j` continues the entry it is in: an operand is missing before it
    * (`a && // guarantee g`, then `b`), or it is an operator. The label is then inside that entry (§5.4
    * recognizes id comments anywhere), which is its own when it has no other. */
  @pure def labelContinues(j: Z): B = {
    if (isP(j - 1, ",")) {
      return F
    }
    val t = tok(j)
    val operand = isP(j, "(") || isP(j, "[") || (isP(j, "!") && !negatedWord(j)) || isLiteral(t) || t.kind == RustTokenKind.RawIdent ||
      (t.kind == RustTokenKind.Ident && !(t.text == "as" || t.text == "is" || t.text == "has" || t.text == "matches" || t.text == "else" || t.text == "in"))
    return stream.expectsOperand(j) || !operand
  }

  /** The clauses starting at `k0`, up to `limit`, and the index after them (§5.3). Entries of the
    * list-shaped clauses are expressions (struct literals excluded, as in Verus); clauses with their
    * own grammar (`RustItemParser.listClauses`) are scanned until Phase 2. In the macro form the body
    * follows: a block is an entry only in item context and when a comma follows it. The start of an item
    * ends the clauses in either form: its predecessor lost its body. A GUMBO id comment starts an
    * entry, so a comma missing before one is diagnosed and both entries are kept. An entry that does
    * not parse ends at the next separator after what was parsed of it, so no token is parsed twice. */
  def clauseHeads(k0: Z, limit: Z, macroForm: B, itemContext: B): (ISZ[ClauseHead], Z) = {
    val clauses = Buffer.create[ClauseHead]()
    var k = k0
    while (k < limit && stream.isSpecKeyword(k)) {
      val kw = k
      val w = tok(k).text
      k = k + 1
      if (w == "by" || w == "atomically") {
        // prover `by(…)`; atomic spec `atomically (…) { … }`
        while (k < limit && isOpener(k)) {
          k = skipTree(k, limit)
        }
      } else {
        val isList = ops.ISZOps(RustItemParser.listClauses).contains(w)
        val entries = Buffer.create[(Z, Z)]()
        // the next entry that has a label, looked up once
        var bound = k
        var more = T
        while (more && k < limit && !stream.isSpecKeyword(k) && !(macroForm && isP(k, ";")) && !isBodyStart(k, limit, macroForm, itemContext) &&
          !itemInClause(k)) {
          if (isP(k, ",") || isP(k, ";") || straysInClause(k)) {
            error(k, s"Expected a clause entry, found '${tok(k).text}'")
            regions.append(Region(RegionKind.Recovered, spanOf(k, k + 1), "clause entry"))
            k = k + 1
          } else {
            val start = k
            if (bound <= start) {
              bound = nextLabel(start, limit)
            }
            val nd = diagnostics.len
            if (isList) {
              val (_, e) = expr(k, bound, 0, T)
              val ok = e >= bound || isP(e, ",") || isP(e, ";") || straysInClause(e) || stream.isSpecKeyword(e) || (macroForm && isP(e, "{")) || itemInClause(e)
              if (diagnostics.len == nd && ok) {
                k = e
              } else {
                if (diagnostics.len == nd) {
                  error(e, s"Unexpected '${tok(e).text}' in a clause entry")
                }
                val from: Z = if (e > start) e else start
                k = scanEntry(start, from, bound, macroForm, itemContext)
                if (k > from) {
                  regions.append(Region(RegionKind.Recovered, spanOf(from, k), "clause entry"))
                }
              }
            } else {
              k = scanEntry(start, start, bound, macroForm, itemContext)
            }
            if (k > start) {
              entries.append((start, k))
            }
            if (k < limit && isP(k, ",")) {
              k = k + 1
            } else if (k > start && k == bound && k < limit) {
              // (after a `,` inside an unclosed group, which is diagnosed as such)
              if (diagnostics.len == nd && !isP(k - 1, ",")) {
                error(k, s"Expected ',' before the next clause entry, found '${tok(k).text}'")
              }
              regions.append(Region(RegionKind.Recovered, spanOf(k - 1, k), "missing comma"))
            } else if (k < limit && (straysInClause(k) || (!macroForm && isP(k, ";")))) {
              error(k, s"Expected ',' after a clause entry, found '${tok(k).text}'")
              regions.append(Region(RegionKind.Recovered, spanOf(k, k + 1), "clause entry"))
              k = if (isP(k + 1, ",") && k + 1 < limit) k + 2 else k + 1
            } else {
              more = F
            }
          }
        }
        clauses.append(ClauseHead(keyword = kw, entries = entries.toIS))
      }
    }
    return (clauses.toIS, k)
  }

  /** the item's body starts at `k`, after clauses in the macro form: a block that no comma follows */
  @pure def isBodyStart(k: Z, limit: Z, macroForm: B, itemContext: B): B = {
    return macroForm && isP(k, "{") && !(itemContext && skipTree(k, limit) < limit && isP(skipTree(k, limit), ","))
  }

  /** an item starts at `k` inside a clause list, where no type can (so `impl` does too) */
  @pure def itemInClause(k: Z): B = {
    return stream.beginsItem(k, verus)
  }

  /** The end of a clause entry that is not (or does not parse as) an expression: a token scan to the
    * next top-level `,`, `;`, stray closer, clause keyword, item, or (macro form) the body's `{` at or after `from`,
    * which is as far as the entry did parse. A `{` after an operator or a control keyword continues the
    * entry. */
  @pure def scanEntry(start: Z, from: Z, limit: Z, macroForm: B, itemContext: B): Z = {
    var k = start
    var pendingCtl: Z = 0
    while (k < limit) {
      val t = tok(k)
      if (k >= from && (isP(k, ",") || isP(k, ";") || straysInClause(k) || itemInClause(k))) {
        return k
      }
      if (k >= from && k > start && stream.isSpecKeyword(k) && t.text != "by" && t.text != "with") {
        return k
      }
      if (macroForm && isP(k, "{")) {
        val prev = tok(k - 1)
        val continues = k < from || (k == start && !isBodyStart(k, limit, macroForm, itemContext)) || (k > start && (pendingCtl > 0 ||
          (prev.kind == RustTokenKind.Punct && !(prev.text == ")" || prev.text == "]" || prev.text == "}" || prev.text == "?" || prev.text == "@" || prev.text == ">")) ||
          (prev.kind == RustTokenKind.Ident && (prev.text == "else" || prev.text == "unsafe" || prev.text == "loop" || prev.text == "proof"))))
        if (!continues) {
          return k
        }
        if (pendingCtl > 0) {
          pendingCtl = pendingCtl - 1
        }
      } else if (t.kind == RustTokenKind.Ident && (t.text == "if" || t.text == "match" || t.text == "while" || t.text == "for")) {
        pendingCtl = pendingCtl + 1
      }
      k = skipTree(k, limit)
    }
    return k
  }

  /** The header and extent of the item starting at `i` (§5.2, §5.3), used for items at every level.
    * It follows the grammar of each item kind; where a required part is missing it is diagnosed, and
    * the item ends at the first of its own terminator and the next item (`RustStream.beginsItem`),
    * so a damaged item never swallows its successor (§4). The result always advances. */
  def itemHead(i: Z, end: Z): ItemHead = {
    val attrs = Buffer.create[(Z, Z)]()
    var k = i
    var n = stream.attrEnd(k, end)
    while (n > k) {
      attrs.append((k, n))
      k = n
      n = stream.attrEnd(k, end)
    }
    val visStart = k
    k = stream.visEnd(k, end)
    val vis = (visStart, k)
    val quals = Buffer.create[(Z, Z)]()
    n = stream.qualifierEnd(k, verus, end)
    while (n > k) {
      quals.append((k, n))
      k = n
      n = stream.qualifierEnd(k, verus, end)
    }
    val none: (Z, Z) = (k, k)
    val h = ItemHead(kind = RustItemKind.Error, verusBlock = F, attrs = attrs.toIS, vis = vis, quals = quals.toIS, keyword = k,
      name = -1, paramsOpen = -1, paramsClose = -1, ret = none, clauses = ISZ(), implTrait = none, implSelf = none, bodyOpen = -1, init = none,
      end = if (k > i) k else i + 1)
    if (k >= end) {
      return h
    }
    val t = tok(k)
    if (isP(k, "{") && quals.size > 0) {
      return h(kind = RustItemKind.ExternBlock, bodyOpen = k, end = skipTree(k, end))
    }
    if (t.kind == RustTokenKind.Ident) {
      val w = t.text
      if (w == "fn") {
        return fnHead(h, end)
      } else if (w == "struct" || w == "enum" || (w == "union" && tok(k + 1).isIdentLike)) {
        return adtHead(h, end)
      } else if (w == "trait") {
        return traitHead(h, end)
      } else if (w == "impl") {
        return implHead(h, end)
      } else if (w == "mod") {
        val (named, e) = nameAfter(h(kind = RustItemKind.Module), end)
        if (named.name < 0) {
          return named
        }
        val b = expect(e, end, ISZ("{", ";"), "module")
        return named(bodyOpen = if (b < end && isP(b, "{")) b else -1, end = pastBlockOrSemi(b, end))
      } else if (w == "use") {
        val e = expect(requiredUsePath(k + 1, end, F), end, ISZ(";"), "use declaration")
        return h(kind = RustItemKind.Use, end = pastSemi(e, end))
      } else if (w == "extern" && isId(k + 1, "crate")) {
        if (isP(k + 2, ";")) {
          error(k + 2, "Expected a crate name, found ';'")
        }
        val a: Z = if (stream.nameable(k + 2)) k + 3 else k + 2
        val b: Z = if (isId(a, "as") && stream.nameable(a + 1)) a + 2 else a
        return h(kind = RustItemKind.ExternCrate, end = pastSemi(expect(b, end, ISZ(";"), "extern crate"), end))
      } else if (w == "broadcast" && isId(k + 1, "use")) {
        val e = expect(requiredUsePath(k + 2, end, T), end, ISZ(";"), "broadcast use")
        return h(kind = RustItemKind.BroadcastUse, end = pastSemi(e, end))
      } else if (w == "broadcast" && isId(k + 1, "group")) {
        val (named, e) = nameAfter(h(kind = RustItemKind.BroadcastGroup, keyword = k + 1), end)
        if (named.name < 0) {
          return named
        }
        return named(end = pastBlockOrSemi(expect(e, end, ISZ("{"), "broadcast group"), end))
      } else if (w == "const" || w == "static") {
        return constHead(h, end)
      } else if (w == "type") {
        return typeAliasHead(h, end)
      } else if (w == "assume_specification") {
        return assumeSpecHead(h, end)
      } else if (w == "verus" && isP(k + 1, "!") && isP(k + 2, "{")) {
        return h(verusBlock = T, bodyOpen = k + 2, end = skipTree(k + 2, end))
      } else if (w == "macro_rules" && isP(k + 1, "!")) {
        if (!(stream.nameable(k + 2) && isOpener(k + 3))) {
          error(k + 2, s"Expected a name and rules in macro_rules, found '${tok(k + 2).text}'")
          return h(end = pastBlockOrSemi(resync(k + 2, end, ISZ("{"), "macro_rules"), end))
        }
        return h(kind = RustItemKind.MacroRules, name = k + 2, end = pastSemi(skipTree(k + 3, end), end))
      }
    }
    // macro invocation `path!(…)` / `path! { … }`
    val bang = stream.macroBang(k)
    if (bang >= 0 && isId(bang - 1, "verus") && isP(bang + 1, "{")) {
      // `vstd::prelude::verus! { … }`
      return h(verusBlock = T, bodyOpen = bang + 1, end = skipTree(bang + 1, end))
    }
    if (bang >= 0 && isOpener(bang + 1)) {
      return h(kind = RustItemKind.MacroCall, name = bang - 1, end = pastSemi(skipTree(bang + 1, end), end))
    }
    // not an item: skip to the next one, or past the next `;`
    error(k, s"Expected an item, found '${tok(k).text}'")
    var r = skipTree(k, end)
    while (r < end && !isP(r - 1, ";") && !stream.beginsItemOrMacro(r, verus)) {
      r = skipTree(r, end)
    }
    regions.append(Region(RegionKind.Recovered, spanOf(i, r), "item recovery"))
    return h(end = r)
  }

  /** `h` with the name after its keyword, and the index after it. Without a name, that is diagnosed,
    * and `h` becomes an error item that ends at its block, its `;`, or the next item. */
  def nameAfter(h: ItemHead, end: Z): (ItemHead, Z) = {
    val n = h.keyword + 1
    if (n < end && stream.namesHere(n, verus)) {
      return (h(name = n, end = n + 1), n + 1)
    }
    error(n, s"Expected a name after '${tok(h.keyword).text}', found '${tok(n).text}'")
    regions.append(Region(RegionKind.Recovered, spanOf(h.keyword, n), "item without a name"))
    val e = pastBlockOrSemi(resync(n, end, ISZ("{"), "item without a name"), end)
    return (h(kind = RustItemKind.Error, end = if (e > n) e else n), e)
  }

  def fnHead(h0: ItemHead, end: Z): ItemHead = {
    val (h, e) = nameAfter(h0(kind = RustItemKind.Fn), end)
    if (h.name < 0) {
      return h
    }
    var k = genericsEnd(e, end)
    var paramsOpen: Z = -1
    var paramsClose: Z = -1
    if (k < end && isP(k, "(")) {
      paramsOpen = k
      if (stream.matchIdx(k) >= 0) {
        paramsClose = closeOf(k, end)
        k = skipTree(k, end)
      } else {
        // unclosed (diagnosed once for the file): the parameters stop before the rest of the header
        val stop = closeOf(k, end)
        k = k + 1
        while (k < stop && !isP(k, "->") && !isP(k, "{") && !isP(k, ";") && !isId(k, "where") && !(verus && stream.isSpecKeyword(k))) {
          k = skipTree(k, stop)
        }
        paramsClose = k
      }
    } else {
      error(k, s"Expected '(' after function name '${tok(h.name).text}', found '${tok(k).text}'")
    }
    var ret: (Z, Z) = (k, k)
    if (k < end && isP(k, "->")) {
      ret = (k + 1, returnTypeEnd(k + 1, end, T))
      k = ret._2
    }
    k = whereEnd(k, end)
    var clauses = ISZ[ClauseHead]()
    if (verus) {
      val (cs, afterSpecs) = contract(k, end, T)
      clauses = cs
      k = afterSpecs
    }
    k = expect(k, end, ISZ("{", ";"), "function")
    return h(paramsOpen = paramsOpen, paramsClose = paramsClose, ret = ret, clauses = clauses, bodyOpen = if (k < end && isP(k, "{")) k else -1,
      end = pastBlockOrSemi(k, end))
  }

  def adtHead(h0: ItemHead, end: Z): ItemHead = {
    val w = tok(h0.keyword).text
    val kd: RustItemKind.Type = if (w == "enum") RustItemKind.Enum else if (w == "union") RustItemKind.Union else RustItemKind.Struct
    val (h, e) = nameAfter(h0(kind = kd), end)
    if (h.name < 0) {
      return h
    }
    var k = whereEnd(genericsEnd(e, end), end)
    val isStruct = kd == RustItemKind.Struct
    k = expect(k, end, if (isStruct) ISZ("{", "(", ";") else ISZ("{"), "type definition")
    if (isStruct && k < end && isP(k, "(")) {
      val semi = expect(whereEnd(skipTree(k, end), end), end, ISZ(";"), "tuple struct")
      return h(bodyOpen = k, end = pastSemi(semi, end))
    }
    if (k < end && isP(k, "{")) {
      // an unclosed member list ends before the next item
      return h(bodyOpen = k, end = if (stream.matchIdx(k) >= 0) skipTree(k, end) else memberClose(k, end))
    }
    return h(end = pastSemi(k, end))
  }

  def traitHead(h0: ItemHead, end: Z): ItemHead = {
    val (h, e) = nameAfter(h0(kind = RustItemKind.Trait), end)
    if (h.name < 0) {
      return h
    }
    var k = genericsEnd(e, end)
    // supertraits, or a trait alias's bounds
    if (k < end && (isP(k, ":") || isP(k, "="))) {
      k = boundsEnd(k + 1, end, T)
    }
    k = expect(whereEnd(k, end), end, ISZ("{", ";"), "trait")
    return h(bodyOpen = if (k < end && isP(k, "{")) k else -1, end = pastBlockOrSemi(k, end))
  }

  def implHead(h: ItemHead, end: Z): ItemHead = {
    var k = h.keyword + 1
    // generics, unless the `<` starts a qualified self type `<T as Tr>::A` (as syn decides)
    if (isP(k, "<") && (isP(k + 1, ">") || isP(k + 1, "#") || tok(k + 1).kind == RustTokenKind.Lifetime || isId(k + 1, "const") ||
      (tok(k + 1).isIdentLike && (isP(k + 2, ">") || isP(k + 2, ",") || isP(k + 2, ":") || isP(k + 2, "="))) || stream.angleIdx(k) < 0)) {
      k = genericArgs(k, end)
    }
    if (isId(k, "const") && !stream.beginsItem(k, verus)) {
      k = k + 1
    }
    if (isP(k, "!") && !isP(k + 1, "{")) {
      // a negative impl, rather than one for the never type
      k = k + 1
    }
    // neither type can itself be an `impl`, so one there is the next item
    var first: (Z, Z) = (k, if (stream.beginsItem(k, verus)) k else typeEnd(k, end, T))
    var implTrait: (Z, Z) = (k, k)
    k = first._2
    if (first._2 <= first._1) {
      error(k, s"Expected a type after 'impl', found '${tok(k).text}'")
    }
    if (k < end && isId(k, "for")) {
      implTrait = first
      first = (k + 1, if (stream.beginsItem(k + 1, verus)) k + 1 else typeEnd(k + 1, end, T))
      k = first._2
      if (first._2 <= first._1) {
        error(k, s"Expected a type after 'for', found '${tok(k).text}'")
      }
    }
    k = expect(whereEnd(k, end), end, ISZ("{"), "impl")
    return h(kind = RustItemKind.Impl, implTrait = implTrait, implSelf = first, bodyOpen = if (k < end && isP(k, "{")) k else -1,
      end = pastBlockOrSemi(k, end))
  }

  /** `const`/`static` items: `name: T = e;`, `name: T;`, or Verus `name: T ensures … { … }` */
  def constHead(h0: ItemHead, end: Z): ItemHead = {
    val isStatic = isId(h0.keyword, "static")
    val kw: Z = if (isStatic && isId(h0.keyword + 1, "mut")) h0.keyword + 1 else h0.keyword
    val (h1, e) = nameAfter(h0(kind = if (isStatic) RustItemKind.Static else RustItemKind.Const, keyword = kw), end)
    val h = h1(keyword = h0.keyword)
    if (h.name < 0) {
      return h
    }
    var k = genericsEnd(e, end)
    if (k < end && isP(k, ":")) {
      val (_, afterTy) = typ(k + 1, end, T)
      k = afterTy
    } else {
      error(k, s"Expected ':' and a type after constant name '${tok(h.name).text}', found '${tok(k).text}'")
    }
    var clauses = ISZ[ClauseHead]()
    if (verus) {
      val (cs, afterSpecs) = contract(k, end, T)
      clauses = cs
      k = afterSpecs
    }
    if (clauses.nonEmpty) {
      k = expect(k, end, ISZ("{", ";"), "constant")
      if (k < end && isP(k, "{")) {
        val (body, afterBody) = block(k, end)
        initNode = Some(body)
        return h(clauses = clauses, bodyOpen = k, init = (k, afterBody), end = pastSemi(afterBody, end))
      }
      return h(clauses = clauses, end = pastSemi(k, end))
    }
    var init: (Z, Z) = (k, k)
    if (k < end && isP(k, "=")) {
      val (initExpr, afterInit) = expr(k + 1, end, 0, F)
      initNode = Some(initExpr)
      init = (k + 1, afterInit)
      k = afterInit
    }
    return h(init = init, end = pastSemi(expect(k, end, ISZ(";"), "constant"), end))
  }

  def typeAliasHead(h0: ItemHead, end: Z): ItemHead = {
    val (h, e) = nameAfter(h0(kind = RustItemKind.TypeAlias), end)
    if (h.name < 0) {
      return h
    }
    var k = genericsEnd(e, end)
    if (k < end && isP(k, ":")) {
      k = boundsEnd(k + 1, end, T)
    }
    k = whereEnd(k, end)
    if (k < end && isP(k, "=")) {
      val (_, afterTy) = typ(k + 1, end, T)
      k = whereEnd(afterTy, end)
    }
    return h(end = pastSemi(expect(k, end, ISZ(";"), "type alias"), end))
  }

  /** the closer of a type's member list at `open`; when it is missing, the next item (members never
    * contain one) */
  @pure def memberClose(open: Z, end: Z): Z = {
    if (stream.matchIdx(open) >= 0 || isP(open, "(")) {
      return closeOf(open, end)
    }
    var k = open + 1
    while (k < end && !stream.beginsItem(k, verus)) {
      k = skipTree(k, end)
    }
    return k
  }

  /** The end of the member starting at `a` (a receiver, or `[attrs] … pattern: T`), and the start of
    * the next one when no comma separates them; both are `b` otherwise. */
  def memberEnd(a: Z, b: Z): (Z, Z) = {
    var e = receiverEnd(a, b)
    if (e <= a || isP(e, ":")) {
      val colon = stream.findPunct(a, b, ":")
      if (colon >= b) {
        return (b, b)
      }
      if (beginsMember(colon + 1, b)) {
        // the type is missing too
        return (colon + 1, colon + 1)
      }
      val (nd, nr) = (diagnostics.len, regions.len)
      e = typeEnd(colon + 1, b, T)
      diagnostics.len = nd
      regions.len = nr
      if (e <= colon + 1) {
        return (b, b)
      }
    }
    var k = e
    while (k < b) {
      val p = memberPrefixEnd(k, b)
      if (namesMember(p, b)) {
        return (e, k)
      }
      // no member starts inside these prefix words either: they end at the same token
      val n = skipTree(k, b)
      k = if (p > n) p else n
    }
    return (b, b)
  }

  /** index past the receiver at `a` (`self`, `mut self`, `&'a mut self`, `tracked self`), or `a` */
  @pure def receiverEnd(a: Z, b: Z): Z = {
    var k = stream.attrsEnd(a, b)
    if (verus && (isId(k, "tracked") || isId(k, "ghost"))) {
      k = k + 1
    }
    if (isP(k, "&")) {
      k = k + 1
      if (tok(k).kind == RustTokenKind.Lifetime) {
        k = k + 1
      }
    }
    if (isId(k, "mut")) {
      k = k + 1
    }
    return if (k < b && isId(k, "self") && !isP(k + 1, "::")) k + 1 else a
  }

  /** whether a parameter or named field starts at `k`: attributes, visibility, a mode, or a simple
    * pattern, and then a `:` */
  @pure def beginsMember(k: Z, b: Z): B = {
    return namesMember(memberPrefixEnd(k, b), b)
  }

  /** index past the attributes, visibility, modes, and pattern prefixes at `k` */
  @pure def memberPrefixEnd(k: Z, b: Z): Z = {
    var j = stream.visEnd(stream.attrsEnd(k, b), b)
    while (j < b && (isP(j, "&") || (isPrefixWord(j) && !isP(j + 1, ":")))) {
      j = j + 1
    }
    return j
  }

  /** a name or a parenthesized pattern is at `j`, and then a `:` */
  @pure def namesMember(j: Z, b: Z): B = {
    if (isP(j, "(") && j < b) {
      val after = skipTree(j, b)
      return after < b && isP(after, ":")
    }
    return j + 1 < b && stream.nameable(j) && isP(j + 1, ":")
  }

  /** Check the types in a struct's, union's, or enum's member list whose opener is at `open`, so
    * damage there is diagnosed like damage in a signature (§4). */
  def memberTypes(open: Z, end: Z, isEnum: B): Unit = {
    val close = memberClose(open, end)
    var ranges: ISZ[(Z, Z)] = ISZ()
    if (!isEnum && isP(open, "{")) {
      val (rs, ds, gs) = RustBodyParser.membersAt(stream = stream, open = open, close = close, verus = verus, depth0 = depth, limits = limits)
      ranges = rs
      for (d <- ds) {
        diagnostics.append(d)
      }
      for (g <- gs) {
        regions.append(g)
      }
    } else {
      ranges = stream.splitTop(open + 1, close, ",")
    }
    for (r <- ranges if r._2 <= r._1) {
      error(r._1, s"Expected a member declaration, found '${tok(r._1).text}'")
    }
    for (r <- ranges if r._2 > r._1) {
      var k = stream.visEnd(stream.attrsEnd(r._1, r._2), r._2)
      if (isEnum) {
        if (stream.nameable(k)) {
          k = k + 1
        } else {
          error(k, s"Expected a variant name, found '${tok(k).text}'")
        }
        if (k < r._2 && (isP(k, "(") || isP(k, "{"))) {
          memberTypes(k, r._2, F)
          k = skipTree(k, r._2)
        }
      } else {
        if ((isId(k, "ghost") || isId(k, "tracked") || isId(k, "exec")) && k + 1 < r._2 && !isP(k + 1, ":") && !isP(k + 1, "::") && !isAngleOpen(k + 1)) {
          k = k + 1
        }
        if (isP(open, "{")) {
          if (stream.nameable(k) && isP(k + 1, ":")) {
            k = k + 2
          } else {
            error(k, s"Expected a field name and ':', found '${tok(k).text}'")
            k = k + 1
          }
        }
        val (_, e) = typ(k, r._2, T)
        k = e
      }
      if (isEnum && k < r._2 && isP(k, "=")) {
        // a discriminant
        k = constExprEnd(k + 1, r._2)
      }
      if (k < r._2) {
        error(k, s"Unexpected '${tok(k).text}' in a member declaration")
        regions.append(Region(RegionKind.Recovered, spanOf(k, r._2), "member declaration"))
      }
    }
  }

  /** Verus `assume_specification<G>[ path ](params) -> T where … requires … ensures …;` */
  def assumeSpecHead(h: ItemHead, end: Z): ItemHead = {
    var k = genericsEnd(h.keyword + 1, end)
    k = expect(k, end, ISZ("["), "assume_specification")
    var paramsOpen: Z = -1
    var paramsClose: Z = -1
    var ret: (Z, Z) = (k, k)
    var clauses = ISZ[ClauseHead]()
    if (k < end && isP(k, "[")) {
      k = skipTree(k, end)
      if (k < end && isP(k, "(")) {
        paramsOpen = k
        paramsClose = closeOf(k, end)
        k = skipTree(k, end)
      }
      if (k < end && isP(k, "->")) {
        ret = (k + 1, returnTypeEnd(k + 1, end, T))
        k = ret._2
      }
      k = whereEnd(k, end)
      val (cs, afterSpecs) = contract(k, end, T)
      clauses = cs
      k = expect(afterSpecs, end, ISZ(";"), "assume_specification")
    }
    return h(kind = RustItemKind.AssumeSpecification, paramsOpen = paramsOpen, paramsClose = paramsClose, ret = ret, clauses = clauses, end = pastSemi(k, end))
  }

  /** a statement starting with an expression that ends at its block (Rust's earlier boundary rule,
    * syn `parse_with_earlier_boundary_rule`): `if`, `match`, loops, blocks, `unsafe`/`const` blocks,
    * labeled ones, and Verus `proof` blocks */
  @pure def startsBlockLike(i: Z): B = {
    val t = tok(i)
    if (t.isPunct("{")) {
      return T
    }
    if (t.kind == RustTokenKind.Lifetime && isP(i + 1, ":")) {
      return T
    }
    if (t.kind != RustTokenKind.Ident) {
      return F
    }
    val w = t.text
    return w == "if" || w == "match" || w == "while" || w == "loop" || (w == "for" && closureBar(i, toksEnd) < 0) ||
      ((w == "unsafe" || w == "const" || (verus && w == "proof")) && isP(i + 1, "{"))
  }

  @pure def toksEnd: Z = {
    return stream.toks.tokens.size
  }

  def stmt(i0: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (isP(i0, "#") && isP(i0 + 1, "!") && stream.attrEnd(i0, end) > i0) {
      // an inner attribute of the block; an item or statement may follow it
      val e = stream.attrEnd(i0, end)
      return (node(RustNodeKind.EmptyStmt, i0, e, ISZ()), e)
    }
    if (stream.beginsItem(i0, verus)) {
      val e = itemExtent(i0, end)
      itemRanges.append((i0, e, depth))
      return (node(RustNodeKind.ItemStmt, i0, e, ISZ()), e)
    }
    // outer attributes on statements
    val i = stream.attrsEnd(i0, end)
    if (i >= end) {
      return (node(RustNodeKind.EmptyStmt, i0, end, ISZ()), end)
    }
    if (isP(i, ";")) {
      return (node(RustNodeKind.EmptyStmt, i0, i + 1, ISZ()), i + 1)
    }
    if (isId(i, "let") || (verus && (isId(i, "ghost") || isId(i, "tracked")) && isId(i + 1, "let"))) {
      return letStmt(i0, if (isId(i, "let")) i else i + 1, end)
    }
    // `m! { … }` is a whole statement, unless `.` or `?` continues it
    val bang = stream.macroBang(i)
    val braceMacro = bang >= 0 && isP(bang + 1, "{")
    val (e, next) = boundaryExpr(i, end, braceMacro)
    if (e.kind == RustNodeKind.Error) {
      val r = recoverStmt(next, end)
      return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
    }
    if (next < end && isP(next, ";")) {
      return (node(RustNodeKind.ExprStmt, i0, next + 1, ISZ(e)), next + 1)
    }
    if (next >= end || isP(next, "}") || (if (braceMacro) e.kind == RustNodeKind.MacroCall else startsBlockLike(i) && isBlockLike(e.kind))) {
      return (node(RustNodeKind.ExprStmt, i0, next, ISZ(e)), next)
    }
    error(next, s"Expected ';' or '}' after expression, found '${tok(next).text}'")
    val r = recoverStmt(next, end)
    return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
  }

  /** An expression under Rust's earlier boundary rule (a statement, or a match-arm body): one that
    * starts with a block-like expression (or, as a statement, a macro with braces) ends after it unless `.`, `?`, or (Verus) `->` continues
    * it, so `true => {} (false) => {}` is two arms, not a call. */
  def boundaryExpr(i0: Z, end: Z, braceMacro: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val i = stream.attrsEnd(i0, end)
    if (!braceMacro && !startsBlockLike(i)) {
      return expr(i, end, 0, F)
    }
    if (!enter(i, end)) {
      return tooDeep(i, end)
    }
    val (e0, next0) = primary(i, end, F)
    var e = e0
    var next = next0
    if ((isP(next, ".") || isP(next, "?") || (verus && isP(next, "->"))) && e.kind != RustNodeKind.Error) {
      val (pe, afterP) = postfix(e, next, end, F)
      val (full, afterFull) = exprFrom(pe, afterP, end, 0, F)
      e = full
      next = afterFull
    }
    leave()
    return (e, next)
  }

  /** Kinds that end a statement or arm without a separator when they start it (`startsBlockLike`). */
  @pure def isBlockLike(k: RustNodeKind.Type): B = {
    return k == RustNodeKind.Block || k == RustNodeKind.If || k == RustNodeKind.Match || k == RustNodeKind.While ||
      k == RustNodeKind.Loop || k == RustNodeKind.For || k == RustNodeKind.BlockExpr
  }

  def letStmt(i0: Z, letIdx: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    var kids = ISZ[SyntaxNode[RustNodeKind.Type]]()
    // Verus `let ghost p` / `let tracked p` with any pattern; the word is a name only where a pattern ends
    val m = letIdx + 2
    val patStart: Z = if (verus && (isId(letIdx + 1, "ghost") || isId(letIdx + 1, "tracked")) &&
      !(isP(m, "=") || isP(m, ":") || isP(m, "::") || isP(m, ";") || isP(m, "@") || isP(m, "|"))) m else letIdx + 1
    val (pat, afterPat) = pattern(patStart, end, T)
    kids = kids :+ pat
    var i = afterPat
    if (isP(i, ":")) {
      val (ty, afterTy) = typ(i + 1, end, T)
      kids = kids :+ ty
      i = afterTy
    }
    if (isP(i, "=")) {
      val (init, afterInit) = expr(i + 1, end, 0, F)
      kids = kids :+ init
      i = afterInit
      if (isId(i, "else") && isP(i + 1, "{")) {
        val (els, afterElse) = block(i + 1, end)
        kids = kids :+ els
        i = afterElse
      }
    }
    // the pattern's bindings are visible after the initializer
    val mode: String =
      if (patStart > letIdx + 1) tok(letIdx + 1).text
      else if (letIdx > i0 && (isId(letIdx - 1, "ghost") || isId(letIdx - 1, "tracked"))) tok(letIdx - 1).text
      else ""
    bindNode(pat, BindingKind.Let, mode)
    if (isP(i, ";")) {
      return (node(RustNodeKind.LetStmt, i0, i + 1, kids), i + 1)
    }
    error(i, s"Expected ';' after let statement, found '${tok(i).text}'")
    val r = recoverStmt(i, end)
    return (node(RustNodeKind.LetStmt, i0, r, kids), r)
  }

  // ------------------------------------------------------------------ expressions

  /** binding power of a binary operator (left, right); (0, 0) when `o` is not binary.
    * Verus levels (§5.3, inventory §5; syn `precedence.rs`) sit below `||`. The left power also
    * names the operator's precedence class (see `nonAssoc`). */
  @pure def binPower(o: String): (Z, Z) = {
    o match {
      case "=" => return (2, 1)
      case "+=" => return (2, 1)
      case "-=" => return (2, 1)
      case "*=" => return (2, 1)
      case "/=" => return (2, 1)
      case "%=" => return (2, 1)
      case "^=" => return (2, 1)
      case "&=" => return (2, 1)
      case "|=" => return (2, 1)
      case "<<=" => return (2, 1)
      case ">>=" => return (2, 1)
      case ".." => return (3, 4)
      case "..=" => return (3, 4)
      case "<==>" => return (5, 6)
      case "<==" => return (7, 8)
      case "==>" => return (10, 9)
      case "||" => return (11, 12)
      case "&&" => return (13, 14)
      case "==" => return (15, 16)
      case "!=" => return (15, 16)
      case "<" => return (15, 16)
      case ">" => return (15, 16)
      case "<=" => return (15, 16)
      case ">=" => return (15, 16)
      case "===" => return (15, 16)
      case "!==" => return (15, 16)
      case "=~=" => return (15, 16)
      case "!~=" => return (15, 16)
      case "|" => return (17, 18)
      case "^" => return (19, 20)
      case "&" => return (21, 22)
      case "<<" => return (23, 24)
      case ">>" => return (23, 24)
      case "+" => return (25, 26)
      case "-" => return (25, 26)
      case "*" => return (27, 28)
      case "/" => return (27, 28)
      case "%" => return (27, 28)
      case _ => return (0, 0)
    }
  }

  /** Non-associative precedence classes (by left power): Verus `<==>` (syn `Associativity::None`),
    * and, in plain Rust, comparisons (rustc rejects `a < b < c`; Verus allows chained comparisons). */
  @pure def nonAssoc(lbp: Z): B = {
    return lbp == 5 || (!verus && lbp == 15)
  }

  val castPower: Z = 29
  val unaryPower: Z = 31

  /** Parse an expression with minimum binding power `minBp`; `noStruct` forbids struct literals
    * (`if`/`while`/`match`/`for` heads, spec clauses). Never fails: on an unexpected token it
    * returns an `Error` node and the caller recovers. */
  def expr(i: Z, end: Z, minBp: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!enter(i, end)) {
      return tooDeep(i, end)
    }
    val (lhs0, after0) = prefix(i, end, noStruct)
    val r = exprFrom(lhs0, after0, end, minBp, noStruct)
    leave()
    return r
  }

  /** The binary/cast/range loop after the operand `lhs0` ending at `k0`. A range is never the
    * left operand of a further operator (syn `parse_expr`), and a non-associative operator cannot
    * chain (diagnosed and recorded as recovered; parsing continues left-associatively). */
  def exprFrom(lhs0: SyntaxNode[RustNodeKind.Type], k0: Z, end: Z, minBp: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    var lhs = lhs0
    var k = k0
    var lastClass: Z = 0
    var done = lhs.kind == RustNodeKind.Error
    while (!done && k < end) {
      val (o, n) = op(k)
      if (lhs.kind == RustNodeKind.Range) {
        done = T
      } else if (isId(k, "as")) {
        if (castPower < minBp) {
          done = T
        } else {
          val (ty, afterTy) = typ(k + 1, end, F)
          lhs = node(RustNodeKind.Cast, lhs.firstToken, afterTy, ISZ(lhs, ty))
          k = afterTy
          lastClass = castPower
          if (ty.kind == RustNodeKind.Error) {
            done = T
          }
        }
      } else if (verus && negatedWord(k)) {
        // `x !is V`, `x !has y`
        if (castPower < minBp) {
          done = T
        } else {
          val (rhs, afterRhs) = expr(k + 2, end, unaryPower, noStruct)
          lhs = node(RustNodeKind.Binary, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
          k = afterRhs
        }
      } else if (verus && (isId(k, "is") || isId(k, "has") || isId(k, "isnt") || isId(k, "hasnt") || isId(k, "matches"))) {
        if (castPower < minBp) {
          done = T
        } else if (isId(k, "matches")) {
          val (pat, afterPat) = pattern(k + 1, end, T)
          lhs = node(RustNodeKind.Binary, lhs.firstToken, afterPat, ISZ(lhs, pat))
          k = afterPat
        } else {
          val (rhs, afterRhs) = expr(k + 1, end, unaryPower, noStruct)
          lhs = node(RustNodeKind.Binary, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
          k = afterRhs
        }
      } else if (n > 0) {
        val (lbp, rbp) = binPower(o)
        if (lbp == 0 || lbp < minBp) {
          done = T
        } else if (o == ".." || o == "..=") {
          // range: the right operand is optional
          if (startsExpr(k + n, end) && !(noStruct && isP(k + n, "{"))) {
            val (rhs, afterRhs) = expr(k + n, end, rbp, noStruct)
            lhs = node(RustNodeKind.Range, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
            k = afterRhs
          } else {
            lhs = node(RustNodeKind.Range, lhs.firstToken, k + n, ISZ(lhs))
            k = k + n
          }
        } else {
          if (lbp == lastClass && nonAssoc(lbp)) {
            error(k, s"Operator '$o' is non-associative: parenthesize the chain")
            regions.append(Region(RegionKind.Recovered, spanOf(k, k + n), "non-associative operator chain"))
          }
          val (rhs, afterRhs) = expr(k + n, end, rbp, noStruct)
          val kind: RustNodeKind.Type = if (lbp == 2) RustNodeKind.Assign else RustNodeKind.Binary
          lhs = node(kind, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
          k = afterRhs
          lastClass = lbp
          if (rhs.kind == RustNodeKind.Error) {
            done = T
          }
        }
      } else {
        done = T
      }
    }
    return (lhs, k)
  }

  /** Verus `!is` / `!has` at `k` */
  @pure def negatedWord(k: Z): B = {
    return isP(k, "!") && (isId(k + 1, "is") || isId(k + 1, "has")) && adjacent(k, k + 1)
  }

  /** The `|` or `||` of the closure whose head starts at `i` (syn `expr_closure`: `for<…>`, `const`,
    * `static`, `async`, `move`, and Verus `proof_fn[options]`, each optional, in this order), or -1 */
  @pure def closureBar(i: Z, end: Z): Z = {
    var k = i
    if (isId(k, "for")) {
      if (!isP(k + 1, "<") || stream.angleEnd(k + 1, end) < 0) {
        return -1
      }
      k = stream.angleEnd(k + 1, end)
    }
    if (isId(k, "const")) {
      k = k + 1
    }
    if (isId(k, "static")) {
      k = k + 1
    }
    if (isId(k, "async")) {
      k = k + 1
    }
    if (isId(k, "move")) {
      k = k + 1
    }
    if (verus && isId(k, "proof_fn")) {
      k = if (isP(k + 1, "[")) skipTree(k + 1, end) else k + 1
    }
    return if (k < end && (isP(k, "|") || isP(k, "||"))) k else -1
  }

  @pure def startsExpr(i: Z, end: Z): B = {
    if (i >= end) {
      return F
    }
    val t = tok(i)
    if (t.kind == RustTokenKind.Eof) {
      return F
    }
    if (t.kind == RustTokenKind.Punct) {
      return t.text == "(" || t.text == "[" || t.text == "{" || t.text == "-" || t.text == "!" || t.text == "*" ||
        t.text == "&" || t.text == "&&" || t.text == "|" || t.text == "||" || t.text == ".." || t.text == "::" ||
        t.text == "<" || t.text == "#"
    }
    return !(t.kind == RustTokenKind.Ident && (t.text == "as" || t.text == "else"))
  }

  /** prefix and primary expressions followed by postfix operators */
  def prefix(i0: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    // outer and inner attributes on expressions (`#[trigger]`, `#![auto]`), skipped iteratively
    if (stream.beginsItem(i0, verus)) {
      // the operand is missing: the next item keeps its attributes
      return noExpr(i0)
    }
    val i = stream.attrsEnd(i0, end)
    if (i >= end) {
      error(i, "Expected an expression")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    val (o, n) = op(i)
    if (verus && (o == "&&&" || o == "|||")) {
      // a bullet list: each element is a whole expression that ends before the next bullet, also
      // when it is a quantifier (a bullet is never an infix operator, syn `BigAnd`/`BigOr`)
      val es = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
      var k = i
      while (k < end && op(k)._1 == o) {
        val (e, after) = expr(k + n, end, 0, noStruct)
        es.append(e)
        k = if (after > k) after else k + n
      }
      return (node(RustNodeKind.BulletList, i, k, es.toIS), k)
    }
    if (o == "-" || o == "!" || o == "*") {
      val (e, after) = expr(i + n, end, unaryPower, noStruct)
      return (node(RustNodeKind.Unary, i, after, ISZ(e)), after)
    }
    if (o == "&" || o == "&&") {
      var k = i + 1
      if (isId(k, "mut") || (isId(k, "raw") && (isId(k + 1, "const") || isId(k + 1, "mut")))) {
        k = if (isId(k, "raw")) k + 2 else k + 1
      }
      val (e, after) = expr(k, end, unaryPower, noStruct)
      return (node(RustNodeKind.Unary, i, after, ISZ(e)), after)
    }
    if (o == ".." || o == "..=") {
      if (startsExpr(i + 1, end) && !(noStruct && isP(i + 1, "{"))) {
        val (e, after) = expr(i + 1, end, 4, noStruct)
        return (node(RustNodeKind.Range, i, after, ISZ(e)), after)
      }
      return (node(RustNodeKind.Range, i, i + 1, ISZ()), i + 1)
    }
    val (p0, after0) = primary(i, end, noStruct)
    return postfix(p0, after0, end, noStruct)
  }

  def postfix(e0: SyntaxNode[RustNodeKind.Type], k0: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    var e = e0
    var k = k0
    var done = e.kind == RustNodeKind.Error
    while (!done && k < end) {
      if (isP(k, "?")) {
        e = node(RustNodeKind.Try, e.firstToken, k + 1, ISZ(e))
        k = k + 1
      } else if (isP(k, "(")) {
        val (args, after) = exprList(k, end)
        e = node(RustNodeKind.Call, e.firstToken, after, e +: args)
        k = after
      } else if (isP(k, "[")) {
        val cl = closeOf(k, end)
        val (ix, afterIx) = expr(k + 1, cl, 0, F)
        if (afterIx < cl) {
          if (ix.kind != RustNodeKind.Error) {
            error(afterIx, s"Expected ']' after index, found '${tok(afterIx).text}'")
          }
          regions.append(Region(RegionKind.Recovered, spanOf(afterIx, cl), "index"))
        }
        val after = skipTree(k, end)
        e = node(RustNodeKind.Index, e.firstToken, after, ISZ(e, ix))
        k = after
      } else if (isP(k, ".")) {
        if (isId(k + 1, "await")) {
          e = node(RustNodeKind.Await, e.firstToken, k + 2, ISZ(e))
          k = k + 2
        } else if (stream.namesHere(k + 1, verus) || tok(k + 1).kind == RustTokenKind.Int) {
          var m = k + 2
          // `t.0(x)` calls the field
          val isName = tok(k + 1).kind != RustTokenKind.Int
          if (isName && isP(m, "::") && isAngleOpen(m + 1)) {
            m = genericArgsIn(m + 1, end, F)
          }
          if (isName && m < end && isP(m, "(")) {
            val (args, after) = exprList(m, end)
            e = node(RustNodeKind.MethodCall, e.firstToken, after, e +: args)
            k = after
          } else {
            e = node(RustNodeKind.Field, e.firstToken, m, ISZ(e))
            k = m
          }
        } else if (tok(k + 1).kind == RustTokenKind.Float) {
          // `t.0.1` lexes `0.1` as a float
          e = node(RustNodeKind.Field, e.firstToken, k + 2, ISZ(e))
          k = k + 2
        } else {
          error(k + 1, "Expected a field or method name after '.'")
          e = node(RustNodeKind.Error, e.firstToken, k + 1, ISZ(e))
          k = k + 1
          done = T
        }
      } else if (verus && isP(k, "->") && (stream.namesHere(k + 1, verus) || tok(k + 1).kind == RustTokenKind.Int)) {
        // Verus postfix variant-field access `x->Variant_0`, `x->field`
        e = node(RustNodeKind.Field, e.firstToken, k + 2, ISZ(e))
        k = k + 2
      } else if (verus && isP(k, "@")) {
        e = node(RustNodeKind.View, e.firstToken, k + 1, ISZ(e))
        k = k + 1
      } else {
        done = T
      }
    }
    return (e, k)
  }

  /** `( e, … )` at `open`; returns the elements and the index after `)` */
  def exprList(open: Z, end: Z): (ISZ[SyntaxNode[RustNodeKind.Type]], Z) = {
    val cl = closeOf(open, end)
    val es = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < cl) {
      val (e, after) = expr(k, cl, 0, F)
      es.append(e)
      val m = skipToSep(after, cl, F, e.kind == RustNodeKind.Error, "argument list")
      k = if (m < cl) m + 1 else cl
    }
    return (es.toIS, skipTree(open, end))
  }

  @pure def isLiteral(t: RustToken): B = {
    val k = t.kind
    return k == RustTokenKind.Int || k == RustTokenKind.Float || k == RustTokenKind.Char || k == RustTokenKind.Byte ||
      k == RustTokenKind.Str || k == RustTokenKind.ByteStr || k == RustTokenKind.CStr || k == RustTokenKind.RawStr ||
      k == RustTokenKind.RawByteStr || k == RustTokenKind.RawCStr || t.isIdent("true") || t.isIdent("false")
  }

  def primary(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    if (isLiteral(t)) {
      return (node(RustNodeKind.Literal, i, i + 1, ISZ()), i + 1)
    }
    if (isP(i, "(")) {
      val cl = closeOf(i, end)
      val (es, after) = exprList(i, end)
      val hasComma = es.size > 1 || (es.size == 1 && cl > 0 && isP(cl - 1, ","))
      return (node(if (hasComma || es.isEmpty) RustNodeKind.Tuple else RustNodeKind.Paren, i, after, es), after)
    }
    if (isP(i, "[")) {
      // `[e; n]` or `[e, …]`
      val cl = closeOf(i, end)
      val es = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
      var k = i + 1
      if (k < cl) {
        val (e0, after0) = expr(k, cl, 0, F)
        es.append(e0)
        if (isP(after0, ";")) {
          val (cnt, afterCnt) = expr(after0 + 1, cl, 0, F)
          es.append(cnt)
          if (afterCnt < cl) {
            if (cnt.kind != RustNodeKind.Error) {
              error(afterCnt, s"Expected ']' after array length, found '${tok(afterCnt).text}'")
            }
            regions.append(Region(RegionKind.Recovered, spanOf(afterCnt, cl), "array"))
          }
          k = cl
        } else {
          val m0 = skipToSep(after0, cl, F, e0.kind == RustNodeKind.Error, "array")
          k = if (m0 < cl) m0 + 1 else cl
          while (k < cl) {
            val (e, after) = expr(k, cl, 0, F)
            es.append(e)
            val m = skipToSep(after, cl, F, e.kind == RustNodeKind.Error, "array")
            k = if (m < cl) m + 1 else cl
          }
        }
      }
      val after = skipTree(i, end)
      return (node(RustNodeKind.Array, i, after, es.toIS), after)
    }
    if (isP(i, "{")) {
      return block(i, end)
    }
    if (isP(i, "|") || isP(i, "||")) {
      return closure(i, i, end, noStruct)
    }
    if (t.kind == RustTokenKind.Lifetime && isP(i + 1, ":")) {
      // labeled loop or block (one label)
      if (tok(i + 2).kind == RustTokenKind.Lifetime) {
        error(i + 2, "Expected a loop or block after a label")
        return (node(RustNodeKind.Error, i, i + 2, ISZ()), i + 2)
      }
      val (e, after) = primary(i + 2, end, noStruct)
      return (node(e.kind, i, after, e.children), after)
    }
    if (t.kind == RustTokenKind.Ident) {
      val w = t.text
      val bar = closureBar(i, end)
      if (bar >= 0) {
        return closure(i, bar, end, noStruct)
      }
      if ((w == "unsafe" || w == "async" || w == "const" || (verus && w == "proof")) && isP(i + 1, "{")) {
        val (b, after) = block(i + 1, end)
        return (node(RustNodeKind.BlockExpr, i, after, ISZ(b)), after)
      }
      if (w == "async" && isId(i + 1, "move") && isP(i + 2, "{")) {
        val (b, after) = block(i + 2, end)
        return (node(RustNodeKind.BlockExpr, i, after, ISZ(b)), after)
      }
      if (w == "if") {
        return ifExpr(i, end)
      }
      if (w == "match") {
        return matchExpr(i, end)
      }
      if (w == "while") {
        pushScope(ScopeKind.Loop, i, i + 1)
        val (cond, afterCond) = condition(i + 1, end, BindingKind.WhileLet)
        val (body, after) = blockOrError(afterCond, end)
        popScope(after)
        return (node(RustNodeKind.While, i, after, ISZ(cond, body)), after)
      }
      if (w == "loop") {
        val (body, after) = blockOrError(specsEnd(i + 1, end), end)
        return (node(RustNodeKind.Loop, i, after, ISZ(body)), after)
      }
      if (w == "for") {
        pushScope(ScopeKind.Loop, i, i + 1)
        val (pat, afterPat) = pattern(i + 1, end, T)
        var k = afterPat
        var kids = ISZ(pat)
        if (isId(k, "in")) {
          var s = k + 1
          if (verus && tok(s).isIdentLike && isP(s + 1, ":") && !isP(s + 1, "::")) {
            // Verus iterator name `for x in it: e`
            s = s + 2
          }
          val (iter, afterIter) = expr(s, end, 0, T)
          kids = kids :+ iter
          k = afterIter
        } else {
          error(k, "Expected 'in' in for loop")
        }
        bindNode(pat, BindingKind.For, "")
        k = specsEnd(k, end)
        val (body, after) = blockOrError(k, end)
        popScope(after)
        return (node(RustNodeKind.For, i, after, kids :+ body), after)
      }
      if (w == "return" || w == "break" || w == "continue" || w == "yield" || w == "become") {
        var k = i + 1
        if (tok(k).kind == RustTokenKind.Lifetime) {
          k = k + 1
        }
        if (w != "continue" && startsExpr(k, end) && !isP(k, "}") && !isP(k, ";") && !isP(k, ",") && !isP(k, ")")) {
          val (e, after) = expr(k, end, 0, noStruct)
          val kd: RustNodeKind.Type = if (w == "return") RustNodeKind.Return else RustNodeKind.Break
          return (node(kd, i, after, ISZ(e)), after)
        }
        val kd: RustNodeKind.Type = if (w == "return") RustNodeKind.Return else if (w == "continue") RustNodeKind.Continue else RustNodeKind.Break
        return (node(kd, i, k, ISZ()), k)
      }
      if (w == "let") {
        // `let` in a condition chain
        val (pat, afterPat) = pattern(i + 1, end, T)
        if (isP(afterPat, "=")) {
          val (e, after) = expr(afterPat + 1, end, 14, T)
          return (node(RustNodeKind.Let, i, after, ISZ(pat, e)), after)
        }
        error(afterPat, "Expected '=' in let condition")
        return (node(RustNodeKind.Error, i, afterPat, ISZ(pat)), afterPat)
      }
      if (verus && (w == "forall" || w == "exists" || w == "choose") && (isP(i + 1, "|") || isP(i + 1, "||"))) {
        val (c, after) = closure(i + 1, i + 1, end, noStruct)
        return (node(RustNodeKind.Quantifier, i, after, ISZ(c)), after)
      }
    }
    if (stream.namesHere(i, verus) || isP(i, "::") || isAngleOpen(i)) {
      val afterPath = exprPath(i, end)
      if (afterPath <= i) {
        return noExpr(i)
      }
      // macro invocation
      if (afterPath < end && isP(afterPath, "!") && isOpener(afterPath + 1)) {
        val after = skipTree(afterPath + 1, end)
        return (node(RustNodeKind.MacroCall, i, after, ISZ()), after)
      }
      // struct literal
      if (!noStruct && afterPath < end && isP(afterPath, "{")) {
        return structLit(i, afterPath, end)
      }
      return (node(RustNodeKind.PathExpr, i, afterPath, ISZ()), afterPath)
    }
    return noExpr(i)
  }

  /** An error where an expression was expected. A token that ends or starts something else (a
    * separator, `=>`, or a reserved word such as an item keyword) is left for the caller. */
  def noExpr(i: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    error(i, s"Expected an expression, found '${t.text}'")
    val keep = stream.beginsItem(i, verus) || isP(i, ";") || isP(i, ",") || isP(i, "=>") || (t.kind == RustTokenKind.Ident && RustStream.isReserved(t.text))
    val after: Z = if (keep) i else i + 1
    return (node(RustNodeKind.Error, i, after, ISZ()), after)
  }

  /** `Path { field: e, shorthand, ..base }` whose `{` is at `open` */
  def structLit(i: Z, open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    var cl = closeOf(open, end)
    // a `;` or `let` is in no struct literal: its `}` is missing, and the one found is a later block's
    var q = open + 1
    while (q < cl && !stream.beginsLet(q) && !(isP(q, ";") && !(tok(q + 1).isIdentLike && isP(q + 2, ":")) && !isP(q + 1, "..") && q + 1 < cl)) {
      q = skipTree(q, cl)
    }
    val unclosed = q < cl
    if (unclosed) {
      error(q, s"Expected '}' after a struct literal, found '${tok(q).text}'")
      regions.append(Region(RegionKind.Uncertain, spanOf(i, q), "struct literal"))
      cl = q
    }
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < cl) {
      var m = k
      while (m < cl && isP(m, "#") && isP(m + 1, "[")) {
        m = skipTree(m + 1, cl)
      }
      var quiet = F
      if (isP(m, "..") && m + 1 >= cl) {
        // destructuring assignment `S { a, .. } = e`
        m = m + 1
      } else if (isP(m, "..")) {
        val (b, afterB) = expr(m + 1, cl, 0, F)
        kids.append(b)
        m = afterB
        quiet = b.kind == RustNodeKind.Error
      } else if ((tok(m).isIdentLike || tok(m).kind == RustTokenKind.Int) && isP(m + 1, ":")) {
        val (v, afterV) = expr(m + 2, cl, 0, F)
        kids.append(v)
        m = afterV
        quiet = v.kind == RustNodeKind.Error
      } else if (tok(m).isIdentLike) {
        // shorthand `name`
        m = m + 1
      }
      m = skipToSep(m, cl, T, quiet, "struct literal")
      if (m < cl && isP(m, ";")) {
        error(m, "Expected ',' in struct literal, found ';'")
        regions.append(Region(RegionKind.Recovered, spanOf(m, m + 1), "struct literal"))
      }
      k = if (m < cl) m + 1 else cl
    }
    val after: Z = if (unclosed) cl else skipTree(open, end)
    return (node(RustNodeKind.StructLit, i, after, kids.toIS), after)
  }

  def blockOrError(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (isP(i, "{")) {
      return block(i, end)
    }
    error(i, s"Expected a block, found '${tok(i).text}'")
    return (node(RustNodeKind.Error, i, i, ISZ()), i)
  }

  /** The end of the contract of a loop or closure at `i` (`invariant …`, `ensures …`, …), whose
    * entries are in expression context: a block after a comma is the body (§5.3). The entries are
    * parsed here and will be indexed in Phase 2. */
  def specsEnd(i: Z, end: Z): Z = {
    if (!verus || !stream.isSpecKeyword(i)) {
      return i
    }
    return clauseHeads(i, end, T, F)._2
  }

  /** an `if`/`while` condition: a `let` chain or an expression, without struct literals; only a loop
    * has a contract after it */
  def condition(i: Z, end: Z, bk: BindingKind.Type): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (c, after) = expr(i, end, 0, T)
    // bind the patterns of `let` conditions in this chain
    bindLets(c, bk)
    return (c, if (bk == BindingKind.WhileLet) specsEnd(after, end) else after)
  }

  /** bind the patterns of the `let`s in a condition chain (`&&`-joined), walked iteratively: a long
    * flat chain is a deep left-nested tree */
  def bindLets(c: SyntaxNode[RustNodeKind.Type], bk: BindingKind.Type): Unit = {
    val stack = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    stack.append(c)
    while (stack.size > 0) {
      val n = stack.data(stack.size - 1)
      stack.len = stack.size - 1
      if (n.kind == RustNodeKind.Let && n.children.nonEmpty) {
        bindNode(n.children(0), bk, "")
      } else if (n.kind == RustNodeKind.Binary) {
        var j = n.children.size - 1
        while (j >= 0) {
          stack.append(n.children(j))
          j = j - 1
        }
      }
    }
  }

  /** `if c {…} else if c2 {…} else {…}`; an `else if` chain is parsed iteratively (no recursion
    * per link) and folded into nested `If` nodes */
  def ifExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val heads = Buffer.create[(Z, SyntaxNode[RustNodeKind.Type], SyntaxNode[RustNodeKind.Type])]()
    var elseOpt: Option[SyntaxNode[RustNodeKind.Type]] = None()
    var k = i
    var more = T
    while (more) {
      pushScope(ScopeKind.Block, k, k + 1)
      val (cond, afterCond) = condition(k + 1, end, BindingKind.IfLet)
      val (thn, afterThen) = blockOrError(afterCond, end)
      popScope(afterThen)
      heads.append((k, cond, thn))
      k = afterThen
      if (isId(k, "else") && isId(k + 1, "if") && thn.kind != RustNodeKind.Error) {
        k = k + 1
      } else if (isId(k, "else")) {
        val (e, after) = blockOrError(k + 1, end)
        elseOpt = Some(e)
        k = after
        more = F
      } else {
        more = F
      }
    }
    var acc: Option[SyntaxNode[RustNodeKind.Type]] = elseOpt
    var j = heads.size - 1
    while (j >= 0) {
      val (ifIdx, cond, thn) = heads.data(j)
      val kids: ISZ[SyntaxNode[RustNodeKind.Type]] = acc match {
        case Some(e) => ISZ(cond, thn, e)
        case _ => ISZ(cond, thn)
      }
      acc = Some(node(RustNodeKind.If, ifIdx, k, kids))
      j = j - 1
    }
    acc match {
      case Some(n) => return (n, k)
      case _ => return (node(RustNodeKind.Error, i, k, ISZ()), k)
    }
  }

  def matchExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (scrut, afterScrut) = expr(i + 1, end, 0, T)
    if (!isP(afterScrut, "{")) {
      error(afterScrut, "Expected '{' after match scrutinee")
      return (node(RustNodeKind.Error, i, afterScrut, ISZ(scrut)), afterScrut)
    }
    val cl = closeOf(afterScrut, end)
    val arms = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = afterScrut + 1
    while (k < cl) {
      k = stream.attrsEnd(k, cl)
      if (k < cl) {
        val armStart = k
        pushScope(ScopeKind.MatchArm, k, k + 1)
        val (pat, afterPat) = pattern(k, cl, T)
        bindNode(pat, BindingKind.MatchArm, "")
        var m = afterPat
        var kids = ISZ(pat)
        if (isId(m, "if")) {
          val (g, afterG) = expr(m + 1, cl, 0, F)
          bindLets(g, BindingKind.IfLet)
          kids = kids :+ g
          m = afterG
        }
        if (isP(m, "=>")) {
          val armBody = m + 1
          val (body, afterBody) = boundaryExpr(armBody, cl, F)
          kids = kids :+ body
          m = afterBody
          if (body.kind == RustNodeKind.Error) {
            m = skipToSep(m, cl, F, T, "match arm")
          } else if (m < cl && !isP(m, ",") && !(isBlockLike(body.kind) && startsBlockLike(stream.attrsEnd(armBody, cl)))) {
            m = skipToSep(m, cl, F, F, "match arm")
          }
        } else {
          error(m, s"Expected '=>' in match arm, found '${tok(m).text}'")
          m = skipToSep(m, cl, F, T, "match arm")
        }
        popScope(m)
        if (m < cl && isP(m, ",")) {
          m = m + 1
        }
        arms.append(node(RustNodeKind.MatchArm, armStart, m, kids))
        k = if (m > k) m else k + 1
      }
    }
    val after = skipTree(afterScrut, end)
    return (node(RustNodeKind.Match, i, after, scrut +: arms.toIS), after)
  }

  /** a closure whose parameter list starts at `bar` (`|` or `||`); `start` includes `move`/`async`.
    * Parameters are `pattern [: type]`, separated by `,`, up to the closing `|`. */
  def closure(start: Z, bar: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    pushScope(ScopeKind.Closure, start, start + 1)
    var k = bar + 1
    if (isP(bar, "|")) {
      // a missing `|` ends the parameters at whatever cannot be one
      while (k < end && !isP(k, "|") && !endsClosureParams(k)) {
        val ps = stream.attrsEnd(k, end)
        val (pat, afterPat) = pattern(ps, end, F)
        bindNode(pat, BindingKind.ClosureParam, "")
        var m = afterPat
        if (isP(m, ":")) {
          m = requiredTypeEnd(m + 1, end)
        }
        if (m < end && !isP(m, ",") && !isP(m, "|")) {
          if (pat.kind != RustNodeKind.Error) {
            error(m, s"Expected ',' or '|' in closure parameters, found '${tok(m).text}'")
          }
          val r = m
          while (m < end && !isP(m, ",") && !isP(m, "|") && !endsClosureParams(m)) {
            m = skipTree(m, end)
          }
          regions.append(Region(RegionKind.Recovered, spanOf(r, m), "closure parameters"))
        }
        if (isP(m, ",")) {
          m = m + 1
        }
        k = if (m > k || endsClosureParams(m)) m else k + 1
      }
      if (k >= end || !isP(k, "|")) {
        error(k, s"Expected '|' after closure parameters, found '${tok(k).text}'")
        regions.append(Region(RegionKind.Recovered, spanOf(start, k), "closure parameters"))
        popScope(k)
        return (node(RustNodeKind.Error, start, k, ISZ()), k)
      }
      k = k + 1
    }
    // a return type or a contract requires a block body, which ends the closure
    val needsBlock = isP(k, "->") || (verus && stream.isSpecKeyword(k))
    if (isP(k, "->")) {
      k = returnTypeEnd(k + 1, end, F)
    }
    k = specsEnd(k, end)
    val (body, after): (SyntaxNode[RustNodeKind.Type], Z) = if (needsBlock) blockOrError(stream.attrsEnd(k, end), end) else expr(k, end, 0, noStruct)
    popScope(after)
    return (node(RustNodeKind.Closure, start, after, ISZ(body)), after)
  }

  /** a token no closure parameter list can contain at its top level */
  @pure def endsClosureParams(k: Z): B = {
    return isP(k, ";") || isP(k, "{") || isP(k, "=>") || isId(k, "let") || stream.beginsItem(k, verus)
  }

  /** an expression path `a::b::<T>::c`, `<T as Tr>::f`, `Self`; returns the index after it */
  def exprPath(i: Z, end: Z): Z = {
    var k = i
    if (isAngleOpen(k)) {
      k = qselfEnd(k, end, F)
    }
    if (isP(k, "::")) {
      k = k + 1
    }
    var more = T
    while (more && k < end) {
      if (stream.namesHere(k, verus)) {
        k = k + 1
        if (isP(k, "::") && isAngleOpen(k + 1)) {
          k = genericArgsIn(k + 1, end, F)
        }
        if (isP(k, "::") && (stream.namesHere(k + 1, verus) || isAngleOpen(k + 1))) {
          k = k + 1
        } else {
          more = F
        }
      } else {
        more = F
      }
    }
    return k
  }

  /** The index after the generic list `<…>` starting at `i` (`<` or `<<`), from the stream's angle
    * matches. An unclosed list is diagnosed and recovered up to the end of its first argument: the
    * next separator, operator, body, clause, or item, so damage here never swallows what follows. */
  def genericArgs(i: Z, end: Z): Z = {
    return genericArgsIn(i, end, T)
  }

  /** `genericArgs`; an unclosed list in a type may contain `impl Tr`, while in an expression `impl`
    * starts an item */
  def genericArgsIn(i: Z, end: Z, inType: B): Z = {
    val e = stream.angleEnd(i, end)
    if (e >= 0) {
      // (the first element after `<<` starts in the middle of that token)
      if (isP(i, "<")) {
        for (r <- stream.splitTop(i + 1, e - 1, ",")) {
          genericElement(r._1, r._2)
        }
      }
      return e
    }
    error(i, "Unclosed generic argument list")
    var k = i + 1
    while (k < end && !isAngleOpen(k) && !isP(k, ",") && !isP(k, ";") && !isP(k, "{") && !isP(k, "(") && !isP(k, "=") &&
      !isP(k, "->") && !isP(k, "=>") && !isP(k, "|") && !isId(k, "where") && !(verus && stream.isSpecKeyword(k)) &&
      !(stream.beginsItemOrMacro(k, verus) && !(inType && isId(k, "impl")))) {
      k = skipTree(k, end)
    }
    regions.append(Region(RegionKind.Recovered, spanOf(i, k), "generic arguments"))
    return k
  }

  /** Check one generic parameter or argument `[a, b)`: a lifetime, a `const` parameter, a constant, or
    * a type, with bounds, a value (`Item = T`), or a default. */
  def genericElement(a: Z, b: Z): Unit = {
    val nd = diagnostics.len
    var k = stream.attrsEnd(a, b)
    if (k >= b) {
      error(a, s"Expected a generic argument, found '${tok(k).text}'")
      return
    }
    if (tok(k).kind == RustTokenKind.Lifetime) {
      k = elementBoundsEnd(k + 1, b)
    } else if (isId(k, "const") && stream.nameable(k + 1)) {
      if (k + 2 < b && isP(k + 2, ":")) {
        k = requiredTypeEnd(k + 3, b)
      } else {
        k = k + 2
        error(k, s"Expected ':' and a type after a const parameter, found '${tok(k).text}'")
      }
    } else if (constArgEnd(k, b) > k) {
      k = constArgEnd(k, b)
    } else {
      k = elementBoundsEnd(requiredTypeEnd(k, b), b)
    }
    if (k < b && isP(k, "=")) {
      val v = constArgEnd(k + 1, b)
      k = if (v > k + 1) v else requiredTypeEnd(k + 1, b)
    }
    if (k < b) {
      if (diagnostics.len == nd) {
        error(k, s"Unexpected '${tok(k).text}' in a generic argument list")
      }
      regions.append(Region(RegionKind.Recovered, spanOf(k, b), "generic arguments"))
    }
  }

  /** index past the `: Bounds` at `k` of a generic parameter, or `k`; one nesting level, since bounds
    * have generic lists of their own */
  def elementBoundsEnd(k: Z, b: Z): Z = {
    if (k >= b || !isP(k, ":")) {
      return k
    }
    if (!enter(k, b)) {
      return b
    }
    val e = boundsEnd(k + 1, b, T)
    leave()
    return e
  }

  /** index past the constant argument at `k` (a literal, `-` and a literal, or a block), or `k` */
  @pure def constArgEnd(k: Z, b: Z): Z = {
    if (k < b && isP(k, "{")) {
      return skipTree(k, b)
    }
    val j: Z = if (isP(k, "-")) k + 1 else k
    return if (j < b && isLiteral(tok(j))) j + 1 else k
  }

  /** index past the qualified self type `<T>` or `<T as Tr>` at `i` */
  def qselfEnd(i: Z, end: Z, inType: B): Z = {
    val e = stream.angleEnd(i, end)
    if (e < 0) {
      return genericArgsIn(i, end, inType)
    }
    if (isP(i, "<") && enter(i, end)) {
      var k = requiredTypeEnd(i + 1, e - 1)
      if (k < e - 1 && isId(k, "as")) {
        k = typePath(k + 1, e - 1)
      }
      if (k < e - 1) {
        error(k, s"Unexpected '${tok(k).text}' in a qualified path")
        regions.append(Region(RegionKind.Recovered, spanOf(k, e - 1), "qualified path"))
      }
      leave()
    }
    return e
  }

  /** The end of a constant expression inside a type or after a discriminant. It is only checked: the
    * scopes and items it may contain are not indexed. */
  def constExprEnd(i: Z, end: Z): Z = {
    val (ns, nb, ni) = (scopes.len, bindings.len, itemRanges.len)
    val (_, e) = expr(i, end, 0, F)
    scopes.len = ns
    bindings.len = nb
    itemRanges.len = ni
    return e
  }

  // ------------------------------------------------------------------ patterns

  /** a pattern (with top-level `|` alternatives when `alts`) */
  def pattern(i: Z, end: Z, alts: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    var k = i
    if (alts && isP(k, "|")) {
      k = k + 1
    }
    val (p0, after0) = patternNoAlt(k, end)
    if (!alts || !isP(after0, "|")) {
      return (p0, after0)
    }
    val ps = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    ps.append(p0)
    var m = after0
    while (isP(m, "|") && m < end) {
      val (p1, after1) = patternNoAlt(m + 1, end)
      ps.append(p1)
      m = if (after1 > m) after1 else m + 1
    }
    return (node(RustNodeKind.PatOr, i, m, ps.toIS), m)
  }

  def patternNoAlt(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (i >= end) {
      error(i, "Expected a pattern")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    if (!enter(i, end)) {
      return tooDeep(i, end)
    }
    val r = patternNoAlt0(i, end)
    leave()
    return r
  }

  def patternNoAlt0(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    if (t.isIdent("_")) {
      return (node(RustNodeKind.PatWild, i, i + 1, ISZ()), i + 1)
    }
    if (isP(i, "..") || isP(i, "..=")) {
      // a half-open range `..=5`, `..-1`, `..MAX`, or the rest pattern `..`
      val (r, after) = rangeTail(i, i, end, RustNodeKind.PatRest)
      if (after > i + 1) {
        return (r, after)
      }
      if (isP(i, "..=")) {
        error(i + 1, s"Expected a range end in pattern, found '${tok(i + 1).text}'")
      }
      return (node(RustNodeKind.PatRest, i, i + 1, ISZ()), i + 1)
    }
    if (isP(i, "&") || isP(i, "&&")) {
      var k = i + 1
      if (isId(k, "mut")) {
        k = k + 1
      }
      val (p, after) = patternNoAlt(k, end)
      return (node(RustNodeKind.PatRef, i, after, ISZ(p)), after)
    }
    if (isP(i, "(")) {
      val cl = closeOf(i, end)
      val ps = patternList(i + 1, cl)
      val after = skipTree(i, end)
      return (node(RustNodeKind.PatTuple, i, after, ps), after)
    }
    if (isP(i, "[")) {
      val cl = closeOf(i, end)
      val ps = patternList(i + 1, cl)
      val after = skipTree(i, end)
      return (node(RustNodeKind.PatSlice, i, after, ps), after)
    }
    if (isLiteral(t) || (isP(i, "-") && isLiteral(tok(i + 1)))) {
      val litEnd: Z = if (isP(i, "-")) i + 2 else i + 1
      return rangeTail(i, litEnd, end, RustNodeKind.PatLit)
    }
    if (isId(i, "box") && !isP(i + 1, ",") && !isP(i + 1, ")") && !isP(i + 1, "=>") && !isP(i + 1, "=") && !isP(i + 1, ":") && !isP(i + 1, "|") && !isP(i + 1, "@") && i + 1 < end) {
      // `box P` (§5.1, `box_patterns`)
      val (p, after) = patternNoAlt(i + 1, end)
      return (node(RustNodeKind.PatRef, i, after, ISZ(p)), after)
    }
    if (t.kind == RustTokenKind.Ident && isPrefixWord(i) && tok(i + 1).isIdentLike) {
      var k = i
      while (isPrefixWord(k) && tok(k + 1).isIdentLike) {
        k = k + 1
      }
      return identPattern(i, k, end)
    }
    if (stream.namesHere(i, verus) || isP(i, "::") || isAngleOpen(i)) {
      val afterPath = exprPath(i, end)
      if (afterPath <= i) {
        error(i, s"Expected a pattern, found '${t.text}'")
        return (node(RustNodeKind.Error, i, i, ISZ()), i)
      }
      if (afterPath < end && isP(afterPath, "!") && isOpener(afterPath + 1)) {
        val after = skipTree(afterPath + 1, end)
        return (node(RustNodeKind.PatMacro, i, after, ISZ()), after)
      }
      if (isP(afterPath, "(")) {
        val cl = closeOf(afterPath, end)
        val ps = patternList(afterPath + 1, cl)
        val after = skipTree(afterPath, end)
        return (node(RustNodeKind.PatTupleStruct, i, after, ps), after)
      }
      if (isP(afterPath, "{")) {
        return structPattern(i, afterPath, end)
      }
      if (afterPath == i + 1 && t.isIdentLike && !t.isIdent("Self")) {
        return identPattern(i, i, end)
      }
      return rangeTail(i, afterPath, end, RustNodeKind.PatPath)
    }
    error(i, s"Expected a pattern, found '${t.text}'")
    val after: Z = if (t.kind == RustTokenKind.Ident || isP(i, "=>") || isP(i, "=") || isP(i, ";")) i else i + 1
    return (node(RustNodeKind.Error, i, after, ISZ()), after)
  }

  /** `Path { field: pat, shorthand, ref mut x, .. }` whose `{` is at `open` */
  def structPattern(i: Z, open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val cl = closeOf(open, end)
    val ps = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < cl) {
      var m = k
      while (m < cl && isP(m, "#") && isP(m + 1, "[")) {
        m = skipTree(m + 1, cl)
      }
      var quiet = F
      if ((tok(m).isIdentLike || tok(m).kind == RustTokenKind.Int) && isP(m + 1, ":")) {
        val (p, afterP) = pattern(m + 2, cl, T)
        ps.append(p)
        m = afterP
        quiet = p.kind == RustNodeKind.Error
      } else if (tok(m).isIdentLike) {
        val (p, afterP) = patternNoAlt(m, cl)
        ps.append(p)
        m = afterP
        quiet = p.kind == RustNodeKind.Error
      } else if (isP(m, "..")) {
        m = m + 1
      }
      m = skipToSep(m, cl, F, quiet, "struct pattern")
      k = if (m < cl) m + 1 else cl
    }
    val after = skipTree(open, end)
    return (node(RustNodeKind.PatStruct, i, after, ps.toIS), after)
  }

  /** prefix words `[start, nameIdx)`, then a name, then an optional `@ subpattern` */
  def identPattern(start: Z, nameIdx: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!tok(nameIdx).isIdentLike) {
      error(nameIdx, "Expected an identifier in pattern")
      return (node(RustNodeKind.Error, start, nameIdx, ISZ()), nameIdx)
    }
    if (isP(nameIdx + 1, "@")) {
      val (sub, after) = patternNoAlt(nameIdx + 2, end)
      return (node(RustNodeKind.PatIdent, start, after, ISZ(sub)), after)
    }
    if (isP(nameIdx + 1, "..") || isP(nameIdx + 1, "..=") || isP(nameIdx + 1, "...")) {
      return rangeTail(start, nameIdx + 1, end, RustNodeKind.PatIdent)
    }
    return (node(RustNodeKind.PatIdent, start, nameIdx + 1, ISZ()), nameIdx + 1)
  }

  /** an optional range tail `..= hi` / `.. hi` / `..` after a range-bound pattern `[i, k)` */
  def rangeTail(i: Z, k: Z, end: Z, k0: RustNodeKind.Type): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (isP(k, "..=") || isP(k, "...") || isP(k, "..")) {
      var m = k + 1
      if (isP(m, "-")) {
        m = m + 1
      }
      if (isLiteral(tok(m))) {
        m = m + 1
      } else if (tok(m).isIdentLike) {
        m = exprPath(m, end)
      } else {
        m = k + 1
      }
      return (node(RustNodeKind.PatRange, i, m, ISZ()), m)
    }
    return (node(k0, i, k, ISZ()), k)
  }

  def patternList(a: Z, b: Z): ISZ[SyntaxNode[RustNodeKind.Type]] = {
    val ps = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = a
    while (k < b) {
      val (p, after) = pattern(k, b, T)
      ps.append(p)
      val m = skipToSep(after, b, F, p.kind == RustNodeKind.Error, "pattern list")
      k = if (m < b) m + 1 else b
    }
    return ps.toIS
  }

  // ------------------------------------------------------------------ types

  /** A type, kept as one `Type` node over its tokens (its structure is not needed for the index). */
  def typ(i: Z, end: Z, allowPlus: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    var k = typeEnd(i, end, allowPlus)
    if (isId(i, "impl") && k < end && (isP(k, "{") || isId(k, "for") || isId(k, "where"))) {
      // no block, `for`, or `where` follows a type here: this is the next item, and the type is missing
      k = i
    }
    if (k <= i) {
      error(i, s"Expected a type, found '${tok(i).text}'")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    return (node(RustNodeKind.Type, i, k, ISZ()), k)
  }

  /** `typeEnd` of a type that must be there */
  def requiredTypeEnd(i: Z, end: Z): Z = {
    val nd = diagnostics.len
    val k = typeEnd(i, end, T)
    if (k <= i && diagnostics.len == nd) {
      error(i, s"Expected a type, found '${tok(i).text}'")
    }
    return k
  }

  /** Check the types in the closed group at `open`: a tuple or parenthesized type, the arguments of
    * `Fn(…)`, or (`named`) the parameters of a function pointer or function value, which may have names
    * and, for `proof_fn` (`modes`), a `tracked` mode. */
  def typeList(open: Z, end: Z, named: B, modes: B): Unit = {
    val close = stream.matchIdx(open)
    if (close < 0 || close >= end) {
      return
    }
    for (r <- stream.splitTop(open + 1, close, ",")) {
      val nd = diagnostics.len
      var k = stream.attrsEnd(r._1, r._2)
      if (named) {
        if (modes && isId(k, "tracked") && k + 1 < r._2 && !isP(k + 1, ":") && !isP(k + 1, "::")) {
          k = k + 1
        }
        if ((stream.nameable(k) || isId(k, "_")) && isP(k + 1, ":")) {
          k = k + 2
        }
      }
      k = if (named && isP(k, "...")) k + 1 else requiredTypeEnd(k, r._2)
      if (k < r._2) {
        if (diagnostics.len == nd) {
          error(k, s"Expected ',' after a type, found '${tok(k).text}'")
        }
        regions.append(Region(RegionKind.Recovered, spanOf(k, r._2), "type list"))
      }
    }
  }

  /** check the closed array or slice type at `open`: `[T]` or `[T; n]` */
  def arrayType(open: Z, end: Z): Unit = {
    val close = stream.matchIdx(open)
    if (close < 0 || close >= end) {
      return
    }
    val nd = diagnostics.len
    var k = requiredTypeEnd(open + 1, close)
    if (k < close && isP(k, ";")) {
      k = constExprEnd(k + 1, close)
    }
    if (k < close) {
      if (diagnostics.len == nd) {
        error(k, s"Expected ']' after an array type, found '${tok(k).text}'")
      }
      regions.append(Region(RegionKind.Recovered, spanOf(k, close), "array type"))
    }
  }

  /** The index after the type at `i` (`i` when none). It follows the type grammar: reference and
    * pointer prefixes, groups, `!`, `_`, `impl`/`dyn` bounds, fn pointers, and paths with generic
    * arguments and `Fn(…) -> T` sugar; `+ Bound` continues it only when `allowPlus` (not after
    * `as`, nor in a reference's referent), so a cast type never absorbs a following operator. */
  def typeEnd(i: Z, end: Z, allowPlus: B): Z = {
    if (i >= end) {
      return i
    }
    if (!enter(i, end)) {
      return skipTree(i, end)
    }
    val r = typeEnd0(i, end, allowPlus)
    leave()
    return r
  }

  def typeEnd0(i: Z, end: Z, allowPlus: B): Z = {
    var k = i
    var plus = allowPlus
    var prefixes = T
    while (prefixes && k < end) {
      if (isP(k, "&") || isP(k, "&&")) {
        k = k + 1
        if (tok(k).kind == RustTokenKind.Lifetime) {
          k = k + 1
        }
        if (isId(k, "mut")) {
          k = k + 1
        }
        plus = F
      } else if (isP(k, "*") && (isId(k + 1, "const") || isId(k + 1, "mut"))) {
        k = k + 2
        plus = F
      } else {
        prefixes = F
      }
    }
    if (k >= end) {
      return noType(i, k)
    }
    val t = tok(k)
    if (isP(k, "(") || isP(k, "[")) {
      if (isP(k, "(")) {
        typeList(k, end, F, F)
      } else {
        arrayType(k, end)
      }
      k = skipTree(k, end)
    } else if (isP(k, "!") || t.isIdent("_") || t.kind == RustTokenKind.Lifetime) {
      k = k + 1
    } else if (isId(k, "impl") || isId(k, "dyn")) {
      val b = boundsEnd(k + 1, end, plus)
      if (b <= k + 1) {
        error(b, s"Expected a bound after '${t.text}', found '${tok(b).text}'")
      }
      return b
    } else if (isId(k, "for") && isP(k + 1, "<")) {
      // higher-ranked `for<'a> fn(&'a u8)` / `for<'a> Fn(&'a u8)`
      val b = genericArgs(k + 1, end)
      val e = typeEnd(b, end, plus)
      return if (e <= b) noType(i, e) else e
    } else if (isId(k, "unsafe") || isId(k, "extern") || isId(k, "fn")) {
      // a fn pointer; `fn` before a name is an item, not a type
      var f = k
      if (isId(f, "unsafe")) {
        f = f + 1
      }
      if (isId(f, "extern")) {
        f = f + 1
        if (tok(f).kind == RustTokenKind.Str || tok(f).kind == RustTokenKind.RawStr) {
          f = f + 1
        }
      }
      if (!(isId(f, "fn") && isP(f + 1, "("))) {
        return noType(i, k)
      }
      typeList(f + 1, end, T, F)
      k = skipTree(f + 1, end)
      if (isP(k, "->")) {
        k = returnTypeEnd(k + 1, end, F)
      }
      return k
    } else if (isP(k, "?") || stream.namesHere(k, verus) || isP(k, "::") || isAngleOpen(k)) {
      val pathStart: Z = if (isP(k, "?")) k + 1 else k
      val e = typePath(pathStart, end)
      if (e <= pathStart) {
        return noType(i, k)
      }
      k = e
    } else {
      return noType(i, k)
    }
    while (plus && isP(k, "+")) {
      k = bound(k + 1, end)
    }
    return k
  }

  /** the end `k` of a type that started at `i` but has nothing there; a bare prefix such as `&` or
    * `*const` is diagnosed here, and a wholly missing type by the caller */
  def noType(i: Z, k: Z): Z = {
    if (k > i) {
      error(k, s"Expected a type, found '${tok(k).text}'")
    }
    return k
  }

  /** `Bound (+ Bound)*` starting at `k` (only the first without `plus`); `k` when there is none */
  def boundsEnd(k: Z, end: Z, plus: B): Z = {
    var e = bound(k, end)
    while (plus && e > k && e < end && isP(e, "+")) {
      e = bound(e + 1, end)
    }
    return e
  }

  /** a trait or lifetime bound: `'a`, `?Sized`, `(Bound)`, `for<'a> Tr`, `[const] Tr`, `async Fn()`,
    * `Path` */
  def bound(k: Z, end: Z): Z = {
    if (tok(k).kind == RustTokenKind.Lifetime) {
      return k + 1
    }
    if (isP(k, "(")) {
      return skipTree(k, end)
    }
    if (isP(k, "?")) {
      return typePath(k + 1, end)
    }
    if (isId(k, "for") && isP(k + 1, "<")) {
      return typePath(genericArgs(k + 1, end), end)
    }
    if (isId(k, "use") && isP(k + 1, "<")) {
      // precise capturing `use<'a, T>`
      return genericArgs(k + 1, end)
    }
    if (isP(k, "~") && isId(k + 1, "const")) {
      return typePath(k + 2, end)
    }
    if (isP(k, "[") && isId(k + 1, "const") && isP(k + 2, "]")) {
      return typePath(k + 3, end)
    }
    if (isId(k, "const") || isId(k, "async")) {
      return typePath(k + 1, end)
    }
    if (stream.nameable(k) || isP(k, "::") || isAngleOpen(k)) {
      return typePath(k, end)
    }
    return k
  }

  /** A return type starting at `i`, just after `->`: an optional Verus `tracked` mode, then a type, or
    * in Verus a named one `(r: T)` (syn `ReturnType`); a missing type is diagnosed. */
  def returnTypeEnd(i: Z, end: Z, allowPlus: B): Z = {
    val t: Z = if (verus && isId(i, "tracked")) i + 1 else i
    val close: Z = if (verus && t < end && isP(t, "(")) stream.matchIdx(t) else -1
    if (close >= 0 && close < end) {
      // no type has a `:` at the top of its parentheses
      val colon = stream.findPunct(t + 1, close, ":")
      if (colon < close) {
        val nd = diagnostics.len
        val (pat, afterPat) = pattern(if (isId(t + 1, "tracked") && t + 2 < colon) t + 2 else t + 1, colon, F)
        if (afterPat < colon && pat.kind != RustNodeKind.Error) {
          error(afterPat, s"Expected ':' after the name of the return value, found '${tok(afterPat).text}'")
        }
        val e = requiredTypeEnd(colon + 1, close)
        if (e < close) {
          if (diagnostics.len == nd) {
            error(e, s"Expected ')' after the named return type, found '${tok(e).text}'")
          }
          regions.append(Region(RegionKind.Recovered, spanOf(e, close), "return type"))
        }
        return close + 1
      }
    }
    val k = typeEnd(t, end, allowPlus)
    if (k <= t) {
      error(t, s"Expected a return type, found '${tok(t).text}'")
    }
    return k
  }

  /** the rest of a Verus specification-function type after `spec_fn` or `FnSpec`: parameters, which may
    * have names, and an optional return type (syn `parse_fn_spec`) */
  def specFnEnd(i: Z, end: Z): Z = {
    if (i >= end || !isP(i, "(")) {
      error(i, s"Expected '(' in spec_fn type, found '${tok(i).text}'")
      return i
    }
    typeList(i, end, T, F)
    val k = skipTree(i, end)
    return if (k < end && isP(k, "->")) returnTypeEnd(k + 1, end, F) else k
  }

  /** the rest of a Verus proof-function type after `proof_fn`: optional generic arguments, optional
    * `[options]`, the parameter list, and an optional return type (syn `parse_fn_proof`) */
  def proofFnEnd(i: Z, end: Z): Z = {
    var k = i
    var typeArgs: Z = 0
    if (isAngleOpen(k)) {
      val close = genericArgs(k, end) - 1
      for (r <- stream.splitTop(k + 1, close, ",") if tok(r._1).kind != RustTokenKind.Lifetime) {
        typeArgs = typeArgs + 1
      }
      k = close + 1
    }
    if (isP(k, "[")) {
      if (typeArgs > 0) {
        // (`builtin_macros` rejects it: the type argument stands for the options)
        error(k, "A proof_fn type has either a type argument or options")
      }
      k = skipTree(k, end)
    }
    if (!isP(k, "(")) {
      error(k, s"Expected '(' in proof_fn type, found '${tok(k).text}'")
      return k
    }
    typeList(k, end, T, T)
    k = skipTree(k, end)
    if (isP(k, "->")) {
      k = returnTypeEnd(k + 1, end, F)
    }
    return k
  }

  /** a type path `<T as Tr>::A`, `a::B<T>`, `Fn(A) -> B`, or a macro type `m!(…)` */
  def typePath(i: Z, end: Z): Z = {
    var k = i
    if (isAngleOpen(k)) {
      k = qselfEnd(k, end, T)
    }
    if (isP(k, "::")) {
      k = k + 1
    }
    if (verus && isId(k, "proof_fn")) {
      return proofFnEnd(k + 1, end)
    }
    if (verus && (isId(k, "spec_fn") || isId(k, "FnSpec"))) {
      return specFnEnd(k + 1, end)
    }
    var more = T
    while (more && k < end && stream.namesHere(k, verus)) {
      k = k + 1
      if (isP(k, "!") && isOpener(k + 1)) {
        return skipTree(k + 1, end)
      }
      if (isP(k, "::") && isAngleOpen(k + 1)) {
        k = genericArgs(k + 1, end)
      } else if (isAngleOpen(k)) {
        k = genericArgs(k, end)
      } else if (isP(k, "(")) {
        typeList(k, end, F, F)
        k = skipTree(k, end)
        if (isP(k, "->")) {
          k = returnTypeEnd(k + 1, end, F)
        }
      }
      if (isP(k, "::") && tok(k + 1).isIdentLike) {
        k = k + 1
      } else {
        more = F
      }
    }
    return k
  }
}
