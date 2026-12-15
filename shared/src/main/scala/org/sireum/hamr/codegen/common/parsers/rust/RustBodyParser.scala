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

  def create(toks: RustTokens, matchIdx: ISZ[Z], verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): RustBodyParser = {
    return RustBodyParser(toks = toks, matchIdx = matchIdx, verus = verus, depth = depth0, limits = limits,
      diagnostics = Buffer.create[(Span, String)](), scopes = Buffer.create[Scope](), bindings = Buffer.create[Binding](),
      scopeStack = Buffer.create[Z](), itemRanges = Buffer.create[(Z, Z, Z)](), regions = Buffer.create[Region](),
      scopeBase = scopeBase)
  }

  /** Parse a function: the parameters `params` (token ranges of whole parameters inside the
    * parentheses at `sigOpen`) in a function scope that covers the signature and the body, and the
    * body whose `{` is token `bodyOpen` (closer `bodyClose`, or the limit when unclosed); a
    * bodyless function passes `bodyOpen = -1` and `sigEnd`, the index after its signature. */
  def parseFn(toks: RustTokens, matchIdx: ISZ[Z], sigOpen: Z, params: ISZ[(Z, Z)], bodyOpen: Z, bodyClose: Z,
              sigEnd: Z, verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): BodyResult = {
    val p = create(toks = toks, matchIdx = matchIdx, verus = verus, scopeBase = scopeBase, depth0 = depth0, limits = limits)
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

  /** The index after the function return type starting at `i`, just after `->`, with diagnostics
    * and regions; for the item parser. */
  def returnTypeEndAt(toks: RustTokens, matchIdx: ISZ[Z], i: Z, end: Z, verus: B, depth0: Z, limits: ParserLimits): (Z, ISZ[(Span, String)], ISZ[Region]) = {
    val p = create(toks = toks, matchIdx = matchIdx, verus = verus, scopeBase = 0, depth0 = depth0, limits = limits)
    val k = p.returnTypeEnd(i, end, T)
    return (k, p.diagnostics.toIS, p.regions.toIS)
  }

  /** The index after the expression starting at `i` (struct literals excluded, as in Verus spec
    * clauses), with its diagnostics and regions; for the item parser (clause entries). */
  def exprEndAt(toks: RustTokens, matchIdx: ISZ[Z], i: Z, end: Z, verus: B, depth0: Z, limits: ParserLimits): (Z, ISZ[(Span, String)], ISZ[Region]) = {
    val p = create(toks = toks, matchIdx = matchIdx, verus = verus, scopeBase = 0, depth0 = depth0, limits = limits)
    val (e, k) = p.expr(i, end, 0, T)
    val k2: Z = if (e.kind == RustNodeKind.Error && k <= i) i + 1 else k
    return (k2, p.diagnostics.toIS, p.regions.toIS)
  }
}

@record class RustBodyParser(val toks: RustTokens,
                             val matchIdx: ISZ[Z],
                             val verus: B,
                             var depth: Z,
                             val limits: ParserLimits,
                             val diagnostics: Buffer[(Span, String)],
                             val scopes: Buffer[Scope],
                             val bindings: Buffer[Binding],
                             val scopeStack: Buffer[Z],
                             val itemRanges: Buffer[(Z, Z, Z)],
                             val regions: Buffer[Region],
                             val scopeBase: Z) {

  // ------------------------------------------------------------------ tokens

  @pure def tok(i: Z): RustToken = {
    val ts = toks.tokens
    return if (i >= 0 && i < ts.size) ts(i) else ts(ts.size - 1)
  }

  @pure def isP(i: Z, s: String): B = {
    return tok(i).isPunct(s)
  }

  @pure def isId(i: Z, s: String): B = {
    return tok(i).isIdent(s)
  }

  /** `a` and `b` are adjacent (no trivia between) */
  @pure def adjacent(a: Z, b: Z): B = {
    return tok(a).span.end == tok(b).span.offset
  }

  @pure def spanOf(a: Z, b: Z): Span = {
    if (b <= a) {
      return Span(tok(a).span.offset, 0)
    }
    val first = tok(a).span
    val last = tok(b - 1).span
    return Span(first.offset, last.offset + last.length - first.offset)
  }

  @pure def node(k: RustNodeKind.Type, a: Z, b: Z, children: ISZ[SyntaxNode[RustNodeKind.Type]]): SyntaxNode[RustNodeKind.Type] = {
    return SyntaxNode[RustNodeKind.Type](kind = k, span = spanOf(a, b), firstToken = a, endToken = b, children = children)
  }

  @pure def isOpener(i: Z): B = {
    return RustItemParser.isOpener(tok(i))
  }

  @pure def skipTree(i: Z, limit: Z): Z = {
    if (isOpener(i)) {
      val m = matchIdx(i)
      return if (m >= 0 && m < limit) m + 1 else limit
    }
    return i + 1
  }

  @pure def closeOf(i: Z, limit: Z): Z = {
    val m = matchIdx(i)
    return if (m >= 0 && m < limit) m else limit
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

  /** a prefix word of an identifier pattern: `ref`, `mut`, `box`, and Verus `ghost`/`tracked` */
  @pure def isPrefixWord(j: Z): B = {
    return isId(j, "ref") || isId(j, "mut") || isId(j, "box") || (verus && (isId(j, "ghost") || isId(j, "tracked")))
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
    if (isP(m, ":")) {
      m = typeEnd(m + 1, b, T)
    }
    if (m < b && pat.kind != RustNodeKind.Error) {
      error(m, s"Unexpected '${tok(m).text}' in parameter")
      regions.append(Region(RegionKind.Recovered, spanOf(m, b), "parameter"))
    }
  }

  // ------------------------------------------------------------------ recovery

  /** skip to the end of the current statement: after a top-level `;`, or before the block's `}` */
  def recoverStmt(i: Z, end: Z): Z = {
    var k = i
    while (k < end && !isP(k, ";") && !isP(k, "}")) {
      k = skipTree(k, end)
    }
    if (k < end && isP(k, ";")) {
      k = k + 1
    }
    if (k <= i) {
      k = i + 1
    }
    regions.append(Region(RegionKind.Recovered, spanOf(i, k), "statement recovery"))
    return k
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
      val (s, next) = stmt(i, close)
      stmts.append(s)
      i = if (next > i) next else i + 1
    }
    val after: Z = if (close < end) close + 1 else end
    popScope(after)
    leave()
    return (node(RustNodeKind.Block, open, after, stmts.toIS), after)
  }

  @pure def isItemStart(i: Z): B = {
    val t = tok(i)
    if (t.kind != RustTokenKind.Ident) {
      return F
    }
    val w = t.text
    if (w == "fn" || w == "struct" || w == "enum" || w == "trait" || w == "impl" || w == "mod" || w == "use" ||
      w == "type" || w == "static" || w == "extern" || w == "macro_rules" || w == "pub") {
      return T
    }
    if (w == "const") {
      return !isP(i + 1, "{") && !isId(i + 1, "move")
    }
    if (w == "unsafe") {
      return isId(i + 1, "fn") || isId(i + 1, "impl") || isId(i + 1, "trait") || isId(i + 1, "extern")
    }
    if (w == "async") {
      return isId(i + 1, "fn")
    }
    if (verus && (w == "spec" || w == "proof" || w == "exec" || w == "open" || w == "closed" || w == "broadcast")) {
      return isId(i + 1, "fn") || (isP(i + 1, "(") && w != "proof")
    }
    return F
  }

  /** end of an item inside a body: after a top-level `;`, or after its first top-level `{…}` group
    * (when not followed by `;`) */
  @pure def itemEnd(i: Z, end: Z): Z = {
    var k = i
    var sawEq = F
    while (k < end) {
      if (isP(k, ";")) {
        return k + 1
      }
      if (isP(k, "=")) {
        sawEq = T
      }
      if (isP(k, "{") && !sawEq) {
        val after = skipTree(k, end)
        return if (isP(after, ";")) after + 1 else after
      }
      k = skipTree(k, end)
    }
    return end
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
    return w == "if" || w == "match" || w == "while" || w == "loop" || w == "for" ||
      ((w == "unsafe" || w == "const" || (verus && w == "proof")) && isP(i + 1, "{"))
  }

  def stmt(i0: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    var i = i0
    // outer attributes on statements
    while (i < end && isP(i, "#") && (isP(i + 1, "[") || (isP(i + 1, "!") && isP(i + 2, "[")))) {
      val br: Z = if (isP(i + 1, "!")) i + 2 else i + 1
      i = skipTree(br, end)
    }
    if (i >= end) {
      return (node(RustNodeKind.EmptyStmt, i0, end, ISZ()), end)
    }
    if (isP(i, ";")) {
      return (node(RustNodeKind.EmptyStmt, i0, i + 1, ISZ()), i + 1)
    }
    if (isItemStart(i)) {
      val e = itemEnd(i, end)
      itemRanges.append((i0, e, depth))
      return (node(RustNodeKind.ItemStmt, i0, e, ISZ()), e)
    }
    if (isId(i, "let") || (verus && (isId(i, "ghost") || isId(i, "tracked")) && isId(i + 1, "let"))) {
      return letStmt(i0, if (isId(i, "let")) i else i + 1, end)
    }
    val (e, next) = boundaryExpr(i, end)
    if (e.kind == RustNodeKind.Error) {
      val r = recoverStmt(next, end)
      return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
    }
    if (next < end && isP(next, ";")) {
      return (node(RustNodeKind.ExprStmt, i0, next + 1, ISZ(e)), next + 1)
    }
    if (next >= end || isP(next, "}") || isBlockLike(e.kind)) {
      return (node(RustNodeKind.ExprStmt, i0, next, ISZ(e)), next)
    }
    error(next, s"Expected ';' or '}' after expression, found '${tok(next).text}'")
    val r = recoverStmt(next, end)
    return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
  }

  /** An expression under Rust's earlier boundary rule (a statement, or a match-arm body): one that
    * starts with a block-like expression ends after it unless `.`, `?`, or (Verus) `->` continues
    * it, so `true => {} (false) => {}` is two arms, not a call. */
  def boundaryExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!startsBlockLike(i)) {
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

  @pure def isBlockLike(k: RustNodeKind.Type): B = {
    return k == RustNodeKind.Block || k == RustNodeKind.If || k == RustNodeKind.Match || k == RustNodeKind.While ||
      k == RustNodeKind.Loop || k == RustNodeKind.For || k == RustNodeKind.BlockExpr || k == RustNodeKind.MacroCall
  }

  def letStmt(i0: Z, letIdx: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    var kids = ISZ[SyntaxNode[RustNodeKind.Type]]()
    // Verus `let ghost x` / `let tracked x`
    val patStart: Z = if (verus && (isId(letIdx + 1, "ghost") || isId(letIdx + 1, "tracked")) && tok(letIdx + 2).isIdentLike) letIdx + 2 else letIdx + 1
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
      case "|||" => return (11, 12)
      case "&&" => return (13, 14)
      case "&&&" => return (13, 14)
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
      } else if (verus && (isId(k, "is") || isId(k, "has") || isId(k, "matches"))) {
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
    var i = i0
    while (i < end && isP(i, "#") && (isP(i + 1, "[") || (isP(i + 1, "!") && isP(i + 2, "[")))) {
      val br: Z = if (isP(i + 1, "!")) i + 2 else i + 1
      i = skipTree(br, end)
    }
    if (i >= end) {
      error(i, "Expected an expression")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    val (o, n) = op(i)
    if (o == "-" || o == "!" || o == "*" || (verus && (o == "&&&" || o == "|||"))) {
      val bp: Z = if (o == "&&&" || o == "|||") 13 else unaryPower
      val (e, after) = expr(i + n, end, bp, noStruct)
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
        val after: Z = if (cl < end) cl + 1 else end
        e = node(RustNodeKind.Index, e.firstToken, after, ISZ(e, ix))
        k = after
      } else if (isP(k, ".")) {
        if (isId(k + 1, "await")) {
          e = node(RustNodeKind.Await, e.firstToken, k + 2, ISZ(e))
          k = k + 2
        } else if (tok(k + 1).isIdentLike || tok(k + 1).kind == RustTokenKind.Int) {
          var m = k + 2
          if (isP(m, "::") && isAngleOpen(m + 1)) {
            m = genericArgs(m + 1, end)
          }
          if (isP(m, "(")) {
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
      } else if (verus && isP(k, "->") && (tok(k + 1).isIdentLike || tok(k + 1).kind == RustTokenKind.Int)) {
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
    return (es.toIS, if (cl < end) cl + 1 else end)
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
      val after: Z = if (cl < end) cl + 1 else end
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
      if (w == "move" && (isP(i + 1, "|") || isP(i + 1, "||"))) {
        return closure(i, i + 1, end, noStruct)
      }
      if ((w == "async" || w == "static") && (isId(i + 1, "move") || isP(i + 1, "|") || isP(i + 1, "||"))) {
        val bar: Z = if (isId(i + 1, "move")) i + 2 else i + 1
        if (isP(bar, "|") || isP(bar, "||")) {
          return closure(i, bar, end, noStruct)
        }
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
        val (body, after) = blockOrError(skipSpecs(i + 1, end), end)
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
        k = skipSpecs(k, end)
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
    if (t.isIdentLike || isP(i, "::") || isP(i, "<")) {
      val afterPath = exprPath(i, end)
      if (afterPath <= i) {
        error(i, s"Expected an expression, found '${t.text}'")
        return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
      }
      // macro invocation
      if (isP(afterPath, "!") && isOpener(afterPath + 1)) {
        val after = skipTree(afterPath + 1, end)
        return (node(RustNodeKind.MacroCall, i, after, ISZ()), after)
      }
      // struct literal
      if (!noStruct && isP(afterPath, "{")) {
        return structLit(i, afterPath, end)
      }
      return (node(RustNodeKind.PathExpr, i, afterPath, ISZ()), afterPath)
    }
    error(i, s"Expected an expression, found '${t.text}'")
    return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
  }

  /** `Path { field: e, shorthand, ..base }` whose `{` is at `open` */
  def structLit(i: Z, open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val cl = closeOf(open, end)
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < cl) {
      var m = k
      while (m < cl && isP(m, "#") && isP(m + 1, "[")) {
        m = skipTree(m + 1, cl)
      }
      var quiet = F
      if (isP(m, "..")) {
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
      m = skipToSep(m, cl, F, quiet, "struct literal")
      k = if (m < cl) m + 1 else cl
    }
    val after: Z = if (cl < end) cl + 1 else end
    return (node(RustNodeKind.StructLit, i, after, kids.toIS), after)
  }

  def blockOrError(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (isP(i, "{")) {
      return block(i, end)
    }
    error(i, s"Expected a block, found '${tok(i).text}'")
    return (node(RustNodeKind.Error, i, i, ISZ()), i)
  }

  /** Verus loop specs before a loop body (`invariant …`, `decreases …`, …): skipped as tokens
    * up to the body (Phase 2 parses them) */
  @pure def skipSpecs(i: Z, end: Z): Z = {
    if (!verus || !(tok(i).kind == RustTokenKind.Ident && ops.ISZOps(RustItemParser.specKeywords).contains(tok(i).text))) {
      return i
    }
    var k = i
    while (k < end && !isP(k, "{")) {
      k = skipTree(k, end)
    }
    // the body is the last top-level `{` group before the end of the loop: skip spec groups whose
    // `{` is followed by `,`
    while (k < end && isP(k, "{") && isP(skipTree(k, end), ",")) {
      k = skipTree(k, end)
      while (k < end && !isP(k, "{")) {
        k = skipTree(k, end)
      }
    }
    return k
  }

  /** an `if`/`while` condition: a `let` chain or an expression, without struct literals */
  def condition(i: Z, end: Z, bk: BindingKind.Type): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (c, after) = expr(i, end, 0, T)
    // bind the patterns of `let` conditions in this chain
    bindLets(c, bk)
    val after2 = skipSpecs(after, end)
    return (c, after2)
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
      while (k < cl && isP(k, "#") && isP(k + 1, "[")) {
        k = skipTree(k + 1, cl)
      }
      if (k < cl) {
        val armStart = k
        pushScope(ScopeKind.MatchArm, k, k + 1)
        val (pat, afterPat) = pattern(k, cl, T)
        bindNode(pat, BindingKind.MatchArm, "")
        var m = afterPat
        var kids = ISZ(pat)
        if (isId(m, "if")) {
          val (g, afterG) = expr(m + 1, cl, 0, F)
          kids = kids :+ g
          m = afterG
        }
        if (isP(m, "=>")) {
          val (body, afterBody) = boundaryExpr(m + 1, cl)
          kids = kids :+ body
          m = afterBody
          if (body.kind == RustNodeKind.Error) {
            m = skipToSep(m, cl, F, T, "match arm")
          } else if (m < cl && !isP(m, ",") && (!isBlockLike(body.kind) || body.kind == RustNodeKind.MacroCall)) {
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
    val after: Z = if (cl < end) cl + 1 else end
    return (node(RustNodeKind.Match, i, after, scrut +: arms.toIS), after)
  }

  /** a closure whose parameter list starts at `bar` (`|` or `||`); `start` includes `move`/`async`.
    * Parameters are `pattern [: type]`, separated by `,`, up to the closing `|`. */
  def closure(start: Z, bar: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    pushScope(ScopeKind.Closure, start, start + 1)
    var k = bar + 1
    if (isP(bar, "|")) {
      while (k < end && !isP(k, "|")) {
        while (k < end && isP(k, "#") && isP(k + 1, "[")) {
          k = skipTree(k + 1, end)
        }
        val (pat, afterPat) = pattern(k, end, F)
        bindNode(pat, BindingKind.ClosureParam, "")
        var m = afterPat
        if (isP(m, ":")) {
          m = typeEnd(m + 1, end, T)
        }
        if (m < end && !isP(m, ",") && !isP(m, "|")) {
          if (pat.kind != RustNodeKind.Error) {
            error(m, s"Expected ',' or '|' in closure parameters, found '${tok(m).text}'")
          }
          val r = m
          while (m < end && !isP(m, ",") && !isP(m, "|")) {
            m = skipTree(m, end)
          }
          regions.append(Region(RegionKind.Recovered, spanOf(r, m), "closure parameters"))
        }
        if (isP(m, ",")) {
          m = m + 1
        }
        k = if (m > k) m else k + 1
      }
      k = k + 1
    }
    // optional `-> T` (a block body must follow)
    if (isP(k, "->")) {
      k = returnTypeEnd(k + 1, end, F)
    }
    k = skipSpecs(k, end)
    val (body, after) = expr(k, end, 0, noStruct)
    popScope(after)
    return (node(RustNodeKind.Closure, start, after, ISZ(body)), after)
  }

  /** an expression path `a::b::<T>::c`, `<T as Tr>::f`, `Self`; returns the index after it */
  def exprPath(i: Z, end: Z): Z = {
    var k = i
    if (isAngleOpen(k)) {
      k = genericArgs(k, end)
    }
    if (isP(k, "::")) {
      k = k + 1
    }
    var more = T
    while (more && k < end) {
      if (tok(k).isIdentLike) {
        k = k + 1
        if (isP(k, "::") && isAngleOpen(k + 1)) {
          k = genericArgs(k + 1, end)
        }
        if (isP(k, "::") && (tok(k + 1).isIdentLike || isAngleOpen(k + 1))) {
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

  /** `<`, or `<<` opening a generic list whose first argument is a qualified path
    * (`Option<<I as Iterator>::Item>`) */
  @pure def isAngleOpen(k: Z): B = {
    return isP(k, "<") || isP(k, "<<")
  }

  /** The index after the generic argument list `<…>` starting at `i` (`<` or `<<`). `>` is a single token
    * (the lexer splits `>>`, `>=`, `>>=`), so the list ends exactly at its own closer and any
    * following punctuation stays for the caller. An unclosed list (reaching `;`, a group closer, or
    * the limit) is diagnosed. */
  def genericArgs(i: Z, end: Z): Z = {
    var d: Z = 0
    var k = i
    while (k < end) {
      val t = tok(k)
      if (t.kind == RustTokenKind.Punct) {
        if (t.text == "<") {
          d = d + 1
        } else if (t.text == "<<") {
          d = d + 2
        } else if (t.text == ">") {
          d = d - 1
        } else if (t.text == ";" || RustItemParser.isCloser(t)) {
          error(i, "Unclosed generic argument list")
          regions.append(Region(RegionKind.Recovered, spanOf(i, k), "generic arguments"))
          return k
        }
      } else if (t.kind == RustTokenKind.Eof) {
        error(i, "Unclosed generic argument list")
        return k
      }
      k = skipTree(k, end)
      if (d <= 0) {
        return k
      }
    }
    return k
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
    if (isP(i, "..")) {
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
      val after: Z = if (cl < end) cl + 1 else end
      return (node(RustNodeKind.PatTuple, i, after, ps), after)
    }
    if (isP(i, "[")) {
      val cl = closeOf(i, end)
      val ps = patternList(i + 1, cl)
      val after: Z = if (cl < end) cl + 1 else end
      return (node(RustNodeKind.PatSlice, i, after, ps), after)
    }
    if (isLiteral(t) || (isP(i, "-") && isLiteral(tok(i + 1)))) {
      val litEnd: Z = if (isP(i, "-")) i + 2 else i + 1
      return rangeTail(i, litEnd, end, RustNodeKind.PatLit)
    }
    if (t.kind == RustTokenKind.Ident && isPrefixWord(i) && tok(i + 1).isIdentLike) {
      var k = i
      while (isPrefixWord(k) && tok(k + 1).isIdentLike) {
        k = k + 1
      }
      return identPattern(i, k, end)
    }
    if (t.isIdentLike || isP(i, "::") || isP(i, "<")) {
      val afterPath = exprPath(i, end)
      if (afterPath <= i) {
        error(i, s"Expected a pattern, found '${t.text}'")
        return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
      }
      if (isP(afterPath, "!") && isOpener(afterPath + 1)) {
        val after = skipTree(afterPath + 1, end)
        return (node(RustNodeKind.PatMacro, i, after, ISZ()), after)
      }
      if (isP(afterPath, "(")) {
        val cl = closeOf(afterPath, end)
        val ps = patternList(afterPath + 1, cl)
        val after: Z = if (cl < end) cl + 1 else end
        return (node(RustNodeKind.PatTupleStruct, i, after, ps), after)
      }
      if (isP(afterPath, "{")) {
        return structPattern(i, afterPath, end)
      }
      if (afterPath == i + 1 && t.isIdentLike) {
        return identPattern(i, i, end)
      }
      return rangeTail(i, afterPath, end, RustNodeKind.PatPath)
    }
    error(i, s"Expected a pattern, found '${t.text}'")
    return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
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
    val after: Z = if (cl < end) cl + 1 else end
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
    val k = typeEnd(i, end, allowPlus)
    if (k <= i) {
      error(i, s"Expected a type, found '${tok(i).text}'")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    return (node(RustNodeKind.Type, i, k, ISZ()), k)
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
      return k
    }
    val t = tok(k)
    if (isP(k, "(") || isP(k, "[")) {
      k = skipTree(k, end)
    } else if (isP(k, "!") || t.isIdent("_") || t.kind == RustTokenKind.Lifetime) {
      k = k + 1
    } else if (isId(k, "impl") || isId(k, "dyn")) {
      k = bound(k + 1, end)
      while (plus && isP(k, "+")) {
        k = bound(k + 1, end)
      }
      return k
    } else if (isId(k, "for") && isP(k + 1, "<")) {
      // higher-ranked `for<'a> fn(&'a u8)` / `for<'a> Fn(&'a u8)`
      return typeEnd(genericArgs(k + 1, end), end, plus)
    } else if (isId(k, "unsafe") || isId(k, "extern") || isId(k, "fn")) {
      if (isId(k, "unsafe")) {
        k = k + 1
      }
      if (isId(k, "extern")) {
        k = k + 1
        if (tok(k).kind == RustTokenKind.Str || tok(k).kind == RustTokenKind.RawStr) {
          k = k + 1
        }
      }
      if (isId(k, "fn")) {
        k = k + 1
      }
      if (isP(k, "(")) {
        k = skipTree(k, end)
      }
      if (isP(k, "->")) {
        k = returnTypeEnd(k + 1, end, F)
      }
      return k
    } else if (isP(k, "?") || t.isIdentLike || isP(k, "::") || isAngleOpen(k)) {
      val pathStart: Z = if (isP(k, "?")) k + 1 else k
      k = typePath(pathStart, end)
    } else {
      return k
    }
    while (plus && isP(k, "+")) {
      k = bound(k + 1, end)
    }
    return k
  }

  /** a trait or lifetime bound: `'a`, `?Sized`, `(Bound)`, `for<'a> Tr`, `Path` */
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
    if (tok(k).isIdentLike || isP(k, "::") || isAngleOpen(k)) {
      return typePath(k, end)
    }
    return k
  }

  /** A return type starting at `i`, just after `->`: an optional Verus `tracked` mode, then a type
    * (syn `ReturnType`); a missing type is diagnosed. */
  def returnTypeEnd(i: Z, end: Z, allowPlus: B): Z = {
    val t: Z = if (verus && isId(i, "tracked")) i + 1 else i
    val k = typeEnd(t, end, allowPlus)
    if (k <= t) {
      error(t, s"Expected a return type, found '${tok(t).text}'")
    }
    return k
  }

  /** the rest of a Verus proof-function type after `proof_fn`: optional generic arguments, optional
    * `[options]`, the parameter list, and an optional return type (syn `parse_fn_proof`) */
  def proofFnEnd(i: Z, end: Z): Z = {
    var k = i
    if (isAngleOpen(k)) {
      k = genericArgs(k, end)
    }
    if (isP(k, "[")) {
      k = skipTree(k, end)
    }
    if (!isP(k, "(")) {
      error(k, s"Expected '(' in proof_fn type, found '${tok(k).text}'")
      return k
    }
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
      k = genericArgs(k, end)
    }
    if (isP(k, "::")) {
      k = k + 1
    }
    if (verus && isId(k, "proof_fn")) {
      return proofFnEnd(k + 1, end)
    }
    var more = T
    while (more && k < end && tok(k).isIdentLike) {
      k = k + 1
      if (isP(k, "!") && isOpener(k + 1)) {
        return skipTree(k + 1, end)
      }
      if (isP(k, "::") && isAngleOpen(k + 1)) {
        k = genericArgs(k + 1, end)
      } else if (isAngleOpen(k)) {
        k = genericArgs(k, end)
      } else if (isP(k, "(")) {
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
