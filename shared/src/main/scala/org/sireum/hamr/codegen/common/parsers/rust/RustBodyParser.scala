// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, Span, SyntaxNode}

/* Phase 1: Rust function bodies (RobustParsers-requirements.md §5.2): statements, expressions
 * (Pratt), patterns, and types, with scopes and bindings (§5.5). Items inside bodies are left as
 * `ItemStmt` ranges for the item parser. Verus operators are recombined from adjacent
 * punctuation in Verus mode (§5.1); the rest of Verus body syntax is Phase 2. */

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
  * which may instead name a constant or unit variant (not resolved here). */
@datatype class Binding(val name: String,
                        val nameSpan: Span,
                        val patternSpan: Span,
                        val scope: Z,
                        val kind: BindingKind.Type,
                        val mutable: B,
                        val mode: String,
                        val maybeConstant: B)

@datatype class BodyResult(val node: SyntaxNode[RustNodeKind.Type],
                           val scopes: ISZ[Scope],
                           val bindings: ISZ[Binding],
                           val itemRanges: ISZ[(Z, Z)],
                           val regions: ISZ[Region],
                           /** diagnostics (span, message); the caller reports them, so a stored
                             * reporter is never deep-copied into this record */
                           val diagnostics: ISZ[(Span, String)])

object RustBodyParser {

  val kind: String = "RustBodyParser"

  /** Parse the block whose `{` is token `open` (closer `close`, or the limit when unclosed),
    * declaring `params` (token ranges of parameter patterns) in the function scope. */
  def parseFnBody(toks: RustTokens, matchIdx: ISZ[Z], open: Z, close: Z,
                  params: ISZ[(Z, Z)], verus: B, scopeBase: Z): BodyResult = {
    val p = RustBodyParser(toks = toks, matchIdx = matchIdx, verus = verus,
      pendingGt = 0, depth = 0, diagnostics = Buffer.create[(Span, String)](), scopes = Buffer.create[Scope](), bindings = Buffer.create[Binding](),
      scopeStack = Buffer.create[Z](), itemRanges = Buffer.create[(Z, Z)](), regions = Buffer.create[Region](),
      scopeBase = scopeBase)
    p.pushScope(ScopeKind.Function, open, close + 1)
    for (r <- params) {
      p.bindPattern(r._1, r._2, BindingKind.Param)
    }
    val (bodyNode, afterBody) = p.block(open, close + 1)
    p.popScope(afterBody)
    return BodyResult(node = bodyNode, scopes = p.scopes.toIS, bindings = p.bindings.toIS, itemRanges = p.itemRanges.toIS,
      regions = p.regions.toIS, diagnostics = p.diagnostics.toIS)
  }
}

@record class RustBodyParser(val toks: RustTokens,
                             val matchIdx: ISZ[Z],
                             val verus: B,
                             var pendingGt: Z,
                             var depth: Z,
                             val diagnostics: Buffer[(Span, String)],
                             val scopes: Buffer[Scope],
                             val bindings: Buffer[Binding],
                             val scopeStack: Buffer[Z],
                             val itemRanges: Buffer[(Z, Z)],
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

  /** Verus operator spelled by adjacent punctuation starting at `i` in Verus mode, with its token
    * count; otherwise the token's own punctuation (count 1). */
  @pure def op(i: Z): (String, Z) = {
    val t = tok(i)
    if (t.kind != RustTokenKind.Punct) {
      return ("", 0)
    }
    if (verus) {
      val t1 = tok(i + 1)
      val adj1 = t1.kind == RustTokenKind.Punct && adjacent(i, i + 1)
      val t2 = tok(i + 2)
      val adj2 = adj1 && t2.kind == RustTokenKind.Punct && adjacent(i + 1, i + 2)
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

  /** Record every binding identifier in the pattern tokens `[a, b)` (a syntactic walk: identifiers
    * that are not path segments, field names, or followed by `(`/`{`/`::`). */
  def bindPattern(a: Z, b: Z, k: BindingKind.Type): Unit = {
    var i = a
    var mutNext = F
    var modeNext: String = ""
    while (i < b) {
      val t = tok(i)
      if (t.kind == RustTokenKind.Ident && (t.text == "mut")) {
        mutNext = T
        i = i + 1
      } else if (t.kind == RustTokenKind.Ident && (t.text == "ref" || t.text == "box")) {
        i = i + 1
      } else if (t.kind == RustTokenKind.Ident && (t.text == "tracked" || t.text == "ghost")) {
        modeNext = t.text
        i = i + 1
      } else if (t.isIdentLike) {
        val prevIsPath = i > a && (isP(i - 1, "::") || isP(i - 1, "."))
        val nextIsPath = isP(i + 1, "::") || isP(i + 1, "(") || isP(i + 1, "{") || isP(i + 1, "!")
        val isFieldName = isP(i + 1, ":") && !isP(i + 1, "::") && i > a && (isP(i - 1, "{") || isP(i - 1, ","))
        if (t.isIdent("_") || prevIsPath || nextIsPath || isFieldName || t.text == "true" || t.text == "false" ||
          t.text == "self" || t.text == "Self" || t.text == "crate" || t.text == "super") {
          i = i + 1
        } else {
          val c0 = conversions.String.toCis(t.text)
          val upper = c0.size > 0 && 'A' <= c0(0) && c0(0) <= 'Z'
          bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = spanOf(a, b), scope = currentScope,
            kind = k, mutable = mutNext, mode = modeNext, maybeConstant = upper))
          mutNext = F
          modeNext = ""
          i = i + 1
        }
      } else if (t.kind == RustTokenKind.Punct && t.text == ":" && !isP(i, "::")) {
        // `name: pattern` in a struct pattern is handled by the field-name test; a `:` followed by
        // a type (closure/fn parameter) ends the pattern
        if (i > a && tok(i - 1).isIdentLike && !(i - 1 > a && (isP(i - 2, "{") || isP(i - 2, ",")))) {
          i = b
        } else {
          i = i + 1
        }
      } else {
        i = i + 1
      }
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
    val close = closeOf(open, end)
    pushScope(ScopeKind.Block, open, close + 1)
    var stmts = ISZ[SyntaxNode[RustNodeKind.Type]]()
    var i = open + 1
    while (i < close) {
      val (s, next) = stmt(i, close)
      stmts = stmts :+ s
      i = if (next > i) next else i + 1
    }
    popScope(if (close < end) close + 1 else end)
    val after: Z = if (close < end) close + 1 else end
    return (node(RustNodeKind.Block, open, after, stmts), after)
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
      itemRanges.append((i0, e))
      return (node(RustNodeKind.ItemStmt, i0, e, ISZ()), e)
    }
    if (isId(i, "let") || (verus && (isId(i, "ghost") || isId(i, "tracked")) && isId(i + 1, "let"))) {
      return letStmt(i0, if (isId(i, "let")) i else i + 1, end)
    }
    val (e, next) = expr(i, end, 0, F)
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
      val (ty, afterTy) = typ(i + 1, end)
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
    val before = bindings.size
    bindPattern(patStart, afterPat, BindingKind.Let)
    if (mode != "") {
      var j = before
      while (j < bindings.size) {
        bindings.data(j) = bindings.data(j)(mode = mode)
        j = j + 1
      }
    }
    if (isP(i, ";")) {
      return (node(RustNodeKind.LetStmt, i0, i + 1, kids), i + 1)
    }
    error(i, s"Expected ';' after let statement, found '${tok(i).text}'")
    val r = recoverStmt(i, end)
    return (node(RustNodeKind.LetStmt, i0, r, kids), r)
  }

  // ------------------------------------------------------------------ expressions

  /** binding power of a binary operator (left, right); (0, 0) when `o` is not binary.
    * Verus levels (§5.3, inventory §5) sit below `||`. */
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

  val castPower: Z = 29
  val unaryPower: Z = 31

  /** Parse an expression with minimum binding power `minBp`; `noStruct` forbids struct literals
    * (`if`/`while`/`match`/`for` heads). Never fails: on an unexpected token it returns an `Error`
    * node and the caller recovers. */
  def expr(i: Z, end: Z, minBp: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (depth > ParserLimits.maxNesting) {
      error(i, s"Expression nesting deeper than ${ParserLimits.maxNesting}")
      val e = skipTree(i, end)
      regions.append(Region(RegionKind.Opaque, spanOf(i, e), "nesting limit"))
      return (node(RustNodeKind.Error, i, e, ISZ()), e)
    }
    depth = depth + 1
    val (lhs0, after0) = prefix(i, end, noStruct)
    var lhs = lhs0
    var k = after0
    var done = lhs.kind == RustNodeKind.Error
    while (!done && k < end) {
      val (o, n) = op(k)
      if (o == "as" || isId(k, "as")) {
        if (castPower < minBp) {
          done = T
        } else {
          val (ty, afterTy) = typ(k + 1, end)
          lhs = node(RustNodeKind.Cast, lhs.firstToken, afterTy, ISZ(lhs, ty))
          k = afterTy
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
          val (rhs, afterRhs) = expr(k + n, end, rbp, noStruct)
          val kind: RustNodeKind.Type = if (lbp == 2) RustNodeKind.Assign else RustNodeKind.Binary
          lhs = node(kind, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
          k = afterRhs
          if (rhs.kind == RustNodeKind.Error) {
            done = T
          }
        }
      } else {
        done = T
      }
    }
    depth = depth - 1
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
  def prefix(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (i >= end) {
      error(i, "Expected an expression")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    val (o, n) = op(i)
    // outer and inner attributes on expressions (`#[trigger]`, `#![auto]`)
    if (isP(i, "#") && isP(i + 1, "[")) {
      return prefix(skipTree(i + 1, end), end, noStruct)
    }
    if (isP(i, "#") && isP(i + 1, "!") && isP(i + 2, "[")) {
      return prefix(skipTree(i + 2, end), end, noStruct)
    }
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
        val (ix, _) = expr(k + 1, cl, 0, F)
        val after: Z = if (cl < end) cl + 1 else end
        e = node(RustNodeKind.Index, e.firstToken, after, ISZ(e, ix))
        k = after
      } else if (isP(k, ".")) {
        if (isId(k + 1, "await")) {
          e = node(RustNodeKind.Await, e.firstToken, k + 2, ISZ(e))
          k = k + 2
        } else if (tok(k + 1).isIdentLike || tok(k + 1).kind == RustTokenKind.Int) {
          var m = k + 2
          if (isP(m, "::") && isP(m + 1, "<")) {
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
    var es = ISZ[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < cl) {
      val (e, after) = expr(k, cl, 0, F)
      es = es :+ e
      var m = after
      if (e.kind == RustNodeKind.Error || !(m >= cl || isP(m, ","))) {
        if (e.kind != RustNodeKind.Error) {
          error(m, s"Expected ',' or ')', found '${tok(m).text}'")
        }
        while (m < cl && !isP(m, ",")) {
          m = skipTree(m, cl)
        }
      }
      k = if (m < cl && isP(m, ",")) m + 1 else if (m > k) m else k + 1
    }
    return (es, if (cl < end) cl + 1 else end)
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
      val cl = closeOf(i, end)
      // `[e; n]` or `[e, …]`: parse elements separated by `,` or `;`
      var es = ISZ[SyntaxNode[RustNodeKind.Type]]()
      var k = i + 1
      while (k < cl) {
        val (e, after) = expr(k, cl, 0, F)
        es = es :+ e
        var m = after
        while (m < cl && !isP(m, ",") && !isP(m, ";")) {
          m = skipTree(m, cl)
        }
        k = if (m < cl) m + 1 else cl
      }
      val after: Z = if (cl < end) cl + 1 else end
      return (node(RustNodeKind.Array, i, after, es), after)
    }
    if (isP(i, "{")) {
      return block(i, end)
    }
    if (isP(i, "|") || isP(i, "||")) {
      return closure(i, i, end, noStruct)
    }
    if (t.kind == RustTokenKind.Lifetime && isP(i + 1, ":")) {
      // labeled loop or block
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
        bindPattern(i + 1, afterPat, BindingKind.For)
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
        val cl = closeOf(afterPath, end)
        var kids = ISZ[SyntaxNode[RustNodeKind.Type]]()
        var k = afterPath + 1
        while (k < cl) {
          var m = k
          if (isP(m, "..")) {
            val (b, afterB) = expr(m + 1, cl, 0, F)
            kids = kids :+ b
            m = afterB
          } else {
            // `name: expr` or shorthand `name`
            if (tok(m).isIdentLike || tok(m).kind == RustTokenKind.Int) {
              m = m + 1
            }
            if (isP(m, ":")) {
              val (v, afterV) = expr(m + 1, cl, 0, F)
              kids = kids :+ v
              m = afterV
            }
          }
          while (m < cl && !isP(m, ",")) {
            m = skipTree(m, cl)
          }
          k = if (m < cl) m + 1 else cl
        }
        val after: Z = if (cl < end) cl + 1 else end
        return (node(RustNodeKind.StructLit, i, after, kids), after)
      }
      return (node(RustNodeKind.PathExpr, i, afterPath, ISZ()), afterPath)
    }
    error(i, s"Expected an expression, found '${t.text}'")
    return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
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

  def bindLets(n: SyntaxNode[RustNodeKind.Type], bk: BindingKind.Type): Unit = {
    if (n.kind == RustNodeKind.Let && n.children.nonEmpty) {
      val pat = n.children(0)
      bindPattern(pat.firstToken, pat.endToken, bk)
    } else if (n.kind == RustNodeKind.Binary) {
      for (ch <- n.children) {
        bindLets(ch, bk)
      }
    }
  }

  def ifExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    pushScope(ScopeKind.Block, i, i + 1)
    val (cond, afterCond) = condition(i + 1, end, BindingKind.IfLet)
    val (thn, afterThen) = blockOrError(afterCond, end)
    popScope(afterThen)
    var kids = ISZ(cond, thn)
    var k = afterThen
    if (isId(k, "else")) {
      if (isId(k + 1, "if")) {
        val (e, after) = ifExpr(k + 1, end)
        kids = kids :+ e
        k = after
      } else {
        val (e, after) = blockOrError(k + 1, end)
        kids = kids :+ e
        k = after
      }
    }
    return (node(RustNodeKind.If, i, k, kids), k)
  }

  def matchExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (scrut, afterScrut) = expr(i + 1, end, 0, T)
    if (!isP(afterScrut, "{")) {
      error(afterScrut, "Expected '{' after match scrutinee")
      return (node(RustNodeKind.Error, i, afterScrut, ISZ(scrut)), afterScrut)
    }
    val cl = closeOf(afterScrut, end)
    var arms = ISZ[SyntaxNode[RustNodeKind.Type]]()
    var k = afterScrut + 1
    while (k < cl) {
      while (k < cl && isP(k, "#") && isP(k + 1, "[")) {
        k = skipTree(k + 1, cl)
      }
      if (k < cl) {
        val armStart = k
        pushScope(ScopeKind.MatchArm, k, k + 1)
        val (pat, afterPat) = pattern(k, cl, T)
        bindPattern(k, afterPat, BindingKind.MatchArm)
        var m = afterPat
        var kids = ISZ(pat)
        if (isId(m, "if")) {
          val (g, afterG) = expr(m + 1, cl, 0, F)
          kids = kids :+ g
          m = afterG
        }
        if (isP(m, "=>")) {
          val (body, afterBody) = expr(m + 1, cl, 0, F)
          kids = kids :+ body
          m = afterBody
          if (body.kind == RustNodeKind.Error) {
            while (m < cl && !isP(m, ",")) {
              m = skipTree(m, cl)
            }
          }
        } else {
          error(m, s"Expected '=>' in match arm, found '${tok(m).text}'")
          while (m < cl && !isP(m, ",")) {
            m = skipTree(m, cl)
          }
        }
        popScope(m)
        if (m < cl && isP(m, ",")) {
          m = m + 1
        }
        arms = arms :+ node(RustNodeKind.MatchArm, armStart, m, kids)
        k = if (m > k) m else k + 1
      }
    }
    val after: Z = if (cl < end) cl + 1 else end
    return (node(RustNodeKind.Match, i, after, scrut +: arms), after)
  }

  /** a closure whose parameter list starts at `bar` (`|` or `||`); `start` includes `move`/`async` */
  def closure(start: Z, bar: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    pushScope(ScopeKind.Closure, start, start + 1)
    var k = bar + 1
    if (isP(bar, "|")) {
      // parameters until the closing `|` (patterns may contain `|` only inside delimiters)
      while (k < end && !isP(k, "|")) {
        val ps = k
        while (k < end && !isP(k, ",") && !isP(k, "|")) {
          k = skipTree(k, end)
        }
        bindPattern(ps, k, BindingKind.ClosureParam)
        if (isP(k, ",")) {
          k = k + 1
        }
      }
      k = k + 1
    }
    // optional `-> T` (a block body must follow)
    if (isP(k, "->")) {
      val (_, afterTy) = typ(k + 1, end)
      k = afterTy
    }
    k = skipSpecs(k, end)
    val (body, after) = expr(k, end, 0, noStruct)
    popScope(after)
    return (node(RustNodeKind.Closure, start, after, ISZ(body)), after)
  }

  /** an expression path `a::b::<T>::c`, `<T as Tr>::f`, `Self`; returns the index after it */
  @pure def exprPath(i: Z, end: Z): Z = {
    var k = i
    if (isP(k, "<")) {
      k = genericArgs(k, end)
    }
    if (isP(k, "::")) {
      k = k + 1
    }
    var more = T
    while (more && k < end) {
      if (tok(k).isIdentLike) {
        k = k + 1
        if (isP(k, "::") && isP(k + 1, "<")) {
          k = genericArgs(k + 1, end)
        }
        if (isP(k, "::") && (tok(k + 1).isIdentLike || isP(k + 1, "<"))) {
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

  /** index after a generic argument list `<…>` starting at `i` (`<`); splits `>>`, `>=`, `>>=` */
  @pure def genericArgs(i: Z, end: Z): Z = {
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
        } else if (t.text == ">>") {
          d = d - 2
        } else if (t.text == ">=") {
          d = d - 1
        } else if (t.text == ">>=") {
          d = d - 2
        } else if (t.text == ";" || (t.text == "{" && d <= 0)) {
          return k
        }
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
    var ps = ISZ(p0)
    var m = after0
    while (isP(m, "|") && m < end) {
      val (p1, after1) = patternNoAlt(m + 1, end)
      ps = ps :+ p1
      m = if (after1 > m) after1 else m + 1
    }
    return (node(RustNodeKind.PatOr, i, m, ps), m)
  }

  def patternNoAlt(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    if (i >= end) {
      error(i, "Expected a pattern")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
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
    if (t.kind == RustTokenKind.Ident && (t.text == "ref" || t.text == "mut" || t.text == "box")) {
      var k = i
      while (isId(k, "ref") || isId(k, "mut") || isId(k, "box")) {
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
        val cl = closeOf(afterPath, end)
        var ps = ISZ[SyntaxNode[RustNodeKind.Type]]()
        var k = afterPath + 1
        while (k < cl) {
          var m = k
          while (isP(m, "#") && isP(m + 1, "[")) {
            m = skipTree(m + 1, cl)
          }
          if (tok(m).isIdentLike || tok(m).kind == RustTokenKind.Int) {
            if (isP(m + 1, ":")) {
              val (p, afterP) = pattern(m + 2, cl, T)
              ps = ps :+ p
              m = afterP
            } else {
              val (p, afterP) = patternNoAlt(m, cl)
              ps = ps :+ p
              m = afterP
            }
          } else if (isId(m, "ref") || isId(m, "mut") || isId(m, "box")) {
            val (p, afterP) = patternNoAlt(m, cl)
            ps = ps :+ p
            m = afterP
          } else if (isP(m, "..")) {
            m = m + 1
          }
          while (m < cl && !isP(m, ",")) {
            m = skipTree(m, cl)
          }
          k = if (m < cl) m + 1 else cl
        }
        val after: Z = if (cl < end) cl + 1 else end
        return (node(RustNodeKind.PatStruct, i, after, ps), after)
      }
      if (afterPath == i + 1 && t.isIdentLike) {
        return identPattern(i, i, end)
      }
      return rangeTail(i, afterPath, end, RustNodeKind.PatPath)
    }
    error(i, s"Expected a pattern, found '${t.text}'")
    return (node(RustNodeKind.Error, i, i + 1, ISZ()), i + 1)
  }

  /** `ref`/`mut` prefixes `[start, nameIdx)`, then a name, then an optional `@ subpattern` */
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
    var ps = ISZ[SyntaxNode[RustNodeKind.Type]]()
    var k = a
    while (k < b) {
      val (p, after) = pattern(k, b, T)
      ps = ps :+ p
      var m = after
      while (m < b && !isP(m, ",")) {
        m = skipTree(m, b)
      }
      k = if (m < b) m + 1 else b
    }
    return ps
  }

  // ------------------------------------------------------------------ types

  /** A type: kept as one `Type` node over its tokens (structure is not needed for the index).
    * It ends at a top-level `,` `;` `=` `)` `]` `}` `|` `{` (when not inside `<…>`), or at `>`
    * closing an enclosing generic list. */
  def typ(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    var k = i
    var d: Z = 0
    var done = F
    while (!done && k < end) {
      val t = tok(k)
      if (t.kind == RustTokenKind.Punct) {
        val s = t.text
        if (s == "<") {
          d = d + 1
          k = k + 1
        } else if (s == "<<") {
          d = d + 2
          k = k + 1
        } else if ((s == ">" || s == ">=") && d > 0) {
          d = d - 1
          k = k + 1
        } else if ((s == ">>" || s == ">>=") && d > 0) {
          d = d - 2
          k = k + 1
          if (d < 0) {
            d = 0
          }
        } else if (s == "->" || s == "::" || s == "&" || s == "&&" || s == "*" || s == "'" || s == "+" || s == "?" || s == "!" || (s == ":" && d > 0) || (s == "=" && d > 0) || (s == "," && d > 0)) {
          k = k + 1
        } else if (s == "(" || s == "[") {
          k = skipTree(k, end)
        } else if (s == "{" && d > 0) {
          k = skipTree(k, end)
        } else {
          done = T
        }
      } else if (t.kind == RustTokenKind.Ident && d == 0 && (t.text == "as" || t.text == "else" || t.text == "in" || t.text == "where")) {
        done = T
      } else if (t.kind == RustTokenKind.Eof) {
        done = T
      } else {
        k = k + 1
      }
    }
    if (k == i) {
      error(i, s"Expected a type, found '${tok(i).text}'")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    return (node(RustNodeKind.Type, i, k, ISZ()), k)
  }
}
