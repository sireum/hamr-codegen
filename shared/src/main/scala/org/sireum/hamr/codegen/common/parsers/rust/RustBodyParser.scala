// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, Span, SyntaxNode}

/* Phase 1: Rust function bodies (RobustParsers-requirements.md §5.2): statements, expressions
 * (Pratt), patterns, and types, with scopes and bindings (§5.5). Items inside bodies are left as
 * `ItemStmt` ranges for the item parser. Verus operators are recombined from adjacent
 * punctuation in Verus mode (§5.1), and Verus statements and expressions are parsed there (§5.3).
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
  // Verus expressions (§5.3)
  /** `e is V`, `e isnt V`, `e !is V`: `e` and the variant's name */
  "Is"
  /** `e has x`, `e hasnt x`, `e !has x` */
  "Has"
  /** `e matches P`, with what `==>`, `&&`, or `&&&` continues it by */
  "Matches"
  /** `assert(e)`, with a block when a proof follows `by`; its `requires` is a clause */
  "Assert"
  /** `assert forall|x| #![trigger t] e implies e2 by { … }`: triggers, expressions, block */
  "AssertForall"
  "Assume"
  /** `reveal(f)`, `reveal_with_fuel(f, n)`, `hide(f)` */
  "Reveal"
  "Final"
  /** `#[trigger] e` with `e`, or `#![trigger t, …]`, `#![auto]`, `#![all_triggers]` of a quantifier with the terms */
  "Trigger"
  /** `atomically |u| { … }` after the arguments of a call */
  "Atomically"
  /** `proof_fn[options]` of a proof closure, its first child */
  "ProofFn"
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
  /** one entry of a clause */
  "Clause"
  /** the names of a `matches` pattern, over what continues it */
  "Matches"
  /** the names bound by a call's `atomically |u| -> (r: T)` */
  "Atomically"
  /** the update `au` of a function's `atomically (au) { … }`, which its other clauses and its body see */
  "AtomicUpdate"
  /** the permission names before or after the `->` of a function's atomic spec */
  "AtomicSpec"
  /** the outputs of a function's `with … -> …`, which its `ensures` see; in the macro form, where the clause has
    * no effect, also its inputs, and nothing sees either */
  "With"
  /** the name or pattern of a return value, which only `ensures` see */
  "Return"
  /** the iterator name of `for x in it: e` */
  "LoopIterator"
  /** what a `for` loop iterates over, which sees neither the pattern nor the iterator's name */
  "Iterated"
}

@enum object BindingKind {
  "Param"
  "Let"
  "ClosureParam"
  /** a variable bound by `forall`, `exists`, or `choose` */
  "Quantifier"
  /** a name in the pattern of `e matches P ==> …` */
  "Matches"
  /** the update function `u` of a call's `atomically |u|` */
  "UpdateFn"
  /** an atomic update: the one of a function's `atomically (au)`, or a name in a call's `atomically |u| -> au` */
  "AtomicUpdate"
  /** a permission name of a function's atomic spec */
  "AtomicPerm"
  /** an erased input of a function's `with`, like a parameter */
  "WithInput"
  /** an erased output of a function's `with`, like a return value */
  "WithOutput"
  /** the iterator name of a `for` loop */
  "Iterator"
  /** a name in the return pattern of a function or closure */
  "Return"
  "IfLet"
  "WhileLet"
  "For"
  "MatchArm"
  /** a name that a Verus macro declares for its block: `k` of `assert_maps_equal!(a, b, k => { … })`, the name of
    * `open_atomic_invariant!`, the pattern of `open_atomic_update!`, and `prev`, `next`, `ret`, and `g` of
    * `atomic_with_ghost!` */
  "Macro"
}

/** A lexical scope. What is visible in it: its own bindings, then those of the scopes in `sees`, then what is
  * visible in `parent`. `sees` is for names that only some parts of a contract see, such as a return value's
  * name (`RustIndex.visibleScopes`). */
@datatype class Scope(val id: Z, val kind: ScopeKind.Type, val span: Span, val parent: Z, val sees: ISZ[Z])

/** A binding identifier (§5.5): `maybeConstant` marks an upper-case single-identifier pattern,
  * which may instead name a constant or unit variant (not resolved here). `mutable` is the
  * binding's own `mut` (not a `&mut` reference pattern's, and not `ref mut`). `mode` is `ghost` or `tracked`
  * when the declaration says so, by that word or by `Ghost(x)` or `Tracked(x)`; a mode that follows from the
  * function is not computed. */
@datatype class Binding(val name: String,
                        val nameSpan: Span,
                        val patternSpan: Span,
                        val scope: Z,
                        val kind: BindingKind.Type,
                        val mutable: B,
                        val mode: String,
                        val maybeConstant: B)

/** What a clause belongs to (§5.3), in the macro form or an attribute. It decides how the clause list ends and whether a block is an
  * entry or the body that follows. */
@enum object ClauseContext {
  /** a function's */
  "Signature"
  "AssumeSpecification"
  /** a `const`'s or `static`'s */
  "Constant"
  "Closure"
  "While"
  "Loop"
  "For"
  /** an `assert(…) by(prover)` */
  "Assert"
  /** a call's `atomically loop` */
  "Atomically"
  /** the block of a function's `atomically (au) { … }` */
  "AtomicSpec"
  /** the erased arguments and results of a call, or the erased fields of a struct literal: `#[verus_spec(with …)]` or
    * `proof_with!(…)` before it or before its `let` */
  "Call"
}

/** One entry of a clause: its token range without the comma, where its expression starts after its
  * attributes, those attributes (not `#[trigger]`, which marks a part of the expression), its scope, and
  * its tree. An argument of `with` or a permission of an atomic spec has its pattern as the tree, its mode, and
  * the token range of its type. */
@datatype class EntryHead(val first: Z, val exprFirst: Z, val end: Z, val attrs: ISZ[(Z, Z)], val scope: Z, val nodeOpt: Option[SyntaxNode[RustNodeKind.Type]],
                          val mode: String, val typ: (Z, Z))

/** A part after the entries of a clause: `when e`, `via e`, or `-> p: T`; in an atomic spec, `type P`, a
  * permission `p: T` before the arrow, whose `keyword` is the `(`, or one after it. */
@datatype class PartHead(val keyword: Z, val entry: EntryHead)

/** A clause as token indices: what it belongs to (`owner` is the keyword of the item, loop, assertion, or call-site
  * `atomically`, after a label, or the first token of the closure), whether it is in an attribute, its keyword, the triggers that apply to all of an `ensures`, its entries, and the parts
  * after them. The prover of `by(p)`, the set of `opens_invariants`, and the name in `atomically (u)`
  * are entries. */
@datatype class ClauseHead(val context: ClauseContext.Type, val inAttr: B, val owner: Z, val keyword: Z, val triggers: ISZ[SyntaxNode[RustNodeKind.Type]],
                           val entries: ISZ[EntryHead], val parts: ISZ[PartHead]) {

  /** it belongs to the item itself, not to a loop or closure in it */
  @strictpure def isItemClause: B = context == ClauseContext.Signature || context == ClauseContext.Constant || context == ClauseContext.AssumeSpecification
}

/** A `with` before an expression or a `let` (syn `WithSpecOnExpr`): its first token (`with`, or the name of
  * `proof_with!`), what it has, and the pattern after `=>`. */
@datatype class WithHead(val keyword: Z, val hasInputs: B, val hasFields: B, val outputsOpt: Option[SyntaxNode[RustNodeKind.Type]]) {

  @strictpure def needsCall: B = hasInputs || outputsOpt.nonEmpty
}

/** What the entries of a contract see, as scopes; -1 for none. `parent` is the parent of their scopes, and
  * `ensuresParent` that of `ensures`; `update` has a function's atomic update, `old` and `result` the permissions
  * before and after the arrow of its atomic spec, `ret` the return value, and `outs` the outputs of `with`. A
  * contract has one of each: where a damaged one repeats a clause, the last counts. `inAtomic` is the contract
  * in the block of an atomic spec.
  *
  * The order is that of shadowing in what `builtin_macros` generates: a function's `ensures` unpack the
  * permissions around each entry, but the clauses in the block unpack the function's parameters after its
  * permissions. */
@datatype class ContractView(val parent: Z, val ensuresParent: Z, val update: Z, val old: Z, val result: Z, val ret: Z, val outs: Z, val inAtomic: B) {

  /** the scopes that entries see before `parent`, the innermost first */
  @pure def sees: ISZ[Z] = {
    val r: ISZ[Z] = if (inAtomic) ISZ(parent, old) else ISZ(update)
    return for (x <- r if x >= 0) yield x
  }

  /** the scopes that the entries of `ensures` see before `ensuresParent`, the innermost first */
  @pure def ensuresSees: ISZ[Z] = {
    val r: ISZ[Z] = if (inAtomic) ISZ(parent, result, old) else ISZ(result, old, ret, outs, update)
    return for (x <- r if x >= 0) yield x
  }
}

object ContractView {
  @strictpure def of(parent: Z, ensuresParent: Z): ContractView =
    ContractView(parent = parent, ensuresParent = ensuresParent, update = -1, old = -1, result = -1, ret = -1, outs = -1, inAtomic = F)
}

/** What one item contains below its header: scopes and bindings (of its parameters, clauses, and body),
  * the tree of a function's body or a constant's initializer (None without one), and every clause, those
  * of loops and closures included, in source order. */
@datatype class BodyResult(val nodeOpt: Option[SyntaxNode[RustNodeKind.Type]],
                           val scopes: ISZ[Scope],
                           val bindings: ISZ[Binding],
                           val clauses: ISZ[ClauseHead],
                           /** nested items: token range, the nesting depth around it, and whether they are in Verus code, so item
                             * parsing continues the same nesting budget (§4) */
                           val itemRanges: ISZ[(Z, Z, Z, B, B)],
                           val regions: ISZ[Region],
                           /** diagnostics (span, message); the caller reports them, so a stored
                             * reporter is never deep-copied into this record */
                           val diagnostics: ISZ[(Span, String)],
                           /** `proof_with!` has an effect in the item (`RustBodyParser.inSpec`) */
                           val inSpec: B,
                           /** the fields of a struct or union, or the variants of an enum, with what their types and
                             * discriminants hold among the rest */
                           val fields: ISZ[FieldHead],
                           val variants: ISZ[VariantHead],
                           /** the token ranges of the contracts in attributes of statements and expressions and of
                             * `proof_with!` payloads, from opener to closer, whose GUMBO labels must belong to an entry */
                           val envelopes: ISZ[(Z, Z)],
                           /** the field token of each `invariant on f` declaration of a `struct_with_invariants!` body */
                           val invariantFields: ISZ[Z],
                           /** the starts of the `itemRanges` right after a statement recovery that skipped `pub` or a qualifier
                             * word: the item may have lost its visibility, qualifiers, or mode, as at item level */
                           val damagedItems: ISZ[Z])

/** the sizes of what a `RustBodyParser` records */
@datatype class ParserMark(val diagnostics: Z, val scopes: Z, val bindings: Z, val clauses: Z, val itemRanges: Z, val openLets: Z, val regions: Z,
                           val envelopes: Z)

/** what follows a `->`: the index after it, the pattern of a named return value, its mode, and its type */
@datatype class ReturnPart(val end: Z, val patternOpt: Option[SyntaxNode[RustNodeKind.Type]], val tracked: B, val typ: (Z, Z)) {

  @pure def head(first: Z): ReturnHead = {
    val pattern: (Z, Z) = patternOpt match {
      case Some(p) => (p.firstToken, p.endToken)
      case _ => (first, first)
    }
    return ReturnHead(all = (first, end), pattern = pattern, typ = typ, tracked = tracked)
  }
}

object RustBodyParser {

  val kind: String = "RustBodyParser"

  def create(stream: RustStream, verus: B, scopeBase: Z, depth0: Z, limits: ParserLimits): RustBodyParser = {
    return RustBodyParser(stream = stream, verus = verus, depth = depth0, limits = limits,
      diagnostics = Buffer.create[(Span, String)](), scopes = Buffer.create[Scope](), bindings = Buffer.create[Binding](),
      scopeStack = Buffer.create[Z](), openLets = Buffer.create[Z](), itemRanges = Buffer.create[(Z, Z, Z, B, B)](), regions = Buffer.create[Region](),
      clauses = Buffer.create[ClauseHead](), scopeBase = scopeBase, brokenList = F, bodyNode = None(), ownerSpecs = ISZ(), inSpec = F,
      envelopes = Buffer.create[(Z, Z)](), stmtMacro = -1, invariantBody = F, invariantFields = Buffer.create[Z](), inGhost = F, damagedItems = Buffer.create[Z]())
  }

  /** Parse the item starting at `i`, a function's parameters, clauses, and body included; members of
    * impls and other containers, and items nested in a body, are left to the item parser. `inSpec` as in
    * `RustBodyParser`, for what is around the item. */
  def itemAt(stream: RustStream, i: Z, end: Z, verus: B, inSpec: B, invariantBody: B, scopeBase: Z, depth0: Z, limits: ParserLimits): (ItemHead, BodyResult) = {
    val p = create(stream = stream, verus = verus, scopeBase = scopeBase, depth0 = depth0, limits = limits)
    p.inSpec = inSpec
    p.invariantBody = invariantBody
    val h = p.itemHead(i, end, T)
    var fields = ISZ[FieldHead]()
    var variants = ISZ[VariantHead]()
    if (h.bodyOpen >= 0 && (h.kind == RustItemKind.Struct || h.kind == RustItemKind.Union)) {
      fields = p.fieldHeads(h.bodyOpen, h.end)
    } else if (h.bodyOpen >= 0 && h.kind == RustItemKind.Enum) {
      variants = p.variantHeads(h.bodyOpen, h.end)
    }
    for (k <- p.openLets.toIS) {
      p.misplacedLet(k)
    }
    // in source order, which label attachment relies on: a constant's attributes are read after its value
    val clauses = ops.ISZOps(p.clauses.toIS).sortWith((x: ClauseHead, y: ClauseHead) => x.keyword < y.keyword)
    val itemRanges = ops.ISZOps(p.itemRanges.toIS).sortWith((x: (Z, Z, Z, B, B), y: (Z, Z, Z, B, B)) => x._1 < y._1)
    return (h, BodyResult(nodeOpt = p.bodyNode, scopes = p.scopes.toIS, bindings = p.bindings.toIS, clauses = clauses,
      itemRanges = itemRanges, regions = p.regions.toIS, diagnostics = p.diagnostics.toIS, inSpec = p.inSpec,
      fields = fields, variants = variants, envelopes = p.envelopes.toIS, invariantFields = p.invariantFields.toIS, damagedItems = p.damagedItems.toIS))
  }

  /** what is wrong in the attributes in `[a, b)`; for the item parser */
  def checkAttrsAt(stream: RustStream, a: Z, b: Z, limits: ParserLimits): ISZ[(Span, String)] = {
    val p = create(stream = stream, verus = F, scopeBase = 0, depth0 = 0, limits = limits)
    p.checkAttrs(a, b)
    return p.diagnostics.toIS
  }

}

@record class RustBodyParser(val stream: RustStream,
                             /** Verus syntax is recognized: in `verus! { … }`, and in the clauses of an attribute */
                             var verus: B,
                             var depth: Z,
                             val limits: ParserLimits,
                             val diagnostics: Buffer[(Span, String)],
                             val scopes: Buffer[Scope],
                             val bindings: Buffer[Binding],
                             val scopeStack: Buffer[Z],
                             /** the `let` conditions (token indices) that no `if`, `while`, or match guard has yet */
                             val openLets: Buffer[Z],
                             val itemRanges: Buffer[(Z, Z, Z, B, B)],
                             val regions: Buffer[Region],
                             val clauses: Buffer[ClauseHead],
                             val scopeBase: Z,
                             /** the list of the attribute being parsed is not closed by its own `)`, so one in it may
                               * have taken another's place */
                             var brokenList: B,
                             /** the function body or `const`/`static` initializer parsed last by `itemHead` */
                             var bodyNode: Option[SyntaxNode[RustNodeKind.Type]],
                             /** the `verus_spec` attributes of the expression parsed next (`takeSpecs`) */
                             var ownerSpecs: ISZ[AttrMacro],
                             /** The code here is that of `#[verus_spec]` or `#[verus_verify]`, which gives each `proof_with!` to
                               * the statement after it; elsewhere the macro has no effect. */
                             var inSpec: B,
                             /** the contracts in attributes of statements and expressions and the `proof_with!` payloads read so far
                               * (`BodyResult.envelopes`) */
                             val envelopes: Buffer[(Z, Z)],
                             /** the first token of the macro that starts the statement being parsed, if any: `calc!` and the
                               * `assert_*` macros expand to statements */
                             var stmtMacro: Z,
                             /** a function's body holds invariant declarations (`struct_with_invariants!`, `invariantDecls`) */
                             var invariantBody: B,
                             /** `BodyResult.invariantFields` */
                             val invariantFields: Buffer[Z],
                             /** The code here is ghost code, where Verus's syntax macro has `inside_ghost > 0` (`syntax.rs`): the
                               * body of a `spec`, `proof` or `axiom` function, a clause entry, `assert`, `assume`, `reveal`, `hide`
                               * and `assert forall`, the argument of `Ghost(…)` or `Tracked(…)`, the value of an exec `let ghost` or
                               * `let tracked`, a `proof { … }` block, `proof!`, a call-site `atomically` block, or the block of a
                               * macro that expands into a proof. There `open_atomic_invariant!` becomes `…_in_proof` and needs a
                               * credit, and only a `proof_fn` closure has `tracked` arguments. */
                             var inGhost: B,
                             /** `BodyResult.damagedItems` */
                             val damagedItems: Buffer[Z]) {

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

  /** token `i` for a message: its text, shortened for a literal */
  @pure def shown(i: Z): String = {
    val t = tok(i)
    if (t.text != "" || t.span.length == 0) {
      return t.text
    }
    val text = stream.toks.source.text(t.span)
    return if (t.span.length > 24) s"${ops.StringOps(text).substring(0, 21)}..." else text
  }

  def error(i: Z, msg: String): Unit = {
    diagnostics.append((tok(i).span, msg))
  }

  /** Record `[a, b)` as syntax that is recognized but not parsed yet, so that nothing is skipped
    * silently (§4, §5.3): `what` names the kind. */
  def unparsed(a: Z, b: Z, what: String): Unit = {
    if (b > a) {
      regions.append(Region(RegionKind.Opaque, spanOf(a, b), what))
    }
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
        error(m, s"Expected $sep in $what, found '${shown(m)}'")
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
      if ((t.text == "=" || t.text == "!") && adj2 && t1.text == "~" && t2.text == "~" && isP(i + 3, "=") && adjacent(i + 2, i + 3)) {
        return (if (t.text == "=") "=~~=" else "!~~=", 4)
      }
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
    pushScopeIn(k, a, b, currentScope, ISZ())
  }

  /** the scope `pushScope` opens next */
  @pure def nextScope: Z = {
    return scopeBase + scopes.size
  }

  /** open a scope whose parent is `parent` and that also sees the scopes `sees` */
  def pushScopeIn(k: ScopeKind.Type, a: Z, b: Z, parent: Z, sees: ISZ[Z]): Unit = {
    val id = scopeBase + scopes.size
    scopes.append(Scope(id = id, kind = k, span = spanOf(a, b), parent = parent, sees = sees))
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
    * iteratively, all with `mode`. The binding's own `mut` is read from the identifier pattern. `self` binds
    * only as a parameter. */
  def bindNode(pat: SyntaxNode[RustNodeKind.Type], k: BindingKind.Type, mode: String): Unit = {
    bindUnwrapped(pat, k, mode, F)
  }

  /** `bindNode`, where with `unwrap` a `Ghost(x)` or `Tracked(x)` at any depth declares `x` in that mode, as
    * Verus does in an initialized `let` (`ExecGhostPatVisitor`). */
  def bindUnwrapped(pat: SyntaxNode[RustNodeKind.Type], k: BindingKind.Type, mode: String, unwrap: B): Unit = {
    val stack = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    stack.append(pat)
    while (stack.size > 0) {
      val n = stack.data(stack.size - 1)
      stack.len = stack.size - 1
      val w: String = if (unwrap) wrapperMode(n) else ""
      if (w != "" && n.children(0).children.isEmpty && !isId(n.children(0).firstToken, "ref")) {
        bindIdent(n = n.children(0), patSpan = pat.span, k = k, mode = w, isNew = T)
      } else {
        if (n.kind == RustNodeKind.PatIdent) {
          bindIdent(n = n, patSpan = pat.span, k = k, mode = mode, isNew = F)
        }
        // children in reverse, so they are visited (and bound) in source order
        var c = n.children.size - 1
        while (c >= 0) {
          stack.append(n.children(c))
          c = c - 1
        }
      }
    }
  }

  /** Bind the pattern of a parameter, or of an input of `with`. In Verus `Ghost(x)` and `Tracked(x)` declare `x`
    * in that mode when they are the whole pattern (`rewrite_args_unwrap_ghost_tracked`). */
  def bindParam(pat: SyntaxNode[RustNodeKind.Type], k: BindingKind.Type, mode: String): Unit = {
    val w: String = if (verus) wrapperMode(pat) else ""
    if (w == "") {
      bindNode(pat, k, mode)
    } else {
      val x = pat.children(0)
      bindIdent(n = x, patSpan = pat.span, k = k, mode = w, isNew = T)
      for (c <- x.children) {
        bindNode(c, k, "")
      }
    }
  }

  /** the mode that the pattern `Ghost(x)` or `Tracked(x)` gives the name `x`; `""` for any other pattern */
  @pure def wrapperMode(n: SyntaxNode[RustNodeKind.Type]): String = {
    val i = n.firstToken
    // a path of one segment, with or without type arguments
    if (n.kind != RustNodeKind.PatTupleStruct || n.children.size != 1 || n.children(0).kind != RustNodeKind.PatIdent ||
      !(isP(i + 1, "(") || (isP(i + 1, "::") && isP(i + 2, "<")))) {
      return ""
    }
    return if (isId(i, "Ghost")) "ghost" else if (isId(i, "Tracked")) "tracked" else ""
  }

  /** Bind the name of the identifier pattern `n`, a part of a pattern with span `patSpan`. With `isNew` it is
    * a variable, whatever its case. */
  def bindIdent(n: SyntaxNode[RustNodeKind.Type], patSpan: Span, k: BindingKind.Type, mode: String, isNew: B): Unit = {
    var j = n.firstToken
    var sawRef = F
    var mutable = F
    while (j < n.endToken && isPrefixWord(j) && (tok(j + 1).isIdentLike)) {
      if (isId(j, "ref")) {
        sawRef = T
      } else if (isId(j, "mut")) {
        mutable = !sawRef
      }
      j = j + 1
    }
    val t = tok(j)
    if (t.isIdentLike && (t.text != "self" || k == BindingKind.Param)) {
      val c0 = conversions.String.toCis(t.text)
      val upper = c0.size > 0 && 'A' <= c0(0) && c0(0) <= 'Z'
      bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = patSpan, scope = currentScope,
        kind = k, mutable = mutable, mode = mode, maybeConstant = !isNew && upper && n.children.isEmpty))
    }
  }

  /** a prefix word of an identifier pattern. (Verus's `ghost` and `tracked` belong to a `let`, a function
    * parameter, or a closure parameter, not to a pattern in it.) */
  @pure def isPrefixWord(j: Z): B = {
    return isId(j, "ref") || isId(j, "mut")
  }

  /** A function parameter `[a, b)`: attributes, an optional Verus `tracked`, then a `self`
    * receiver (`self`, `mut self`, `&'a mut self`, `self: T`) or `pattern: type`. */
  def param(a: Z, b: Z): Unit = {
    var k = a
    while (k < b && isP(k, "#") && isP(k + 1, "[")) {
      k = skipTree(k + 1, b)
    }
    noSpecs(a, k, "a parameter")
    var mode: String = ""
    if (verus && isId(k, "tracked") && k + 1 < b && !isP(k + 1, "::")) {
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
    bindParam(pat, BindingKind.Param, mode)
    var m = afterPat
    if (isP(m, ":") && isP(m + 1, "...")) {
      // a named C-variadic `args: ...`
      m = m + 2
    } else if (isP(m, ":")) {
      m = requiredTypeEnd(m + 1, b)
    } else if (m >= b && pat.kind != RustNodeKind.Error && !isId(m - 1, "self")) {
      error(m, s"Expected ':' and a type after the parameter, found '${shown(m)}'")
    }
    if (m < b && pat.kind != RustNodeKind.Error) {
      error(m, s"Unexpected '${shown(m)}' in parameter")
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
    if (k < end && !isP(k - 1, ";") && stream.beginsItem(k, verus)) {
      var j = i
      var qualified = F
      while (j < k && !qualified) {
        qualified = tok(j).kind == RustTokenKind.Ident && (tok(j).text == "pub" || RustStream.isQualifierWord(tok(j).text, verus))
        j = j + 1
      }
      if (qualified) {
        damagedItems.append(stream.attrsEnd(k, end))
        damagedItems.append(k)
      }
    }
    return k
  }

  /** A statement starts at `k`, for recovery: an item, a `let` (not a `let` condition), a loop, a `match`, an
    * assertion, or, at the start of a line, a name or another word that starts one, where the code before it
    * does not go on. So a missing `;` costs no statement but the damaged one. */
  @pure def startsStmt(k: Z): B = {
    if (stream.beginsItem(k, verus) || stream.beginsLet(k)) {
      return T
    }
    val t = tok(k)
    if (!t.isIdentLike || stream.expectsOperand(k)) {
      return F
    }
    val w = t.text
    if (w == "while" || w == "loop" || w == "match" || w == "for" || w == "return" ||
      (verus && ((w == "assert" && (isP(k + 1, "(") || isId(k + 1, "forall"))) || (w == "proof" && isP(k + 1, "{"))))) {
      return T
    }
    return stream.startsLine(k) && (w == "if" || w == "unsafe" || w == "break" || w == "continue" || w == "self" || w == "Self" ||
      (stream.namesHere(k, verus) && !(w == "is" || w == "isnt" || w == "has" || w == "hasnt" || w == "matches" || w == "implies" || w == "by")))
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
    // a `proof_with!` whose owner is the next statement
    var withOpt: Option[WithHead] = None()
    while (i < close) {
      val start = i
      if (isP(i, "}")) {
        // the closer an unclosed struct literal in here had taken (see `structLit`)
        i = i + 1
      } else {
        val before = withOpt
        withOpt = None()
        before match {
          case Some(w) => bindWithOutputs(w, stream.attrsEnd(i, close))
          case _ =>
        }
        val bang = withMacro(i, close)
        if (bang >= 0) {
          val (s, next, w) = withStmt(i, bang, close)
          stmts.append(s)
          withOpt = w
          i = next
        } else {
          val (s, next) = stmt(i, close)
          stmts.append(s)
          i = if (next > i) next else i + 1
        }
        before match {
          case Some(w) => checkWithStmt(w, stmts.data(stmts.size - 1), start)
          case _ =>
        }
      }
    }
    val after: Z = if (close < end) close + 1 else end
    popScope(after)
    leave()
    return (node(RustNodeKind.Block, open, after, stmts.toIS), after)
  }

  /** what is recorded so far, for `reset` after looking ahead */
  def mark: ParserMark = {
    return ParserMark(diagnostics = diagnostics.len, scopes = scopes.len, bindings = bindings.len, clauses = clauses.len, itemRanges = itemRanges.len,
      openLets = openLets.len, regions = regions.len, envelopes = envelopes.len)
  }

  def reset(m: ParserMark): Unit = {
    diagnostics.len = m.diagnostics
    scopes.len = m.scopes
    bindings.len = m.bindings
    clauses.len = m.clauses
    itemRanges.len = m.itemRanges
    openLets.len = m.openLets
    regions.len = m.regions
    envelopes.len = m.envelopes
  }

  /** index past the item starting at `i`, without keeping anything else of it: the item parser
    * parses (and diagnoses) the item again from the returned range */
  def itemExtent(i: Z, end: Z): Z = {
    val m = mark
    val node0 = bodyNode
    val h = itemHead(i, end, F)
    bodyNode = node0
    reset(m)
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
    error(k, st"Expected ${(for (p <- puncts) yield st"'$p'", " or ")} in $what, found '${shown(k)}'".render)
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
      val subject = k
      k = if (tok(k).kind == RustTokenKind.Lifetime) k + 1 else typeEnd(k, end, F)
      if (k == subject && isP(k, ":")) {
        error(k, "Expected a type before ':' in a where clause")
      }
      if (isP(k, ":") && verus && stream.isSpecKeyword(k + 1)) {
        // (verus_syn reads it as the name of a trait: `where T: requires …` has no contract)
        k = k + 2
      } else if (isP(k, ":")) {
        k = boundsEnd(k + 1, end, T)
      } else {
        error(k, s"Expected ':' after a type in a where clause, found '${shown(k)}'")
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
    if (!isAngleOpen(k)) {
      return k
    }
    val nd = diagnostics.len
    val e = genericArgs(k, end)
    if (diagnostics.len == nd && stream.angleEnd(k, end) >= 0) {
      // they read as arguments, but a parameter is a name
      for (r <- stream.splitTop(k + 1, e - 1, ",")) {
        val a = stream.attrsEnd(r._1, r._2)
        val x: Z = if (isId(a, "const")) a + 1 else a
        if (!(tok(x).kind == RustTokenKind.Lifetime || stream.nameable(x)) || !(x + 1 >= r._2 || isP(x + 1, ":") || isP(x + 1, "="))) {
          error(x, s"Expected a generic parameter, found '${shown(x)}'")
        } else if (!isId(a, "const") && tok(x).kind != RustTokenKind.Lifetime) {
          // (that of a type parameter is a type, after its bounds)
          val eq: Z = if (isP(x + 1, ":")) boundsEnd(x + 2, r._2, T) else x + 1
          if (eq < r._2 && isP(eq, "=") && (eq + 1 >= r._2 || typeEnd(eq + 1, r._2, T) != r._2)) {
            error(eq + 1, s"The default of a type parameter is a type, found '${shown(eq + 1)}'")
          }
        }
      }
    }
    return e
  }

  /** index past a use path `a::{b, c::*} as d` */
  def usePathEnd(k0: Z, end: Z): Z = {
    var k = k0
    if (isP(k, "::")) {
      k = k + 1
    }
    while (k < end && stream.namesHere(k, verus) && isP(k + 1, "::")) {
      k = k + 2
    }
    if (k >= end || !(stream.namesHere(k, verus) || isP(k, "*") || isP(k, "{"))) {
      return k
    }
    if (isP(k, "{")) {
      useGroup(k, end)
    }
    k = skipTree(k, end)
    return if (isId(k, "as") && stream.nameable(k + 1)) k + 2 else k
  }

  /** `usePathEnd` of a path that must be there; only its absence before the `;` is diagnosed here */
  def requiredUsePath(k: Z, end: Z): Z = {
    val e = usePathEnd(k, end)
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
      val e = usePathEnd(r._1, r._2)
      val missing = e <= r._1 || isP(e - 1, "::")
      if (missing || e < r._2) {
        val expected: String = if (missing) "a path" else "','"
        error(e, s"Expected $expected in a use group, found '${shown(e)}'")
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
  def contract(k0: Z, limit: Z, context: ClauseContext.Type, inAttr: B, owner: Z, view0: ContractView): (Z, ContractView) = {
    // an attribute and the braces of an atomic spec hold nothing but clauses
    val closed = inAttr || context == ClauseContext.AtomicSpec
    var k = k0
    var view = view0
    var last: Z = -1
    var more = T
    while (more) {
      val (afterClauses, view2, last2) = clauseHeads(k0 = k, limit = limit, context = context, inAttr = inAttr, owner = owner, view0 = view, last0 = last)
      k = afterClauses
      view = view2
      last = last2
      var j = k
      while (j < limit && !stream.isSpecKeyword(j) &&
        !(!closed && (isP(j, "{") || isP(j, ";") || isP(j, "=") || isId(j, "let") || stream.beginsItem(j, verus)))) {
        j = skipTree(j, limit)
      }
      more = j > k && j < limit && stream.isSpecKeyword(j)
      if (j > k && (more || closed)) {
        val what: String = if (inAttr) "verus_spec" else if (closed) "an atomic spec" else "contract"
        error(k, s"Unexpected '${shown(k)}' in $what")
        regions.append(Region(RegionKind.Recovered, spanOf(k, j), what))
        k = j
      }
    }
    return (k, view)
  }

  /** The clauses of the `verus_spec(…)` attributes of the item with header `h`, in the current scope;
    * `hasReturn` when it is a function with a return type. Also checks its `verus_verify`. */
  def attrContracts(h: ItemHead, hasReturn: B): Unit = {
    val isConstant = h.kind == RustItemKind.Const || h.kind == RustItemKind.Static
    val isOwner = h.kind == RustItemKind.Fn || isConstant
    val context: ClauseContext.Type = if (isConstant) ClauseContext.Constant else ClauseContext.Signature
    var isFirst = T
    var seen = F
    for (a <- h.attrs) {
      val specs = RustStream.attrMacros(stream, a._1, a._2, "verus_spec")
      for (i <- 0 until specs.size) {
        val s = specs(i)
        if ((seen && !s.isGated) || (s.isGated && i > 0)) {
          error(a._1, "An item has one verus_spec attribute")
        }
        seen = seen || !s.isGated
        if (s.open >= 0) {
          attrContract(s = s, owner = h.keyword, context = context, hasReturn = hasReturn, isFirst = isFirst, bindingsFrom = 0)
        }
        if (!isOwner || (isConstant && !verus && h.init._2 <= h.init._1)) {
          error(s.name, if (isConstant) "A constant with verus_spec needs a value" else "verus_spec is for functions, constants, loops, closures, and calls")
        }
        isFirst = F
      }
      for (v <- RustStream.attrMacros(stream, a._1, a._2, "verus_verify")) {
        verifyArgs(v, h.kind == RustItemKind.Fn)
        if (isOwner && seen && !v.isGated) {
          error(v.name, "verus_verify must come before verus_spec")
        }
      }
    }
  }

  /** check the arguments of the `verus_verify` at `v`, on a function or (`isFn`) not (`rewrite_verus_attribute`) */
  def verifyArgs(v: AttrMacro, isFn: B): Unit = {
    if (v.open < 0) {
      return
    }
    var external: Z = -1
    var verified: Z = -1
    var publish: Z = -1
    var isDual = F
    for (r <- stream.splitTop(v.open + 1, closeOf(v.open, v.limit), ",")) {
      val k = r._1
      val w = tok(k).text
      val after: Z = if (k + 1 < r._2 && isP(k + 1, "(")) skipTree(k + 1, r._2) else k + 1
      if (k >= r._2 || !tok(k).isIdentLike || !(after == r._2 || (isP(k + 1, "=") && k + 3 == r._2 && isLiteral(tok(k + 2))))) {
        error(k, s"Expected an argument of verus_verify, found '${shown(k)}'")
      } else if (w == "external" || w == "external_body" || w == "external_type_specification") {
        external = k
      } else if (w == "rlimit" || w == "spinoff_prover" || w == "external_derive" || w == "ext_equal") {
        verified = k
        // (a comma around the number does not matter)
        // (a buffer, as a range's `for … yield` appends to an immutable sequence)
        val nsb = Buffer.create[Z]()
        if (isP(k + 1, "(")) {
          for (j <- k + 2 until closeOf(k + 1, r._2) if !isP(j, ",")) {
            nsb.append(j)
          }
        }
        val ns = nsb.toIS
        if (w == "rlimit" && !isP(k + 1, "=") && !(ns.size == 1 && (isId(ns(0), "infinity") || tok(ns(0)).kind == RustTokenKind.Int || tok(ns(0)).kind == RustTokenKind.Float))) {
          error(k + 1, "'rlimit' takes a number or 'infinity'")
        }
      } else if (w == "open" || w == "closed" || w == "opaque") {
        publish = k
      } else if (w == "dual_spec") {
        isDual = T
        if (isFn && k + 1 < r._2 && !(isP(k + 1, "(") && stream.nameable(k + 2) && isP(k + 3, ")"))) {
          error(k + 1, "Expected the name of the spec function in dual_spec")
        }
      } else if (!(w == "reject_recursive_types" || w == "reject_recursive_types_in_ground_variants" || w == "accept_recursive_types")) {
        error(k, s"verus_verify has no argument '$w'")
      }
    }
    if (external >= 0 && verified >= 0) {
      error(verified, s"verus_verify cannot have both '${shown(external)}' and '${shown(verified)}'")
    }
    if (publish >= 0 && !(isDual && isFn)) {
      error(publish, s"'${shown(publish)}' in verus_verify needs 'dual_spec' on a function")
    }
  }

  /** the attributes in `[a, b)` are on an expression or statement, which `verus_verify` cannot be */
  def noVerify(a: Z, b: Z): Unit = {
    for (v <- RustStream.attrMacros(stream, a, b, "verus_verify") if !v.isGated) {
      error(v.name, "verus_verify is for items")
    }
  }

  /** `verus_spec` cannot be in the attributes in `[a, b)`, which are on `what` */
  def noSpecs(a: Z, b: Z, what: String): Unit = {
    for (s <- RustStream.attrMacros(stream, a, b, "verus_spec") if !s.isGated) {
      error(s.name, s"verus_spec cannot be on $what")
    }
  }

  /** the attribute in the tokens `[a, b)` has a path, and after it nothing, a group, or a value */
  def checkAttr(a: Z, b: Z): Unit = {
    val m: Z = if (isP(a + 1, "!")) a + 3 else a + 2
    if (verus && isP(a + 1, "!") && isId(m, "trigger")) {
      return
    }
    checkMeta(m, b - 1, 0)
  }

  /** The attribute (a path, and after it nothing, a group, or `= value`) in the tokens `[m, end)`, at `depth`
    * in `cfg_attr`s. The condition of `cfg` and `cfg_attr` is checked, and the attributes of `cfg_attr`. */
  def checkMeta(m: Z, end: Z, depth: Z): Unit = {
    if (isId(m, "unsafe") || isP(m, "::") || isP(m, "$") || isId(m, "crate") || isId(m, "self") || isId(m, "super")) {
      return
    }
    if (verus && isId(m, "verifier") && !isP(m + 1, "::") && !(isP(m + 1, "(") && stream.nameable(m + 2) && (isP(m + 3, ")") || isP(m + 3, "=") || (isOpener(m + 3) && isP(skipTree(m + 3, end), ")"))))) {
      // the old form of `#[verifier::name]`, which `verus!` rewrites
      error(m, "The attribute 'verifier' takes one name: '#[verifier::name]'")
    } else if (!stream.nameable(m)) {
      error(m, s"Expected the name of an attribute, found '${shown(m)}'")
    } else if (!(m + 1 == end || isP(m + 1, "::") || isP(m + 1, "(") || isP(m + 1, "[") || isP(m + 1, "{") || isP(m + 1, "="))) {
      error(m + 1, s"Unexpected '${shown(m + 1)}' in an attribute")
    } else {
      var k = m + 1
      while (k + 1 < end && isP(k, "::") && tok(k + 1).isIdentLike) {
        k = k + 2
      }
      val w = tok(k - 1).text
      if (k < end && isOpener(k)) {
        val after = skipTree(k, end)
        if (after < end && stream.matchIdx(k) >= 0) {
          error(after, s"Unexpected '${shown(after)}' after the arguments of an attribute")
        }
        if (k == m + 1 && stream.matchIdx(k) >= 0 && (w == "cfg" || w == "cfg_attr") && isP(k, "(")) {
          val parts = stream.splitTop(k + 1, closeOf(k, end), ",")
          if (parts.isEmpty) {
            error(k + 1, s"Expected a condition in '$w'")
          }
          for (i <- 0 until parts.size) {
            val p = parts(i)
            if (p._2 <= p._1) {
              error(p._1, s"Expected ${if (i == 0) "a condition" else "an attribute"} in '$w', found '${shown(p._1)}'")
            } else if (i == 0) {
              cfgCondition(p._1, p._2)
            } else if (w == "cfg") {
              error(p._1, "'cfg' has one condition")
            } else if (depth < limits.maxNesting) {
              checkMeta(p._1, p._2, depth + 1)
            } else {
              error(p._1, s"Nesting deeper than ${limits.maxNesting}")
              regions.append(Region(RegionKind.Opaque, spanOf(p._1, p._2), "nesting limit"))
            }
          }
        }
      } else if (k < end && isP(k, "=")) {
        if (w == "verus_spec" || w == "verus_verify") {
          error(k, s"'$w' takes its arguments in '(…)'")
        } else if (k + 1 >= end) {
          error(k + 1, "Expected a value after '=' in an attribute")
        }
      } else if (k < end) {
        error(k, s"Unexpected '${shown(k)}' in an attribute")
      }
    }
  }

  /** The condition of `cfg` or `cfg_attr` in `[a, b)`: a name, `name = "value"`, `true`, `false`, or
    * `all(…)`, `any(…)`, `not(…)` and the like around conditions. Nested ones are checked iteratively. */
  def cfgCondition(a: Z, b: Z): Unit = {
    val todo = Buffer.create[(Z, Z)]()
    todo.append((a, b))
    while (todo.size > 0) {
      val (p, q) = todo.data(todo.size - 1)
      todo.len = todo.size - 1
      if (!(tok(p).isIdentLike && (stream.nameable(p) || isId(p, "true") || isId(p, "false")))) {
        error(p, s"Expected a condition, found '${shown(p)}'")
      } else if (p + 1 < q && isP(p + 1, "=")) {
        if (!(p + 3 == q && isLiteral(tok(p + 2)))) {
          error(p + 2, s"Expected one literal after '=' in a condition, found '${shown(p + 2)}'")
        }
      } else if (p + 1 < q && isP(p + 1, "(") && stream.matchIdx(p + 1) >= 0) {
        if (skipTree(p + 1, q) < q) {
          error(skipTree(p + 1, q), s"Unexpected '${shown(skipTree(p + 1, q))}' in a condition")
        }
        // only `all`, `any`, and `not` hold conditions; `version("1.42")` and other (nightly) predicates have their own arguments
        val rs: ISZ[(Z, Z)] = if (isId(p, "all") || isId(p, "any") || isId(p, "not")) stream.splitTop(p + 2, closeOf(p + 1, q), ",") else ISZ()
        for (r <- rs) {
          if (r._2 <= r._1) {
            error(r._1, s"Expected a condition, found '${shown(r._1)}'")
          } else {
            todo.append(r)
          }
        }
      } else if (p + 1 < q) {
        error(p + 1, s"Unexpected '${shown(p + 1)}' in a condition")
      }
    }
  }

  /** check the attributes in `[a, b)` (`checkAttr`) */
  def checkAttrs(a: Z, b: Z): Unit = {
    var k = a
    var n = stream.attrEnd(k, b)
    while (n > k) {
      checkAttr(k, n)
      k = n
      n = stream.attrEnd(k, b)
    }
  }

  /** Start on the argument of the attribute macro `s`, which is Verus code in any file; its end, and what
    * `closeSpec` restores. */
  def openSpec(s: AttrMacro): (Z, B, B, B) = {
    val (verus0, broken0, inSpec0) = (verus, brokenList, inSpec)
    verus = T
    // (`proof_with!` has no effect there: the payload is rewritten by the Verus visitor, not by `ExecReplacer`)
    inSpec = F
    // the macro's own end bounds the list, so an unbalanced `(` cannot run past it and an extra
    // `)` does not end it early
    val m = stream.matchIdx(s.open)
    val close: Z = if (m >= 0 && m + 1 == s.limit) m else s.limit
    brokenList = close == s.limit
    envelopes.append((s.open, close))
    return (close, verus0, broken0, inSpec0)
  }

  def closeSpec(verus0: B, broken0: B, inSpec0: B): Unit = {
    verus = verus0
    brokenList = broken0
    inSpec = inSpec0
  }

  /** The clauses of the `verus_spec(…)` (or with `[…]` or `{…}`) at `s`, of the item with keyword `owner` or the
    * closure that starts there. The name of the return value counts only where there is one: for a function with
    * a return type (`hasReturn`) or outputs of `with`. Elsewhere Verus ignores it (`sig_specs_attr`). Only
    * in the first such attribute (`isFirst`) are its names checked. The result says whether it gives the return
    * type (`r: T =>`). */
  def attrContract(s: AttrMacro, owner: Z, context: ClauseContext.Type, hasReturn: B, isFirst: B, bindingsFrom: Z): B = {
    val (close, verus0, broken0, inSpec0) = openSpec(s)
    var k = s.open + 1
    var view = contractView
    val nb = bindings.len
    var afterReturn = nb
    var hasType = F
    // `p =>`, or `p: T =>`, where `p` is a name or a group (syn `SignatureSpecAttr`)
    val afterPat = skipTree(k, close)
    if (k < close && (isP(afterPat, "=>") || (isP(afterPat, ":") && !stream.isSpecKeyword(k)))) {
      view = view(ret = bindReturn(pattern(k, afterPat, F)._1, ""))
      afterReturn = bindings.len
      k = afterPat
      if (isP(k, ":")) {
        hasType = T
        val afterType = typeEnd(k + 1, close, T)
        if (afterType <= k + 1) {
          error(k + 1, s"Expected the type of the return value, found '${shown(k + 1)}'")
        } else if (isP(afterType, "=>") && afterType > skipTree(k + 1, close)) {
          error(k + 1, "The type of a return value in verus_spec must be one name or group")
        }
        k = afterType
      }
      if (isP(k, "=>")) {
        k = k + 1
      } else {
        error(k, "Expected '=>' after the named return of verus_spec")
        k = resync(k, close, ISZ("=>"), "verus_spec")
        k = if (k < close && isP(k, "=>")) k + 1 else k
      }
    }
    val (_, after) = contract(k0 = k, limit = close, context = context, inAttr = T, owner = owner, view0 = view)
    if (hasReturn || context == ClauseContext.Closure || (after.outs >= 0 && context == ClauseContext.Signature)) {
      if (isFirst) {
        checkReturnNames(at = s.open + 1, inAttr = T, ret = after.ret, isClosure = context == ClauseContext.Closure, from = bindingsFrom)
      }
    } else if (afterReturn > nb) {
      val rest = Buffer.create[Binding]()
      for (i <- afterReturn until bindings.len) {
        rest.append(bindings.data(i))
      }
      bindings.len = nb
      for (i <- 0 until rest.size) {
        bindings.append(rest.data(i))
      }
    }
    closeSpec(verus0, broken0, inSpec0)
    return hasType
  }

  /** The iterator's name in the attribute `s` of a loop, `it =>` (syn `LoopSpec`); -1 without one. */
  @pure def iteratorName(s: AttrMacro): Z = {
    return if (s.open >= 0 && s.open + 2 < s.limit && stream.nameable(s.open + 1) && !isId(s.open + 1, "_") && isP(s.open + 2, "=>")) s.open + 1 else -1
  }

  /** The clauses of the attributes `specs` of the loop with keyword `owner`. Each is in the order of `LoopSpec`, and
    * no clause is in two of them. The macro for a `for` loop gives it all its clauses at once, so there only the
    * first attribute has any. They go before the clauses from `first` on, which are in the loop's head. */
  def loopSpecs(specs: ISZ[AttrMacro], owner: Z, context: ClauseContext.Type, view: ContractView, first: Z): Unit = {
    val n = clauses.len
    var seen = ISZ[String]()
    var isFirst = T
    for (s <- specs) {
      val m = clauses.len
      if (s.open >= 0) {
        val (close, verus0, broken0, inSpec0) = openSpec(s)
        var k = s.open + 1
        if (iteratorName(s) >= 0) {
          k = k + 2
        } else if (isP(k + 1, "=>") && k + 1 < close) {
          error(k, s"Expected the name of the iterator, found '${shown(k)}'")
          k = k + 2
        }
        contract(k0 = k, limit = close, context = context, inAttr = T, owner = owner, view0 = view)
        closeSpec(verus0, broken0, inSpec0)
      }
      if (!s.isGated) {
        var own = ISZ[String]()
        for (i <- m until clauses.len) {
          val c = clauses.data(i)
          if (c.inAttr && c.owner == owner) {
            val w = tok(c.keyword).text
            if (context == ClauseContext.For && !isFirst) {
              error(c.keyword, "The clauses of a 'for' loop are in its first verus_spec attribute")
            } else if (ops.ISZOps(seen).contains(w)) {
              error(c.keyword, s"Repeated '$w'")
            }
            if (!ops.ISZOps(own).contains(w)) {
              own = own :+ w
            }
          }
        }
        for (w <- own if !ops.ISZOps(seen).contains(w)) {
          seen = seen :+ w
        }
        isFirst = F
      }
    }
    moveClauses(n, first)
  }

  /** put the clauses from `from` on before those from `to` on, as their attribute is before what is around those */
  def moveClauses(from: Z, to: Z): Unit = {
    if (from <= to || from >= clauses.len) {
      return
    }
    val moved = Buffer.create[ClauseHead]()
    for (i <- from until clauses.len) {
      moved.append(clauses.data(i))
    }
    for (i <- to until from) {
      moved.append(clauses.data(i))
    }
    for (i <- 0 until moved.size) {
      clauses.data(to + i) = moved.data(i)
    }
  }

  /** The `with` (syn `WithSpecOnExpr`) whose keyword, or the name of `proof_with!`, is at `kw` and whose parts are
    * in `[k0, limit)`, before the owner at `owner`: `e, … => p |= q` with the erased arguments of a call, the pattern
    * for its erased results, and the erased result of this function that goes with it, or `x: Ghost(e), …` with
    * the erased fields of a struct literal. The names in them are uses. It becomes a clause with the arguments or fields as
    * entries and the rest as parts. */
  def withHead(kw: Z, k0: Z, limit: Z, owner: Z): WithHead = {
    val ix = clauses.len
    val empty = ClauseHead(context = ClauseContext.Call, inAttr = T, owner = owner, keyword = kw, triggers = ISZ(), entries = ISZ(), parts = ISZ())
    clauses.append(empty)
    val entries = Buffer.create[EntryHead]()
    var hasInputs = F
    var hasFields = F
    var k = k0
    while (k < limit && !isP(k, "=>") && !isP(k, "|=")) {
      val start = k
      val isField = isP(k + 1, ":") && k + 1 < limit
      if (isField && !stream.nameable(k)) {
        error(k, s"Expected the name of a field, found '${shown(k)}'")
      }
      val first: Z = if (isField) k + 2 else k
      val (e, after) = expr(first, limit, 0, F)
      if (isField) {
        hasFields = T
        if (e.kind != RustNodeKind.Error && !isErased(e)) {
          error(first, "An erased field is 'Ghost(e)' or 'Tracked(e)'")
        }
      } else {
        hasInputs = T
      }
      k = after
      if (k < limit && !isP(k, ",") && !isP(k, "=>") && !isP(k, "|=")) {
        if (e.kind != RustNodeKind.Error) {
          error(k, s"Expected ',', '=>', or '|=' in 'with', found '${shown(k)}'")
        }
        val from = k
        while (k < limit && !isP(k, ",") && !isP(k, "=>") && !isP(k, "|=")) {
          k = skipTree(k, limit)
        }
        regions.append(Region(RegionKind.Recovered, spanOf(from, k), "with"))
      }
      entries.append(EntryHead(first = start, exprFirst = first, end = if (after > start) after else start + 1, attrs = ISZ(), scope = currentScope, nodeOpt = Some(e), mode = "", typ = (after, after)))
      k = if (k < limit && isP(k, ",")) k + 1 else if (k > start) k else start + 1
    }
    val parts = Buffer.create[PartHead]()
    var outputsOpt: Option[SyntaxNode[RustNodeKind.Type]] = None()
    for (arrow <- ISZ[String]("=>", "|=")) {
      if (k < limit && isP(k, arrow)) {
        if (isP(k + 1, "|")) {
          error(k + 1, s"Expected a pattern after '$arrow', found '|'")
        }
        val (pat, after) = pattern(k + 1, limit, F)
        parts.append(PartHead(keyword = k, entry = EntryHead(first = k + 1, exprFirst = k + 1, end = if (after > k + 1) after else k + 2, attrs = ISZ(), scope = currentScope, nodeOpt = Some(pat),
          mode = "", typ = (after, after))))
        if (arrow == "=>") {
          outputsOpt = Some(pat)
        }
        k = after
        if (pat.kind == RustNodeKind.Error) {
          while (k < limit && !(arrow == "=>" && isP(k, "|="))) {
            k = skipTree(k, limit)
          }
        }
      }
    }
    if (k < limit) {
      error(k, s"Unexpected '${shown(k)}' in 'with'")
      regions.append(Region(RegionKind.Recovered, spanOf(k, limit), "with"))
    }
    if (hasFields && (hasInputs || outputsOpt.nonEmpty)) {
      error(kw, "'with' has either erased fields or the arguments and results of a call")
    }
    clauses.data(ix) = empty(entries = entries.toIS, parts = parts.toIS)
    return WithHead(keyword = kw, hasInputs = hasInputs, hasFields = hasFields, outputsOpt = outputsOpt)
  }

  /** `e` is `Ghost(…)` or `Tracked(…)` */
  @pure def isErased(e: SyntaxNode[RustNodeKind.Type]): B = {
    return e.kind == RustNodeKind.Call && e.children.nonEmpty && e.children(0).endToken == e.firstToken + 1 && (isId(e.firstToken, "Ghost") || isId(e.firstToken, "Tracked"))
  }

  /** the `with` of each attribute of `specs` on the expression or `let` at `owner` */
  def withSpecs(specs: ISZ[AttrMacro], owner: Z): ISZ[WithHead] = {
    val r = Buffer.create[WithHead]()
    for (s <- specs) {
      if (s.open >= 0 && s.open + 1 < s.limit && isId(s.open + 1, "with")) {
        val (close, verus0, broken0, inSpec0) = openSpec(s)
        r.append(withHead(kw = s.open + 1, k0 = s.open + 2, limit = close, owner = owner))
        closeSpec(verus0, broken0, inSpec0)
      } else {
        error(s.name, "verus_spec on an expression or a 'let' has a 'with'")
        if (s.open >= 0) {
          regions.append(Region(RegionKind.Recovered, spanOf(s.open, s.limit), "verus_spec"))
        }
      }
    }
    return r.toIS
  }

  /** what `w` is on is the expression `e`, or the call that `?` follows there (`rewrite_with_expr`) */
  def checkWith(w: WithHead, e: SyntaxNode[RustNodeKind.Type]): Unit = {
    var o = e
    while (o.kind == RustNodeKind.Try && o.children.nonEmpty) {
      o = o.children(0)
    }
    if (o.kind == RustNodeKind.Error) {
      return
    }
    if (w.needsCall && o.kind != RustNodeKind.Call && o.kind != RustNodeKind.MethodCall) {
      error(w.keyword, "Erased arguments and results need a call")
    } else if (w.hasFields && !w.needsCall && e.kind != RustNodeKind.StructLit) {
      error(w.keyword, "Erased fields need a struct literal")
    }
  }

  /** With a `let` at `i`, the owner of `w`, each `Ghost(x)` or `Tracked(x)` in the pattern for the erased results
    * declares `x` in the block, before the `let` (`rewrite_exe_pat`). Other names there are in scope already. */
  def bindWithOutputs(w: WithHead, i: Z): Unit = {
    w.outputsOpt match {
      case Some(pat) if isId(i, "let") =>
        val stack = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
        stack.append(pat)
        while (stack.size > 0) {
          val n = stack.data(stack.size - 1)
          stack.len = stack.size - 1
          val mode = wrapperMode(n)
          if (mode != "" && n.children(0).children.isEmpty && !isId(n.children(0).firstToken, "ref")) {
            bindIdent(n = n.children(0), patSpan = pat.span, k = BindingKind.Let, mode = mode, isNew = T)
          } else {
            var c = n.children.size - 1
            while (c >= 0) {
              stack.append(n.children(c))
              c = c - 1
            }
          }
        }
      case _ =>
    }
  }

  /** the initializer of the `let` statement `s` */
  @pure def initOf(s: SyntaxNode[RustNodeKind.Type]): Option[SyntaxNode[RustNodeKind.Type]] = {
    val i: Z = if (s.children.size > 1 && s.children(1).kind == RustNodeKind.Type) 2 else 1
    return if (s.kind == RustNodeKind.LetStmt && i < s.children.size) Some(s.children(i)) else None()
  }

  /** `s`, which starts at `start`, can follow the `proof_with!` with `w` (`ExecReplacer`) */
  def checkWithStmt(w: WithHead, s: SyntaxNode[RustNodeKind.Type], start: Z): Unit = {
    val i = stream.attrsEnd(start, s.endToken)
    initOf(s) match {
      case Some(e) =>
        checkWith(w, e)
        if (RustStream.attrMacros(stream, start, i, "verus_spec").nonEmpty) {
          error(w.keyword, "A 'let' has one 'with': in proof_with or in verus_spec")
        }
      case _ =>
        val isExpr = s.kind == RustNodeKind.ExprStmt && s.children.nonEmpty
        // a macro with `;` or braces is a statement of its own
        val isMacro = isExpr && s.children(0).kind == RustNodeKind.MacroCall && (isP(s.endToken - 1, ";") || isP(s.endToken - 1, "}"))
        if (isExpr && !isMacro) {
          checkWith(w, s.children(0))
        } else if (!(isExpr && s.children(0).kind == RustNodeKind.Error)) {
          error(w.keyword, "Expected an expression or a 'let' with a value after proof_with")
        }
    }
  }

  /** the `!` of the statement `proof_with!(…)` at `i`, or -1 */
  @pure def withMacro(i: Z, end: Z): Z = {
    val k = stream.attrsEnd(i, end)
    if (!(isId(k, "proof_with") && isP(k + 1, "!") && k + 2 < end && isOpener(k + 2))) {
      return -1
    }
    val after = skipTree(k + 2, end)
    return if (after >= end || isP(after, ";") || (isP(k + 2, "{") && !isP(after, ".") && !isP(after, "?"))) k + 1 else -1
  }

  /** The statement `proof_with!(…)` at `i` with its `;`, where `bang` is the `!`; the index after it, and what
    * it gives to the next statement. Outside the code of an attribute it has no effect and can hold anything. */
  def withStmt(i: Z, bang: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z, Option[WithHead]) = {
    checkAttrs(i, bang - 1)
    val after = skipTree(bang + 1, end)
    var r: Option[WithHead] = None()
    if (inSpec) {
      val verus0 = verus
      verus = T
      envelopes.append((bang + 1, closeOf(bang + 1, end)))
      r = Some(withHead(kw = bang - 1, k0 = bang + 2, limit = closeOf(bang + 1, end), owner = stream.attrsEnd(pastSemi(after, end), end)))
      verus = verus0
    } else {
      unparsed(i, after, "proof_with outside verus_spec")
    }
    val next = pastSemi(after, end)
    return (node(RustNodeKind.ExprStmt, i, next, ISZ(node(RustNodeKind.MacroCall, bang - 1, after, ISZ()))), next, r)
  }

  /** The macro `proof!` or `proof_decl!` whose argument opens at `open` (`i` is where its path starts), in plain
    * Rust or Verus. `proof!` holds a block. A `let` of `proof_decl!` is one of the block around it, must be `ghost`
    * or `tracked`, and needs no value; its other statements are proof blocks of their own (`proof_rewrite`,
    * `rewrite_proof_decl`). */
  def proofMacro(i: Z, open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val after = skipTree(open, end)
    val (verus0, inSpec0, inGhost0) = (verus, inSpec, inGhost)
    verus = T
    inSpec = F
    inGhost = T
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    if (isId(open - 2, "proof")) {
      kids.append(block(open, after)._1)
    } else if (enter(open, end)) {
      val close = closeOf(open, end)
      var k = open + 1
      while (k < close) {
        val first = stream.attrsEnd(k, close)
        // (also right after the opening parenthesis of `proof_decl!(let ghost x = …;)`)
        val isLet = isId(first, "let") && (first == open + 1 || stream.beginsLet(first))
        if (isLet && !((isId(first + 1, "ghost") || isId(first + 1, "tracked")) && !isP(first + 2, "::"))) {
          error(first, "A 'let' in proof_decl is 'let ghost' or 'let tracked'")
        }
        // (a macro stays where it is, so a `proof_decl!` in it declares in the block too)
        val inPlace = isLet || (stream.macroBang(first) >= 0 && !stream.beginsItem(k, T))
        if (!inPlace) {
          pushScope(ScopeKind.Block, k, k + 1)
        }
        val bang = withMacro(k, close)
        val (s, next): (SyntaxNode[RustNodeKind.Type], Z) = if (bang >= 0) withStmtOnly(k, bang, close) else stmt(k, close)
        kids.append(s)
        k = if (next > k) next else k + 1
        if (!inPlace) {
          popScope(k)
        }
      }
      leave()
    }
    verus = verus0
    inSpec = inSpec0
    inGhost = inGhost0
    return (node(RustNodeKind.MacroCall, i, after, kids.toIS), after)
  }

  def withStmtOnly(i: Z, bang: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (s, next, _) = withStmt(i, bang, end)
    return (s, next)
  }

  // ------------------------------------------------------------------ Verus macros with Verus code (§4.J)

  /** The macro at `i` whose argument, Verus code, opens at `open` (inventory §4.J): `calc!`, `seq!`, `set!`, `map!`,
    * `imap!`, `iset!`, `assert_*_equal!`, `assert_by_contradiction!`, the macros that open an invariant or an atomic update,
    * and `atomic_with_ghost!`. Each has the shape that its `macro_rules!` in vstd (or its parser in `builtin_macros`) gives it;
    * where that is broken, the error is reported and the rest of the argument recorded. The names a macro declares for its
    * block are bound in a scope over that block. */
  def containerMacro(i: Z, open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val after = skipTree(open, end)
    if (!enter(open, end)) {
      return (node(RustNodeKind.MacroCall, i, after, ISZ()), after)
    }
    val (verus0, inSpec0) = (verus, inSpec)
    verus = T
    inSpec = F
    val close = closeOf(open, end)
    val w = tok(open - 2).text
    if ((w == "calc" || (ops.StringOps(w).startsWith("assert_") && w != "assert_by_contradiction")) && i != stmtMacro) {
      error(i, s"$w is a statement, not an expression")
    }
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    // Whether the arguments are ghost code is the macro's, whatever the code around it (vstd wraps each in a macro of
    // `builtin_macros` that starts a visitor of its own): `verus_proof_macro_exprs!` and `calc!` make all of them ghost;
    // the invariant and atomic-update macros make the invariant or update ghost and the rest as the form (the `_in_proof`
    // one, which Verus also chooses in ghost code); `atomic_with_ghost!` makes its operands exec and its block a proof.
    val inGhost0 = inGhost
    // (Verus renames `open_local_invariant`, `open_atomic_invariant`, `open_atomic_update`, `peek_atomic_update`, and
    // `try_open_atomic_update` in ghost code)
    val ghostForm = inGhost || ops.StringOps(w).endsWith("_in_proof")
    if (w == "calc") {
      inGhost = T
      calcArgs(open + 1, close, kids)
    } else if (w == "seq" || w == "set" || w == "map" || w == "imap" || w == "iset") {
      inGhost = T
      collectionArgs(w, open + 1, close, kids)
    } else if (w == "assert_by_contradiction") {
      inGhost = T
      contradictionArgs(open + 1, close, kids)
    } else if (ops.StringOps(w).startsWith("assert_")) {
      inGhost = T
      equalArgs(w, open + 1, close, kids)
    } else if (ops.StringOps(w).startsWith("open_atomic_invariant") || ops.StringOps(w).startsWith("open_local_invariant")) {
      invariantArgs(ghostForm, open + 1, close, kids)
    } else if (w == "atomic_with_ghost") {
      inGhost = F
      atomicGhostArgs(open + 1, close, kids)
    } else {
      updateArgs(ghostForm, open + 1, close, kids)
    }
    inGhost = inGhost0
    verus = verus0
    inSpec = inSpec0
    leave()
    return (node(RustNodeKind.MacroCall, i, after, kids.toIS), after)
  }

  /** Report that the argument of a macro is broken at `k`, before `close`, and record what is left of it. */
  def macroError(k: Z, close: Z, msg: String): Unit = {
    error(k, msg)
    if (k < close) {
      regions.append(Region(RegionKind.Recovered, spanOf(k, close), "macro argument"))
    }
  }

  /** an expression of a macro's argument at `k`, added to `kids`; the index after it, or -1 when it is broken (reported) */
  def macroExpr(k: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Z = {
    if (k >= close) {
      macroError(k, close, "Expected an expression")
      return -1
    }
    val nd = diagnostics.len
    val (e, after) = expr(k, close, 0, F)
    kids.append(e)
    if (e.kind == RustNodeKind.Error || diagnostics.len > nd) {
      if (after < close) {
        regions.append(Region(RegionKind.Recovered, spanOf(after, close), "macro argument"))
      }
      return -1
    }
    return after
  }

  /** the token `p` at `k` of a macro's argument: the index after it, or -1 (reported) */
  def macroPunct(k: Z, close: Z, p: String, what: String): Z = {
    if (k < close && isP(k, p)) {
      return k + 1
    }
    macroError(k, close, s"Expected '$p' $what, found '${shown(k)}'")
    return -1
  }

  /** the block at `k`, in a scope that `names` (identifier tokens with their mode and mutability, as the macro declares
    * them) and `pat` (if any, with `mode`) are bound in as `Macro`; `proof` when the macro puts the block into a proof. The
    * index after it, or -1 (reported). */
  def macroBlock(k: Z, close: Z, names: ISZ[(Z, String, B)], patOpt: Option[SyntaxNode[RustNodeKind.Type]], mode: String, proof: B,
                 kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Z = {
    if (!(k < close && isP(k, "{"))) {
      macroError(k, close, s"Expected a block, found '${shown(k)}'")
      return -1
    }
    pushScope(ScopeKind.Block, k, k + 1)
    for (n <- names if n._1 >= 0) {
      val t = tok(n._1)
      bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = currentScope, kind = BindingKind.Macro,
        mutable = n._3, mode = n._2, maybeConstant = F))
    }
    patOpt match {
      case Some(p) => bindNode(p, BindingKind.Macro, mode)
      case _ =>
    }
    val inGhost0 = inGhost
    inGhost = inGhost || proof
    val (b, after) = block(k, close)
    inGhost = inGhost0
    kids.append(b)
    popScope(after)
    return after
  }

  /** nothing but at most a trailing comma (`comma`) is left before `close` */
  def macroEnd(k: Z, close: Z, comma: B): Unit = {
    val e: Z = if (comma && k < close && isP(k, ",")) k + 1 else k
    if (e < close) {
      macroError(e, close, s"Unexpected '${shown(e)}' at the end of the macro")
    }
  }

  /** `calc!`: `(R) e0; ((R2)? { proof } e1;)+` where each middle relation fits the top one (`calc_macro.rs`) */
  def calcArgs(first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    val (top, k0) = calcRelation(first, close)
    if (top == "") {
      regions.append(Region(RegionKind.Recovered, spanOf(first, close), "macro argument"))
      return
    }
    var k = macroExpr(k0, close, kids)
    k = if (k >= 0) macroPunct(k, close, ";", "after a step of calc") else -1
    var steps: Z = 0
    while (k >= 0 && k < close) {
      if (!isP(k, "{")) {
        val (r, k2) = calcRelation(k, close)
        if (r == "") {
          regions.append(Region(RegionKind.Recovered, spanOf(k, close), "macro argument"))
          return
        }
        if (!calcFits(top, r)) {
          error(k, s"The relation '$r' does not fit the relation '$top' of calc")
        }
        k = k2
      }
      if (k >= close) {
        macroError(k, close, "Expected a block after the relation")
        return
      }
      k = macroBlock(k, close, ISZ(), None(), "", T, kids)
      k = if (k >= 0) macroExpr(k, close, kids) else -1
      k = if (k >= 0) macroPunct(k, close, ";", "after a step of calc") else -1
      steps = steps + 1
    }
    if (k >= 0 && steps == 0) {
      error(first, "A calc has more than one step")
    }
  }

  /** the relation of `calc!` at `k`, also in parentheses: its operator and the index after it; "" when it is missing
    * (reported) */
  def calcRelation(k: Z, close: Z): (String, Z) = {
    if (k < close && isP(k, "(")) {
      val inner = closeOf(k, close)
      if (!enter(k, close)) {
        return ("", -1)
      }
      val (r, after) = calcRelation(k + 1, inner)
      leave()
      if (r != "" && after < inner) {
        macroError(after, close, s"Unexpected '${shown(after)}' in a relation of calc")
        return ("", -1)
      }
      return (r, skipTree(k, close))
    }
    val (o, n) = op(k)
    if (k < close && (o == "==>" || o == "==" || o == "<==>" || o == "<=" || o == "<" || o == ">=" || o == ">")) {
      return (o, k + n)
    }
    macroError(k, close, s"Expected a relation of calc ('==', '<', '<=', '>', '>=', '==>', '<==>'), found '${shown(k)}'")
    return ("", -1)
  }

  /** the middle relation `r` of `calc!` can prove the relation `top` (`RelationOp::compatible`) */
  @pure def calcFits(top: String, r: String): B = {
    top match {
      case "==" => return r == "=="
      case "<=" => return r == "<" || r == "==" || r == "<="
      case "<" => return r == "<" || r == "==" || r == "<="
      case ">=" => return r == ">" || r == "==" || r == ">="
      case ">" => return r == ">" || r == "==" || r == ">="
      case "==>" => return r == "==>" || r == "==" || r == "<==>"
      case _ => return r == "<==>" || r == "=="
    }
  }

  /** `seq![e, …]` or `seq![e; n]`, `set![e, …]`, `iset![e, …]`, `map![k => v, …]`, `imap![k => v, …]`, each list with an
    * optional trailing comma */
  def collectionArgs(w: String, first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    val isMap = w == "map" || w == "imap"
    var k = first
    var n: Z = 0
    if (k < close && isP(k, ",") && k + 1 == close) {
      return
    }
    while (k >= 0 && k < close) {
      k = macroExpr(k, close, kids)
      if (k >= 0 && isMap) {
        k = macroPunct(k, close, "=>", "after a key")
        k = if (k >= 0) macroExpr(k, close, kids) else -1
      }
      n = n + 1
      if (k >= 0 && k < close) {
        if (w == "seq" && n == 1 && isP(k, ";")) {
          // `seq![e; n]`
          k = macroExpr(k + 1, close, kids)
          if (k >= 0) {
            macroEnd(k, close, F)
          }
          return
        }
        k = macroPunct(k, close, ",", s"between the elements of $w")
      }
    }
  }

  /** `assert_by_contradiction!(e, { proof })` */
  def contradictionArgs(first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    var k = macroExpr(first, close, kids)
    k = if (k >= 0) macroPunct(k, close, ",", "and a block after the condition") else -1
    k = if (k >= 0) macroBlock(k, close, ISZ(), None(), "", T, kids) else -1
    if (k >= 0) {
      macroEnd(k, close, F)
    }
  }

  /** `assert_seqs_equal!(a, b)` and the like, with an optional trailing comma, then optionally `, x => { proof }` where `x`
    * is bound in the block. All but `assert_seqs_equal!` allow a type after `x`. `a == b` can stand for `a, b`: the
    * `macro_rules!` match the `spec_eq` that it becomes, which for maps and multisets is spelled so only in vstd itself. */
  def equalArgs(w: String, first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    val eqForm = T
    val n0 = kids.size
    var k = macroExpr(first, close, kids)
    if (k < 0) {
      return
    }
    val e = kids.data(n0)
    val isEq = eqForm && e.kind == RustNodeKind.Binary && e.children.size == 2 && op(e.children(0).endToken)._1 == "=="
    if (!(isEq && (k >= close || isP(k, ",")))) {
      k = macroPunct(k, close, ",", s"between the two arguments of $w")
      k = if (k >= 0) macroExpr(k, close, kids) else -1
    }
    if (k < 0 || k >= close) {
      return
    }
    k = macroPunct(k, close, ",", s"after the arguments of $w")
    if (k < 0 || (k >= close && !isEq)) {
      // (`a, b,`; the form `a == b` has no trailing comma)
      return
    }
    if (k >= close) {
      error(k - 1, s"Unexpected ',' at the end of $w")
      return
    }
    val x = k
    if (!stream.nameable(x) || isId(x, "_")) {
      macroError(x, close, s"Expected the name of the element in $w, found '${shown(x)}'")
      return
    }
    k = x + 1
    if (isP(k, ":")) {
      if (w == "assert_seqs_equal") {
        error(k, "The index of assert_seqs_equal has no type")
      }
      val te = requiredTypeEnd(k + 1, close)
      // (the macro reads it as an expression first, where a `<` that does not follow `::` is a comparison; a macro's
      // arguments, the leading `<…>` of a qualified path, and the arguments of a turbofish, which are types, are no part
      // of that)
      var j = k + 1
      if (isP(j, "<")) {
        j = angleEnd(j, te)
      }
      while (j < te) {
        if (isP(j, "!") && j + 1 < te && stream.isOpener(j + 1)) {
          j = skipTree(j + 1, te)
        } else if (isP(j, "::") && isP(j + 1, "<")) {
          j = angleEnd(j + 1, te)
        } else {
          if (isP(j, "<") && !isP(j - 1, "::")) {
            error(j, s"The type of the element in $w is also an expression: its generic arguments need '::<'")
          }
          j = j + 1
        }
      }
      k = te
    }
    k = macroPunct(k, close, "=>", s"after the name of the element in $w")
    k = if (k >= 0) macroBlock(k, close, ISZ((x, "", F)), None(), "", T, kids) else -1
    if (k >= 0) {
      macroEnd(k, close, F)
    }
  }

  /** `open_atomic_invariant!(inv => x => { … })` and the like, also with a credit first: `(credit => inv => x => { … })`,
    * which the `_in_proof` ones need. `x` is a name, bound in the block. */
  def invariantArgs(ghostForm: B, first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    var k = first
    var n: Z = 0
    // (the credit and the invariant are ghost code; the block is as the form)
    inGhost = T
    while (k >= 0 && n < 2 && !(n > 0 && stream.nameable(k) && isP(k + 1, "=>") && isP(k + 2, "{"))) {
      k = macroExpr(k, close, kids)
      k = if (k >= 0) macroPunct(k, close, "=>", "after the invariant") else -1
      n = n + 1
    }
    if (k < 0) {
      return
    }
    // (`open_atomic_invariant!` puts its own credit first, and in proof code becomes `…_in_proof`, which takes the caller's)
    inGhost = ghostForm
    if (ghostForm && n < 2) {
      error(first, "An invariant opened in ghost code needs a credit first: 'credit => inv => x => { … }'")
    } else if (!ghostForm && n > 1) {
      error(first, "An invariant opened in exec code takes no credit: 'inv => x => { … }'")
    }
    if (!stream.nameable(k) || isId(k, "_")) {
      macroError(k, close, s"Expected the name of the opened invariant, found '${shown(k)}'")
      return
    }
    val x = k
    k = macroPunct(x + 1, close, "=>", "after the name of the opened invariant")
    // (`let (guard, mut x)`, in the code around the macro)
    k = if (k >= 0) macroBlock(k, close, ISZ((x, "tracked", T)), None(), "", ghostForm, kids) else -1
    if (k >= 0) {
      macroEnd(k, close, F)
    }
  }

  /** `open_atomic_update!(au, p => { … })` and the like: a pattern (without alternatives at the top) that is also an
    * expression, as the macro reads it, bound in the block; the update is ghost code, and the pattern and the block are
    * as the form (`ghostForm`) */
  def updateArgs(ghostForm: B, first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    // (the update is ghost code; the pattern and the block are as the form)
    inGhost = T
    var k = macroExpr(first, close, kids)
    inGhost = ghostForm
    k = if (k >= 0) macroPunct(k, close, ",", "after the atomic update") else -1
    if (k < 0) {
      return
    }
    val (pat, afterPat) = pattern(k, close, T)
    if (pat.kind == RustNodeKind.PatOr) {
      error(k, "Alternatives in the pattern of an atomic update need parentheses")
    }
    for (j <- k until afterPat if isId(j, "ref") || isP(j, "@")) {
      error(j, s"The pattern of an atomic update is also an expression: '${shown(j)}' cannot be in it")
    }
    k = macroPunct(afterPat, close, "=>", "after the pattern")
    k = if (k >= 0) macroBlock(k, close, ISZ(), Some(pat), "", ghostForm, kids) else -1
    if (k >= 0) {
      macroEnd(k, close, F)
    }
  }

  /** `atomic_with_ghost!(a => op(args); update prev -> next; returning ret; ghost g => { … })` (`atomic_ghost.rs`):
    * the operation is one of vstd's, with its number of operands; `update` and `returning` are optional, in that order, and
    * `ghost` may be left out. `prev`, `next`, `ret`, and `g` are bound in the block. */
  def atomicGhostArgs(first: Z, close: Z, kids: Buffer[SyntaxNode[RustNodeKind.Type]]): Unit = {
    var k = macroExpr(first, close, kids)
    k = if (k >= 0) macroPunct(k, close, "=>", "after the atomic") else -1
    if (k < 0) {
      return
    }
    if (!(tok(k).isIdentLike && isP(k + 1, "("))) {
      macroError(k, close, s"Expected an atomic operation and its operands, found '${shown(k)}'")
      return
    }
    val opName = tok(k).text
    val arity: Z = opName match {
      case "load" => 0
      case "no_op" => 0
      case "compare_exchange" => 2
      case "compare_exchange_weak" => 2
      case "store" => 1
      case "swap" => 1
      case "fetch_add" => 1
      case "fetch_add_wrapping" => 1
      case "fetch_sub" => 1
      case "fetch_sub_wrapping" => 1
      case "fetch_or" => 1
      case "fetch_and" => 1
      case "fetch_xor" => 1
      case "fetch_nand" => 1
      case "fetch_max" => 1
      case "fetch_min" => 1
      case _ => -1
    }
    val (args, afterArgs) = exprList(k + 1, close)
    for (a <- args) {
      kids.append(a)
    }
    if (arity < 0) {
      error(k, s"'$opName' is not an operation of atomic_with_ghost")
    } else if (args.size != arity) {
      error(k, s"'$opName' takes $arity operand${if (arity == 1) "" else "s"}, found ${args.size}")
    }
    k = macroPunct(afterArgs, close, ";", "after the operation")
    // (`update`, `returning`, and `ghost` are taken as these words wherever they are, and the names are identifiers)
    @strictpure def isName(j: Z): B = stream.nameable(j) && !isId(j, "_")
    var names = ISZ[(Z, String, B)]()
    if (k >= 0 && isId(k, "update")) {
      if (!(isName(k + 1) && isP(k + 2, "->") && isName(k + 3))) {
        macroError(k + 1, close, "Expected 'update prev -> next;'")
        return
      }
      names = names ++ ISZ((k + 1, "ghost", F), (k + 3, "ghost", F))
      k = macroPunct(k + 4, close, ";", "after 'update prev -> next'")
    }
    if (k >= 0 && isId(k, "returning")) {
      if (!isName(k + 1)) {
        macroError(k + 1, close, "Expected 'returning ret;'")
        return
      }
      names = names :+ ((k + 1, "ghost", F))
      k = macroPunct(k + 2, close, ";", "after 'returning ret'")
    }
    if (k < 0) {
      return
    }
    if (isId(k, "ghost")) {
      k = k + 1
    }
    if (!isName(k) || isId(k, "update") || isId(k, "returning")) {
      macroError(k, close, s"Expected the name of the ghost state, found '${shown(k)}'")
      return
    }
    val g = k
    k = macroPunct(g + 1, close, "=>", "after the name of the ghost state")
    if (k < 0) {
      return
    }
    // (`let ghost prev`, `next`, `ret`, and `let tracked (mut perm, mut g)` in vstd's expansion; the block is a proof)
    k = macroBlock(k, close, names :+ ((g, "tracked", T)), None(), "", T, kids)
    if (k >= 0) {
      macroEnd(k, close, F)
    }
  }

  /** The body at `open` of the `spec` function of `struct_with_invariants!` (`struct_decl_inv.rs`): declarations
    * `invariant on f with (a, b) forall |x: T, …| where (e) specifically (e) is (p: T, …) { … }`, where `on` and `is` may
    * be left out and the parts between are optional, and `predicate { … }`. The names after `with`, the bound variables,
    * and the parameters are names, distinct, and bound in a scope over their declaration. */
  def invariantDecls(open: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!enter(open, end)) {
      return tooDeep(open, end)
    }
    val close = closeOf(open, end)
    val after: Z = if (close < end) close + 1 else end
    pushScope(ScopeKind.Block, open, after)
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = open + 1
    while (k < close) {
      val start = k
      if (isId(k, "invariant")) {
        val (afterDecl, ks) = invariantDecl(k, close)
        for (x <- ks) {
          kids.append(x)
        }
        k = afterDecl
      } else if (isId(k, "predicate") && isP(k + 1, "{")) {
        val (b, afterB) = block(k + 1, close)
        kids.append(b)
        k = afterB
      } else {
        error(k, s"Expected an 'invariant' or 'predicate' declaration, found '${shown(k)}'")
      }
      if (k < close && (k <= start || (!isId(k, "invariant") && !isId(k, "predicate")))) {
        // what is left of a broken declaration, up to the next one
        var m: Z = if (k > start) k else k + 1
        while (m < close && !isId(m, "invariant") && !isId(m, "predicate")) {
          m = skipTree(m, close)
        }
        if (k > start) {
          error(k, s"Unexpected '${shown(k)}' after an invariant declaration")
        }
        regions.append(Region(RegionKind.Recovered, spanOf(k, m), "invariant declaration"))
        k = m
      }
    }
    popScope(after)
    leave()
    return (node(RustNodeKind.Block, open, after, kids.toIS), after)
  }

  /** The declaration `invariant …` at `k0` of `invariantDecls`; the index after it, and its expressions and predicate.
    * As `struct_decl_inv.rs` expands it, `where` and `specifically` go into the wf function: they see the bound variables
    * of `forall` and the function's names, `self` among them. The predicate becomes the body of a function of a generated
    * type, without `self`: it sees the names after `with`, the bound variables, and the parameters after `is`. All of those
    * are names and distinct. */
  /** a parameter's name in an invariant declaration: not `_`, and not `ghost` or `tracked`, which `FnArg` takes as
    * keywords there (Verus at the pin) */
  @pure def invariantName(x: Z): B = {
    return stream.nameable(x) && !isId(x, "_") && !isId(x, "ghost") && !isId(x, "tracked")
  }

  def invariantDecl(k0: Z, close: Z): (Z, ISZ[SyntaxNode[RustNodeKind.Type]]) = {
    val kids = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    // every declared name with its token, for the check that they are distinct
    val declared = Buffer.create[(String, Z)]()
    def bind(x: Z, scope: Z, mode: String): Unit = {
      val t = tok(x)
      declared.append((t.text, x))
      bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = scope, kind = BindingKind.Macro,
        mutable = F, mode = mode, maybeConstant = F))
    }
    var k = k0 + 1
    if (isId(k, "on") && stream.nameable(k + 1)) {
      k = k + 1
    }
    if (stream.nameable(k)) {
      invariantFields.append(k)
      k = k + 1
    } else {
      error(k, s"Expected the field of the invariant, found '${shown(k)}'")
    }
    // the names after `with`, which the predicate sees
    val withNames = Buffer.create[Z]()
    if (isId(k, "with") && isP(k + 1, "(")) {
      for (r <- stream.splitTop(k + 2, closeOf(k + 1, close), ",")) {
        if (r._2 == r._1 + 1 && stream.nameable(r._1) && !isId(r._1, "_")) {
          withNames.append(r._1)
        } else {
          error(r._1, s"Expected the name of a field, found '${shown(r._1)}'")
        }
      }
      k = skipTree(k + 1, close)
    }
    // the bound variables, which `where`, `specifically`, and the predicate see
    val condScope = nextScope
    pushScope(ScopeKind.Block, k, k + 1)
    if (isId(k, "forall") && isP(k + 1, "||")) {
      k = k + 2
    } else if (isId(k, "forall") && isP(k + 1, "|")) {
      var m = k + 2
      while (m < close && !isP(m, "|") && !isP(m, "{")) {
        val (pat, afterPat) = pattern(m, close, F)
        if (pat.kind == RustNodeKind.PatIdent && pat.children.isEmpty && stream.nameable(pat.firstToken) && !isId(pat.firstToken, "_") && afterPat == pat.firstToken + 1) {
          bind(pat.firstToken, condScope, "")
        } else {
          error(m, "A bound variable of an invariant is a name")
        }
        var n = afterPat
        if (isP(n, ":")) {
          n = requiredTypeEnd(n + 1, close)
        } else {
          error(n, s"Expected ':' and a type after a bound variable, found '${shown(n)}'")
        }
        if (isP(n, ",")) {
          n = n + 1
        } else if (!isP(n, "|")) {
          n = skipToSep(n, close, F, T, "bound variables")
          n = if (isP(n, ",")) n + 1 else n
        }
        m = if (n > m) n else m + 1
      }
      k = if (m < close && isP(m, "|")) m + 1 else m
    }
    for (part <- ISZ[String]("where", "specifically")) {
      if (isId(k, part) && isP(k + 1, "(")) {
        val (es, afterEs) = exprList(k + 1, close)
        if (es.size != 1 || isP(closeOf(k + 1, close) - 1, ",")) {
          error(k + 1, s"'$part' takes one expression")
        }
        for (e <- es) {
          kids.append(e)
        }
        k = afterEs
      }
    }
    popScope(k)
    // the predicate's own scope, outside the function, which sees the bound variables
    val predScope = nextScope
    pushScopeIn(ScopeKind.Block, k, k + 1, -1, ISZ(condScope))
    for (x <- withNames.toIS) {
      bind(x, predScope, "")
    }
    if (isId(k, "is") && isP(k + 1, "(")) {
      k = k + 1
    }
    if (isP(k, "(")) {
      val ms = members(k, closeOf(k, close))
      for (j <- 0 until ms.size if ms(j)._2 <= ms(j)._1) {
        error(ms(j)._1, s"Expected a parameter, found '${shown(ms(j)._1)}'")
      }
      for (r <- ms if r._2 > r._1) {
        val isTracked = isId(r._1, "tracked") && r._1 + 1 < r._2 && !isP(r._1 + 1, ":")
        val p0: Z = if (isTracked) r._1 + 1 else r._1
        val (pat, afterPat) = pattern(p0, r._2, F)
        if (pat.kind == RustNodeKind.PatIdent && pat.children.isEmpty && invariantName(pat.firstToken) && afterPat == pat.firstToken + 1) {
          bind(pat.firstToken, predScope, if (isTracked) "tracked" else "")
        } else {
          error(p0, "A parameter of an invariant is a name")
        }
        if (isP(afterPat, ":")) {
          val te = requiredTypeEnd(afterPat + 1, r._2)
          if (te < r._2) {
            error(te, s"Unexpected '${shown(te)}' in a parameter")
          }
        } else {
          error(afterPat, s"Expected ':' and a type after a parameter, found '${shown(afterPat)}'")
        }
      }
      k = skipTree(k, close)
    } else {
      error(k, s"Expected the parameters of the invariant in '(…)', found '${shown(k)}'")
    }
    if (isP(k, "{")) {
      val (b, afterB) = block(k, close)
      kids.append(b)
      k = afterB
    } else {
      error(k, s"Expected the predicate of the invariant, found '${shown(k)}'")
    }
    popScope(k)
    // distinct names (`check_dupe_param_names`), by hash and then position, in n log n
    val ds = ops.ISZOps(declared.toIS).sortWith((x: (String, Z), y: (String, Z)) => x._1.hash < y._1.hash || (x._1.hash == y._1.hash && x._2 < y._2))
    for (a <- 1 until ds.size) {
      var b = a - 1
      var dup = F
      while (b >= 0 && ds(b)._1.hash == ds(a)._1.hash && !dup) {
        dup = ds(b)._1 == ds(a)._1
        b = b - 1
      }
      if (dup) {
        error(ds(a)._2, s"'${ds(a)._1}' is declared twice in this invariant")
      }
    }
    return (k, kids.toIS)
  }

  /** the `verus_spec` attributes of the expression that starts here, once */
  def takeSpecs(): ISZ[AttrMacro] = {
    val r = ownerSpecs
    ownerSpecs = ISZ()
    return r
  }

  /** a loop, also after a label, or a closure starts at `i`: the owner of clauses */
  @pure def startsClauseOwner(i: Z, end: Z): B = {
    val k: Z = if (tok(i).kind == RustTokenKind.Lifetime && isP(i + 1, ":")) i + 2 else i
    return isP(k, "|") || isP(k, "||") || closureBar(k, end) >= 0 || isId(k, "loop") || isId(k, "while") || isId(k, "for")
  }

  /** The attributes `specs` apply to the expression `e` at `i`, the leftmost operand with what follows it: a loop or
    * closure has taken them, and for another the `with`s are `withs`. */
  def checkSpecs(specs: ISZ[AttrMacro], withs: ISZ[WithHead], i: Z, end: Z, e: SyntaxNode[RustNodeKind.Type]): Unit = {
    for (w <- withs) {
      checkWith(w, e)
    }
    if (specs.nonEmpty && startsClauseOwner(i, end) &&
      !(e.kind == RustNodeKind.Loop || e.kind == RustNodeKind.While || e.kind == RustNodeKind.For || e.kind == RustNodeKind.Closure || e.kind == RustNodeKind.Error)) {
      error(specs(0).name, "verus_spec is on a loop or closure, not on what continues it")
    }
  }

  /** A return value (and, in an attribute, an output of `with`) must not have the name of a parameter; one in
    * `Ghost(x)` or `Tracked(x)` does not count (`check_verus_return_idents`). `ret` is the scope of the return
    * value's name, if any; an error is put at token `at`. */
  def checkReturnNames(at: Z, inAttr: B, ret: Z, isClosure: B, from: Z): Unit = {
    val rets = Buffer.create[String]()
    val params = Buffer.create[String]()
    for (i <- from until bindings.len) {
      val b = bindings.data(i)
      if (isClosure) {
        // (its scope is the current one; the bindings before it are those of the function around it)
        if (b.kind == BindingKind.Return && b.scope == ret) {
          rets.append(b.name)
        } else if (b.kind == BindingKind.ClosureParam && b.scope == currentScope) {
          params.append(b.name)
        }
      } else if ((b.kind == BindingKind.Return && b.scope == ret) || (inAttr && b.kind == BindingKind.WithOutput)) {
        rets.append(b.name)
      } else if ((b.kind == BindingKind.Param || (inAttr && b.kind == BindingKind.WithInput) || (!inAttr && b.kind == BindingKind.AtomicUpdate && b.mode == "tracked")) &&
        !isUnwrapped(b)) {
        params.append(b.name)
      }
    }
    if (rets.size == 0) {
      return
    }
    val names = params.toIS
    val ix = ChainIndex.create(for (n <- names) yield n.hash)
    for (n <- rets.toIS) {
      var i: Z = if (names.isEmpty) -1 else ix.first(n.hash)
      while (i >= 0) {
        if (names(i) == n) {
          error(at, s"The return value '$n' has the name of a parameter")
          i = -1
        } else {
          i = ix.nexts(i)
        }
      }
    }
  }

  /** `b` is the `x` of a parameter `Ghost(x)` or `Tracked(x)` */
  @pure def isUnwrapped(b: Binding): B = {
    if (b.mode == "" || b.patternSpan.length <= b.nameSpan.length) {
      return F
    }
    val w: String = if (b.mode == "ghost") "Ghost" else "Tracked"
    return stream.toks.source.text(Span(b.patternSpan.offset, w.size)) == w
  }


  /** what a contract in the current scope sees, before return names and the like are added */
  @pure def contractView: ContractView = {
    return ContractView.of(currentScope, currentScope)
  }

  /** Where the entry at `i` ends at the latest, before `limit`: the first token after it, at its level, that
    * starts something else whatever the entry lacks: another entry, because a GUMBO id comment precedes it
    * (see `labelContinues`), a clause (unless it belongs to a closure before it), or, with `letEnds`, a `let`
    * statement.
    * Inside an unclosed group a label or clause counts after a comma, where the entry would take the
    * labelled ones after it along. */
  @pure def entryBound(i: Z, limit: Z, letEnds: B): Z = {
    // unclosed openers; in a broken list every `(` may be one
    var unclosed: Z = 0
    var sawClosure = F
    var j = i
    while (j < limit) {
      if (j > i) {
        if (stream.isSpecKeyword(j)) {
          val ends: B = if (unclosed > 0) isP(j - 1, ",") else stream.isClauseWord(j)
          return if (ends && !sawClosure) j else limit
        }
        if (isP(j, ";") || itemInClause(j)) {
          return limit
        }
        if (letEnds && stream.beginsLet(j)) {
          return j
        }
        if (stream.gumboLabel(j) && (if (unclosed > 0) isP(j - 1, ",") else !labelContinues(j))) {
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
      if (isOpener(j) && (stream.matchIdx(j) < 0 || (brokenList && isP(j, "(")))) {
        unclosed = unclosed + 1
        j = j + 1
      } else if (isOpener(j)) {
        j = skipTree(j, limit)
      } else {
        unclosed = if (isP(j, ")") && unclosed > 0) unclosed - 1 else unclosed
        j = j + 1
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
    if (isId(j, "when") || isId(j, "via")) {
      // a part of the clause
      return T
    }
    if (isP(j - 1, "]") && stream.matchIdx(j - 1) > 0) {
      // after an attribute
      val o = stream.matchIdx(j - 1)
      if (isP(o - 1, "#") || (isP(o - 1, "!") && isP(o - 2, "#"))) {
        return T
      }
    }
    val t = tok(j)
    val operand = isP(j, "(") || isP(j, "[") || (isP(j, "!") && !negatedWord(j)) || isLiteral(t) || t.kind == RustTokenKind.RawIdent ||
      (t.kind == RustTokenKind.Ident && !(t.text == "as" || t.text == "is" || t.text == "has" || t.text == "matches" || t.text == "else" || t.text == "in"))
    return stream.expectsOperand(j) || !operand
  }

  /** The clauses starting at `k0`, up to `limit`, and the index after them (§5.3); they are added to
    * `clauses`, also when they are out of order or not allowed in `context`, which is diagnosed. `last0` is
    * the rank of the clause before them (see `clauseRank`). The start of an item or a `let` ends them: the
    * owner lost its body.
    *
    * Each entry has a scope of its own, which sees what `view0` says. The second result is the view of later
    * clauses, which an atomic spec and `with` extend, and the third the rank of the last clause. */
  def clauseHeads(k0: Z, limit: Z, context: ClauseContext.Type, inAttr: B, owner: Z, view0: ContractView, last0: Z): (Z, ContractView, Z) = {
    var k = k0
    var view = view0
    var last = last0
    // the clause before is a list of entries
    var listed = F
    while (k < limit && stream.isSpecKeyword(k)) {
      val w = tok(k).text
      val rank = clauseRank(context, inAttr, w)
      if (w == "recommends" && k > k0 && isP(k - 1, ",") && listed) {
        // (it does not end a list, syn `peek_spec_keyword`)
        error(k - 1, "Unexpected ',': after it Verus reads 'recommends' as a name")
      }
      if (rank < 0) {
        error(k, s"A contract here has no '$w'")
      } else if (rank == last) {
        error(k, s"Repeated '$w'")
      } else if (rank < last) {
        error(k, s"'$w' must come before '${clauseOrder(context, inAttr)(last)}'")
      } else {
        last = rank
      }
      val empty = ClauseHead(context = context, inAttr = inAttr, owner = owner, keyword = k, triggers = ISZ(), entries = ISZ(), parts = ISZ())
      listed = !(w == "by" || w == "atomically" || w == "with")
      if (w == "by") {
        k = proverClause(empty, limit)
      } else if (w == "atomically") {
        val (afterSpec, view2) = atomicSpec(empty, limit, view)
        k = afterSpec
        view = view2
      } else if (w == "with") {
        val (afterWith, view2) = withClause(empty, limit, view)
        k = afterWith
        view = view2
      } else {
        k = listClause(empty, limit, view)
      }
    }
    return (k, view, last)
  }

  /** The clauses of a contract in `context` in their fixed order (syn `SignatureSpec`, `ExprWhile`, …). An attribute
    * has those of `SignatureSpecAttr` or `LoopSpec`: for a constant Verus reads all of a function's and uses the
    * `ensures`, and for a closure it ignores a prover and an atomic spec, but rejects the others. */
  @pure def clauseOrder(context: ClauseContext.Type, inAttr: B): ISZ[String] = {
    if (inAttr) {
      context match {
        case ClauseContext.Closure => return ISZ("by", "atomically", "requires", "ensures")
        case ClauseContext.Constant => return clauseOrder(ClauseContext.Signature, F)
        case _ =>
          if (isLoop(context)) {
            return ISZ("invariant", "invariant_except_break", "ensures", "decreases")
          }
      }
    }
    context match {
      case ClauseContext.Closure => return ISZ("requires", "ensures")
      case ClauseContext.While => return ISZ("invariant_except_break", "invariant", "invariant_ensures", "ensures", "decreases")
      case ClauseContext.Loop => return ISZ("invariant_except_break", "invariant", "invariant_ensures", "ensures", "decreases")
      case ClauseContext.For => return ISZ("invariant_except_break", "invariant", "ensures", "decreases")
      case ClauseContext.Assert => return ISZ("requires")
      case ClauseContext.Atomically => return ISZ("invariant_except_break", "invariant", "ensures")
      case ClauseContext.AtomicSpec => return ISZ("requires", "ensures", "outer_mask", "inner_mask")
      case ClauseContext.Constant => return ISZ("ensures")
      case ClauseContext.AssumeSpecification => return ISZ("requires", "ensures", "default_ensures", "returns", "opens_invariants", "no_unwind")
      case _ => return ISZ("by", "with", "atomically", "requires", "recommends", "ensures", "default_ensures", "returns", "decreases", "opens_invariants", "no_unwind")
    }
  }

  /** the place of clause `w` in `clauseOrder`, or -1 when a contract in `context` has no such clause */
  @pure def clauseRank(context: ClauseContext.Type, inAttr: B, w: String): Z = {
    val order = clauseOrder(context, inAttr)
    for (i <- 0 until order.size) {
      if (order(i) == w) {
        return i
      }
    }
    return -1
  }

  /** in item context a block that a comma follows is a clause entry; elsewhere it is the body */
  @pure def isItemContext(context: ClauseContext.Type): B = {
    return context == ClauseContext.Signature || context == ClauseContext.Constant || context == ClauseContext.AssumeSpecification
  }

  @pure def isLoop(context: ClauseContext.Type): B = {
    return context == ClauseContext.For || context == ClauseContext.While || context == ClauseContext.Loop
  }

  /** The contract of `h` can have `when`, `via`, and triggers for all of its `ensures`. In an attribute that of a
    * closure or constant is read like a function's. */
  @pure def isSignature(h: ClauseHead): B = {
    return h.context == ClauseContext.Signature || h.context == ClauseContext.AssumeSpecification ||
      (h.inAttr && (h.context == ClauseContext.Closure || h.context == ClauseContext.Constant))
  }

  /** the entry of clause `w` is a set of invariants */
  @pure def isSetClause(w: String): B = {
    return w == "opens_invariants" || w == "outer_mask" || w == "inner_mask"
  }

  /** Whether the `{` at `k` is an entry of a clause of `h`: 0 when it is the body instead, 1 when it is an
    * entry, and 2 when it must be one, because another block or a clause follows, but is not written as one
    * (syn `Specification::parse_in`). */
  @pure def blockEntry(h: ClauseHead, k: Z, limit: Z): Z = {
    val isSet = isSetClause(tok(h.keyword).text)
    if (h.inAttr) {
      // no body follows, but the block is read as one all the same
      val k2 = skipTree(k, limit)
      return if (isSet || (isSignature(h) && k2 < limit && isP(k2, ","))) 1 else 2
    }
    if (h.context == ClauseContext.AtomicSpec) {
      return if (isSet) 1 else 2
    }
    val after = skipTree(k, limit)
    if (after >= limit) {
      return 0
    }
    if (isP(after, ",")) {
      // (a constant's `ensures` are in the context of an expression; elsewhere there the block can be the body)
      return if (h.context == ClauseContext.Constant) 2 else if (isItemContext(h.context)) 1 else 0
    }
    if (isSet && isP(after, ";")) {
      return 1
    }
    if (isP(after, "{") || stream.isSpecKeyword(after)) {
      return if (isSet) 1 else 2
    }
    return 0
  }

  /** A `let` after the contract of `h` can only be the next statement: the contract is one of an assertion, a
    * loop, or a closure. Elsewhere it is a stray word, and the clauses go on after it. */
  @pure def endsAtLet(h: ClauseHead): B = {
    return !h.inAttr && !isItemContext(h.context) && h.context != ClauseContext.AtomicSpec
  }

  /** a body, or another block, follows the contract of `h` */
  @pure def hasBlock(h: ClauseHead): B = {
    return !h.inAttr && h.context != ClauseContext.AtomicSpec
  }

  /** what ends the entries of a clause of `h` at `k`, besides a missing comma */
  @pure def endsEntries(h: ClauseHead, k: Z, limit: Z): B = {
    return k >= limit || stream.isSpecKeyword(k) || itemInClause(k) || (endsAtLet(h) && stream.beginsLet(k)) || (!h.inAttr && isP(k, ";") && h.context != ClauseContext.AtomicSpec) ||
      (isSignature(h) && (isId(k, "when") || isId(k, "via"))) || (isP(k, "{") && blockEntry(h, k, limit) == 0)
  }

  /** The clause `empty`, whose entries are expressions, with the parts after them (`recommends e via f`,
    * `decreases e when c via f`, `no_unwind when c`); the index after it. The set of `opens_invariants`,
    * `outer_mask`, and `inner_mask` (`any`, `none`, `[a, b]`, `any / [a]`, or an expression) is one entry. A
    * GUMBO id comment starts an entry, so a comma missing before one is diagnosed and both are kept. */
  def listClause(empty: ClauseHead, limit: Z, view: ContractView): Z = {
    val w = tok(empty.keyword).text
    val isEnsures = w == "ensures" || w == "default_ensures"
    val most: Z = if (w == "no_unwind") 0 else if (isSetClause(w)) 1 else -1
    val entries = Buffer.create[EntryHead]()
    // the place of this clause, before those of closures inside its entries
    val ix = clauses.len
    clauses.append(empty)
    val parent: Z = if (isEnsures) view.ensuresParent else view.parent
    // the masks of an atomic spec see the function's parameters only
    val sees: ISZ[Z] = if (isEnsures) view.ensuresSees else if (w == "outer_mask" || w == "inner_mask") ISZ() else view.sees
    val triggers = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = empty.keyword + 1
    // where the entry at `k` ends at the latest
    var bound = k
    var more = T
    while (more && !endsEntries(empty, k, limit)) {
      if (isP(k, ",") || isP(k, ";") || straysInClause(k)) {
        error(k, s"Expected a clause entry, found '${shown(k)}'")
        regions.append(Region(RegionKind.Recovered, spanOf(k, k + 1), "clause entry"))
        k = k + 1
      } else {
        val start = k
        if (bound <= start) {
          bound = entryBound(start, limit, endsAtLet(empty))
        }
        val nd = diagnostics.len
        if (entries.size == most) {
          error(k, if (most == 0) s"'$w' has no entries, found '${shown(k)}'" else s"'$w' takes one set, found '${shown(k)}'")
        } else if (isP(k, "{") && blockEntry(empty, k, limit) == 2) {
          error(k, s"A block in this clause needs ${if (if (empty.inAttr) isSignature(empty) else isItemContext(empty.context) && empty.context != ClauseContext.Constant) "a comma after it" else "parentheses"}: it looks like the body")
        }
        val entry = clauseEntry(h = empty, start = start, bound = bound, parent = parent, sees = sees, hoist = w == "ensures" && entries.size == 0, triggers = triggers)
        k = entry.end
        if (k > start) {
          entries.append(entry)
        }
        if (k < limit && isP(k, ",")) {
          k = k + 1
        } else if (k > start && k == bound && !endsEntries(empty, k, limit)) {
          // (after a `,` inside an unclosed group, which is diagnosed as such)
          if (diagnostics.len == nd && !isP(k - 1, ",")) {
            error(k, s"Expected ',' before the next clause entry, found '${shown(k)}'")
          }
          regions.append(Region(RegionKind.Recovered, spanOf(k - 1, k), "missing comma"))
        } else if (k < limit && (straysInClause(k) || (empty.inAttr && isP(k, ";")))) {
          error(k, s"Expected ',' after a clause entry, found '${shown(k)}'")
          regions.append(Region(RegionKind.Recovered, spanOf(k, k + 1), "clause entry"))
          k = if (isP(k + 1, ",") && k + 1 < limit) k + 2 else k + 1
        } else {
          more = F
        }
      }
    }
    if (most == 1 && entries.size == 0) {
      error(k, s"Expected a set of invariants after '$w', found '${shown(k)}'")
    }
    val parts = Buffer.create[PartHead]()
    while (k < limit && startsPart(empty, k)) {
      val pk = k
      if (parts.size > 0 && !(isId(pk, "via") && isId(parts.data(parts.size - 1).keyword, "when"))) {
        error(pk, s"'${shown(pk)}' is repeated or after 'via'")
      }
      if (bound <= pk + 1) {
        bound = entryBound(pk + 1, limit, endsAtLet(empty))
      }
      val entry = clauseEntry(h = empty, start = pk + 1, bound = bound, parent = view.parent, sees = view.sees, hoist = F, triggers = triggers)
      if (entry.end <= pk + 1) {
        error(pk + 1, s"Expected an expression after '${shown(pk)}', found '${shown(pk + 1)}'")
      }
      parts.append(PartHead(keyword = pk, entry = entry))
      k = entry.end
    }
    clauses.data(ix) = empty(triggers = triggers.toIS, entries = entries.toIS, parts = parts.toIS)
    return k
  }

  /** `when` or `via` at `k` continues clause `h` */
  @pure def startsPart(h: ClauseHead, k: Z): B = {
    val w = tok(h.keyword).text
    return isSignature(h) && ((isId(k, "when") && (w == "decreases" || w == "no_unwind")) || (isId(k, "via") && (w == "decreases" || w == "recommends")))
  }

  /** The entry of clause `h` at `start`: attributes, then an expression (struct literals excluded, as in Verus)
    * that ends before `bound`. One that does not parse ends at the next separator after what was parsed of it,
    * so no token is parsed twice. With `hoist`, the triggers among its attributes are added to `triggers`:
    * they apply to all of a function's `ensures` (syn `remove_top_level_attrs`). */
  def clauseEntry(h: ClauseHead, start: Z, bound: Z, parent: Z, sees: ISZ[Z], hoist: B, triggers: Buffer[SyntaxNode[RustNodeKind.Type]]): EntryHead = {
    val scopeId = nextScope
    pushScopeIn(ScopeKind.Clause, start, start + 1, parent, sees)
    val attrs = Buffer.create[(Z, Z)]()
    var first = start
    var n = stream.attrEnd(first, bound)
    while (n > first && !isId(first + 2, "trigger")) {
      if (hoist && isP(first + 1, "!") && (isId(first + 3, "trigger") || isId(first + 3, "auto") || isId(first + 3, "all_triggers"))) {
        if (!isSignature(h)) {
          error(first, "Only the 'ensures' of a function have triggers for all of them")
        }
        for (t <- innerTriggers(first, n)._1) {
          triggers.append(t)
        }
      } else {
        checkAttr(first, n)
        attrs.append((first, n))
      }
      first = n
      n = stream.attrEnd(first, bound)
    }
    if (first > start && itemInClause(first)) {
      // the attribute has no end, and its tokens ran up to the next item
      error(first, s"Expected an expression, found '${shown(first)}'")
      popScope(first)
      return EntryHead(first = start, exprFirst = first, end = first, attrs = attrs.toIS, scope = scopeId, nodeOpt = Some(node(RustNodeKind.Error, first, first, ISZ())),
        mode = "", typ = (first, first))
    }
    val nd = diagnostics.len
    // a constant's initializer is no part of its `ensures`
    val end: Z = if (h.context == ClauseContext.Constant && !h.inAttr) stream.findPunct(first, bound, "=") else bound
    val w = tok(h.keyword).text
    // (a clause is ghost code)
    val inGhost0 = inGhost
    inGhost = T
    val (node0, e): (SyntaxNode[RustNodeKind.Type], Z) = if (isSetClause(w)) invariantSet(first, end) else expr(first, end, 0, T)
    inGhost = inGhost0
    if (w == "decreases" && node0.kind == RustNodeKind.Tuple) {
      error(first, "'decreases' takes 'x, y' instead of a tuple")
    }
    var k = e
    // a block right after an entry, without a comma, is the body
    val ok = e >= end || isP(e, ",") || isP(e, ";") || straysInClause(e) || endsEntries(h, e, bound) || (isP(e, "{") && hasBlock(h))
    if (diagnostics.len > nd || !ok) {
      if (diagnostics.len == nd) {
        error(e, s"Unexpected '${shown(e)}' in a clause entry")
      }
      val from: Z = if (e > first) e else first
      k = scanEntry(h = h, start = first, from = from, limit = end)
      if (k > from) {
        regions.append(Region(RegionKind.Recovered, spanOf(from, k), "clause entry"))
      }
    }
    popScope(k)
    return EntryHead(first = start, exprFirst = first, end = k, attrs = attrs.toIS, scope = scopeId, nodeOpt = Some(node0), mode = "", typ = (k, k))
  }

  /** the set of invariants at `i`: `any`, `none`, `[a, b]`, `any / [a, b]`, or an expression (syn
    * `InvariantNameSet`); the first ones are not part of an expression */
  def invariantSet(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (isId(i, "none") || (isId(i, "any") && !isP(i + 1, "/"))) {
      return (node(RustNodeKind.PathExpr, i, i + 1, ISZ()), i + 1)
    }
    if (isId(i, "any")) {
      if (!isP(i + 2, "[")) {
        error(i + 2, s"Expected a list of invariants after 'any /', found '${shown(i + 2)}'")
        return (node(RustNodeKind.Error, i, i + 2, ISZ()), i + 2)
      }
      val (es, after) = invariantList(i + 2, end)
      return (node(RustNodeKind.Binary, i, after, ISZ(node(RustNodeKind.PathExpr, i, i + 1, ISZ()), es)), after)
    }
    return if (isP(i, "[")) invariantList(i, end) else expr(i, end, 0, T)
  }

  /** the list `[a, b]` at `i` of a set of invariants */
  def invariantList(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val semi = stream.findPunct(i + 1, closeOf(i, end), ";")
    if (semi < closeOf(i, end)) {
      error(semi, "Expected ',' in a list of invariants, found ';'")
    }
    return array(i, end)
  }


  /** an entry that is only the name at `i`, in the current scope */
  def nameEntry(i: Z): EntryHead = {
    return EntryHead(first = i, exprFirst = i, end = i + 1, attrs = ISZ(), scope = currentScope, nodeOpt = Some(node(RustNodeKind.PathExpr, i, i + 1, ISZ())),
      mode = "", typ = (i + 1, i + 1))
  }

  /** the prover `by(p)` of a function, the clause `empty`; the index after it */
  def proverClause(empty: ClauseHead, limit: Z): Z = {
    var entries = ISZ[EntryHead]()
    val k = empty.keyword + 1
    if (tok(k + 1).isIdentLike && isP(k + 2, ")")) {
      entries = ISZ(nameEntry(k + 1))
      // (Verus ignores the one in an attribute)
      if (!empty.inAttr && !(isId(k + 1, "bit_vector") || isId(k + 1, "nonlinear_arith") || isId(k + 1, "integer_ring"))) {
        error(k + 1, s"A function has the prover 'bit_vector', 'nonlinear_arith', or 'integer_ring', not '${shown(k + 1)}'")
      }
    } else {
      error(k + 1, s"Expected the name of a prover, found '${shown(k + 1)}'")
    }
    clauses.append(empty(entries = entries))
    return skipTree(k, limit)
  }

  /** The erased inputs and outputs of a function, `with p: T, … -> q: U, …`, the clause `empty` (syn
    * `WithSpecOnFn`): the inputs are like parameters, and the outputs are visible in `ensures`. In the
    * macro form, and on a constant, Verus parses the clause but ignores it, so there its names are visible
    * nowhere. The index after it, and the view of later clauses. */
  def withClause(empty: ClauseHead, limit: Z, view0: ContractView): (Z, ContractView) = {
    val isIgnored = !empty.inAttr || empty.context != ClauseContext.Signature
    val entries = Buffer.create[EntryHead]()
    val ix = clauses.len
    clauses.append(empty)
    if (isIgnored) {
      pushScope(ScopeKind.With, empty.keyword, empty.keyword + 1)
    }
    var k = withArgs(empty.keyword + 1, limit, BindingKind.WithInput, entries)
    if (isIgnored) {
      popScope(k)
    }
    var view = view0
    val parts = Buffer.create[PartHead]()
    if (k < limit && isP(k, "->")) {
      val arrow = k
      val outs = Buffer.create[EntryHead]()
      if (!isIgnored) {
        view = view(outs = nextScope)
      }
      pushScope(ScopeKind.With, arrow, arrow + 1)
      k = withArgs(arrow + 1, limit, BindingKind.WithOutput, outs)
      popScope(k)
      for (i <- 0 until outs.size) {
        parts.append(PartHead(keyword = arrow, entry = outs.data(i)))
      }
    }
    clauses.data(ix) = empty(entries = entries.toIS, parts = parts.toIS)
    return (k, view)
  }

  /** the arguments `tracked? p: T, …` at `k0` of a `with`, bound as `bk` in the current scope; the index after
    * them */
  def withArgs(k0: Z, limit: Z, bk: BindingKind.Type, r: Buffer[EntryHead]): Z = {
    var k = k0
    var more = T
    while (more && k < limit && !endsWithArg(k)) {
      val start = k
      val nd = diagnostics.len
      val first = stream.attrsEnd(k, limit)
      val isTracked = isId(first, "tracked") && !isP(first + 1, "::")
      val (pat, afterPat) = pattern(if (isTracked) first + 1 else first, limit, F)
      val mode: String = if (isTracked) "tracked" else ""
      if (isTracked && bk == BindingKind.WithOutput) {
        error(first, "An output of 'with' has no mode")
      }
      if (bk == BindingKind.WithInput) {
        bindParam(pat, bk, mode)
      } else {
        bindNode(pat, bk, mode)
      }
      k = afterPat
      var typ = (k, k)
      if (k < limit && isP(k, ":")) {
        typ = (k + 1, requiredTypeEnd(k + 1, limit))
        k = typ._2
      } else if (diagnostics.len == nd) {
        error(k, s"Expected ':' and a type after an argument of 'with', found '${shown(k)}'")
      }
      val from = k
      while (k < limit && !isP(k, ",") && !endsWithArg(k)) {
        k = skipTree(k, limit)
      }
      if (k > from) {
        if (diagnostics.len == nd) {
          error(from, s"Expected ',' after an argument of 'with', found '${shown(from)}'")
        }
        regions.append(Region(RegionKind.Recovered, spanOf(from, k), "with"))
      }
      r.append(EntryHead(first = start, exprFirst = first, end = k, attrs = ISZ(), scope = currentScope, nodeOpt = Some(pat), mode = mode, typ = typ))
      if (k < limit && isP(k, ",")) {
        k = k + 1
      } else {
        more = F
      }
    }
    return k
  }

  @pure def endsWithArg(k: Z): B = {
    return isP(k, "->") || stream.isSpecKeyword(k) || isP(k, "{") || isP(k, ";") || itemInClause(k)
  }

  /** The atomic spec of a function, the clause `empty` (syn `AtomicSpec`):
    * `atomically (au) { type P, (a: T) -> (b: U), requires …, ensures …, outer_mask s, inner_mask s }`. `au` is
    * visible in the function's other clauses and its body, but not in the block (`builtin_macros` makes methods
    * of a predicate type of the clauses there), the first permissions in its `requires`, and all of them in its
    * `ensures` and the function's. In an attribute Verus parses the clause but ignores it, so nothing outside the
    * block sees its names. The index after it, and the view of later clauses, which says in `sees` what the body
    * sees too. */
  def atomicSpec(empty: ClauseHead, limit: Z, view0: ContractView): (Z, ContractView) = {
    var entries = ISZ[EntryHead]()
    val kw = empty.keyword
    var k = kw + 1
    var view = view0
    if (k < limit && isP(k, "(")) {
      val t = tok(k + 1)
      if (stream.nameable(k + 1) && isP(k + 2, ")")) {
        val update = nextScope
        pushScope(ScopeKind.AtomicUpdate, k, k + 3)
        entries = ISZ(nameEntry(k + 1))
        bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = update, kind = BindingKind.AtomicUpdate,
          mutable = F, mode = "tracked", maybeConstant = F))
        popScope(k + 3)
        if (!empty.inAttr) {
          view = view(update = update)
        }
      } else {
        error(k + 1, s"Expected a name for the atomic update, found '${shown(k + 1)}'")
      }
      k = skipTree(k, limit)
    } else {
      error(k, s"Expected '(' and a name after 'atomically', found '${shown(k)}'")
    }
    val ix = clauses.len
    clauses.append(empty(entries = entries))
    if (k >= limit || !isP(k, "{")) {
      error(k, s"Expected the block of an atomic spec, found '${shown(k)}'")
      return (k, view)
    }
    val close = closeOf(k, limit)
    val after = skipTree(k, limit)
    val next: Z = if (after < limit && isP(after, ",")) after + 1 else after
    if (!enter(k, limit)) {
      return (next, view)
    }
    val parts = Buffer.create[PartHead]()
    var j = k + 1
    if (j < close && isId(j, "type")) {
      // the name of the generated predicate type
      if (stream.nameable(j + 1)) {
        parts.append(PartHead(keyword = j, entry = nameEntry(j + 1)))
        j = j + 2
      } else {
        error(j + 1, s"Expected a name after 'type', found '${shown(j + 1)}'")
        j = j + 1
      }
      if (j < close && isP(j, ",")) {
        j = j + 1
      } else {
        error(j, s"Expected ',' after the predicate type, found '${shown(j)}'")
      }
    }
    j = atomicResync(j, close)
    var inner = ContractView.of(currentScope, currentScope)(inAtomic = T)
    if (j < close && isP(j, "(")) {
      val old = nextScope
      perms(j, j, close, parts)
      inner = inner(old = old)
      if (!empty.inAttr) {
        view = view(old = old)
      }
      j = skipTree(j, close)
    }
    if (j < close && isP(j, "->")) {
      if (inner.old < 0) {
        error(j, "Expected permissions before '->'")
      }
      if (isP(j + 1, "(")) {
        val result = nextScope
        perms(j, j + 1, close, parts)
        inner = inner(result = result)
        if (!empty.inAttr) {
          view = view(result = result)
        }
        j = skipTree(j + 1, close)
      } else {
        error(j + 1, s"Expected '(' and permissions after '->', found '${shown(j + 1)}'")
        j = j + 1
      }
    }
    j = if (j < close && isP(j, ",")) j + 1 else j
    clauses.data(ix) = empty(entries = entries, parts = parts.toIS)
    // (its clauses have the form of the atomic spec's)
    contract(k0 = j, limit = close, context = ClauseContext.AtomicSpec, inAttr = empty.inAttr, owner = kw, view0 = inner)
    leave()
    return (next, view)
  }

  /** the start of the permissions or clauses of an atomic spec at or after `j`; what is skipped is diagnosed */
  def atomicResync(j: Z, close: Z): Z = {
    var r = j
    while (r < close && !isP(r, "(") && !isP(r, "->") && !stream.isSpecKeyword(r)) {
      r = skipTree(r, close)
    }
    if (r > j) {
      error(j, s"Expected permissions or a clause of an atomic spec, found '${shown(j)}'")
      regions.append(Region(RegionKind.Recovered, spanOf(j, r), "atomic spec"))
    }
    return r
  }

  /** bind the permissions `(a: T, …)` at `open` in a scope of their own, and add them to `r` as parts with the
    * keyword `kw` */
  def perms(kw: Z, open: Z, end: Z, r: Buffer[PartHead]): Unit = {
    val close = closeOf(open, end)
    pushScope(ScopeKind.AtomicSpec, open, open + 1)
    for (g <- stream.splitTop(open + 1, close, ",")) {
      val t = tok(g._1)
      if (g._2 > g._1 && stream.nameable(g._1) && isP(g._1 + 1, ":")) {
        bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = currentScope, kind = BindingKind.AtomicPerm,
          mutable = F, mode = "", maybeConstant = F))
        val e = requiredTypeEnd(g._1 + 2, g._2)
        if (e < g._2) {
          error(e, s"Expected ',' after a permission, found '${shown(e)}'")
        }
        r.append(PartHead(keyword = kw, entry = EntryHead(first = g._1, exprFirst = g._1, end = g._2, attrs = ISZ(), scope = currentScope,
          nodeOpt = Some(node(RustNodeKind.PatIdent, g._1, g._1 + 1, ISZ())), mode = "", typ = (g._1 + 2, e))))
      } else {
        error(g._1, s"Expected 'name: Type', found '${shown(g._1)}'")
      }
    }
    popScope(skipTree(open, end))
  }

  /** an item starts at `k` inside a clause list, where no type can (so `impl` does too) */
  @pure def itemInClause(k: Z): B = {
    return stream.beginsItem(k, verus)
  }

  /** The end of an entry of clause `h` that is not (or does not parse as) an expression: a token scan to the
    * next top-level `,`, `;`, stray closer, or end of the entries (`endsEntries`) at or after `from`, which is
    * as far as the entry did parse. A `{` after an operator or a control keyword continues the entry. */
  @pure def scanEntry(h: ClauseHead, start: Z, from: Z, limit: Z): Z = {
    var k = start
    var pendingCtl: Z = 0
    while (k < limit) {
      val t = tok(k)
      if (isP(k, "{")) {
        val prev = tok(k - 1)
        val continues = k < from || (k == start && blockEntry(h, k, limit) != 0) || (k > start && (pendingCtl > 0 ||
          (prev.kind == RustTokenKind.Punct && !(prev.text == ")" || prev.text == "]" || prev.text == "}" || prev.text == "?" || prev.text == "@" || prev.text == ">")) ||
          (prev.kind == RustTokenKind.Ident && (prev.text == "else" || prev.text == "unsafe" || prev.text == "loop" || prev.text == "proof"))))
        if (!continues && !h.inAttr) {
          return k
        }
        if (pendingCtl > 0) {
          pendingCtl = pendingCtl - 1
        }
      } else if (k >= from && (isP(k, ",") || isP(k, ";") || straysInClause(k) || (k > start && endsEntries(h, k, limit)))) {
        return k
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
    * so a damaged item never swallows its successor (§4). The result always advances. `full` parses
    * everything that belongs to the item (see `itemAt`); without it only the header and what its extent
    * depends on, so that an item nested in a body is not parsed completely at every level around it. */
  def itemHead(i: Z, end: Z, full: B): ItemHead = {
    bodyNode = None()
    val h = itemHeadOf(i, end, full)
    if (full && h.kind != RustItemKind.Fn && h.kind != RustItemKind.AssumeSpecification) {
      attrContracts(h, F)
    }
    return h
  }

  /** What is before the keyword of the item at `i`: its attributes, visibility, and qualifiers; and where its
    * keyword would be, as the head of an error item that ends there. */
  def itemPrefix(i: Z, end: Z, full: B): ItemHead = {
    val attrs = Buffer.create[(Z, Z)]()
    var vis: (Z, Z) = (i, i)
    val quals = Buffer.create[(Z, Z)]()
    var k = i
    var isDamaged = F
    var more = T
    while (more) {
      var n = stream.attrEnd(k, end)
      while (n > k) {
        attrs.append((k, n))
        if (full) {
          checkAttr(k, n)
        }
        k = n
        n = stream.attrEnd(k, end)
      }
      if (vis._2 <= vis._1) {
        vis = (k, stream.visEnd(k, end))
        if (full) {
          checkVis(vis._1, vis._2)
        }
        k = vis._2
      }
      n = stream.qualifierEnd(k, verus, end)
      while (n > k) {
        quals.append((k, n))
        if (full && isId(k, "open") && isId(k + 2, "in")) {
          checkInPath(k + 3, n - 1, T)
        }
        k = n
        n = stream.qualifierEnd(k, verus, end)
      }
      // a misspelled word (`pbu fn`, `sepc fn`) or a stray `;` after an attribute does not take what is before
      // it away from the item
      val j = strayEnd(k = k, end = end, hasAttrs = attrs.size > 0, hasPart = attrs.size > 0 || quals.size > 0 || vis._2 > vis._1)
      more = j > k
      if (more) {
        error(k, s"Unexpected '${shown(k)}' before an item")
        regions.append(Region(RegionKind.Recovered, spanOf(k, j), "before an item"))
        isDamaged = T
        k = j
      }
    }
    if (full && !inSpec) {
      inSpec = RustStream.attrMacros(stream, i, k, "verus_spec").nonEmpty || RustStream.attrMacros(stream, i, k, "verus_verify").nonEmpty
    }
    val none: (Z, Z) = (k, k)
    return ItemHead(kind = RustItemKind.Error, verusBlock = F, isDamaged = isDamaged, attrs = attrs.toIS, vis = vis, quals = quals.toIS, keyword = k,
      name = -1, paramsOpen = -1, paramsClose = -1, params = ISZ(), generics = none, retOpt = None(), typ = none, parts = ISZ(), implTrait = none, implSelf = none, bodyOpen = -1, init = none,
      end = if (k > i) k else i + 1)
  }

  def itemHeadOf(i: Z, end: Z, full: B): ItemHead = {
    val h = itemPrefix(i, end, full)
    val k = h.keyword
    if (k >= end) {
      return h
    }
    val t = tok(k)
    if (isP(k, "{") && h.quals.nonEmpty) {
      return h(kind = RustItemKind.ExternBlock, bodyOpen = k, end = skipTree(k, end))
    }
    if (t.kind == RustTokenKind.Ident) {
      val w = t.text
      if (w == "fn") {
        return fnHead(h, end, full)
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
        val e = expect(requiredUsePath(k + 1, end), end, ISZ(";"), "use declaration")
        return h(kind = RustItemKind.Use, end = pastSemi(e, end))
      } else if (w == "extern" && isId(k + 1, "crate")) {
        if (isP(k + 2, ";")) {
          error(k + 2, "Expected a crate name, found ';'")
        }
        val a: Z = if (stream.nameable(k + 2)) k + 3 else k + 2
        val b: Z = if (isId(a, "as") && stream.nameable(a + 1)) a + 2 else a
        return h(kind = RustItemKind.ExternCrate, end = pastSemi(expect(b, end, ISZ(";"), "extern crate"), end))
      } else if (verus && w == "broadcast" && isId(k + 1, "use")) {
        var paths = ISZ[(Z, Z)]()
        var e = k + 2
        if (isP(e, "{")) {
          paths = pathList(e, end)
          e = memberListEnd(e, end)
        } else {
          // (a list without braces is an older form that Verus still accepts)
          val ps = Buffer.create[(Z, Z)]()
          var more = T
          while (more) {
            val a = e
            e = requiredPathEnd(a, end)
            if (e > a) {
              ps.append((a, e))
            }
            more = e > a && e < end && isP(e, ",") && !isP(e + 1, ";")
            e = if (e < end && isP(e, ",")) e + 1 else e
          }
          paths = ps.toIS
        }
        return h(kind = RustItemKind.BroadcastUse, parts = paths, end = pastSemi(expect(e, end, ISZ(";"), "broadcast use"), end))
      } else if (verus && w == "broadcast" && isId(k + 1, "group")) {
        val (named, e) = nameAfter(h(kind = RustItemKind.BroadcastGroup, keyword = k + 1), end)
        if (named.name < 0) {
          return named
        }
        val open = expect(e, end, ISZ("{"), "broadcast group")
        return named(parts = if (open < end && isP(open, "{")) pathList(open, end) else ISZ(),
          end = if (open < end && isP(open, "{")) memberListEnd(open, end) else pastBlockOrSemi(open, end))
      } else if (verus && w == "global") {
        return globalHead(h, end)
      } else if (w == "const" || w == "static") {
        return constHead(h, end)
      } else if (w == "type") {
        return typeAliasHead(h, end)
      } else if (verus && w == "assume_specification") {
        return assumeSpecHead(h, end, full)
      } else if (w == "verus" && isP(k + 1, "!") && isP(k + 2, "{")) {
        return h(verusBlock = T, bodyOpen = k + 2, end = skipTree(k + 2, end))
      } else if (w == "macro_rules" && isP(k + 1, "!")) {
        if (!(stream.nameable(k + 2) && isOpener(k + 3))) {
          error(k + 2, s"Expected a name and rules in macro_rules, found '${shown(k + 2)}'")
          return h(end = pastBlockOrSemi(resync(k + 2, end, ISZ("{"), "macro_rules"), end))
        }
        return h(kind = RustItemKind.MacroRules, name = k + 2, end = pastSemi(skipTree(k + 3, end), end))
      }
    }
    // macro invocation `path!(…)` / `path! { … }`
    val bang = stream.macroBang(k)
    if (bang >= 0 && isP(bang + 1, "{") && (isId(bang - 1, "verus") || isId(bang - 1, "verus_impl") || isId(bang - 1, "verus_trait_impl"))) {
      // `vstd::prelude::verus! { … }`, or the members of an impl in `verus_impl! { … }`
      return h(verusBlock = T, bodyOpen = bang + 1, end = skipTree(bang + 1, end))
    }
    if (bang >= 0 && isOpener(bang + 1)) {
      return h(kind = RustItemKind.MacroCall, name = bang - 1, end = pastSemi(skipTree(bang + 1, end), end))
    }
    // not an item: skip to the next one, or past the next `;`
    error(k, s"Expected an item, found '${shown(k)}'")
    var r = skipTree(k, end)
    while (r < end && !isP(r - 1, ";") && !stream.beginsItemOrMacro(r, verus)) {
      r = skipTree(r, end)
    }
    regions.append(Region(RegionKind.Recovered, spanOf(i, r), "item recovery"))
    return h(end = r)
  }

  /** The index after one or two words at `k` that cannot start an item, where one starts after them, or after a
    * `;` there that follows an attribute; `k` otherwise. Without anything of the item before them (`hasPart`), the
    * words must be on its line: one on a line of its own says nothing about the item after it. */
  @pure def strayEnd(k: Z, end: Z, hasAttrs: B, hasPart: B): Z = {
    if (k >= end) {
      return k
    }
    if (isP(k, ";")) {
      return if (hasAttrs && k + 1 < end && stream.beginsItem(k + 1, verus)) k + 1 else k
    }
    var j = k
    while (j < end && j < k + 2 && stream.nameable(j) && !RustStream.isItemWord(tok(j).text, verus)) {
      j = j + 1
      if (j < end && stream.beginsItem(j, verus)) {
        return if (hasPart || !stream.startsLine(j)) j else k
      }
    }
    return k
  }

  /** `pub(in …)` in the tokens `[a, b)` has a path */
  def checkVis(a: Z, b: Z): Unit = {
    if (b > a + 2 && isId(a + 2, "in")) {
      checkInPath(a + 3, b - 1, F)
    }
  }

  /** The tokens `[a, b)` after the `in` of `pub(in …)` or `open(in …)` are a path without generic arguments. With
    * `isFull`, it starts at `crate`, `self`, or `super` (or `::`), as from edition 2018 on. */
  def checkInPath(a: Z, b: Z, isFull: B): Unit = {
    val first: Z = if (isP(a, "::")) a + 1 else a
    var k = first
    var ok = F
    var more = T
    while (more) {
      val isRoot = isId(k, "crate") || isId(k, "self") || isId(k, "super")
      ok = k < b && (stream.nameable(k) || isRoot) && !(isFull && a == first && k == first && !isRoot)
      more = ok && k + 1 < b && isP(k + 1, "::")
      k = if (more) k + 2 else if (ok) k + 1 else k
    }
    if (!ok || k < b) {
      error(k, s"Expected a path after 'in', found '${shown(k)}'")
    }
  }

  /** the end of the required expression path at `k`; a missing one is diagnosed, and then it is `k` */
  def requiredPathEnd(k: Z, end: Z): Z = {
    val e: Z = if (k < end && !stream.beginsItem(k, verus)) exprPath(k, end) else k
    if (e <= k || isP(e - 1, "::")) {
      error(e, s"Expected a path, found '${shown(e)}'")
    }
    return e
  }

  /** the paths in the braces at `open`, which may have attributes */
  def pathList(open: Z, end: Z): ISZ[(Z, Z)] = {
    val close = memberClose(open, end)
    itemInList(open, close, end)
    val r = Buffer.create[(Z, Z)]()
    for (g <- stream.splitTop(open + 1, close, ",")) {
      val a = stream.attrsEnd(g._1, g._2)
      checkAttrs(g._1, a)
      val e = requiredPathEnd(a, g._2)
      if (e > a) {
        r.append((a, e))
      }
      if (e > a && e < g._2) {
        error(e, s"Expected ',' after a path, found '${shown(e)}'")
      }
      if (e < g._2) {
        regions.append(Region(RegionKind.Recovered, spanOf(e, g._2), "path list"))
      }
    }
    return r.toIS
  }

  /** Verus `global size_of T == n;` or `global layout T is size == n, align == m;` (syn `Global`) */
  def globalHead(h: ItemHead, end: Z): ItemHead = {
    val isLayout = isId(h.keyword + 1, "layout")
    if (!isLayout && !isId(h.keyword + 1, "size_of")) {
      error(h.keyword + 1, s"Expected 'size_of' or 'layout' after 'global', found '${shown(h.keyword + 1)}'")
      return h(end = pastSemi(resync(h.keyword + 1, end, ISZ(";"), "global"), end))
    }
    val a = h.keyword + 2
    var k = requiredTypeEnd(a, end)
    val parts = Buffer.create[(Z, Z)]()
    parts.append((a, k))
    if (k > a) {
      // (Verus makes a name of the type)
      var ok = T
      for (j <- a until k) {
        for (c <- conversions.String.toCis(tok(j).text) if !(('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '<' || c == '>')) {
          ok = F
        }
      }
      if (!ok) {
        error(a, "The type of a 'global' has only letters, digits, '<', and '>'")
      }
    }
    if (isLayout) {
      k = expectWord(k, end, "is")
      k = expectWord(k, end, "size")
    }
    k = globalNumber(k, end, parts)
    if (isLayout && k < end && isP(k, ",")) {
      k = expectWord(k + 1, end, "align")
      k = globalNumber(k, end, parts)
    }
    return h(kind = RustItemKind.GlobalLayout, parts = parts.toIS, end = pastSemi(expect(k, end, ISZ(";"), "global"), end))
  }

  /** The suffix of the number at `i` is a type of numbers, in Verus code also `int`, `nat`, or `real` (the lexer takes any word
    * after the digits). Verus lets another one through only where its rewriting drops the number before rustc
    * sees it, as in the fuel of `reveal_with_fuel`, a `spec const`, an erased argument, or the value of some constants
    * with `verus_spec`; that is not followed here. */
  def checkSuffix(i: Z): Unit = {
    val cs = conversions.String.toCis(stream.toks.source.text(tok(i).span))
    val radix: C = if (cs.size > 1 && cs(0) == '0' && (cs(1) == 'x' || cs(1) == 'o' || cs(1) == 'b')) cs(1) else '0'
    val isHex = radix == 'x'
    var j: Z = if (radix == 'x' || radix == 'o' || radix == 'b') 2 else 0
    var done = F
    while (j < cs.size && !done) {
      val c = cs(j)
      if (('0' <= c && c <= '9') || c == '_' || (c == '.' && !isHex) || (isHex && (('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')))) {
        j = j + 1
      } else if ((c == 'e' || c == 'E') && radix == '0' && j + 1 < cs.size && (('0' <= cs(j + 1) && cs(j + 1) <= '9') || cs(j + 1) == '+' || cs(j + 1) == '-' || cs(j + 1) == '_')) {
        j = j + 2
      } else {
        done = T
      }
    }
    if (j >= cs.size) {
      return
    }
    val s = conversions.String.fromCis(ops.ISZOps(cs).slice(j, cs.size))
    val isFloat = tok(i).kind == RustTokenKind.Float
    val ok: B = s match {
      // (`f16` and `f128` are unstable, but parsed)
      case "f16" => radix == '0'
      case "f32" => radix == '0'
      case "f64" => radix == '0'
      case "f128" => radix == '0'
      case "int" => verus
      case "nat" => verus
      case "real" => verus
      case _ => !isFloat && (s == "u8" || s == "u16" || s == "u32" || s == "u64" || s == "u128" || s == "usize" ||
        s == "i8" || s == "i16" || s == "i32" || s == "i64" || s == "i128" || s == "isize")
    }
    if (!ok) {
      error(i, s"'$s' is not a suffix of a number here")
    }
  }

  /** index past the word `w` at `k`; a missing one is diagnosed */
  def expectWord(k: Z, end: Z, w: String): Z = {
    if (k < end && isId(k, w)) {
      return k + 1
    }
    error(k, s"Expected '$w', found '${shown(k)}'")
    return k
  }

  /** index past `== n` at `k`, where the number is added to `parts` */
  def globalNumber(k: Z, end: Z, parts: Buffer[(Z, Z)]): Z = {
    if (k + 1 < end && isP(k, "==") && tok(k + 1).kind == RustTokenKind.Int) {
      parts.append((k + 1, k + 2))
      val cs = conversions.String.toCis(stream.toks.source.text(tok(k + 1).span))
      val isHex = cs.size > 1 && cs(1) == 'x'
      var suffixed = F
      for (j <- (if (cs.size > 1 && cs(0) == '0' && (cs(1) == 'x' || cs(1) == 'o' || cs(1) == 'b')) 2 else 0) until cs.size) {
        val c = cs(j)
        suffixed = suffixed || (('a' <= c && c <= 'z' && !(isHex && c <= 'f')) || ('A' <= c && c <= 'Z' && !(isHex && c <= 'F')))
      }
      if (suffixed) {
        error(k + 1, "The number has no type here")
      }
      return k + 2
    }
    error(k, s"Expected '==' and a number, found '${shown(k)}'")
    return k
  }

  /** `h` with the name after its keyword, and the index after it. Without a name, that is diagnosed,
    * and `h` becomes an error item that ends at its block, its `;`, or the next item. */
  def nameAfter(h: ItemHead, end: Z): (ItemHead, Z) = {
    val n = h.keyword + 1
    if (n < end && stream.namesHere(n, verus)) {
      return (h(name = n, end = n + 1), n + 1)
    }
    error(n, s"Expected a name after '${tok(h.keyword).text}', found '${shown(n)}'")
    regions.append(Region(RegionKind.Recovered, spanOf(h.keyword, n), "item without a name"))
    val e = pastBlockOrSemi(resync(n, end, ISZ("{"), "item without a name"), end)
    return (h(kind = RustItemKind.Error, end = if (e > n) e else n), e)
  }

  /** Open the scope of the function or `assume_specification` with header `h` and, when `full`, bind its
    * parameters and parse the clauses of its attributes in it; the parameters' ranges. */
  def openSignature(h: ItemHead, paramsOpen: Z, paramsClose: Z, first: Z, full: B): ISZ[(Z, Z)] = {
    pushScope(ScopeKind.Function, first, first + 1)
    if (!full) {
      return ISZ()
    }
    val params = Buffer.create[(Z, Z)]()
    if (paramsOpen >= 0) {
      for (r <- members(paramsOpen, paramsClose)) {
        if (r._2 > r._1) {
          params.append(r)
          param(r._1, r._2)
        } else {
          error(r._1, s"Expected a parameter, found '${shown(r._1)}'")
        }
      }
    }
    attrContracts(h, paramsOpen >= 0 && isP(paramsClose + 1, "->"))
    return params.toIS
  }

  /** A function's header, and its body when `full`, in one function scope. */
  def fnHead(h0: ItemHead, end: Z, full: B): ItemHead = {
    val (h, e) = nameAfter(h0(kind = RustItemKind.Fn), end)
    if (h.name < 0) {
      return h
    }
    var k = genericsEnd(e, end)
    val generics = (e, k)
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
      error(k, s"Expected '(' after function name '${tok(h.name).text}', found '${shown(k)}'")
    }
    val params = openSignature(h = h, paramsOpen = paramsOpen, paramsClose = paramsClose, first = if (paramsOpen >= 0) paramsOpen else h.name, full = full)
    val retFirst = k + 1
    var retOpt: Option[ReturnHead] = None()
    var view = contractView
    if (k < end && isP(k, "->")) {
      val r = returnPart(retFirst, end, T)
      retOpt = Some(r.head(retFirst))
      view = returnView(view, r)
      k = r.end
    }
    k = whereEnd(k, end)
    var bodySees = ISZ[Z]()
    if (verus) {
      val (afterSpecs, after) = contract(k0 = k, limit = end, context = ClauseContext.Signature, inAttr = F, owner = h.keyword, view0 = view)
      k = afterSpecs
      bodySees = after.sees
      if (after.ret >= 0) {
        checkReturnNames(at = retFirst, inAttr = F, ret = after.ret, isClosure = F, from = 0)
      }
    }
    k = expect(k, end, ISZ("{", ";"), "function")
    val hasBody = k < end && isP(k, "{")
    if (!hasBody) {
      for (i <- 0 until clauses.len) {
        val c = clauses.data(i)
        if (c.inAttr && c.owner == h.keyword && isId(c.keyword, "with")) {
          error(c.keyword, "A function without a body cannot have 'with' in verus_spec")
        }
      }
    }
    val itemEnd = pastBlockOrSemi(k, end)
    if (full && hasBody) {
      val ix = scopes.len
      val inGhost0 = inGhost
      inGhost = F
      for (q <- h.quals) {
        inGhost = inGhost || isId(q._1, "proof") || isId(q._1, "axiom") || isId(q._1, "spec")
      }
      val (body, _): (SyntaxNode[RustNodeKind.Type], Z) = if (invariantBody) invariantDecls(k, itemEnd) else block(k, itemEnd)
      inGhost = inGhost0
      bodyNode = Some(body)
      if (bodySees.nonEmpty && ix < scopes.len) {
        val sc = scopes.data(ix)
        scopes.data(ix) = sc(sees = bodySees)
      }
    }
    popScope(itemEnd)
    return h(paramsOpen = paramsOpen, paramsClose = paramsClose, params = params, generics = generics, retOpt = retOpt, bodyOpen = if (hasBody) k else -1, end = itemEnd)
  }

  def adtHead(h0: ItemHead, end: Z): ItemHead = {
    val w = tok(h0.keyword).text
    val kd: RustItemKind.Type = if (w == "enum") RustItemKind.Enum else if (w == "union") RustItemKind.Union else RustItemKind.Struct
    val (h1, e) = nameAfter(h0(kind = kd), end)
    if (h1.name < 0) {
      return h1
    }
    var k = genericsEnd(e, end)
    val h = h1(generics = (e, k))
    k = whereEnd(k, end)
    val isStruct = kd == RustItemKind.Struct
    k = expect(k, end, if (isStruct) ISZ("{", "(", ";") else ISZ("{"), "type definition")
    if (isStruct && k < end && isP(k, "(")) {
      val semi = expect(whereEnd(skipTree(k, end), end), end, ISZ(";"), "tuple struct")
      return h(bodyOpen = k, end = pastSemi(semi, end))
    }
    if (k < end && isP(k, "{")) {
      // an unclosed member list ends before the next item
      return h(bodyOpen = k, end = memberListEnd(k, end))
    }
    return h(end = pastSemi(k, end))
  }

  def traitHead(h0: ItemHead, end: Z): ItemHead = {
    val (h1, e) = nameAfter(h0(kind = RustItemKind.Trait), end)
    if (h1.name < 0) {
      return h1
    }
    var k = genericsEnd(e, end)
    val h = h1(generics = (e, k))
    // supertraits, or a trait alias's bounds
    val isAlias = k < end && isP(k, "=")
    if (k < end && (isP(k, ":") || isAlias)) {
      k = boundsEnd(k + 1, end, T)
    }
    k = expect(whereEnd(k, end), end, if (isAlias) ISZ(";") else ISZ("{", ";"), "trait")
    return h(bodyOpen = if (k < end && isP(k, "{")) k else -1, end = pastBlockOrSemi(k, end))
  }

  def implHead(h: ItemHead, end: Z): ItemHead = {
    var k = h.keyword + 1
    var generics = (k, k)
    // generics, unless the `<` starts a qualified self type `<T as Tr>::A` (as syn decides)
    if (isP(k, "<") && (isP(k + 1, ">") || isP(k + 1, "#") || tok(k + 1).kind == RustTokenKind.Lifetime || isId(k + 1, "const") ||
      (tok(k + 1).isIdentLike && (isP(k + 2, ">") || isP(k + 2, ",") || isP(k + 2, ":") || isP(k + 2, "="))) || stream.angleIdx(k) < 0)) {
      k = genericsEnd(k, end)
      generics = (h.keyword + 1, k)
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
      error(k, s"Expected a type after 'impl', found '${shown(k)}'")
    }
    if (k < end && isId(k, "for")) {
      implTrait = first
      if (!(tok(first._1).isIdentLike || isP(first._1, "::") || isP(first._1, "<") || isP(first._1, "?"))) {
        error(first._1, s"Expected a trait after 'impl', found the type '${shown(first._1)}'")
      }
      first = (k + 1, if (stream.beginsItem(k + 1, verus)) k + 1 else typeEnd(k + 1, end, T))
      k = first._2
      if (first._2 <= first._1) {
        error(k, s"Expected a type after 'for', found '${shown(k)}'")
      }
    }
    k = expect(whereEnd(k, end), end, ISZ("{"), "impl")
    return h(kind = RustItemKind.Impl, generics = generics, implTrait = implTrait, implSelf = first, bodyOpen = if (k < end && isP(k, "{")) k else -1,
      end = pastBlockOrSemi(k, end))
  }

  /** `const`/`static` items: `name: T = e;`, `name: T;`, or Verus `name: T ensures … { … }` */
  def constHead(h0: ItemHead, end: Z): ItemHead = {
    val isStatic = isId(h0.keyword, "static")
    val kw: Z = if (isStatic && isId(h0.keyword + 1, "mut")) h0.keyword + 1 else h0.keyword
    val (h1, e) = nameAfter(h0(kind = if (isStatic) RustItemKind.Static else RustItemKind.Const, keyword = kw), end)
    if (h1.name < 0) {
      return h1(keyword = h0.keyword)
    }
    var k = genericsEnd(e, end)
    var ty = (k, k)
    if (k < end && isP(k, ":")) {
      val (_, afterTy) = typ(k + 1, end, T)
      ty = (k + 1, afterTy)
      k = afterTy
    } else {
      error(k, s"Expected ':' and a type after constant name '${tok(h1.name).text}', found '${shown(k)}'")
    }
    val h = h1(keyword = h0.keyword, generics = (e, if (ty._1 > e) ty._1 - 1 else k), typ = ty)
    val nc = clauses.len
    if (verus) {
      k = contract(k0 = k, limit = end, context = ClauseContext.Constant, inAttr = F, owner = h.keyword, view0 = contractView)._1
    }
    if (clauses.len > nc) {
      if (k < end && isP(k, "=")) {
        // the initializer must be a block; what is there is parsed all the same
        error(k, "A constant with a contract is initialized by a block, not '='")
        val (init, afterInit) = expr(k + 1, end, 0, F)
        bodyNode = Some(init)
        return h(init = (k + 1, afterInit), end = pastSemi(expect(afterInit, end, ISZ(";"), "constant"), end))
      }
      k = expect(k, end, ISZ("{"), "constant with a contract")
      if (k < end && isP(k, "{")) {
        val (body, afterBody) = block(k, end)
        bodyNode = Some(body)
        // (no `;` after it)
        return h(bodyOpen = k, init = (k, afterBody), end = afterBody)
      }
      return h(end = pastSemi(k, end))
    }
    var init: (Z, Z) = (k, k)
    if (k < end && isP(k, "=")) {
      val (initExpr, afterInit) = expr(k + 1, end, 0, F)
      bodyNode = Some(initExpr)
      init = (k + 1, afterInit)
      k = afterInit
    }
    return h(init = init, end = pastSemi(expect(k, end, ISZ(";"), "constant"), end))
  }

  def typeAliasHead(h0: ItemHead, end: Z): ItemHead = {
    val (h1, e) = nameAfter(h0(kind = RustItemKind.TypeAlias), end)
    if (h1.name < 0) {
      return h1
    }
    var k = genericsEnd(e, end)
    var h = h1(generics = (e, k))
    if (k < end && isP(k, ":")) {
      k = boundsEnd(k + 1, end, T)
    }
    k = whereEnd(k, end)
    if (k < end && isP(k, "=")) {
      val (_, afterTy) = typ(k + 1, end, T)
      h = h(typ = (k + 1, afterTy))
      k = whereEnd(afterTy, end)
    }
    return h(end = pastSemi(expect(k, end, ISZ(";"), "type alias"), end))
  }

  /** The closer of the list of members or paths at `open`; or the next item, which is never in one: its closer is
    * missing then, and what matches the opener belongs to something around it. */
  @pure def memberClose(open: Z, end: Z): Z = {
    val close = closeOf(open, end)
    if (isP(open, "(")) {
      return close
    }
    var k = open + 1
    while (k < close && !stream.beginsItem(k, verus)) {
      k = skipTree(k, close)
    }
    return if (k < close) k else close
  }

  /** an item that ends the list at `open`, whose end is `close`, is diagnosed */
  def itemInList(open: Z, close: Z, end: Z): Unit = {
    if (close < closeOf(open, end)) {
      error(close, s"Expected '}' before the next item, found '${shown(close)}'")
    }
  }

  /** index past the list at `open`: past its closer, or at the next item (`memberClose`) */
  @pure def memberListEnd(open: Z, end: Z): Z = {
    val close = memberClose(open, end)
    return if (close == stream.matchIdx(open)) close + 1 else close
  }

  /** Split the parameters or named fields between `open` and `close` at their commas, and where one
    * is missing before another member (which is diagnosed), so it does not hide that member. The
    * range between two adjacent commas is kept, empty, for the caller to diagnose. */
  def members(open: Z, close: Z): ISZ[(Z, Z)] = {
    val r = Buffer.create[(Z, Z)]()
    for (m <- stream.splitTop(open + 1, close, ",")) {
      var s = m._1
      if (m._2 <= m._1) {
        r.append(m)
      }
      while (s < m._2) {
        val (e, next) = memberEnd(s, m._2)
        r.append((s, e))
        if (next < m._2) {
          error(e, s"Expected ',', found '${shown(e)}'")
          regions.append(Region(RegionKind.Recovered, if (next > e) spanOf(e, next) else spanOf(e - 1, e), "missing comma"))
        }
        s = next
      }
    }
    return r.toIS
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
      val m = mark
      e = typeEnd(colon + 1, b, T)
      reset(m)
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
    while (j < b && (isP(j, "&") || ((isPrefixWord(j) || (verus && (isId(j, "tracked") || isId(j, "ghost")))) && !isP(j + 1, ":")))) {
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

  /** The fields of a struct, a union, or a variant, whose list opens with the `{` or `(` at `open`. Damage there
    * is diagnosed like damage in a signature (§4). */
  def fieldHeads(open: Z, end: Z): ISZ[FieldHead] = {
    val close = memberClose(open, end)
    itemInList(open, close, end)
    val named = isP(open, "{")
    val r = Buffer.create[FieldHead]()
    for (m <- (if (named) members(open, close) else stream.splitTop(open + 1, close, ","))) {
      if (m._2 <= m._1) {
        error(m._1, s"Expected a member declaration, found '${shown(m._1)}'")
      } else {
        val visStart = stream.attrsEnd(m._1, m._2)
        checkAttrs(m._1, visStart)
        noSpecs(m._1, visStart, "a field")
        var k = stream.visEnd(visStart, m._2)
        val vis = (visStart, k)
        checkVis(visStart, k)
        var mode: Z = -1
        // (in Verus these words are no names; a type can be a path that starts with one)
        if (verus && (isId(k, "ghost") || isId(k, "tracked") || isId(k, "exec")) && !isP(k + 1, "::")) {
          mode = k
          k = k + 1
        }
        var name: Z = -1
        if (named) {
          if (stream.nameable(k) && isP(k + 1, ":")) {
            name = k
            k = k + 2
          } else {
            error(k, s"Expected a field name and ':', found '${shown(k)}'")
            k = k + 1
          }
        }
        val (_, e) = typ(k, m._2, T)
        memberRest(e, m._2)
        if (!named || name >= 0) {
          r.append(FieldHead(all = m, vis = vis, mode = mode, name = name, typ = (k, e)))
        }
      }
    }
    return r.toIS
  }

  /** what is left of a member at `k` is diagnosed */
  def memberRest(k: Z, end: Z): Unit = {
    if (k < end) {
      error(k, s"Unexpected '${shown(k)}' in a member declaration")
      regions.append(Region(RegionKind.Recovered, spanOf(k, end), "member declaration"))
    }
  }

  /** the variants of the enum whose list opens at `open` */
  def variantHeads(open: Z, end: Z): ISZ[VariantHead] = {
    val close = memberClose(open, end)
    itemInList(open, close, end)
    val r = Buffer.create[VariantHead]()
    for (m <- stream.splitTop(open + 1, close, ",")) {
      if (m._2 <= m._1) {
        error(m._1, s"Expected a member declaration, found '${shown(m._1)}'")
      } else {
        val visStart = stream.attrsEnd(m._1, m._2)
        checkAttrs(m._1, visStart)
        noSpecs(m._1, visStart, "a variant")
        val name = stream.visEnd(visStart, m._2)
        var k = name
        if (stream.nameable(k)) {
          k = k + 1
        } else {
          error(k, s"Expected a variant name, found '${shown(k)}'")
        }
        var group: Z = -1
        var fields = ISZ[FieldHead]()
        if (k < m._2 && (isP(k, "(") || isP(k, "{"))) {
          group = k
          fields = fieldHeads(k, m._2)
          k = skipTree(k, m._2)
        }
        var value = (k, k)
        if (k < m._2 && isP(k, "=")) {
          value = (k + 1, constExprEnd(k + 1, m._2))
          k = value._2
        }
        memberRest(k, m._2)
        if (stream.nameable(name)) {
          r.append(VariantHead(all = m, name = name, open = group, fields = fields, value = value))
        }
      }
    }
    return r.toIS
  }

  /** Verus `assume_specification<G>[ path ](params) -> T where … requires … ensures …;` */
  def assumeSpecHead(h: ItemHead, end: Z, full: B): ItemHead = {
    var k = genericsEnd(h.keyword + 1, end)
    val generics = (h.keyword + 1, k)
    k = expect(k, end, ISZ("["), "assume_specification")
    var paramsOpen: Z = -1
    var paramsClose: Z = -1
    var retOpt: Option[ReturnHead] = None()
    var target = ISZ[(Z, Z)]()
    var params = ISZ[(Z, Z)]()
    if (k < end && isP(k, "[")) {
      val close = closeOf(k, end)
      val e = requiredPathEnd(k + 1, close)
      if (e > k + 1) {
        target = ISZ((k + 1, e))
        if (e < close) {
          error(e, s"Expected ']' after the path of assume_specification, found '${shown(e)}'")
          regions.append(Region(RegionKind.Recovered, spanOf(e, close), "path of assume_specification"))
        }
      }
      k = skipTree(k, end)
      if (k < end && isP(k, "(")) {
        paramsOpen = k
        paramsClose = closeOf(k, end)
        k = skipTree(k, end)
      }
      params = openSignature(h = h, paramsOpen = paramsOpen, paramsClose = paramsClose, first = if (paramsOpen >= 0) paramsOpen else h.keyword, full = full)
      for (r <- params) {
        val a = stream.attrsEnd(r._1, r._2)
        val p: Z = if (isId(a, "tracked")) a + 1 else a
        val x: Z = if (isId(p, "mut")) p + 1 else p
        if ((isP(x + 1, ":") && (isId(x, "_") || (!stream.nameable(x) && !isId(x, "self")))) || isP(x, "(") || isP(x + 1, "(") || (tok(x).kind == RustTokenKind.Punct && ops.StringOps(tok(x).text).startsWith("&"))) {
          error(x, "A parameter of assume_specification is a name, not a pattern")
        }
      }
      var view = contractView
      if (k < end && isP(k, "->")) {
        val r = returnPart(k + 1, end, T)
        retOpt = Some(r.head(k + 1))
        view = returnView(view, r)
        k = r.end
      }
      val retFirst: Z = retOpt match {
        case Some(x) => x.all._1
        case _ => k
      }
      k = whereEnd(k, end)
      k = contract(k0 = k, limit = end, context = ClauseContext.AssumeSpecification, inAttr = F, owner = h.keyword, view0 = view)._1
      if (view.ret >= 0) {
        checkReturnNames(at = retFirst, inAttr = F, ret = view.ret, isClosure = F, from = 0)
      }
      k = expect(k, end, ISZ(";"), "assume_specification")
      popScope(pastSemi(k, end))
    }
    return h(kind = RustItemKind.AssumeSpecification, paramsOpen = paramsOpen, paramsClose = paramsClose, params = params, generics = generics, retOpt = retOpt, parts = target, end = pastSemi(k, end))
  }

  /** a statement starting with an expression that ends at its block (Rust's earlier boundary rule,
    * syn `parse_with_earlier_boundary_rule`): `if`, `match`, loops, blocks, `unsafe`/`const` blocks,
    * labeled ones, and Verus `proof` blocks and assertions, which may end with a proof */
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
    return (verus && w == "assert" && (isP(i + 1, "(") || isId(i + 1, "forall"))) || w == "if" || w == "match" || w == "while" || w == "loop" || (w == "for" && closureBar(i, toksEnd) < 0) ||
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
      itemRanges.append((i0, e, depth, verus, inSpec))
      return (node(RustNodeKind.ItemStmt, i0, e, ISZ()), e)
    }
    // outer attributes on statements
    val i = stream.attrsEnd(i0, end)
    checkAttrs(i0, i)
    noVerify(i0, i)
    val specs = RustStream.attrMacros(stream, i0, i, "verus_spec")
    if (i >= end || isP(i, ";")) {
      noSpecs(i0, i, "an empty statement")
    }
    if (i >= end) {
      return (node(RustNodeKind.EmptyStmt, i0, end, ISZ()), end)
    }
    if (isP(i, ";")) {
      return (node(RustNodeKind.EmptyStmt, i0, i + 1, ISZ()), i + 1)
    }
    if (isId(i, "let") || (verus && (isId(i, "ghost") || isId(i, "tracked")) && isId(i + 1, "let"))) {
      if (!isId(i, "let")) {
        error(i, s"'${shown(i)}' comes after 'let'")
      }
      return letStmt(i0, if (isId(i, "let")) i else i + 1, end, specs)
    }
    if (verus && !isP(i + 1, "(") && ((isId(i, "assert") && !isId(i + 1, "forall") && !isP(i + 1, "!")) || isId(i, "assume") || isId(i, "reveal") || isId(i, "reveal_with_fuel") || isId(i, "hide"))) {
      // (at the start of a statement these words are no names)
      error(i + 1, s"Expected '(' after '${shown(i)}', found '${shown(i + 1)}'")
    }
    // `m! { … }` is a whole statement, unless `.` or `?` continues it
    val bang = stream.macroBang(i)
    val braceMacro = bang >= 0 && isP(bang + 1, "{")
    // (one with parentheses or brackets and no `;` after it is an expression: the block's value)
    stmtMacro = if (bang >= 0 && (isP(bang + 1, "{") || isP(skipTree(bang + 1, end), ";"))) i else -1
    ownerSpecs = specs
    val (e, next): (SyntaxNode[RustNodeKind.Type], Z) = if (startsBullets(i)) bullets(i, end) else boundaryExpr(i, end, braceMacro)
    ownerSpecs = ISZ()
    if (specs.nonEmpty && e.kind != RustNodeKind.Error && next < end && isP(next, ";") && (bang >= 0 || !(stream.namesHere(i, F) || isP(i, "::") || isPathWord(i)))) {
      // rustc gives the `;` to the macro too, unless the statement starts with a path
      error(specs(0).name, "Verus cannot read this attribute with the ';' after the statement: write '{ … };'")
    }
    if (e.kind == RustNodeKind.Error) {
      val r = recoverStmt(next, end)
      return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
    }
    if (next < end && isP(next, ";")) {
      return (node(RustNodeKind.ExprStmt, i0, next + 1, ISZ(e)), next + 1)
    }
    if (next >= end || isP(next, "}") || (if (braceMacro) e.kind == RustNodeKind.MacroCall else startsBlockLike(i) && endsStatement(e))) {
      return (node(RustNodeKind.ExprStmt, i0, next, ISZ(e)), next)
    }
    error(next, s"Expected ';' or '}' after expression, found '${shown(next)}'")
    val r = recoverStmt(next, end)
    return (node(RustNodeKind.ExprStmt, i0, r, ISZ(e)), r)
  }

  /** An expression under Rust's earlier boundary rule (a statement, or a match-arm body): one that
    * starts with a block-like expression (or, as a statement, a macro with braces) ends after it unless `.`, `?`, or (Verus) `->` continues
    * it, so `true => {} (false) => {}` is two arms, not a call. */
  def boundaryExpr(i0: Z, end: Z, braceMacro: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val i = stream.attrsEnd(i0, end)
    val specs = takeSpecs() ++ RustStream.attrMacros(stream, i0, i, "verus_spec")
    if (!braceMacro && !startsBlockLike(i)) {
      ownerSpecs = specs
      val r = expr(i, end, 0, F)
      ownerSpecs = ISZ()
      return r
    }
    if (!enter(i, end)) {
      return tooDeep(i, end)
    }
    val isOwner = specs.nonEmpty && startsClauseOwner(i, end)
    val withs: ISZ[WithHead] = if (isOwner) ISZ() else withSpecs(specs, i)
    ownerSpecs = if (isOwner) specs else ISZ()
    val (e0, next0) = primary(i, end, F)
    ownerSpecs = ISZ()
    if (!(isP(next0, ".") || isP(next0, "?"))) {
      checkSpecs(specs, withs, i, end, e0)
    }
    var e = e0
    var next = next0
    if ((isP(next, ".") || isP(next, "?") || (verus && isP(next, "->"))) && e.kind != RustNodeKind.Error) {
      val (pe, afterP) = postfix(e, next, end, F)
      checkSpecs(specs, withs, i, end, pe)
      val (full, afterFull) = exprFrom(pe, afterP, end, 0, F)
      e = full
      next = afterFull
    }
    leave()
    return (e, next)
  }

  /** `e`, which starts a statement or arm, also ends it without a separator */
  @pure def endsStatement(e: SyntaxNode[RustNodeKind.Type]): B = {
    if (e.kind == RustNodeKind.Assert || e.kind == RustNodeKind.AssertForall) {
      return e.children.nonEmpty && e.children(e.children.size - 1).kind == RustNodeKind.Block
    }
    return isBlockLike(e.kind)
  }

  /** Kinds that end a statement or arm without a separator when they start it (`startsBlockLike`). */
  @pure def isBlockLike(k: RustNodeKind.Type): B = {
    return k == RustNodeKind.Block || k == RustNodeKind.If || k == RustNodeKind.Match || k == RustNodeKind.While ||
      k == RustNodeKind.Loop || k == RustNodeKind.For || k == RustNodeKind.BlockExpr
  }

  /** a keyword of a later edition than Rust 2015 (`async`, `await`, `dyn`, `try`, `gen`), a name in an older one; the edition
    * is not known here */
  @pure def isEditionWord(i: Z): B = {
    return isId(i, "async") || isId(i, "await") || isId(i, "dyn") || isId(i, "try") || isId(i, "gen")
  }

  /** a word other than a name that a path starts with */
  @pure def isPathWord(i: Z): B = {
    return isId(i, "self") || isId(i, "Self") || isId(i, "super") || isId(i, "crate")
  }

  /** the `let` statement at `i0` whose `let` is at `letIdx`, with its `verus_spec` attributes */
  def letStmt(i0: Z, letIdx: Z, end: Z, specs: ISZ[AttrMacro]): (SyntaxNode[RustNodeKind.Type], Z) = {
    var kids = ISZ[SyntaxNode[RustNodeKind.Type]]()
    val withs = withSpecs(specs, letIdx)
    for (w <- withs) {
      bindWithOutputs(w, letIdx)
    }
    if (specs.size > 1 && !specs(0).isGated && !specs(1).isGated) {
      error(specs(1).name, "A 'let' has one verus_spec attribute")
    }
    // Verus `let ghost p` / `let tracked p` with any pattern; there the word is never a name
    val patStart: Z = if (verus && (isId(letIdx + 1, "ghost") || isId(letIdx + 1, "tracked")) && !isP(letIdx + 2, "::")) letIdx + 2 else letIdx + 1
    val (pat, afterPat) = pattern(patStart, end, T)
    if (isP(patStart, "|") || pat.kind == RustNodeKind.PatOr) {
      error(patStart, "Alternatives in a 'let' statement need parentheses")
    }
    kids = kids :+ pat
    var i = afterPat
    if (isP(i, ":")) {
      val (ty, afterTy) = typ(i + 1, end, T)
      kids = kids :+ ty
      i = afterTy
    }
    val initialized = isP(i, "=")
    if (initialized) {
      // (the value of `let ghost` and `let tracked` is ghost code)
      val inGhost0 = inGhost
      inGhost = inGhost || patStart == letIdx + 2
      val (init, afterInit) = expr(i + 1, end, 0, F)
      inGhost = inGhost0
      for (w <- withs) {
        checkWith(w, init)
      }
      kids = kids :+ init
      i = afterInit
      if (isId(i, "else") && isP(i + 1, "{")) {
        val (els, afterElse) = block(i + 1, end)
        kids = kids :+ els
        i = afterElse
      }
    }
    if (!initialized && specs.nonEmpty) {
      error(specs(0).name, "A 'let' with verus_spec needs a value")
    }
    // the pattern's bindings are visible after the initializer
    val mode: String =
      if (patStart > letIdx + 1) tok(letIdx + 1).text
      else if (letIdx > i0 && (isId(letIdx - 1, "ghost") || isId(letIdx - 1, "tracked"))) tok(letIdx - 1).text
      else ""
    bindUnwrapped(pat, BindingKind.Let, mode, verus && initialized)
    if (isP(i, ";")) {
      return (node(RustNodeKind.LetStmt, i0, i + 1, kids), i + 1)
    }
    error(i, s"Expected ';' after let statement, found '${shown(i)}'")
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
      case "=~~=" => return (15, 16)
      case "!~~=" => return (15, 16)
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
      } else if (verus && startsVerusOperator(k)) {
        // `x is V`, `x !is V`, `x has y`, `x !has y`, `x matches P`
        val w: Z = if (negatedWord(k)) k + 1 else k
        if (castPower < minBp) {
          done = T
        } else if (isId(w, "matches")) {
          val (m, afterM) = matchesTail(lhs = lhs, k = w, end = end, noStruct = noStruct, inBullet = F)
          lhs = m
          k = afterM
        } else if (isId(w, "is") || isId(w, "isnt")) {
          val v = w + 1
          if (v < end && stream.namesHere(v, verus)) {
            lhs = node(RustNodeKind.Is, lhs.firstToken, v + 1, ISZ(lhs, node(RustNodeKind.PathExpr, v, v + 1, ISZ())))
            k = v + 1
            if (k < end && (isP(k, "::") || isP(k, "("))) {
              error(k, s"'${tok(w).text}' takes one unqualified variant name, found '${shown(k)}'")
              val from = k
              while (k < end && (isP(k, "::") || stream.nameable(k))) {
                k = k + 1
              }
              k = if (k < end && isP(k, "(")) skipTree(k, end) else k
              regions.append(Region(RegionKind.Recovered, spanOf(from, k), "variant name"))
            }
          } else {
            error(v, s"Expected a variant name after '${tok(w).text}', found '${shown(v)}'")
            lhs = node(RustNodeKind.Is, lhs.firstToken, v, ISZ(lhs))
            k = v
            done = T
          }
        } else {
          val (rhs, afterRhs) = expr(w + 1, end, unaryPower, noStruct)
          lhs = node(RustNodeKind.Has, lhs.firstToken, afterRhs, ISZ(lhs, rhs))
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
            if (o == "..=") {
              error(k, "'..=' needs an end")
            }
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

  /** one of Verus's operators that are words is at `k` */
  @pure def startsVerusOperator(k: Z): B = {
    val t = tok(k)
    if (t.kind == RustTokenKind.Punct) {
      return t.text == "!" && negatedWord(k)
    }
    return t.kind == RustTokenKind.Ident && (t.text == "is" || t.text == "has" || t.text == "isnt" || t.text == "hasnt" || t.text == "matches")
  }

  /** `lhs matches P`, whose `matches` is at `k`. `==>` and `&&` after the pattern take everything that
    * binds at least as tightly, and in a bullet a following `&&&` takes the rest of the list (syn
    * `parse_matches`); only that sees the names of the pattern. */
  def matchesTail(lhs: SyntaxNode[RustNodeKind.Type], k: Z, end: Z, noStruct: B, inBullet: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    pushScope(ScopeKind.Matches, k + 1, k + 2)
    val (pat, afterPat) = pattern(k + 1, end, F)
    bindNode(pat, BindingKind.Matches, "")
    var kids = ISZ(lhs, pat)
    var m = afterPat
    val (o, n): (String, Z) = if (m < end) op(m) else ("", 0)
    if (o == "==>" || o == "&&") {
      val (rhs, afterRhs) = expr(m + n, end, binPower(o)._1, noStruct)
      kids = kids :+ rhs
      m = afterRhs
    } else if (o == "&&&" && inBullet) {
      val (rhs, afterRhs) = bullets(m, end)
      kids = kids :+ rhs
      m = afterRhs
    } else if (o == "&&&") {
      error(m, "In a list of '&&&', a 'matches' expression needs its own '&&&' in front")
    }
    popScope(m)
    return (node(RustNodeKind.Matches, lhs.firstToken, m, kids), m)
  }

  /** a bullet list `&&& a &&& b` or `||| a ||| b` starts at `i` */
  @pure def startsBullets(i: Z): B = {
    // (asked for every operand, so the first token decides nearly always)
    if (!verus || !(isP(i, "&&") || isP(i, "||"))) {
      return F
    }
    val o = op(i)._1
    return o == "&&&" || o == "|||"
  }

  /** The bullet list at `i`. Each element is a whole expression that ends before the next bullet, also
    * when it is a quantifier (a bullet is never an infix operator, syn `BigAnd`/`BigOr`). */
  def bullets(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    if (!enter(i, end)) {
      return tooDeep(i, end)
    }
    val (o, n) = op(i)
    val es = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = i
    while (k < end && op(k)._1 == o) {
      val (lhs, afterLhs) = prefix(k + n, end, F)
      val (e, after): (SyntaxNode[RustNodeKind.Type], Z) =
        if (o == "&&&" && afterLhs < end && isId(afterLhs, "matches") && lhs.kind != RustNodeKind.Error) matchesTail(lhs = lhs, k = afterLhs, end = end, noStruct = F, inBullet = T)
        else exprFrom(lhs, afterLhs, end, 0, F)
      es.append(e)
      k = if (after > k) after else k + n
    }
    leave()
    return (node(RustNodeKind.BulletList, i, k, es.toIS), k)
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

  /** Prefix and primary expressions followed by postfix operators, with their attributes; `#[trigger]` is
    * a node around what it marks, and a `verus_spec`, also one in `ownerSpecs`, applies to all of it. */
  def prefix(i0: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val specBuf = Buffer.create[AttrMacro]()
    for (s <- takeSpecs()) {
      specBuf.append(s)
    }
    if (stream.beginsItem(i0, verus)) {
      // the operand is missing: the next item keeps its attributes
      return noExpr(i0)
    }
    var i = i0
    var marked = F
    var n0 = stream.attrEnd(i, end)
    while (n0 > i) {
      // (an entry or a block takes its inner attributes before its first expression or statement)
      if (isP(i + 1, "!")) {
        error(i, "An inner attribute '#![…]' is only at the start of a clause entry or a block")
      }
      if (verus && isP(i + 1, "[") && isId(i + 2, "trigger")) {
        marked = T
        if (i + 4 < n0) {
          error(i + 3, "#[trigger] takes no arguments")
        }
      } else {
        checkAttr(i, n0)
        noVerify(i, n0)
        val own = RustStream.attrMacros(stream, i, n0, "verus_spec")
        for (s <- own) {
          specBuf.append(s)
        }
        if (verus && own.isEmpty) {
          // `#![verifier::proof_note(…)]`, …
          unparsed(i, n0, "expression attribute")
        }
      }
      i = n0
      n0 = stream.attrEnd(i, end)
    }
    if (i >= end) {
      error(i, "Expected an expression")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    val specs = specBuf.toIS
    val isOwner = specs.nonEmpty && startsClauseOwner(i, end)
    val withs: ISZ[WithHead] = if (specs.isEmpty || isOwner) ISZ() else withSpecs(specs, i)
    ownerSpecs = if (isOwner) specs else ISZ()
    val (e, after) = prefixOf(i, end, noStruct)
    ownerSpecs = ISZ()
    if (specs.nonEmpty) {
      checkSpecs(specs, withs, i, end, e)
    }
    return if (marked && e.kind != RustNodeKind.Error) (node(RustNodeKind.Trigger, i0, after, ISZ(e)), after) else (e, after)
  }

  /** `prefix` after the attributes */
  def prefixOf(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val (o, n) = op(i)
    if (startsBullets(i)) {
      error(i, s"A leading '$o' must be inside a block")
      return bullets(i, end)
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
      if (o == "..=") {
        error(i, "'..=' needs an end")
      }
      return (node(RustNodeKind.Range, i, i + 1, ISZ()), i + 1)
    }
    val (p0, after0) = primary(i, end, noStruct)
    return postfix(p0, after0, end, noStruct)
  }

  /** the index after the `>` that closes the `<` at `lt` (before `limit`), skipping token trees */
  @pure def angleEnd(lt: Z, limit: Z): Z = {
    var d: Z = 0
    var m = lt
    while (m < limit && (m == lt || d > 0)) {
      if (isP(m, "<")) {
        d = d + 1
      } else if (isP(m, ">")) {
        d = d - 1
      } else if (stream.isOpener(m)) {
        m = skipTree(m, limit) - 1
      }
      m = m + 1
    }
    return m
  }

  /** Whether the path `[first, open)` called at `open` is the wrapper `Ghost` or `Tracked` as Verus's `handle_mode_blocks`
    * takes it: one segment (`path_is_ident`, so also `::Ghost`), perhaps with generic arguments, and one argument. */
  @pure def isModeWrapper(first: Z, open: Z, end: Z): B = {
    val f: Z = if (isP(first, "::")) first + 1 else first
    if (!(isId(f, "Ghost") || isId(f, "Tracked"))) {
      return F
    }
    if (open != f + 1) {
      // `Ghost::<T>`: the generic arguments must end right before the call
      if (!(isP(f + 1, "::") && isP(f + 2, "<"))) {
        return F
      }
      if (angleEnd(f + 2, open) != open) {
        return F
      }
    }
    var n: Z = 0
    for (r <- stream.splitTop(open + 1, closeOf(open, end), ",") if r._2 > r._1) {
      n = n + 1
    }
    return n == 1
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
        // (the argument of `Ghost(…)` and `Tracked(…)` is ghost code)
        val inGhost0 = inGhost
        inGhost = inGhost || (verus && e.kind == RustNodeKind.PathExpr && isModeWrapper(e.firstToken, k, end))
        val (args, after) = exprList(k, end)
        inGhost = inGhost0
        val (more, afterMore): (ISZ[SyntaxNode[RustNodeKind.Type]], Z) = atomicallyPart(after, end)
        e = node(RustNodeKind.Call, e.firstToken, afterMore, (e +: args) ++ more)
        k = afterMore
      } else if (isP(k, "[")) {
        val cl = closeOf(k, end)
        val (ix, afterIx) = expr(k + 1, cl, 0, F)
        if (afterIx < cl) {
          if (ix.kind != RustNodeKind.Error) {
            error(afterIx, s"Expected ']' after index, found '${shown(afterIx)}'")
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
            val (more, afterMore): (ISZ[SyntaxNode[RustNodeKind.Type]], Z) = atomicallyPart(after, end)
            e = node(RustNodeKind.MethodCall, e.firstToken, afterMore, (e +: args) ++ more)
            k = afterMore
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

  /** the `atomically` part at `k` after a call's arguments, when there is one, and the index after it */
  def atomicallyPart(k: Z, end: Z): (ISZ[SyntaxNode[RustNodeKind.Type]], Z) = {
    if (!startsAtomically(k, end)) {
      return (ISZ(), k)
    }
    val (a, after) = atomicallyCall(k, end)
    return (ISZ(a), after)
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

  /** An operand without prefix or postfix operators. (It dispatches only: the JVM never compiles a method
    * of more than 8000 bytes of bytecode, and this one runs for every operand.) */
  def primary(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    if (t.kind == RustTokenKind.Int || t.kind == RustTokenKind.Float) {
      checkSuffix(i)
    }
    if (verus && (t.text == "forall" || t.text == "exists" || t.text == "choose") && t.kind == RustTokenKind.Ident && isP(i + 1, "(")) {
      error(i, s"'${t.text}' takes its variables between '|', not parentheses")
    }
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
      return array(i, end)
    }
    if (isP(i, "{")) {
      return block(i, end)
    }
    if (isP(i, "|") || isP(i, "||")) {
      return closure(start = i, bar = i, end = end, noStruct = noStruct, bk = BindingKind.ClosureParam)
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
        return closure(start = i, bar = bar, end = end, noStruct = noStruct, bk = BindingKind.ClosureParam)
      }
      if ((w == "unsafe" || w == "async" || w == "const" || (verus && w == "proof")) && isP(i + 1, "{")) {
        val inGhost0 = inGhost
        inGhost = inGhost || w == "proof"
        val (b, after) = block(i + 1, end)
        inGhost = inGhost0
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
      if (w == "while" || w == "loop" || w == "for") {
        return loopExpr(i, end)
      }
      if (w == "return" || w == "break" || w == "continue" || w == "yield" || w == "become") {
        return jump(i, end, noStruct)
      }
      if (w == "let") {
        return letCondition(i, end)
      }
      if (verus && ((w == "assert" && isId(i + 1, "forall")) ||
        (i + 1 < end && isP(i + 1, "(") && (w == "assert" || w == "assume" || w == "reveal" || w == "reveal_with_fuel" || w == "hide" || w == "final")))) {
        // (all but `final` are ghost code)
        val inGhost0 = inGhost
        inGhost = inGhost || w != "final"
        val r: (SyntaxNode[RustNodeKind.Type], Z) = if (isId(i + 1, "forall")) assertForall(i, end) else proofCall(i, end)
        inGhost = inGhost0
        return r
      }
      if (verus && (w == "forall" || w == "exists" || w == "choose") && (isP(i + 1, "|") || isP(i + 1, "||"))) {
        val (c, after) = closure(start = i + 1, bar = i + 1, end = end, noStruct = noStruct, bk = BindingKind.Quantifier)
        return (node(RustNodeKind.Quantifier, i, after, ISZ(c)), after)
      }
    }
    if (verus && isId(i, "final") && !isP(i + 1, "(")) {
      error(i + 1, s"Expected '(' after 'final', found '${shown(i + 1)}'")
    }
    if (stream.namesHere(i, verus) || isP(i, "::") || isAngleOpen(i)) {
      return pathExpr(i, end, noStruct)
    }
    return noExpr(i)
  }

  /** `[e; n]` or `[e, …]` at `i` */
  def array(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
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
            error(afterCnt, s"Expected ']' after array length, found '${shown(afterCnt)}'")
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

  /** the `while`, `loop`, or `for` loop at `i`, with its contract in Verus */
  def loopExpr(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val w = tok(i).text
    val specs = takeSpecs()
    val firstClause = clauses.len
    if (w == "while") {
      pushScope(ScopeKind.Loop, i, i + 1)
      val (cond, afterCond) = condition(i + 1, end, BindingKind.WhileLet)
      loopSpecs(specs = specs, owner = i, context = ClauseContext.While, view = contractView, first = firstClause)
      val (body, after) = blockOrError(afterCond, end)
      popScope(after)
      return (node(RustNodeKind.While, i, after, ISZ(cond, body)), after)
    }
    if (w == "loop") {
      loopSpecs(specs = specs, owner = i, context = ClauseContext.Loop, view = contractView, first = firstClause)
      val (body, after) = blockOrError(specsEnd(i = i + 1, end = end, context = ClauseContext.Loop, owner = i, view = contractView), end)
      return (node(RustNodeKind.Loop, i, after, ISZ(body)), after)
    }
    if (w == "for") {
      val outer = currentScope
      pushScope(ScopeKind.Loop, i, i + 1)
      if (verus && isP(i + 1, "|")) {
        error(i + 1, "Expected a pattern after 'for', found '|'")
      }
      val (pat, afterPat) = pattern(i + 1, end, T)
      var k = afterPat
      var kids = ISZ(pat)
      // what the `ensures` see: the iterator's name, but not the pattern
      var ensuresParent = outer
      if (isId(k, "in")) {
        var s = k + 1
        // Verus iterator name `for x in it: e`, or `it =>` in the first attribute
        var iterator: Z = if (specs.nonEmpty) iteratorName(specs(0)) else -1
        if (verus && stream.nameable(s) && isP(s + 1, ":")) {
          iterator = s
          s = s + 2
        }
        if (iterator >= 0) {
          // it is in a scope between the pattern's and the one around the loop
          ensuresParent = nextScope
          pushScopeIn(ScopeKind.LoopIterator, iterator, iterator + 1, outer, ISZ())
          val t = tok(iterator)
          bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = ensuresParent, kind = BindingKind.Iterator, mutable = F, mode = "ghost", maybeConstant = F))
          popScope(iterator + 1)
          val loop = scopes.data(currentScope - scopeBase)
          scopes.data(currentScope - scopeBase) = loop(parent = ensuresParent)
        }
        pushScopeIn(ScopeKind.Iterated, s, s + 1, outer, ISZ())
        val (iter, afterIter) = expr(s, end, 0, T)
        popScope(afterIter)
        kids = kids :+ iter
        k = afterIter
      } else {
        error(k, "Expected 'in' in for loop")
      }
      bindNode(pat, BindingKind.For, "")
      loopSpecs(specs = specs, owner = i, context = ClauseContext.For, view = ContractView.of(currentScope, ensuresParent), first = firstClause)
      k = specsEnd(i = k, end = end, context = ClauseContext.For, owner = i,
        view = ContractView.of(currentScope, ensuresParent))
      val (body, after) = blockOrError(k, end)
      popScope(after)
      return (node(RustNodeKind.For, i, after, kids :+ body), after)
    }
    return noExpr(i)
  }

  /** `return e`, `break 'l e`, `continue 'l`, … at `i` */
  def jump(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val w = tok(i).text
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

  /** a `let` in a condition chain at `i` */
  def letCondition(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    openLets.append(i)
    val (pat, afterPat) = pattern(i + 1, end, T)
    if (isP(afterPat, "=")) {
      val (e, after) = expr(afterPat + 1, end, 14, T)
      return (node(RustNodeKind.Let, i, after, ISZ(pat, e)), after)
    }
    error(afterPat, "Expected '=' in let condition")
    return (node(RustNodeKind.Error, i, afterPat, ISZ(pat)), afterPat)
  }

  /** a path, macro invocation, or struct literal at `i` */
  def pathExpr(i: Z, end: Z, noStruct: B): (SyntaxNode[RustNodeKind.Type], Z) = {
    val afterPath = exprPath(i, end)
    if (afterPath <= i) {
      return noExpr(i)
    }
    // macro invocation
    if (afterPath < end && isP(afterPath, "!") && isOpener(afterPath + 1)) {
      val after = skipTree(afterPath + 1, end)
      val name = tok(afterPath - 1).text
      if (name == "proof" || name == "proof_decl") {
        return proofMacro(i, afterPath + 1, end)
      }
      if (name == "proof_with" && afterPath == i + 1) {
        error(i, "proof_with must be a statement before the one it is for")
      }
      if ((verus || inSpec) && RustStream.isVerusContainer(name) && name != "struct_with_invariants") {
        return containerMacro(i, afterPath + 1, end)
      }
      if (verus && RustStream.isVerusContainer(name)) {
        unparsed(i, after, s"macro $name")
      }
      return (node(RustNodeKind.MacroCall, i, after, ISZ()), after)
    }
    // struct literal
    if (!noStruct && afterPath < end && isP(afterPath, "{")) {
      return structLit(i, afterPath, end)
    }
    return (node(RustNodeKind.PathExpr, i, afterPath, ISZ()), afterPath)
  }

  /** `assert(e)` with its `by` part, `assume(e)`, `reveal(f)`, `reveal_with_fuel(f, n)`, `hide(f)`, or
    * `final(e)` at `i` (syn `Assert`, `Assume`, `RevealHide`, `ExprFinal`) */
  def proofCall(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val w = tok(i).text
    val (args, afterArgs) = exprList(i + 1, end)
    var kids = args
    var k = afterArgs
    val most: Z = if (w == "reveal_with_fuel") 2 else 1
    if (args.isEmpty || args.size > most || (w == "reveal_with_fuel" && args.size == 1 && isP(afterArgs - 2, ","))) {
      error(i + 1, s"'$w' takes ${if (most == 1) "one argument" else "a function and its fuel"}")
    } else if ((w == "reveal" || w == "reveal_with_fuel" || w == "hide") && args(0).kind != RustNodeKind.PathExpr && args(0).kind != RustNodeKind.Error) {
      error(args(0).firstToken, s"'$w' takes the name of a function")
    } else if ((w == "assert" || w == "assume" || w == "final") && isP(afterArgs - 2, ",") && isP(afterArgs - 1, ")")) {
      error(afterArgs - 2, s"'$w' takes one argument, without a comma after it")
    }
    if (w == "assert" && k < end && isId(k, "by")) {
      k = k + 1
      val prover = k < end && isP(k, "(")
      // a computed assertion has neither 'requires' nor a block
      val computes = prover && (isId(k + 1, "compute") || isId(k + 1, "compute_only"))
      if (prover) {
        if (!(tok(k + 1).isIdentLike && isP(k + 2, ")"))) {
          error(k + 1, s"Expected the name of a prover, found '${shown(k + 1)}'")
        } else if (!(computes || isId(k + 1, "bit_vector") || isId(k + 1, "nonlinear_arith"))) {
          error(k + 1, s"An assertion has the prover 'compute', 'compute_only', 'bit_vector', or 'nonlinear_arith', not '${shown(k + 1)}'")
        }
        k = skipTree(k, end)
      }
      if (computes && k < end && (isId(k, "requires") || isP(k, "{"))) {
        error(k, s"An assertion by computation has no ${if (isP(k, "{")) "block" else "'requires'"}")
      }
      if (k < end && isId(k, "requires")) {
        if (!prover) {
          error(k, "An assertion needs a prover to have 'requires'")
        }
        k = specsEnd(i = k, end = end, context = ClauseContext.Assert, owner = i, view = contractView)
      }
      if (k < end && isP(k, "{")) {
        val inGhost0 = inGhost
        inGhost = T
        val (b, afterB) = block(k, end)
        inGhost = inGhost0
        kids = kids :+ b
        k = afterB
      } else if (!prover) {
        error(k, s"Expected a prover or a block after 'by', found '${shown(k)}'")
      }
    }
    val kind: RustNodeKind.Type = w match {
      case "assert" => RustNodeKind.Assert
      case "assume" => RustNodeKind.Assume
      case "final" => RustNodeKind.Final
      case _ => RustNodeKind.Reveal
    }
    return (node(kind, i, k, kids), k)
  }

  /** `assert forall|x: T| #![trigger t] e implies e2 by { … }` at `i`: the variables are visible in all of
    * it (syn `AssertForall`) */
  def assertForall(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val bar = i + 2
    if (!isP(bar, "|") && !isP(bar, "||")) {
      error(bar, s"Expected '|' after 'assert forall', found '${shown(bar)}'")
      return (node(RustNodeKind.Error, i, bar, ISZ()), bar)
    }
    pushScope(ScopeKind.Closure, bar, bar + 1)
    val afterBar = closureParams(start = i, bar = bar, end = end, bk = BindingKind.Quantifier, isTyped = F)
    if (!closesParams(bar, afterBar)) {
      popScope(afterBar)
      return (node(RustNodeKind.Error, i, afterBar, ISZ()), afterBar)
    }
    val (triggers, afterTriggers) = innerTriggers(afterBar, end)
    val (e, afterE) = expr(afterTriggers, end, 0, F)
    var kids = triggers :+ e
    var k = afterE
    if (k < end && isId(k, "implies")) {
      val (e2, afterE2) = expr(k + 1, end, 0, F)
      kids = kids :+ e2
      k = afterE2
    }
    if (k < end && isId(k, "by")) {
      val inGhost0 = inGhost
      inGhost = T
      val (b, afterB) = blockOrError(k + 1, end)
      inGhost = inGhost0
      kids = kids :+ b
      k = afterB
    } else {
      error(k, s"Expected 'by' and a block in 'assert forall', found '${shown(k)}'")
    }
    popScope(k)
    return (node(RustNodeKind.AssertForall, i, k, kids), k)
  }

  /** The inner attributes at `k`, after the variables of a quantifier: `#![trigger t, …]`, `#![auto]`, and
    * `#![all_triggers]` as nodes, and the index after them. */
  def innerTriggers(k0: Z, end: Z): (ISZ[SyntaxNode[RustNodeKind.Type]], Z) = {
    val r = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
    var k = k0
    var n = stream.attrEnd(k, end)
    while (n > k && isP(k + 1, "!")) {
      val name = k + 3
      val close = closeOf(k + 2, end)
      if (isId(name, "trigger")) {
        val es = Buffer.create[SyntaxNode[RustNodeKind.Type]]()
        var m = name + 1
        // (`#![trigger]` is an empty list of terms)
        while (m < close) {
          val (e, after) = expr(m, close, 0, F)
          es.append(e)
          val sep = skipToSep(after, close, F, e.kind == RustNodeKind.Error, "trigger")
          m = if (sep < close) sep + 1 else close
        }
        r.append(node(RustNodeKind.Trigger, k, n, es.toIS))
      } else if ((isId(name, "auto") || isId(name, "all_triggers")) && (name + 1 >= close || (isP(name + 1, "(") && isP(name + 2, ")") && name + 3 >= close))) {
        r.append(node(RustNodeKind.Trigger, k, n, ISZ()))
      } else {
        error(name, s"Expected 'trigger', 'auto', or 'all_triggers', found '${shown(name)}'")
      }
      k = n
      n = stream.attrEnd(k, end)
    }
    return (r.toIS, k)
  }

  /** The `atomically` part at `i` after the arguments of a call (inventory §4.D):
    * `'l: atomically loop |u,| -> (r: T) invariant … { … }`. `u` and the return pattern are visible in the
    * clauses and the block. */
  def atomicallyCall(i: Z, end: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val kw: Z = if (tok(i).kind == RustTokenKind.Lifetime) i + 2 else i
    var k = kw + 1
    val loops = k < end && isId(k, "loop")
    if (loops) {
      k = k + 1
    }
    pushScope(ScopeKind.Atomically, k, k + 1)
    if (k + 1 < end && isP(k, "|") && stream.nameable(k + 1)) {
      val t = tok(k + 1)
      bindings.append(Binding(name = t.text, nameSpan = t.span, patternSpan = t.span, scope = currentScope, kind = BindingKind.UpdateFn,
        mutable = F, mode = "", maybeConstant = F))
      k = k + 2
      if (k < end && isP(k, ",")) {
        k = k + 1
      }
    } else {
      error(k, s"Expected '|' and a name after 'atomically', found '${shown(k)}'")
    }
    if (k < end && isP(k, "|")) {
      k = k + 1
    } else {
      error(k, s"Expected '|' after the update function, found '${shown(k)}'")
    }
    if (k < end && isP(k, "->")) {
      if (isP(k + 1, "(")) {
        val close = closeOf(k + 1, end)
        val (pat, afterPat) = pattern(k + 2, close, F)
        bindNode(pat, BindingKind.AtomicUpdate, "ghost")
        val e: Z = if (afterPat < close && isP(afterPat, ":")) requiredTypeEnd(afterPat + 1, close) else afterPat
        if (e < close && pat.kind != RustNodeKind.Error) {
          error(e, s"Expected ')' after the return pattern, found '${shown(e)}'")
          regions.append(Region(RegionKind.Recovered, spanOf(e, close), "return pattern"))
        }
        k = skipTree(k + 1, end)
      } else {
        k = requiredTypeEnd(k + 1, end)
      }
    }
    if (k < end && stream.isSpecKeyword(k) && !loops) {
      error(k, "Only 'atomically loop' has clauses")
    }
    k = specsEnd(i = k, end = end, context = ClauseContext.Atomically, owner = kw, view = contractView)
    val inGhost0 = inGhost
    inGhost = T
    val (b, after) = blockOrError(k, end)
    inGhost = inGhost0
    popScope(after)
    return (node(RustNodeKind.Atomically, i, after, ISZ(b)), after)
  }

  /** `atomically`, perhaps labelled, continues the call that ends at `k` */
  @pure def startsAtomically(k: Z, end: Z): B = {
    return verus && k < end && (isId(k, "atomically") || (tok(k).kind == RustTokenKind.Lifetime && isP(k + 1, ":") && isId(k + 2, "atomically")))
  }

  /** An error where an expression was expected. A token that ends or starts something else (a
    * separator, `=>`, or a reserved word such as an item keyword) is left for the caller. */
  def noExpr(i: Z): (SyntaxNode[RustNodeKind.Type], Z) = {
    val t = tok(i)
    error(i, s"Expected an expression, found '${shown(i)}'")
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
      error(q, s"Expected '}' after a struct literal, found '${shown(q)}'")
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
      noSpecs(k, m, "a field")
      var quiet = F
      if (isP(m, ",")) {
        error(m, "Expected a field, found ','")
      }
      if (isP(m, "..") && m + 1 >= cl) {
        // destructuring assignment `S { a, .. } = e`
        m = m + 1
      } else if (isP(m, "..")) {
        val (b, afterB) = expr(m + 1, cl, 0, F)
        kids.append(b)
        m = afterB
        quiet = b.kind == RustNodeKind.Error
      } else if ((tok(m).isIdentLike || tok(m).kind == RustTokenKind.Int) && isP(m + 1, ":")) {
        if (tok(m).kind == RustTokenKind.Ident && !stream.nameable(m) && !isEditionWord(m)) {
          error(m, s"'${shown(m)}' is a keyword, not the name of a field")
        }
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
    error(i, s"Expected a block, found '${shown(i)}'")
    return (node(RustNodeKind.Error, i, i, ISZ()), i)
  }

  /** The end of the contract at `i` of the loop, closure, assertion, or call with keyword `owner` (`invariant …`,
    * `ensures …`, …), whose entries are in expression context: a block after a comma is the body (§5.3). What is
    * between the owner's head and a clause, or between two, is diagnosed, and the clauses go on after it. */
  def specsEnd(i: Z, end: Z, context: ClauseContext.Type, owner: Z, view: ContractView): Z = {
    if (!verus) {
      return i
    }
    var k = i
    var last: Z = -1
    // the head of a closure or assertion can end without a contract or block
    var more: B = stream.isSpecKeyword(k) || !(context == ClauseContext.Closure || context == ClauseContext.Assert)
    while (more) {
      var j = k
      while (j < end && !stream.isSpecKeyword(j) && !isP(j, "{") && !isP(j, "}") && !isP(j, ";") && !startsStmt(j)) {
        j = skipTree(j, end)
      }
      more = j < end && stream.isSpecKeyword(j)
      if (more) {
        if (j > k) {
          error(k, s"Unexpected '${shown(k)}' before '${shown(j)}'")
          regions.append(Region(RegionKind.Recovered, spanOf(k, j), "contract"))
        }
        val (afterClauses, _, last2) = clauseHeads(k0 = j, limit = end, context = context, inAttr = F, owner = owner, view0 = view, last0 = last)
        k = afterClauses
        last = last2
      }
    }
    return k
  }

  /** an `if`/`while` condition: a `let` chain or an expression, without struct literals; only a loop
    * has a contract after it */
  def condition(i: Z, end: Z, bk: BindingKind.Type): (SyntaxNode[RustNodeKind.Type], Z) = {
    val n = openLets.len
    val (c, after) = expr(i, end, 0, T)
    // bind the patterns of `let` conditions in this chain
    bindLets(c, bk, n)
    return (c, if (bk == BindingKind.WhileLet) specsEnd(i = after, end = end, context = ClauseContext.While, owner = i - 1, view = contractView) else after)
  }

  /** Bind the patterns of the `let`s in the condition `c`, walked iteratively: a long flat chain is a deep
    * left-nested tree. Those that `&&` joins are conditions; the others of `openLets` from `from` on are in the
    * wrong place. */
  def bindLets(c: SyntaxNode[RustNodeKind.Type], bk: BindingKind.Type, from: Z): Unit = {
    val stack = Buffer.create[(SyntaxNode[RustNodeKind.Type], B)]()
    val chained = Buffer.create[Z]()
    stack.append((c, T))
    while (stack.size > 0) {
      val (n, inChain) = stack.data(stack.size - 1)
      stack.len = stack.size - 1
      if (n.kind == RustNodeKind.Let && n.children.nonEmpty) {
        bindNode(n.children(0), bk, "")
        if (inChain) {
          chained.append(n.firstToken)
        }
      } else if (n.kind == RustNodeKind.Binary && n.children.nonEmpty) {
        val joins = inChain && isP(n.children(0).endToken, "&&")
        var j = n.children.size - 1
        while (j >= 0) {
          stack.append((n.children(j), joins))
          j = j - 1
        }
      }
    }
    // both are in source order
    var j: Z = 0
    for (i <- from until openLets.len) {
      val k = openLets.data(i)
      while (j < chained.size && chained.data(j) < k) {
        j = j + 1
      }
      if (j >= chained.size || chained.data(j) != k) {
        misplacedLet(k)
      }
    }
    openLets.len = from
  }

  def misplacedLet(k: Z): Unit = {
    error(k, "'let' is an expression only as a condition of 'if', 'while', or a match guard, joined by '&&'")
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
      val attrsStart = k
      k = stream.attrsEnd(k, cl)
      noSpecs(attrsStart, k, "a match arm")
      if (k < cl) {
        val armStart = k
        pushScope(ScopeKind.MatchArm, k, k + 1)
        val (pat, afterPat) = pattern(k, cl, T)
        bindNode(pat, BindingKind.MatchArm, "")
        var m = afterPat
        var kids = ISZ(pat)
        if (isId(m, "if")) {
          val n = openLets.len
          val (g, afterG) = expr(m + 1, cl, 0, F)
          bindLets(g, BindingKind.IfLet, n)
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
          } else if (m < cl && !isP(m, ",") && !(endsStatement(body) && startsBlockLike(stream.attrsEnd(armBody, cl)))) {
            m = skipToSep(m, cl, F, F, "match arm")
          }
        } else {
          error(m, s"Expected '=>' in match arm, found '${shown(m)}'")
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
    * Parameters are `pattern [: type]`, separated by `,`, up to the closing `|`, and are bound as `bk`. */
  def closure(start: Z, bar: Z, end: Z, noStruct: B, bk: BindingKind.Type): (SyntaxNode[RustNodeKind.Type], Z) = {
    val specs = takeSpecs()
    // (a return name of the closure is checked against the bindings from here on, its own)
    val closureBindings = bindings.len
    pushScope(ScopeKind.Closure, start, start + 1)
    var k = closureParams(start = start, bar = bar, end = end, bk = bk, isTyped = specs.nonEmpty)
    if (!closesParams(bar, k)) {
      popScope(k)
      return (node(RustNodeKind.Error, start, k, ISZ()), k)
    }
    if (bk == BindingKind.Quantifier) {
      val (triggers, afterTriggers) = innerTriggers(k, end)
      val (b, afterB) = expr(afterTriggers, end, 0, noStruct)
      popScope(afterB)
      return (node(RustNodeKind.Closure, start, afterB, triggers :+ b), afterB)
    }
    // Verus `proof_fn[options]`
    var proof = start
    while (proof < bar && !(verus && isId(proof, "proof_fn"))) {
      proof = proof + 1
    }
    val isProof = proof < bar
    var kids = ISZ[SyntaxNode[RustNodeKind.Type]]()
    var reqEns = F
    if (isProof) {
      kids = ISZ(node(RustNodeKind.ProofFn, proof, bar, ISZ()))
      if (isP(proof + 1, "[")) {
        reqEns = proofOptions(proof + 1, bar)
      }
    }
    // a return type or a contract requires a block body, which ends the closure
    val afterParams = k
    val needsBlock = isP(k, "->") || startsClosureContract(k)
    var view = contractView
    if (isP(k, "->")) {
      val r = returnPart(k + 1, end, F)
      if (r.tracked && !isProof) {
        error(k + 1, "Only a proof_fn closure can return 'tracked'")
      }
      view = returnView(view, r)
      k = r.end
    }
    if (reqEns && k < end && startsClosureContract(k)) {
      error(k, "A proof_fn closure has either the option ReqEns or a contract")
    }
    if (startsClosureContract(k)) {
      k = specsEnd(i = k, end = end, context = ClauseContext.Closure, owner = start, view = view)
    }
    val inSpec0 = inSpec
    if (specs.nonEmpty) {
      var hasType = needsBlock && isP(afterParams, "->")
      var isFirst = T
      for (s <- specs) {
        if (s.open >= 0 && attrContract(s = s, owner = start, context = ClauseContext.Closure, hasReturn = T, isFirst = isFirst, bindingsFrom = closureBindings)) {
          hasType = T
        }
        isFirst = F
      }
      if (!hasType) {
        error(specs(0).name, "A closure with verus_spec needs a return type: '-> T', or 'r: T =>' in the attribute")
      }
      inSpec = T
    }
    val (body, after): (SyntaxNode[RustNodeKind.Type], Z) = if (needsBlock) blockOrError(stream.attrsEnd(k, end), end) else expr(k, end, 0, noStruct)
    inSpec = inSpec0
    popScope(after)
    return (node(RustNodeKind.Closure, start, after, kids :+ body), after)
  }

  /** A closure has `requires` and `ensures` only: after its parameters another clause word is a name. */
  @pure def startsClosureContract(k: Z): B = {
    return verus && stream.isSpecKeyword(k) && (isId(k, "requires") || isId(k, "ensures"))
  }

  /** whether `k`, the result of `closureParams` for the list at `bar`, follows its closing `|` */
  @pure def closesParams(bar: Z, k: Z): B = {
    return isP(bar, "||") || (k > bar + 1 && isP(k - 1, "|"))
  }

  /** Bind the parameters of the list that starts at `bar` (`|` or `||`) as `bk`; the index after the closing
    * `|`. When that is missing, it is diagnosed and the result is where the parameters stop (see
    * `closesParams`). With `isTyped`, for a `verus_spec` attribute, a pattern that is not a name needs a type
    * (`closure_to_fn_sig`). */
  def closureParams(start: Z, bar: Z, end: Z, bk: BindingKind.Type, isTyped: B): Z = {
    var k = bar + 1
    if (!isP(bar, "|")) {
      return k
    }
    // (in ghost code only `proof_fn` closures have `tracked` arguments: the macro rewrites them there, and in exec code, and
    // leaves the word elsewhere, where rustc rejects it, Verus at the pin)
    var proofFn = F
    for (j <- start until bar) {
      proofFn = proofFn || isId(j, "proof_fn")
    }
    // a missing `|` ends the parameters at whatever cannot be one
    while (k < end && !isP(k, "|") && !endsClosureParams(k)) {
      // Verus `tracked` comes before the attributes (syn `closure_arg`); `assert forall` does not take it
      val isTracked = verus && !isId(start, "assert") && isId(k, "tracked") && !isP(k + 1, "::")
      if (isTracked && bk == BindingKind.ClosureParam && !proofFn && inGhost) {
        error(k, "In ghost code only a proof_fn closure has 'tracked' arguments")
      }
      val ps = stream.attrsEnd(if (isTracked) k + 1 else k, end)
      val (pat, afterPat) = pattern(ps, end, F)
      bindNode(pat, bk, if (isTracked) "tracked" else "")
      var m = afterPat
      if (isP(m, ":")) {
        m = requiredTypeEnd(m + 1, end)
      } else if (isTyped && pat.kind != RustNodeKind.PatIdent && pat.kind != RustNodeKind.Error) {
        error(ps, "With verus_spec a closure parameter that is not a name needs a type")
      }
      if (m < end && !isP(m, ",") && !isP(m, "|")) {
        if (pat.kind != RustNodeKind.Error) {
          error(m, s"Expected ',' or '|' in closure parameters, found '${shown(m)}'")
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
    if (k < end && isP(k, "|")) {
      return k + 1
    }
    error(k, s"Expected '|' after closure parameters, found '${shown(k)}'")
    regions.append(Region(RegionKind.Recovered, spanOf(start, k), "closure parameters"))
    return k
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
      error(a, s"Expected a generic argument, found '${shown(k)}'")
      return
    }
    if (tok(k).kind == RustTokenKind.Lifetime) {
      k = elementBoundsEnd(k + 1, b)
    } else if (isId(k, "const") && stream.nameable(k + 1)) {
      if (k + 2 < b && isP(k + 2, ":")) {
        k = requiredTypeEnd(k + 3, b)
      } else {
        k = k + 2
        error(k, s"Expected ':' and a type after a const parameter, found '${shown(k)}'")
      }
    } else {
      val e = constArgEnd(k, b)
      k = if (e > k) e else elementBoundsEnd(requiredTypeEnd(k, b), b)
    }
    if (k < b && isP(k, "=")) {
      val v = constArgEnd(k + 1, b)
      k = if (v > k + 1) v else requiredTypeEnd(k + 1, b)
    }
    if (k < b) {
      if (diagnostics.len == nd) {
        error(k, s"Unexpected '${shown(k)}' in a generic argument list")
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
  def constArgEnd(k: Z, b: Z): Z = {
    if (k < b && isP(k, "{")) {
      val (_, e) = block(k, b)
      return e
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
        val asAt = k
        k = typePath(k + 1, e - 1)
        if (k <= asAt + 1) {
          error(asAt + 1, s"Expected a trait after 'as', found '${shown(asAt + 1)}'")
        }
      }
      if (k < e - 1) {
        error(k, s"Unexpected '${shown(k)}' in a qualified path")
        regions.append(Region(RegionKind.Recovered, spanOf(k, e - 1), "qualified path"))
      } else if (!isP(e, "::")) {
        error(e, s"Expected '::' after a qualified type, found '${shown(e)}'")
      }
      leave()
    }
    return e
  }

  /** the end of a constant expression inside a type or after a discriminant; its scopes, contracts, and items are
    * those of the item around it */
  def constExprEnd(i: Z, end: Z): Z = {
    val (_, e) = expr(i, end, 0, F)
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
        error(i + 1, s"Expected a range end in pattern, found '${shown(i + 1)}'")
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
      val kind = tok(litEnd - 1).kind
      if (kind == RustTokenKind.Int || kind == RustTokenKind.Float) {
        checkSuffix(litEnd - 1)
      }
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
    if (!stream.nameable(nameIdx) && !isPathWord(nameIdx) && !isEditionWord(nameIdx)) {
      error(nameIdx, s"'${shown(nameIdx)}' is a keyword, not a name")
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
      error(i, s"Expected a type, found '${shown(i)}'")
      return (node(RustNodeKind.Error, i, i, ISZ()), i)
    }
    return (node(RustNodeKind.Type, i, k, ISZ()), k)
  }

  /** `typeEnd` of a type that must be there */
  def requiredTypeEnd(i: Z, end: Z): Z = {
    val nd = diagnostics.len
    val k = typeEnd(i, end, T)
    if (k <= i && diagnostics.len == nd) {
      error(i, s"Expected a type, found '${shown(i)}'")
    }
    return k
  }

  /** Check the types in the closed group at `open`: a tuple or parenthesized type, the arguments of
    * `Fn(…)`, or (`named`) the parameters of a function pointer or function value, which may have names
    * and, for `proof_fn` (`modes`), a `tracked` mode; a function pointer may end with `...`
    * (`variadic`). Without `attributed` they have no attributes. */
  def typeList(open: Z, end: Z, named: B, modes: B, variadic: B, attributed: B): Unit = {
    val close = stream.matchIdx(open)
    if (close < 0 || close >= end) {
      return
    }
    for (r <- stream.splitTop(open + 1, close, ",")) {
      val nd = diagnostics.len
      var k = stream.attrsEnd(r._1, r._2)
      if (k > r._1 && !attributed) {
        error(r._1, "Attributes are not allowed here")
      }
      if (named) {
        if (modes && isId(k, "tracked") && k + 1 < r._2 && !isP(k + 1, ":") && !isP(k + 1, "::")) {
          k = k + 1
        }
        if ((stream.nameable(k) || isId(k, "_")) && isP(k + 1, ":")) {
          k = k + 2
        }
      }
      k = if (variadic && isP(k, "...")) k + 1 else requiredTypeEnd(k, r._2)
      if (k < r._2) {
        if (diagnostics.len == nd) {
          error(k, s"Expected ',' after a type, found '${shown(k)}'")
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
        error(k, s"Expected ']' after an array type, found '${shown(k)}'")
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
        typeList(open = k, end = end, named = F, modes = F, variadic = F, attributed = F)
      } else {
        arrayType(k, end)
      }
      k = skipTree(k, end)
    } else if (isP(k, "!") || t.isIdent("_")) {
      k = k + 1
    } else if (isId(k, "impl") || isId(k, "dyn")) {
      val b = boundsEnd(k + 1, end, plus)
      if (b <= k + 1) {
        error(b, s"Expected a bound after '${t.text}', found '${shown(b)}'")
      }
      return b
    } else if (isId(k, "for") && isP(k + 1, "<")) {
      // higher-ranked `for<'a> fn(&'a u8)` / `for<'a> Fn(&'a u8)`
      val b = genericArgs(k + 1, end)
      if (verus && (isId(b, "spec_fn") || isId(b, "FnSpec") || isId(b, "proof_fn"))) {
        error(k, s"A ${tok(b).text} type has no 'for' lifetimes")
      }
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
      typeList(open = f + 1, end = end, named = T, modes = F, variadic = T, attributed = T)
      k = skipTree(f + 1, end)
      if (isP(k, "->")) {
        k = typeReturnEnd(k + 1, end, F)
      }
      return k
    } else if (isP(k, "?") || stream.namesHere(k, verus) || isP(k, "::") || isAngleOpen(k)) {
      val pathStart: Z = if (isP(k, "?")) k + 1 else k
      val e = typePath(pathStart, end)
      if (e <= pathStart || (e == pathStart + 1 && isP(pathStart, "::"))) {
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
      error(k, s"Expected a type, found '${shown(k)}'")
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

  /** The return part of a function or closure, just after its `->` at `i`: an optional Verus `tracked` mode,
    * then a type, or in Verus a named one `(tracked? p: T)` (syn `ReturnType`). A missing type is
    * diagnosed. */
  def returnPart(i: Z, end: Z, allowPlus: B): ReturnPart = {
    val t: Z = if (verus && isId(i, "tracked")) i + 1 else i
    val close: Z = if (verus && t < end && isP(t, "(")) stream.matchIdx(t) else -1
    if (close >= 0 && close < end) {
      // no type has a `:` at the top of its parentheses
      val colon = stream.findPunct(t + 1, close, ":")
      if (colon < close) {
        val nd = diagnostics.len
        val inner = isId(t + 1, "tracked") && t + 2 < colon
        if (isId(t + 1, "tracked") && t + 2 == colon) {
          error(colon, "Expected the name of the return value after 'tracked'")
        }
        val (pat, afterPat) = pattern(if (inner) t + 2 else t + 1, colon, F)
        val patFirst: Z = if (inner) t + 2 else t + 1
        if (afterPat < colon && pat.kind != RustNodeKind.Error) {
          error(afterPat, s"Expected ':' after the name of the return value, found '${shown(afterPat)}'")
        } else if (pat.kind != RustNodeKind.Error && !isP(patFirst, "(") && !(pat.kind == RustNodeKind.PatIdent && colon == patFirst + 1)) {
          // (syn `is_pat_return`)
          error(patFirst, "A named return value is a name or a pattern in parentheses")
        }
        val e = requiredTypeEnd(colon + 1, close)
        if (e < close) {
          if (diagnostics.len == nd) {
            error(e, s"Expected ')' after the named return type, found '${shown(e)}'")
          }
          regions.append(Region(RegionKind.Recovered, spanOf(e, close), "return type"))
        }
        return ReturnPart(end = close + 1, patternOpt = Some(pat), tracked = inner || t > i, typ = (colon + 1, e))
      }
    }
    val k = typeEnd(t, end, allowPlus)
    if (k <= t) {
      error(t, s"Expected a return type, found '${shown(t)}'")
    }
    return ReturnPart(end = k, patternOpt = None(), tracked = t > i, typ = (t, k))
  }

  /** The return type of a function pointer, `Fn(…)`, `spec_fn`, or (`modes`) `proof_fn` type, just after its
    * `->` at `i`: it has no name, and only that of a `proof_fn` can be `tracked`. */
  def typeReturnEnd(i: Z, end: Z, modes: B): Z = {
    val r = returnPart(i, end, F)
    if (r.patternOpt.nonEmpty) {
      error(i, "A return value has no name in a function type")
    }
    if (r.tracked && !modes) {
      error(i, "Only a proof_fn type can return 'tracked'")
    }
    return r.end
  }

  /** `view` with the names of the return part `r` visible in `ensures` */
  def returnView(view: ContractView, r: ReturnPart): ContractView = {
    r.patternOpt match {
      case Some(pat) => return view(ret = bindReturn(pat, if (r.tracked) "tracked" else ""))
      case _ => return view
    }
  }

  /** bind the return pattern `pat` in a scope of its own inside the current scope; that scope */
  def bindReturn(pat: SyntaxNode[RustNodeKind.Type], mode: String): Z = {
    pushScope(ScopeKind.Return, pat.firstToken, pat.endToken)
    val id = currentScope
    bindNode(pat, BindingKind.Return, mode)
    popScope(pat.endToken)
    return id
  }

  /** the rest of a Verus specification-function type after `spec_fn` or `FnSpec`: parameters, which may
    * have names, and an optional return type (syn `parse_fn_spec`) */
  def specFnEnd(i: Z, end: Z): Z = {
    if (i >= end || !isP(i, "(")) {
      error(i, s"Expected '(' in spec_fn type, found '${shown(i)}'")
      return i
    }
    typeList(open = i, end = end, named = T, modes = F, variadic = F, attributed = F)
    val k = skipTree(i, end)
    return if (k < end && isP(k, "->")) typeReturnEnd(k + 1, end, F) else k
  }

  /** the rest of a Verus proof-function type after `proof_fn`: optional generic arguments, optional
    * `[options]`, the parameter list, and an optional return type (syn `parse_fn_proof`) */
  def proofFnEnd(i: Z, end: Z): Z = {
    var k = i
    var typeArgs: Z = 0
    if (isAngleOpen(k)) {
      // `<'a>`, `<T>`, or `<'a, T>`
      val close = genericArgs(k, end) - 1
      val args = stream.splitTop(k + 1, close, ",")
      for (j <- 0 until args.size) {
        val t = args(j)._1
        if (isP(t, "{") || isP(t, "-") || isLiteral(tok(t)) || (stream.nameable(t) && isP(t + 1, "="))) {
          error(t, "A proof_fn type takes a lifetime and a type as generic arguments, no constant or associated type")
        }
        if (tok(t).kind == RustTokenKind.Lifetime) {
          if (j > 0) {
            error(args(j)._1, "A proof_fn type takes a lifetime only as its first generic argument")
          }
        } else {
          typeArgs = typeArgs + 1
          if (typeArgs == 2) {
            error(args(j)._1, "A proof_fn type takes one type argument")
          }
        }
      }
      k = close + 1
    }
    if (isP(k, "[")) {
      if (typeArgs > 0) {
        // (`builtin_macros` rejects it: the type argument stands for the options)
        error(k, "A proof_fn type has either a type argument or options")
      }
      proofOptions(k, end)
      k = skipTree(k, end)
    }
    if (!isP(k, "(")) {
      error(k, s"Expected '(' in proof_fn type, found '${shown(k)}'")
      return k
    }
    typeList(open = k, end = end, named = T, modes = T, variadic = F, attributed = T)
    k = skipTree(k, end)
    if (isP(k, "->")) {
      k = typeReturnEnd(k + 1, end, T)
    }
    return k
  }

  /** Check the options `[Once, Copy, ReqEns<T>, …]` at `open` of a `proof_fn` (`builtin_macros`
    * `ProofFnOptions`); whether `ReqEns` is among them. */
  def proofOptions(open: Z, end: Z): B = {
    val close = closeOf(open, end)
    var usage = F
    var reqEns = F
    val seen = Buffer.create[String]()
    for (r <- stream.splitTop(open + 1, close, ",")) {
      val w = tok(r._1).text
      if (r._2 <= r._1) {
        error(r._1, s"Expected an option of proof_fn, found '$w'")
      } else if (w == "ReqEns" && isAngleOpen(r._1 + 1)) {
        val e = genericArgs(r._1 + 1, r._2)
        if (e < r._2 || stream.splitTop(r._1 + 2, e - 1, ",").size != 1 || tok(r._1 + 2).kind == RustTokenKind.Lifetime) {
          error(r._1, "The proof_fn option ReqEns takes one type")
        }
        if (reqEns) {
          error(r._1, "Repeated proof_fn option 'ReqEns'")
        }
        reqEns = T
      } else if (r._2 > r._1 + 1 || !(w == "Once" || w == "Mut" || w == "Copy" || w == "Send" || w == "Sync")) {
        error(r._1, s"Unexpected proof_fn option '${stream.textOf(r._1, r._2)}'")
      } else if (ops.ISZOps(seen.toIS).contains(w) || (usage && (w == "Once" || w == "Mut"))) {
        error(r._1, s"Repeated proof_fn option '$w'")
      } else {
        seen.append(w)
        usage = usage || w == "Once" || w == "Mut"
      }
    }
    return reqEns
  }

  /** A type path `<T as Tr>::A`, `a::B<T>`, `Fn(A) -> B`, or a macro type `m!(…)`. In Verus a clause keyword is
    * not one: the type before it is missing. */
  def typePath(i: Z, end: Z): Z = {
    if (verus && stream.isClauseWord(i)) {
      return i
    }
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
        typeList(open = k, end = end, named = F, modes = F, variadic = F, attributed = F)
        k = skipTree(k, end)
        if (isP(k, "->")) {
          k = typeReturnEnd(k + 1, end, F)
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
