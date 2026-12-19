// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span, SyntaxNode}
import org.sireum.message.Reporter

/* Model of the Rust/Verus source index (RobustParsers-requirements.md §5.5): items, signatures,
 * fields, clauses, GUMBO ids, markers, GUMBOX doc ids, and (Phase 1) parameters, bodies, scopes,
 * and bindings. One item datatype keeps the model small; the typed per-kind API of §5.5 is
 * planned work. */

@enum object RustItemKind {
  "Module"
  "Use"
  "ExternCrate"
  "Fn"
  "Struct"
  "Enum"
  "Union"
  "Trait"
  "Impl"
  "Const"
  "Static"
  "TypeAlias"
  "ExternBlock"
  "MacroRules"
  "MacroCall"
  "BroadcastGroup"
  "BroadcastUse"
  "AssumeSpecification"
  /** Verus `global size_of T == n;` or `global layout T is size == n, align == m;` */
  "GlobalLayout"
  "Error"
}

@enum object SpecForm {
  /** inside `verus! { … }` */
  "Macro"
  /** inside `#[verus_spec(…)]` */
  "Attribute"
}

@enum object GumboKind {
  "Assume"
  "Guarantee"
  "Case"
  "Invariant"
}

/** A GUMBO id comment (`// guarantee <id>` …) attached to a clause entry (§5.4). */
@datatype class GumboId(val kind: GumboKind.Type,
                        val id: String,
                        val idSpan: Span,
                        val description: ISZ[String],
                        val synthetic: B)

/** One comma-separated entry of a clause; `span` excludes its attributes (`#![verifier::proof_note(…)]`) and
  * the trailing comma, `scope` holds the names bound in it, and `nodeOpt` is its tree. An argument of `with`
  * and a permission of an atomic spec have a mode (`tracked`) and the text of their type. */
@datatype class ClauseEntry(val span: Span,
                            val attrs: ISZ[RustAttr],
                            val mode: String,
                            val typeText: String,
                            val scope: Z,
                            val nodeOpt: Option[SyntaxNode[RustNodeKind.Type]],
                            val gumboOpt: Option[GumboId],
                            val markerOpt: Option[String])

/** A part after the entries of a clause: `when e`, `via e`, or an output `-> p: T` of `with`; of the clause
  * `atomically (u)`, the name in `type P` and the permissions before (`(`) and after (`->`) the arrow. */
@datatype class ClausePart(val keyword: String, val keywordSpan: Span, val entry: ClauseEntry)

/** A clause: `form` is how it is written; its entries, the parts after them, and the triggers that apply to all of an `ensures`. The prover
  * of `by(p)`, the set of `opens_invariants`, and the name in `atomically (u)` are entries. `context` says what it belongs to and `ownerSpan` is the first word of that. */
@datatype class Clause(val keyword: String,
                       val form: SpecForm.Type,
                       val context: ClauseContext.Type,
                       val ownerSpan: Span,
                       val keywordSpan: Span,
                       val triggers: ISZ[SyntaxNode[RustNodeKind.Type]],
                       val entries: ISZ[ClauseEntry],
                       val parts: ISZ[ClausePart])

@datatype class RustAttr(val path: String,
                         val span: Span,
                         val isInner: B)

@datatype class RustParam(val patternText: String,
                          val typeText: String,
                          val tracked: B,
                          val span: Span,
                          val nameSpanOpt: Option[Span])

/** A field of a struct, a union, or an enum variant. One without a name has its position as `name` (`0`, `1`, …)
  * and the start of its type as `nameSpan`. `mode` is `ghost`, `tracked`, `exec`, or empty. */
@datatype class RustField(val name: String,
                          val vis: String,
                          val mode: String,
                          val typeText: String,
                          val span: Span,
                          val nameSpan: Span)

/** a generic parameter: a lifetime, a type, or (`isConst`) a constant; `text` is all of it, with bounds and default */
@datatype class RustGeneric(val name: String, val isConst: B, val text: String, val span: Span, val nameSpan: Span)

/** what a struct or a variant has after its name */
@enum object RustShape {
  "Unit"
  "Tuple"
  "Struct"
}

/** a variant of an enum, with the span of its discriminant when it has one */
@datatype class RustVariant(val name: String,
                            val shape: RustShape.Type,
                            val fields: ISZ[RustField],
                            val discriminantOpt: Option[Span],
                            val span: Span,
                            val nameSpan: Span)

/** The return part of a function or `assume_specification`, after the `->`: `T`, `tracked T`, `(r: T)`, or
  * `(tracked (a, b): T)`. `text` is all of it, and `patternText` is empty without a name. */
@datatype class RustReturn(val text: String,
                           val patternText: String,
                           val typeText: String,
                           val tracked: B,
                           val span: Span,
                           /** the name, when it is one and no pattern */
                           val nameSpanOpt: Option[Span])

/** a path that an item refers to */
@datatype class RustPathRef(val text: String, val span: Span)

/** Verus `global size_of T == size;` or (`isLayout`) `global layout T is size == size, align == align;` */
@datatype class RustLayout(val isLayout: B, val typeText: String, val size: String, val alignOpt: Option[String])

/** An item. Fields that do not apply to its kind are empty. `path` is the enclosing module path
  * (`verus!` blocks are transparent) plus, for impl members, `<SelfType>` or `<Trait for SelfType>`,
  * plus the item's name; an `assume_specification` has its target path as name, which is not declared there. */
@datatype class RustItem(val kind: RustItemKind.Type,
                         val name: String,
                         val path: ISZ[String],
                         val span: Span,
                         val nameSpanOpt: Option[Span],
                         val vis: String,
                         val attrs: ISZ[RustAttr],
                         /** Rust's own: `const`, `async`, `unsafe`, `extern "C"`, `default`, …, in order, and `mut` of a `static` */
                         val qualifiers: ISZ[String],
                         /** the Verus mode as written, or empty: `spec`, `spec(checked)`, `proof`, `axiom`, or `exec` for a
                           * function (the first two and `proof` and `exec` for a constant), `ghost`, `tracked`, or `exec` for
                           * a type */
                         val mode: String,
                         /** `open`, `open(crate)`, `open(in a::b)`, `closed`, `uninterp`, or empty */
                         val publish: String,
                         /** a `broadcast` function */
                         val isBroadcast: B,
                         val generics: ISZ[RustGeneric],
                         /** the generic parameters as `RustStream.nameText` writes them, without `<` and `>`: `T: Clone, U` */
                         val genericsText: String,
                         val params: ISZ[RustParam],
                         val retOpt: Option[RustReturn],
                         /** the type of a constant, or what a type alias stands for, as written; or empty */
                         val typeText: String,
                         /** from its visibility or first qualifier up to its body, without attributes */
                         val headSpan: Span,
                         val bodySpanOpt: Option[Span],
                         /** the item's own contract */
                         val clauses: ISZ[Clause],
                         /** the contracts of the loops, closures, and assertions in its body and clauses, and those in its
                           * atomic spec */
                         val innerClauses: ISZ[Clause],
                         val fields: ISZ[RustField],
                         /** of a struct */
                         val shapeOpt: Option[RustShape.Type],
                         /** of an enum */
                         val variants: ISZ[RustVariant],
                         /** what a `broadcast use` or `broadcast group` lists, or the target of an `assume_specification` */
                         val paths: ISZ[RustPathRef],
                         val layoutOpt: Option[RustLayout],
                         /** Of an impl; the texts of types and paths here, in `path`, and in `paths` have spaces and
                           * comments normalized (`RustStream.nameText`). */
                         val selfType: String,
                         val traitOpt: Option[String],
                         /** `impl !Tr for S` */
                         val isNegativeImpl: B,
                         val children: ISZ[RustItem],
                         val inVerus: B,
                         /** its extent, nesting, or header depends on damage, such as an unclosed delimiter or a misspelled
                           * word before its keyword (§4, recovery envelope); never present it as exact */
                         val uncertain: B,
                         /** functions: scopes and bindings of the parameters, clauses, and body, and the parsed body when
                           * there is one; constants: the parsed initializer; other items only when an attribute gives
                           * them clauses */
                         val body: Option[BodyResult]) {

  @strictpure def pathString: String = st"${(path, "::")}".render

  /** the return part as written, or empty */
  @strictpure def retText: String = retOpt match {
    case Some(r) => r.text
    case _ => ""
  }
}

/** What Verus generates from a source item (§5.5 `Derived`) */
@enum object DerivedKind {
  /** the spec function of `#[verus_verify(dual_spec)]`: the name given there, or `__VERUS_SPEC_<name>` */
  "DualSpec"
  /** the verified function `_VERUS_VERIFIED_<name>` of an attribute-form function with `with`; the source name is an
    * unverified stub */
  "VerifiedFunction"
  /** the predicate type of a function's atomic spec: its `type P`, or `<Name>AtomicUpdatePredicate` */
  "AtomicPredicate"
  /** `InvariantPredicate_auto_<Struct>_<field>` of `struct_with_invariants!`, for a field with an invariant */
  "InvariantPredicate"
  /** `FieldType_<Struct>_<field>` of `struct_with_invariants!`, for every field */
  "FieldTypeAlias"
}

/** An artifact that Verus generates (§5.5 `Derived`): never declared in the source, so no declaration lookup
  * returns it. `path` is where it is, and `sourcePath` and `sourceSpan` name the item it comes from. */
@datatype class RustDerived(val kind: DerivedKind.Type,
                            val name: String,
                            val path: ISZ[String],
                            val sourcePath: ISZ[String],
                            val sourceSpan: Span,
                            /** its source item is uncertain, or the part that gives its name is damaged (§4) */
                            val uncertain: B)

/** A source declaration (§5.5 `allSymbols`): its qualified name, what it is (an item, a field, a variant, or a binding,
  * which includes parameters), the kind of item or binding, and the spans of its name and of the item it is in.
  * `uncertain` is that item's (§4): the declaration may not be what the source means. */
@datatype class RustSymbol(val name: String,
                           val artifact: RustArtifactKind.Type,
                           val itemKind: RustItemKind.Type,
                           val bindingKindOpt: Option[BindingKind.Type],
                           val nameSpan: Span,
                           val itemSpan: Span,
                           val uncertain: B)

/** A GUMBOX / contracts.rs doc-comment id (§5.4). `section` is the doc comment's title class
  * (`I-Assm`, `I-Guar`, `Initialize`, `Compute`, `Case`, or the contracts.rs leading words). */
@datatype class GumboDocId(val kind: String,
                           val id: String,
                           val idSpan: Span,
                           val section: String,
                           val ownerPath: ISZ[String],
                           /** the owner item itself, which a path cannot tell from another item with that path (under `cfg`) */
                           val ownerSpan: Span)

@enum object RustArtifactKind {
  "Item"
  "Field"
  "Variant"
  "Param"
  "Clause"
  "ClauseEntry"
  "Binding"
}

/** The innermost recorded artifact containing an offset (§5.5 `symbolAt`): its kind, the innermost
  * item around it, the artifact itself in the matching field, and the innermost lexical scope. */
@datatype class RustArtifact(val kind: RustArtifactKind.Type,
                             val item: RustItem,
                             val fieldOpt: Option[RustField],
                             val variantOpt: Option[RustVariant],
                             val paramOpt: Option[RustParam],
                             val clauseOpt: Option[Clause],
                             val entryOpt: Option[ClauseEntry],
                             val bindingOpt: Option[Binding],
                             val scopeOpt: Option[Scope])

/** An index of spans for "the innermost span that contains an offset" in logarithmic time plus the nesting depth:
  * `order` lists the positions of the spans by start (a longer one first, and the earlier position first when both
  * are equal), `starts` their starts in that order, and `parents` for each the nearest one before it in that order
  * that is still open at its start (-1 for none). Among spans that contain the offset, the result is the one that starts
  * last, of equal spans the later position; for nested spans that is the innermost. */
@datatype class SpanTree(val order: ISZ[Z], val starts: ISZ[Z], val ends: ISZ[Z], val parents: ISZ[Z]) {
  /** the position of the innermost span that contains `offset`, or -1 */
  @pure def innermost(offset: Z): Z = {
    var lo: Z = 0
    var hi: Z = starts.size
    while (lo < hi) {
      val mid = (lo + hi) / 2
      if (starts(mid) <= offset) {
        lo = mid + 1
      } else {
        hi = mid
      }
    }
    var k = lo - 1
    while (k >= 0 && !(starts(k) <= offset && offset < ends(k))) {
      k = parents(k)
    }
    return if (k < 0) -1 else order(k)
  }
}

object SpanTree {
  @pure def create(spans: ISZ[Span]): SpanTree = {
    // (not `for (i <- spans.indices) yield i`: a range's `map` appends to an immutable sequence, which is quadratic)
    val positions = MSZ.create[Z](spans.size, 0)
    for (i <- spans.indices) {
      positions(i) = i
    }
    val idx: ISZ[Z] = positions.toIS
    val order = ops.ISZOps(idx).sortWith((x: Z, y: Z) => spans(x).offset < spans(y).offset ||
      (spans(x).offset == spans(y).offset && (spans(x).length > spans(y).length || (spans(x).length == spans(y).length && x < y))))
    val parents = MSZ.create[Z](order.size, -1)
    // the spans still open, innermost last
    val open = MSZ.create[Z](order.size, 0)
    var n: Z = 0
    for (k <- order.indices) {
      val sp = spans(order(k))
      while (n > 0 && spans(order(open(n - 1))).end <= sp.offset) {
        n = n - 1
      }
      parents(k) = if (n > 0) open(n - 1) else -1
      open(n) = k
      n = n + 1
    }
    return SpanTree(order = order, starts = for (o <- order) yield spans(o).offset, ends = for (o <- order) yield spans(o).end, parents = parents.toIS)
  }
}

/** What `RustIndex.symbolAt` looks for in one item, by span: its scopes and binding names, its clauses' keywords and
  * entries (`entries` pairs each with its clause's position in `clauses`), its parameters, fields, and variants. */
@datatype class ItemTrees(val scopes: SpanTree, val bindings: SpanTree, val clauses: ISZ[Clause], val keywords: SpanTree,
                          val entries: ISZ[(Z, ClauseEntry)], val entrySpans: SpanTree, val params: SpanTree, val fields: SpanTree,
                          val variants: SpanTree)

/** A chained hash index over the positions `0 until n` of some sequence, built in place in linear
  * time (the persistent library maps copy their table on every insertion). `heads` maps a hash
  * slot to the first position in it and `nexts` links positions in increasing order, -1 at the
  * end; a chain may mix keys, so lookups compare them. */
@datatype class ChainIndex(val heads: ISZ[Z], val nexts: ISZ[Z]) {
  @strictpure def first(hash: Z): Z = heads(ChainIndex.slot(hash, heads.size))
}

object ChainIndex {
  @pure def slot(hash: Z, slots: Z): Z = {
    val r = hash % slots
    return if (r < 0) r + slots else r
  }

  @pure def create(hashes: ISZ[Z]): ChainIndex = {
    val slots = hashes.size * 2 + 1
    val heads = MSZ.create[Z](slots, -1)
    val nexts = MSZ.create[Z](hashes.size, -1)
    var i = hashes.size - 1
    while (i >= 0) {
      val s = slot(hashes(i), slots)
      nexts(i) = heads(s)
      heads(s) = i
      i = i - 1
    }
    return ChainIndex(heads = heads.toIS, nexts = nexts.toIS)
  }
}

object RustIndex {
  @strictpure def bindingHash(scope: Z, name: String): Z = scope * 31 + name.hash

  /** `text` written as `RustStream.nameText` writes types and paths: the same whatever its spaces and comments are */
  def normalize(text: String): String = {
    val toks = RustLexer.lex(SourceText.create(None(), text), Reporter.create)
    val n = toks.tokens.size
    val s = RustStream.create(toks, RustItemParser.matchDelimiters(toks.tokens, 64), ISZ())
    return s.nameText(0, n - 1)
  }

  @pure def isLocal(k: BindingKind.Type): B = {
    k match {
      case BindingKind.Param => return F
      case BindingKind.Return => return F
      case BindingKind.WithInput => return F
      case BindingKind.WithOutput => return F
      case BindingKind.AtomicPerm => return F
      case _ => return T
    }
  }
}

@datatype class RustIndex(val source: SourceText,
                          /** the token stream that syntax nodes' token indices refer to */
                          val tokens: RustTokens,
                          /** the inner attributes of the file, `#![…]` */
                          val attrs: ISZ[RustAttr],
                          val items: ISZ[RustItem],
                          val markers: ISZ[Marker],
                          val placeholders: ISZ[Placeholder],
                          val headers: ISZ[EditPolicyHeader],
                          val docIds: ISZ[GumboDocId],
                          val lexErrors: Z,
                          val parseErrors: Z,
                          val opaqueMacroCalls: Z,
                          /** opaque, recovered, and uncertain regions (§4, §10 criterion 2) */
                          val regions: ISZ[Region],
                          /** what Verus generates from the items (§5.5 `Derived`), in source order of those */
                          val derived: ISZ[RustDerived]) {

  // ---------------------------------------------------------------- lookups of §5.5; syntactic, candidates in source order

  @memoize def structs: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Struct || i.kind == RustItemKind.Union) yield i
  }

  @memoize def enums: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Enum) yield i
  }

  @memoize def traits: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Trait) yield i
  }

  @memoize def impls: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Impl) yield i
  }

  // (built once, so lookups do not scan: §4)
  @memoize def implsBySelf: ChainIndex = {
    return ChainIndex.create(for (i <- impls) yield i.selfType.hash)
  }

  /** the owners of fields, by path: structs and unions, and enum variants as `E::V` */
  /** the path of each struct, union, and enum variant, with its item (the enum's for a variant) and its fields */
  @memoize def fieldOwners: ISZ[(String, RustItem, ISZ[RustField])] = {
    val r = Buffer.create[(String, RustItem, ISZ[RustField])]()
    for (s <- structs) {
      r.append((s.pathString, s, s.fields))
    }
    for (e <- enums; v <- e.variants) {
      r.append((st"${e.pathString}::${v.name}".render, e, v.fields))
    }
    return r.toIS
  }

  @memoize def fieldOwnersByPath: ChainIndex = {
    return ChainIndex.create(for (o <- fieldOwners) yield o._1.hash)
  }

  /** each trait by its name and by its path */
  @memoize def traitKeys: ISZ[(String, RustItem)] = {
    val r = Buffer.create[(String, RustItem)]()
    for (t <- traits) {
      r.append((t.name, t))
      if (t.pathString != t.name) {
        r.append((t.pathString, t))
      }
    }
    return r.toIS
  }

  @memoize def traitsByKey: ChainIndex = {
    return ChainIndex.create(for (t <- traitKeys) yield t._1.hash)
  }

  @memoize def markersById: ChainIndex = {
    return ChainIndex.create(for (m <- markers) yield m.id.hash)
  }

  @memoize def docIdsById: ChainIndex = {
    return ChainIndex.create(for (d <- docIds) yield d.id.hash)
  }

  @memoize def functionsByOffset: ChainIndex = {
    return ChainIndex.create(for (f <- functions) yield f.span.offset)
  }

  @memoize def derivedByName: ChainIndex = {
    return ChainIndex.create(for (d <- derived) yield d.name.hash)
  }

  @memoize def derivedBySource: ChainIndex = {
    return ChainIndex.create(for (d <- derived) yield st"${(d.sourcePath, "::")}".render.hash)
  }

  /** The impls for the type `selfType`, with its arguments (`S<T>`), of the trait `traitOpt` or inherent with `None`, and
    * with the generic parameters `genericOpt` (as written, `T: Clone, U`; any with `None`). The texts are compared after
    * `RustIndex.normalize`; bounds in a `where` clause are not compared. A negative impl (`impl !Tr for S`) implements
    * nothing and is not among them. */
  def getImpl(selfType: String, traitOpt: Option[String], genericOpt: Option[String]): ISZ[RustItem] = {
    val trOpt: Option[String] = traitOpt match {
      case Some(t) => Some(RustIndex.normalize(t))
      case _ => None()
    }
    val geOpt: Option[String] = genericOpt match {
      case Some(g) => Some(RustIndex.normalize(g))
      case _ => None()
    }
    val r = Buffer.create[RustItem]()
    for (i <- implsForType(selfType) if i.traitOpt == trOpt && !i.isNegativeImpl) {
      geOpt match {
        case Some(g) =>
          if (i.genericsText == g) {
            r.append(i)
          }
        case _ => r.append(i)
      }
    }
    return r.toIS
  }

  /** the impls, inherent, of traits, and negative, for the type `selfType` (with its arguments) */
  def implsForType(selfType: String): ISZ[RustItem] = {
    return implsWithSelf(RustIndex.normalize(selfType))
  }

  /** the impls whose self type, as `nameText` writes it, is `st` */
  @pure def implsWithSelf(st: String): ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    var i = implsBySelf.first(st.hash)
    while (i >= 0) {
      if (impls(i).selfType == st) {
        r.append(impls(i))
      }
      i = implsBySelf.nexts(i)
    }
    return r.toIS
  }

  /** the functions `method` of the impls for `selfType` */
  def implMethod(selfType: String, method: String): ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    for (i <- implsForType(selfType); c <- i.children if c.kind == RustItemKind.Fn && c.name == method) {
      r.append(c)
    }
    return r.toIS
  }

  /** the functions `method` of the traits named or with the path `traitName` */
  @pure def traitMethod(traitName: String, method: String): ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    var i = traitsByKey.first(traitName.hash)
    while (i >= 0) {
      if (traitKeys(i)._1 == traitName) {
        for (c <- traitKeys(i)._2.children if c.kind == RustItemKind.Fn && c.name == method) {
          r.append(c)
        }
      }
      i = traitsByKey.nexts(i)
    }
    return r.toIS
  }

  /** The structs and unions with the path `owner`, or the enum variants `E::V` with that path, each with its item (the
    * enum's for a variant) and its fields, in source order. More than one (`cfg`-gated alternatives) is an ambiguity
    * that the caller resolves, and the fields of an uncertain item are uncertain (§4). */
  @pure def fields(owner: String): ISZ[(RustItem, ISZ[RustField])] = {
    val r = Buffer.create[(RustItem, ISZ[RustField])]()
    var i = fieldOwnersByPath.first(owner.hash)
    while (i >= 0) {
      if (fieldOwners(i)._1 == owner) {
        r.append((fieldOwners(i)._2, fieldOwners(i)._3))
      }
      i = fieldOwnersByPath.nexts(i)
    }
    return ops.ISZOps(r.toIS).sortWith((x: (RustItem, ISZ[RustField]), y: (RustItem, ISZ[RustField])) => x._1.span.offset < y._1.span.offset)
  }

  /** the field `name` of each candidate of `fields(owner)` that has one, with that candidate's item */
  @pure def field(owner: String, name: String): ISZ[(RustItem, RustField)] = {
    return for (o <- fields(owner); f <- o._2 if f.name == name) yield (o._1, f)
  }

  /** the markers with the id `id` */
  @pure def marker(id: String): ISZ[Marker] = {
    val r = Buffer.create[Marker]()
    var i = markersById.first(id.hash)
    while (i >= 0) {
      if (markers(i).id == id) {
        r.append(markers(i))
      }
      i = markersById.nexts(i)
    }
    return r.toIS
  }

  /** the functions whose GUMBOX doc comments have the id `id`, once each, in source order: the items that carry the
    * comment, not others with their path */
  @pure def gumboDocOwners(id: String): ISZ[RustItem] = {
    val offsets = Buffer.create[Z]()
    var i = docIdsById.first(id.hash)
    while (i >= 0) {
      if (docIds(i).id == id) {
        offsets.append(docIds(i).ownerSpan.offset)
      }
      i = docIdsById.nexts(i)
    }
    val sorted = ops.ISZOps(offsets.toIS).sortWith((x: Z, y: Z) => x < y)
    val r = Buffer.create[RustItem]()
    for (k <- 0 until sorted.size if k == 0 || sorted(k) != sorted(k - 1)) {
      var j = functionsByOffset.first(sorted(k))
      while (j >= 0) {
        if (functions(j).span.offset == sorted(k)) {
          r.append(functions(j))
        }
        j = functionsByOffset.nexts(j)
      }
    }
    return r.toIS
  }

  /** the entry with the GUMBO id `id` in the contract of the item with path `path`, when there is exactly one, and how
    * many there are (several for a synthetic id, §5.4) */
  @pure def gumboClause(path: String, id: String): (Option[(String, ClauseEntry)], Z) = {
    val all = gumboClauses(path, id)
    return (if (all.size == 1) Some(all(0)) else None(), all.size)
  }

  /** what Verus generates with the name `name` */
  @pure def derivedNamed(name: String): ISZ[RustDerived] = {
    val r = Buffer.create[RustDerived]()
    var i = derivedByName.first(name.hash)
    while (i >= 0) {
      if (derived(i).name == name) {
        r.append(derived(i))
      }
      i = derivedByName.nexts(i)
    }
    return r.toIS
  }

  /** what Verus generates from the item with path `path` */
  @pure def derivedFrom(path: String): ISZ[RustDerived] = {
    val r = Buffer.create[RustDerived]()
    var i = derivedBySource.first(path.hash)
    while (i >= 0) {
      if (st"${(derived(i).sourcePath, "::")}".render == path) {
        r.append(derived(i))
      }
      i = derivedBySource.nexts(i)
    }
    return r.toIS
  }

  /** Every source declaration (§5.5): items, fields, variants and their fields, and the bindings of each item's
    * parameters, clauses, and body, by qualified name (the item's path, then the name). These are declarations, not
    * the resolution of names where they are used. */
  @memoize def allSymbols: ISZ[RustSymbol] = {
    val r = Buffer.create[RustSymbol]()
    for (i <- allItems) {
      val p = i.pathString
      // (the target of an `assume_specification` is its name, but not declared there)
      if (i.name != "" && i.kind != RustItemKind.MacroCall && i.kind != RustItemKind.Error && i.kind != RustItemKind.AssumeSpecification) {
        r.append(RustSymbol(name = p, artifact = RustArtifactKind.Item, itemKind = i.kind, bindingKindOpt = None(), nameSpan = i.nameSpanOpt.getOrElse(i.span),
          itemSpan = i.span, uncertain = i.uncertain))
      }
      for (f <- i.fields) {
        r.append(RustSymbol(name = st"$p::${f.name}".render, artifact = RustArtifactKind.Field, itemKind = i.kind, bindingKindOpt = None(), nameSpan = f.nameSpan,
          itemSpan = i.span, uncertain = i.uncertain))
      }
      for (v <- i.variants) {
        r.append(RustSymbol(name = st"$p::${v.name}".render, artifact = RustArtifactKind.Variant, itemKind = i.kind, bindingKindOpt = None(), nameSpan = v.nameSpan,
          itemSpan = i.span, uncertain = i.uncertain))
        for (f <- v.fields) {
          r.append(RustSymbol(name = st"$p::${v.name}::${f.name}".render, artifact = RustArtifactKind.Field, itemKind = i.kind, bindingKindOpt = None(),
            nameSpan = f.nameSpan, itemSpan = i.span, uncertain = i.uncertain))
        }
      }
      i.body match {
        case Some(b) =>
          for (x <- b.bindings) {
            r.append(RustSymbol(name = st"$p::${x.name}".render, artifact = RustArtifactKind.Binding, itemKind = i.kind, bindingKindOpt = Some(x.kind),
              nameSpan = x.nameSpan, itemSpan = i.span, uncertain = i.uncertain))
          }
        case _ =>
      }
    }
    return r.toIS
  }

  @memoize def allItems: ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    def rec(is: ISZ[RustItem]): Unit = {
      for (i <- is) {
        r.append(i)
        rec(i.children)
      }
    }
    rec(items)
    return r.toIS
  }

  @memoize def functions: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Fn) yield i
  }

  @memoize def functionPaths: ISZ[String] = {
    return for (f <- functions) yield f.pathString
  }

  /** functions by path, built once and in linear time (§4: repeated lookups do not rescan) */
  @memoize def functionsByPath: ChainIndex = {
    return ChainIndex.create(for (p <- functionPaths) yield p.hash)
  }

  /** every function at path `p` (several when duplicated or conditional), in source order */
  @pure def fnsByPath(p: String): ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    var i = functionsByPath.first(p.hash)
    while (i >= 0) {
      if (functionPaths(i) == p) {
        r.append(functions(i))
      }
      i = functionsByPath.nexts(i)
    }
    return r.toIS
  }

  /** the items that can have a contract: functions, constants, and `assume_specification`s */
  @memoize def contractOwners: ISZ[RustItem] = {
    return for (i <- allItems if i.kind == RustItemKind.Fn || i.kind == RustItemKind.Const || i.kind == RustItemKind.Static || i.kind == RustItemKind.AssumeSpecification) yield i
  }

  @memoize def contractOwnersByPath: ChainIndex = {
    return ChainIndex.create(for (i <- contractOwners) yield i.pathString.hash)
  }

  /** every item at path `p` that can have a contract, in source order */
  @pure def ownersByPath(p: String): ISZ[RustItem] = {
    val r = Buffer.create[RustItem]()
    var i = contractOwnersByPath.first(p.hash)
    while (i >= 0) {
      if (contractOwners(i).pathString == p) {
        r.append(contractOwners(i))
      }
      i = contractOwnersByPath.nexts(i)
    }
    return r.toIS
  }

  /** Every clause entry of the function, constant, or `assume_specification` `path` carrying GUMBO id `id`, with its
    * keyword: of the item's contract, then of those inside it, each in source order. */
  @pure def gumboClauses(path: String, id: String): ISZ[(String, ClauseEntry)] = {
    val r = Buffer.create[(String, ClauseEntry)]()
    for (f <- ownersByPath(path); c <- f.clauses ++ f.innerClauses; e <- c.entries) {
      e.gumboOpt match {
        case Some(g) if g.id == id => r.append((c.keyword, e))
        case _ =>
      }
    }
    return r.toIS
  }

  @strictpure def errorCount: Z = lexErrors + parseErrors

  /** parameters of the function(s) at path `p` (§5.5) */
  @pure def parameters(p: String): ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- fnsByPath(p)) {
      f.body match {
        case Some(b) => r = r ++ (for (x <- b.bindings if x.kind == BindingKind.Param) yield x)
        case _ =>
      }
    }
    return r
  }

  /** Local bindings of the function(s) at path `p`, in source order, shadowed ones included: those its
    * body or the expressions of its contracts declare. Not the parameters, the arguments of `with`
    * (`erasedArguments`), the permissions of an atomic spec, or the names of return values (`returnNames`). */
  @pure def locals(p: String): ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- fnsByPath(p)) {
      f.body match {
        case Some(b) => r = r ++ (for (x <- b.bindings if RustIndex.isLocal(x.kind)) yield x)
        case _ =>
      }
    }
    return r
  }

  /** the erased inputs and outputs (`WithInput`, `WithOutput`) that a `with` gives the function(s) at path `p` */
  @pure def erasedArguments(p: String): ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- fnsByPath(p)) {
      f.body match {
        case Some(b) => r = r ++ (for (x <- b.bindings if x.kind == BindingKind.WithInput || x.kind == BindingKind.WithOutput) yield x)
        case _ =>
      }
    }
    return r
  }

  /** the names of return values of the function(s) at path `p` and of the closures in them, in source order */
  @pure def returnNames(p: String): ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- fnsByPath(p)) {
      f.body match {
        case Some(b) => r = r ++ (for (x <- b.bindings if x.kind == BindingKind.Return) yield x)
        case _ =>
      }
    }
    return r
  }

  @memoize def allScopes: ISZ[Scope] = {
    val r = Buffer.create[Scope]()
    for (f <- allItems) {
      f.body match {
        case Some(b) =>
          for (sc <- b.scopes) {
            r.append(sc)
          }
        case _ =>
      }
    }
    return r.toIS
  }

  @memoize def allBindings: ISZ[Binding] = {
    val r = Buffer.create[Binding]()
    for (f <- allItems) {
      f.body match {
        case Some(b) =>
          for (x <- b.bindings) {
            r.append(x)
          }
        case _ =>
      }
    }
    return r.toIS
  }

  /** scopes by id, built once and in linear time (§4) */
  @memoize def scopesById: ChainIndex = {
    return ChainIndex.create(for (s <- allScopes) yield s.id)
  }

  @pure def scopeOf(id: Z): Option[Scope] = {
    var i = scopesById.first(id)
    while (i >= 0) {
      if (allScopes(i).id == id) {
        return Some(allScopes(i))
      }
      i = scopesById.nexts(i)
    }
    return None()
  }

  /** The scopes whose bindings are visible in scope `id`, the innermost first (§5.5): a name refers to the
    * binding in the first of them that has it. A `let` is visible in all of its block or
    * condition: also before it and in its own initializer. */
  @pure def visibleScopes(id: Z): ISZ[Z] = {
    val r = Buffer.create[Z]()
    var next = id
    while (next >= 0) {
      scopeOf(next) match {
        case Some(s) =>
          r.append(s.id)
          for (x <- s.sees) {
            r.append(x)
          }
          next = s.parent
        case _ => next = -1
      }
    }
    return r.toIS
  }

  /** bindings by (scope, name), built once and in linear time (§4) */
  @memoize def bindingsByScopeName: ChainIndex = {
    return ChainIndex.create(for (b <- allBindings) yield RustIndex.bindingHash(b.scope, b.name))
  }

  /** bindings named `name` declared directly in scope `scopeId`, in source order */
  @pure def bindings(scopeId: Z, name: String): ISZ[Binding] = {
    val r = Buffer.create[Binding]()
    var i = bindingsByScopeName.first(RustIndex.bindingHash(scopeId, name))
    while (i >= 0) {
      val b = allBindings(i)
      if (b.scope == scopeId && b.name == name) {
        r.append(b)
      }
      i = bindingsByScopeName.nexts(i)
    }
    return r.toIS
  }

  /** The innermost recorded artifact containing `offset` (§5.5): a binding's name, a clause entry,
    * a clause keyword, a parameter, a field, or else the innermost item; None outside every item.
    * The scope is the innermost lexical scope of that item (an outer function's scopes are not visible
    * in an item nested in it): on equal spans the later one, which is nested (a function scope and its
    * body block can coincide). A clause entry that no scope contains, a name in an attribute, is in the scope
    * it records. */
  @pure def symbolAt(offset: Z): Option[RustArtifact] = {
    val k = itemTree.innermost(offset)
    if (k < 0) {
      return None()
    }
    val item = allItems(k)
    val scopeOpt: Option[Scope] = item.body match {
      case Some(b) =>
        val s = itemTrees(k).scopes.innermost(offset)
        if (s >= 0) Some(b.scopes(s)) else None()
      case _ => None()
    }
    return Some(artifactIn(k, offset, scopeOpt))
  }

  /** `allItems` by span, for `symbolAt` */
  @memoize def itemTree: SpanTree = {
    return SpanTree.create(for (i <- allItems) yield i.span)
  }

  /** what `symbolAt` looks for in the item at position `k` of `allItems`, by span (built when first asked for) */
  @memoize def itemTrees(k: Z): ItemTrees = {
    val item = allItems(k)
    val cs = item.clauses ++ item.innerClauses
    val refs = Buffer.create[(Z, ClauseEntry)]()
    for (ci <- cs.indices; e <- cs(ci).entries ++ (for (q <- cs(ci).parts) yield q.entry)) {
      refs.append((ci, e))
    }
    val entries = refs.toIS
    val (scopes, bindings): (SpanTree, SpanTree) = item.body match {
      case Some(b) => (SpanTree.create(for (sc <- b.scopes) yield sc.span), SpanTree.create(for (x <- b.bindings) yield x.nameSpan))
      case _ => (SpanTree.create(ISZ()), SpanTree.create(ISZ()))
    }
    return ItemTrees(scopes = scopes, bindings = bindings, clauses = cs, keywords = SpanTree.create(for (c <- cs) yield c.keywordSpan),
      entries = entries, entrySpans = SpanTree.create(for (e <- entries) yield e._2.span), params = SpanTree.create(for (q <- item.params) yield q.span),
      fields = SpanTree.create(for (f <- item.fields) yield f.span), variants = SpanTree.create(for (v <- item.variants) yield v.span))
  }

  @pure def artifactIn(k: Z, offset: Z, scopeOpt: Option[Scope]): RustArtifact = {
    val item = allItems(k)
    val t = itemTrees(k)
    val base = RustArtifact(kind = RustArtifactKind.Item, item = item, fieldOpt = None(), variantOpt = None(), paramOpt = None(),
      clauseOpt = None(), entryOpt = None(), bindingOpt = None(), scopeOpt = scopeOpt)
    item.body match {
      case Some(b) =>
        val j = t.bindings.innermost(offset)
        if (j >= 0) {
          return base(kind = RustArtifactKind.Binding, bindingOpt = Some(b.bindings(j)))
        }
      case _ =>
    }
    val c = t.keywords.innermost(offset)
    if (c >= 0) {
      return base(kind = RustArtifactKind.Clause, clauseOpt = Some(t.clauses(c)))
    }
    // the innermost entry: one of a closure's contract lies inside another
    val ei = t.entrySpans.innermost(offset)
    if (ei >= 0) {
      val (ci, e) = t.entries(ei)
      // (an entry that no scope of the item contains, a name in an attribute, is in the scope it records)
      val sOpt: Option[Scope] = if (scopeOpt.isEmpty && item.body.nonEmpty) scopeOf(e.scope) else scopeOpt
      return base(kind = RustArtifactKind.ClauseEntry, clauseOpt = Some(t.clauses(ci)), entryOpt = Some(e), scopeOpt = sOpt)
    }
    val pi = t.params.innermost(offset)
    if (pi >= 0) {
      return base(kind = RustArtifactKind.Param, paramOpt = Some(item.params(pi)))
    }
    val fi = t.fields.innermost(offset)
    if (fi >= 0) {
      return base(kind = RustArtifactKind.Field, fieldOpt = Some(item.fields(fi)))
    }
    val vi = t.variants.innermost(offset)
    if (vi >= 0) {
      val v = item.variants(vi)
      for (x <- v.fields if x.span.contains(offset)) {
        return base(kind = RustArtifactKind.Field, fieldOpt = Some(x), variantOpt = Some(v))
      }
      return base(kind = RustArtifactKind.Variant, variantOpt = Some(v))
    }
    return base
  }

}
