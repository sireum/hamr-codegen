// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span}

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

/** One comma-separated entry of a clause; `span` excludes the trailing comma. */
@datatype class ClauseEntry(val span: Span,
                            val gumboOpt: Option[GumboId],
                            val markerOpt: Option[String])

@datatype class Clause(val keyword: String,
                       val form: SpecForm.Type,
                       val keywordSpan: Span,
                       val entries: ISZ[ClauseEntry])

@datatype class RustAttr(val path: String,
                         val span: Span,
                         val isInner: B)

@datatype class RustParam(val patternText: String,
                          val typeText: String,
                          val tracked: B,
                          val span: Span,
                          val nameSpanOpt: Option[Span])

@datatype class RustField(val name: String,
                          val vis: String,
                          val mode: String,
                          val span: Span,
                          val nameSpan: Span)

/** An item. Fields that do not apply to its kind are empty. `path` is the enclosing module path
  * (`verus!` blocks are transparent) plus, for impl members, `<SelfType>` or `<Trait for SelfType>`,
  * plus the item's name. */
@datatype class RustItem(val kind: RustItemKind.Type,
                         val name: String,
                         val path: ISZ[String],
                         val span: Span,
                         val nameSpanOpt: Option[Span],
                         val vis: String,
                         val attrs: ISZ[RustAttr],
                         val qualifiers: ISZ[String],
                         val params: ISZ[RustParam],
                         val retText: String,
                         val bodySpanOpt: Option[Span],
                         val clauses: ISZ[Clause],
                         val fields: ISZ[RustField],
                         val selfType: String,
                         val traitOpt: Option[String],
                         val children: ISZ[RustItem],
                         val inVerus: B,
                         /** its extent or nesting depends on damage, such as an unclosed delimiter
                           * (§4, recovery envelope); never present it as exact */
                         val uncertain: B,
                         /** functions: parameter bindings and scopes, and the parsed body when there is one */
                         val body: Option[BodyResult]) {

  @strictpure def pathString: String = st"${(path, "::")}".render
}

/** A GUMBOX / contracts.rs doc-comment id (§5.4). `section` is the doc comment's title class
  * (`I-Assm`, `I-Guar`, `Initialize`, `Compute`, `Case`, or the contracts.rs leading words). */
@datatype class GumboDocId(val kind: String,
                           val id: String,
                           val idSpan: Span,
                           val section: String,
                           val ownerPath: ISZ[String])

@enum object RustArtifactKind {
  "Item"
  "Field"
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
                             val paramOpt: Option[RustParam],
                             val clauseOpt: Option[Clause],
                             val entryOpt: Option[ClauseEntry],
                             val bindingOpt: Option[Binding],
                             val scopeOpt: Option[Scope])

@datatype class RustIndex(val source: SourceText,
                          /** the token stream that syntax nodes' token indices refer to */
                          val tokens: RustTokens,
                          val items: ISZ[RustItem],
                          val markers: ISZ[Marker],
                          val placeholders: ISZ[Placeholder],
                          val headers: ISZ[EditPolicyHeader],
                          val docIds: ISZ[GumboDocId],
                          val lexErrors: Z,
                          val parseErrors: Z,
                          val opaqueMacroCalls: Z,
                          /** opaque, recovered, and uncertain regions (§4, §10 criterion 2) */
                          val regions: ISZ[Region]) {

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

  /** functions by path, built once (§4: repeated lookups do not rescan) */
  @memoize def functionsByPath: HashSMap[String, ISZ[RustItem]] = {
    var m = HashSMap.empty[String, ISZ[RustItem]]
    for (f <- functions) {
      val k = f.pathString
      m.get(k) match {
        case Some(fs) => m = m + k ~> (fs :+ f)
        case _ => m = m + k ~> ISZ(f)
      }
    }
    return m
  }

  /** every function at path `p` (several when duplicated or conditional), in source order */
  @pure def fnsByPath(p: String): ISZ[RustItem] = {
    functionsByPath.get(p) match {
      case Some(fs) => return fs
      case _ => return ISZ()
    }
  }

  /** every clause entry of function `fnPath` carrying GUMBO id `id`, in source order */
  @pure def gumboClauses(fnPath: String, id: String): ISZ[(String, ClauseEntry)] = {
    var r = ISZ[(String, ClauseEntry)]()
    for (f <- fnsByPath(fnPath); c <- f.clauses; e <- c.entries) {
      e.gumboOpt match {
        case Some(g) if g.id == id => r = r :+ ((c.keyword, e))
        case _ =>
      }
    }
    return r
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

  /** local bindings of the function(s) at path `p`, in source order, shadowed ones included */
  @pure def locals(p: String): ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- fnsByPath(p)) {
      f.body match {
        case Some(b) => r = r ++ (for (x <- b.bindings if x.kind != BindingKind.Param) yield x)
        case _ =>
      }
    }
    return r
  }

  @memoize def allScopes: ISZ[Scope] = {
    val r = Buffer.create[Scope]()
    for (f <- functions) {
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
    for (f <- functions) {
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

  /** bindings by (scope, name), built once (§4) */
  @memoize def bindingsByScopeName: HashSMap[(Z, String), ISZ[Binding]] = {
    var m = HashSMap.empty[(Z, String), ISZ[Binding]]
    for (b <- allBindings) {
      val k = (b.scope, b.name)
      m.get(k) match {
        case Some(bs) => m = m + k ~> (bs :+ b)
        case _ => m = m + k ~> ISZ(b)
      }
    }
    return m
  }

  /** bindings named `name` declared directly in scope `scopeId`, in source order */
  @pure def bindings(scopeId: Z, name: String): ISZ[Binding] = {
    bindingsByScopeName.get((scopeId, name)) match {
      case Some(bs) => return bs
      case _ => return ISZ()
    }
  }

  /** The innermost recorded artifact containing `offset` (§5.5): a binding's name, a clause entry,
    * a clause keyword, a parameter, a field, or else the innermost item; None outside every item.
    * The scope is the innermost lexical scope: on equal spans the later one, which is nested (a
    * function scope and its body block can coincide). */
  @pure def symbolAt(offset: Z): Option[RustArtifact] = {
    var itemOpt: Option[RustItem] = None()
    for (i <- allItems if i.span.contains(offset)) {
      itemOpt match {
        case Some(cur) if cur.span.length < i.span.length =>
        case _ => itemOpt = Some(i)
      }
    }
    var scopeOpt: Option[Scope] = None()
    for (sc <- allScopes if sc.span.contains(offset)) {
      scopeOpt match {
        case Some(cur) if cur.span.length < sc.span.length =>
        case _ => scopeOpt = Some(sc)
      }
    }
    itemOpt match {
      case Some(item) => return Some(artifactIn(item, offset, scopeOpt))
      case _ => return None()
    }
  }

  @pure def artifactIn(item: RustItem, offset: Z, scopeOpt: Option[Scope]): RustArtifact = {
    val base = RustArtifact(kind = RustArtifactKind.Item, item = item, fieldOpt = None(), paramOpt = None(),
      clauseOpt = None(), entryOpt = None(), bindingOpt = None(), scopeOpt = scopeOpt)
    item.body match {
      case Some(b) =>
        var j: Z = 0
        while (j < b.bindings.size) {
          if (b.bindings(j).nameSpan.contains(offset)) {
            return base(kind = RustArtifactKind.Binding, bindingOpt = Some(b.bindings(j)))
          }
          j = j + 1
        }
      case _ =>
    }
    var ci: Z = 0
    while (ci < item.clauses.size) {
      val c = item.clauses(ci)
      var ei: Z = 0
      while (ei < c.entries.size) {
        if (c.entries(ei).span.contains(offset)) {
          return base(kind = RustArtifactKind.ClauseEntry, clauseOpt = Some(c), entryOpt = Some(c.entries(ei)))
        }
        ei = ei + 1
      }
      if (c.keywordSpan.contains(offset)) {
        return base(kind = RustArtifactKind.Clause, clauseOpt = Some(c))
      }
      ci = ci + 1
    }
    var pi: Z = 0
    while (pi < item.params.size) {
      if (item.params(pi).span.contains(offset)) {
        return base(kind = RustArtifactKind.Param, paramOpt = Some(item.params(pi)))
      }
      pi = pi + 1
    }
    var fi: Z = 0
    while (fi < item.fields.size) {
      if (item.fields(fi).span.contains(offset)) {
        return base(kind = RustArtifactKind.Field, fieldOpt = Some(item.fields(fi)))
      }
      fi = fi + 1
    }
    return base
  }
}
