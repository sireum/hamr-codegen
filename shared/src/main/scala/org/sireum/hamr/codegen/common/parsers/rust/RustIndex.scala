// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span}

/* Phase 0 spike model of the Rust/Verus source index (RobustParsers-requirements.md §5.5).
 * It covers items, signatures, fields, clauses, GUMBO ids, markers, and GUMBOX doc ids; bodies
 * are token trees until Phase 1. One item datatype keeps the spike small; the typed per-kind
 * API of §5.5 replaces it in Phase 1. */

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
                         /** Phase 1: the parsed body with its scopes and bindings (functions only) */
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

@datatype class RustIndex(val source: SourceText,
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
    var r = ISZ[Scope]()
    for (f <- functions) {
      f.body match {
        case Some(b) => r = r ++ b.scopes
        case _ =>
      }
    }
    return r
  }

  @memoize def allBindings: ISZ[Binding] = {
    var r = ISZ[Binding]()
    for (f <- functions) {
      f.body match {
        case Some(b) => r = r ++ b.bindings
        case _ =>
      }
    }
    return r
  }

  /** bindings named `name` declared directly in scope `scopeId` */
  @pure def bindings(scopeId: Z, name: String): ISZ[Binding] = {
    return for (b <- allBindings if b.scope == scopeId && b.name == name) yield b
  }

  /** the innermost item containing `offset`, and the innermost scope containing it, if any */
  @pure def symbolAt(offset: Z): (Option[RustItem], Option[Scope]) = {
    var item: Option[RustItem] = None()
    for (i <- allItems if i.span.contains(offset)) {
      item match {
        case Some(cur) if cur.span.length <= i.span.length =>
        case _ => item = Some(i)
      }
    }
    var scope: Option[Scope] = None()
    for (s <- allScopes if s.span.contains(offset)) {
      scope match {
        case Some(cur) if cur.span.length <= s.span.length =>
        case _ => scope = Some(s)
      }
    }
    return (item, scope)
  }
}
