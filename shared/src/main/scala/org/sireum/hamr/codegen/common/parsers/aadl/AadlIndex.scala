// #Sireum
package org.sireum.hamr.codegen.common.parsers.aadl

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{Marker, Placeholder, EditPolicyHeader, Region, SourceText, Span}
import org.sireum.hamr.codegen.common.parsers.gumbo.{GumboAnnex, GumboClause}
import org.sireum.hamr.codegen.common.parsers.rust.{ChainIndex, SpanTree}

@enum object AadlSymbolKind {
  "Package"
  "PropertySet"
  /** `with A, B;` (one symbol per name) */
  "With"
  /** `renames …;` */
  "Renames"
  "PropertyDefinition"
  "PropertyType"
  "PropertyConstant"
  "ComponentType"
  "ComponentImplementation"
  "FeatureGroupType"
  "Prototype"
  "Feature"
  "Subcomponent"
  "Connection"
  "FlowSpec"
  "FlowImpl"
  "EndToEndFlow"
  "Mode"
  "ModeTransition"
  "CallSequence"
  "Call"
  "PropertyAssociation"
  "AnnexSubclause"
  "AnnexLibrary"
  /** a damaged declaration, kept with its span */
  "Error"
}

/** One declaration of an AADL file (`RobustParsers-requirements.md` §7.1). `name` is as written (a classifier
  * implementation `T.i`; a property association's property `P` or `S::P`; empty for an unnamed mode transition), and
  * `lower` its case-folded form, which lookups compare. `nameSpan` is the name's span; `span` the whole declaration,
  * through its `;` (a classifier through `end T;`, a package through `end P;`); `headerSpan` a classifier's header (its
  * category through its name, `extends …` included; for the others, `span`). `owner` is the symbol it belongs to: the
  * package or property set of a classifier, `with`, `renames`, property definitions, types, and constants, and of a
  * package-level annex library or property association; the classifier of its members (features, subcomponents,
  * connections, flows, modes, calls, prototypes, property associations, annex subclauses); the member whose `{ … }`
  * list holds a property association (a feature, subcomponent, connection, flow, mode, transition, call sequence; its
  * `section` is then `properties`); the call sequence of a call; -1 for a package or property set. `section` is the
  * section it is in, lower case (`public`, `private`, `features`, `subcomponents`, `internal features`, …; empty at
  * file level). `category` is a classifier's or subcomponent's category (`thread group`, `virtual bus`, …), a feature's
  * direction and kind (`in event data port`, `requires bus access`, `feature group`, …), a connection's kind (`port`,
  * `feature group`, …), a flow's kind (`source`, `sink`, `path`), a property association's operator (`=>`, `+=>`), or
  * an annex's name as written. `classifier` is the classifier text a declaration refers to (a feature's or
  * subcomponent's classifier, a feature group's type; empty if none); `extendsText` what `extends` names; `inverseOf`
  * what `inverse of` names (a feature group type's or a feature group feature's); `refined` marks `refined to`;
  * `detail` keeps further text as written (a connection's `source -> destination`, a flow's path, an array dimension,
  * `applies to …`, `in modes (…)`). `valueSpanOpt` is an opaque span: a property association's or constant's value, an
  * annex's body (inside `{** … **}`). `uncertain` marks a declaration recovery touched. */
@datatype class AadlSymbol(val id: Z,
                           val kind: AadlSymbolKind.Type,
                           val name: String,
                           val lower: String,
                           val nameSpan: Span,
                           val span: Span,
                           val headerSpan: Span,
                           val owner: Z,
                           val section: String,
                           val category: String,
                           val classifier: String,
                           val extendsText: String,
                           val inverseOf: String,
                           val refined: B,
                           val detail: String,
                           val valueSpanOpt: Option[Span],
                           val uncertain: B) {

  @strictpure def isClassifier: B =
    kind == AadlSymbolKind.ComponentType || kind == AadlSymbolKind.ComponentImplementation ||
      kind == AadlSymbolKind.FeatureGroupType

  @strictpure def isAnnex: B = kind == AadlSymbolKind.AnnexSubclause || kind == AadlSymbolKind.AnnexLibrary
}

/** The AADL symbol table of one file (§7.1). Lookups compare names case-insensitively and return candidates in source
  * order (duplicates included: §4); qualified names `P::T` and `P::T.i` select by package. `gumbo` holds each GUMBO
  * annex (any case of the name) by the id of its annex symbol, read by the GUMBO parser in the AADL dialect;
  * `gumboErrors` counts its errors. */
@datatype class AadlIndex(val source: SourceText,
                          val tokens: AadlTokens,
                          val symbols: ISZ[AadlSymbol],
                          val regions: ISZ[Region],
                          val markers: ISZ[Marker],
                          val placeholders: ISZ[Placeholder],
                          val headers: ISZ[EditPolicyHeader],
                          val gumbo: ISZ[(Z, GumboAnnex)],
                          val lexErrors: Z,
                          val parseErrors: Z,
                          val gumboErrors: Z) {

  @strictpure def errorCount: Z = lexErrors + parseErrors + gumboErrors

  /** the GUMBO annex of annex symbol `annexId` */
  @pure def gumboOf(annexId: Z): Option[GumboAnnex] = {
    for (g <- gumbo if g._1 == annexId) {
      return Some(g._2)
    }
    return None()
  }

  /** the GUMBO clauses whose own id is `id` (any case; not alerts, handlers, bindings, or schema references, which
    * are named by what they refer to: `GumboAnnex.alerts`, `handlers`, `bindings`) in the GUMBO annexes of `ownerId` (a
    * classifier's subclauses, a package's libraries), in source order */
  @pure def gumboClause(ownerId: Z, id: String): ISZ[GumboClause] = {
    var r = ISZ[GumboClause]()
    for (a <- annex(ownerId, "gumbo")) {
      gumboOf(a.id) match {
        case Some(g) => r = r ++ g.clause(id)
        case _ =>
      }
    }
    return r
  }

  @memoize def byName: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.lower.hash)
  }

  @memoize def byOwner: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.owner)
  }

  /** the symbols whose case-folded name is `lower`, of the kinds `ok`, in source order */
  @pure def named(lower: String, ok: AadlSymbolKind.Type => B @pure): ISZ[AadlSymbol] = {
    val r = Buffer.create[AadlSymbol]()
    val ix = byName
    var k = ix.first(lower.hash)
    while (k >= 0) {
      val s = symbols(k)
      if (s.lower == lower && ok(s.kind)) {
        r.append(s)
      }
      k = ix.nexts(k)
    }
    return r.toIS
  }

  /** the symbols owned by `owner`, of the kinds `ok`, in source order */
  @pure def owned(owner: Z, ok: AadlSymbolKind.Type => B @pure): ISZ[AadlSymbol] = {
    val r = Buffer.create[AadlSymbol]()
    val ix = byOwner
    var k = ix.first(owner)
    while (k >= 0) {
      val s = symbols(k)
      if (s.owner == owner && ok(s.kind)) {
        r.append(s)
      }
      k = ix.nexts(k)
    }
    return r.toIS
  }

  /** `qualifiedName` split at its last `::` into (the package, lower case, or empty; the rest, lower case) */
  @pure def splitQualified(qualifiedName: String): (String, String) = {
    val q = AadlLexer.lowerAscii(qualifiedName)
    val so = ops.StringOps(q)
    val i = so.lastIndexOf(':')
    if (i > 0 && so.substring(i - 1, i) == ":") {
      return (so.substring(0, i - 1), so.substring(i + 1, so.size))
    }
    return ("", q)
  }

  /** the package or property set of symbol `s` (its outermost owner) */
  @pure def unitOf(s: AadlSymbol): Z = {
    var k = s.id
    var n: Z = 0
    while (symbols(k).owner >= 0 && n < 64) {
      k = symbols(k).owner
      n = n + 1
    }
    return k
  }

  /** the classifiers named `qualifiedName` (`T`, `T.i`, `P::T`, `P::T.i`) of the kinds `ok` */
  @pure def classifiers(qualifiedName: String, ok: AadlSymbolKind.Type => B @pure): ISZ[AadlSymbol] = {
    val (pkg, nm) = splitQualified(qualifiedName)
    val cands = named(nm, ok)
    if (pkg == "") {
      return cands
    }
    return for (c <- cands if symbols(unitOf(c)).lower == pkg) yield c
  }

  @pure def packageNamed(name: String): ISZ[AadlSymbol] = {
    return named(AadlLexer.lowerAscii(name), (k: AadlSymbolKind.Type) => k == AadlSymbolKind.Package)
  }

  @pure def component(qualifiedName: String): ISZ[AadlSymbol] = {
    return classifiers(qualifiedName, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.ComponentType ||
      k == AadlSymbolKind.ComponentImplementation)
  }

  @pure def implementation(qualifiedName: String): ISZ[AadlSymbol] = {
    return classifiers(qualifiedName, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.ComponentImplementation)
  }

  @pure def featureGroupType(qualifiedName: String): ISZ[AadlSymbol] = {
    return classifiers(qualifiedName, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.FeatureGroupType)
  }

  /** the features of classifier `classifierId` (a component type or a feature group type), in source order */
  @pure def features(classifierId: Z): ISZ[AadlSymbol] = {
    return owned(classifierId, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.Feature)
  }

  @pure def feature(classifierId: Z, name: String): ISZ[AadlSymbol] = {
    val l = AadlLexer.lowerAscii(name)
    return for (f <- features(classifierId) if f.lower == l) yield f
  }

  @pure def subcomponents(implId: Z): ISZ[AadlSymbol] = {
    return owned(implId, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.Subcomponent)
  }

  @pure def connections(implId: Z): ISZ[AadlSymbol] = {
    return owned(implId, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.Connection)
  }

  /** the property associations of `ownerId` (a package, classifier, feature, subcomponent, …) */
  @pure def properties(ownerId: Z): ISZ[AadlSymbol] = {
    return owned(ownerId, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.PropertyAssociation)
  }

  /** the annexes of `ownerId` (subclauses of a classifier, libraries of a package) named `annexName` in any case */
  @pure def annex(ownerId: Z, annexName: String): ISZ[AadlSymbol] = {
    val l = AadlLexer.lowerAscii(annexName)
    return for (a <- owned(ownerId, (k: AadlSymbolKind.Type) => k == AadlSymbolKind.AnnexSubclause ||
      k == AadlSymbolKind.AnnexLibrary) if a.lower == l) yield a
  }

  @memoize def extents: SpanTree = {
    return SpanTree.create(for (s <- symbols) yield s.span)
  }

  /** the innermost declaration whose span contains `offset` */
  @pure def symbolAt(offset: Z): Option[AadlSymbol] = {
    val k = extents.innermost(offset)
    return if (k < 0) None() else Some(symbols(k))
  }

  @strictpure def allSymbols: ISZ[AadlSymbol] = symbols
}
