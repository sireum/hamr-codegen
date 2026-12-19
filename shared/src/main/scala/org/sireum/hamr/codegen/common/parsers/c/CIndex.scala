// #Sireum
package org.sireum.hamr.codegen.common.parsers.c

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span}
import org.sireum.hamr.codegen.common.parsers.rust.{ChainIndex, SpanTree}

@enum object CSymbolKind {
  "Function"
  "Global"
  "Typedef"
  "Struct"
  "Union"
  "Enum"
  "Enumerator"
  "Field"
  "Param"
  "Local"
  "Label"
  /** a damaged declaration that recovery skipped (§6.3 `Error`) */
  "Error"
}

@enum object CScopeKind {
  "File"
  /** the parameter list of a function declarator */
  "Prototype"
  /** a function definition: its parameters and the outermost block of its body */
  "Function"
  "Block"
  /** the declaration of a `for` and its body */
  "For"
  /** the member list of a struct or union */
  "Members"
}

/** A lexical scope: `owner` is the function (`Function`, `Prototype` of a function's own declarator) or the tag
  * (`Members`) it belongs to, -1 otherwise. */
@datatype class CScope(val id: Z, val kind: CScopeKind.Type, val span: Span, val parent: Z, val owner: Z)

/** A declared name (§6.3). Spans:
  *  - `nameSpan`: the identifier (a tag's name; for an anonymous tag, its `struct`/`union`/`enum` keyword; for an
  *    anonymous member, the member's type);
  *  - `declSpan`: its own extent: the declarator with its initializer or bit width (one of several declarators of a
  *    declaration), a function definition's declarator through its body, a tag's specifier through its `}`;
  *  - `span`: the whole declaration, specifiers through `;` (or the body's `}`).
  * `sigSpanOpt` is a function's signature (its specifiers through its parameter list and what follows it before `;`
  * or the body), `bodySpanOpt` a function definition's body or a tag's member list (braces included).
  * `typeText` is a function's return type (its specifiers and the pointers before its name), and otherwise the declared
  * type (specifiers and declarator without the name), as written with spaces normalized; empty for tags, labels, and
  * enumerators. `storage` is the storage class as written (`static`, `extern`, `typedef`, `_Thread_local`, …, several
  * joined by a space); `qualifiers` the qualifiers and function specifiers (`const`, `volatile`, `inline`, …) and
  * `attributes` the attributes (`__attribute__((…))`, `[[…]]`, and macros taken as attributes, §6.2) as written.
  * `owner` is the tag of a field (an anonymous member's fields belong to the anonymous tag, which `ref` of the member
  * names), the enum of an enumerator, the function of a parameter, local, or label (a parameter of a function
  * pointer inside a declaration has none), and -1 otherwise. `ref` is the tag a declaration defines inline
  * (`struct T { … } x;`), or -1. `cond` is the innermost conditional branch of the name (§6.2); `uncertain` marks a
  * declaration recovery touched, or one the parser read across a conditional group it could not parse branch by
  * branch; `guessed` one that depends on a name taken as a type or a macro by guess; `ambiguous` one reading of a
  * construct that is also read another way under other conditions (`ambiguities`). */
@datatype class CSymbol(val id: Z,
                        val kind: CSymbolKind.Type,
                        val name: String,
                        val nameSpan: Span,
                        val declSpan: Span,
                        val span: Span,
                        val sigSpanOpt: Option[Span],
                        val bodySpanOpt: Option[Span],
                        val isDefinition: B,
                        val typeText: String,
                        val storage: String,
                        val qualifiers: ISZ[String],
                        val attributes: ISZ[String],
                        val hasInit: B,
                        val scope: Z,
                        val owner: Z,
                        val ref: Z,
                        val cond: CCond,
                        val uncertain: B,
                        val guessed: B,
                        val ambiguous: B) {

  @strictpure def isTag: B = kind == CSymbolKind.Struct || kind == CSymbolKind.Union || kind == CSymbolKind.Enum

  @strictpure def isFunctionDefinition: B = kind == CSymbolKind.Function && isDefinition
}

/** A construct read two ways because a name in it is a typedef only under some conditions (§6.2, joining typedef
  * state): `readings` are `declaration` and `expression` (a statement) or `cast` and `call`/`expression` (an
  * expression), the first under `typedefCond`, the second otherwise. The declaration reading's names are symbols
  * marked `ambiguous`. */
@datatype class CAmbiguity(val span: Span, val name: String, val nameSpan: Span, val typedefCond: String,
                           val readings: ISZ[String])

/** The final meaning of a name the parser met as a type without a definition in the file, or with one under some
  * conditions only (§6.2): its class at the end of the file (file scope), for `CondTypedef` the condition, and whether
  * that meaning rests on a guess (a name from an unseen header on some path). */
@datatype class CTypeName(val name: String, val cls: CNameClass.Type, val cond: String, val guessed: B)

/** The C symbol table of one file (§6.3; the requirements' `CFile`). */
@datatype class CIndex(val source: SourceText,
                       val tokens: CTokens,
                       val directives: CDirectives,
                       val symbols: ISZ[CSymbol],
                       val scopes: ISZ[CScope],
                       val ambiguities: ISZ[CAmbiguity],
                       val typeNames: ISZ[CTypeName],
                       val markers: ISZ[Marker],
                       val placeholders: ISZ[Placeholder],
                       val headers: ISZ[EditPolicyHeader],
                       val lexErrors: Z,
                       val directiveErrors: Z,
                       val parseErrors: Z,
                       /** opaque (macro invocations, conditional branches not parsed), recovered, and uncertain regions
                         * (§4, §10 criterion 2) */
                       val regions: ISZ[Region]) {

  @strictpure def errorCount: Z = lexErrors + directiveErrors + parseErrors

  @strictpure def includes: ISZ[CDirective] = directives.includes

  @strictpure def macros: ISZ[CDirective] = directives.macros

  /** the declarations at file scope (§6.3 items): functions, globals, typedefs, tags (with those defined inside other
    * tags, which C puts in the file scope), and damaged declarations, in source order */
  @memoize def items: ISZ[CSymbol] = {
    return for (s <- symbols if s.scope == 0 && (s.kind == CSymbolKind.Function || s.kind == CSymbolKind.Global ||
      s.kind == CSymbolKind.Typedef || s.isTag || s.kind == CSymbolKind.Error)) yield s
  }

  @memoize def byName: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.name.hash)
  }

  /** the symbols named `name` of the kinds `ok`, in source order */
  @pure def named(name: String, ok: CSymbolKind.Type => B @pure): ISZ[CSymbol] = {
    val r = Buffer.create[CSymbol]()
    val ix = byName
    var k = ix.first(name.hash)
    while (k >= 0) {
      val s = symbols(k)
      if (s.name == name && ok(s.kind)) {
        r.append(s)
      }
      k = ix.nexts(k)
    }
    return r.toIS
  }

  // (built once, so lookups do not scan: §4)
  @memoize def byOwner: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.owner)
  }

  /** the symbols owned by `owner` of the kinds `ok`, in source order */
  @pure def owned(owner: Z, ok: CSymbolKind.Type => B @pure): ISZ[CSymbol] = {
    val r = Buffer.create[CSymbol]()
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

  /** the functions named `name` at file scope: definitions and prototypes, conditional duplicates included */
  @pure def function(name: String): ISZ[CSymbol] = {
    return for (s <- named(name, (k: CSymbolKind.Type) => k == CSymbolKind.Function) if s.scope == 0) yield s
  }

  /** the function definitions named `name` at file scope */
  @pure def functionDefinition(name: String): ISZ[CSymbol] = {
    return for (s <- function(name) if s.isDefinition) yield s
  }

  /** the file-scope variables named `name` (definitions and `extern` declarations) */
  @pure def global(name: String): ISZ[CSymbol] = {
    return for (s <- named(name, (k: CSymbolKind.Type) => k == CSymbolKind.Global) if s.scope == 0) yield s
  }

  @pure def typedef(name: String): ISZ[CSymbol] = {
    return named(name, (k: CSymbolKind.Type) => k == CSymbolKind.Typedef)
  }

  /** the structs and unions with tag `tag` (definitions and forward declarations) */
  @pure def struct(tag: String): ISZ[CSymbol] = {
    return named(tag, (k: CSymbolKind.Type) => k == CSymbolKind.Struct || k == CSymbolKind.Union)
  }

  @pure def enumTag(tag: String): ISZ[CSymbol] = {
    return named(tag, (k: CSymbolKind.Type) => k == CSymbolKind.Enum)
  }

  /** the members of tag symbol `tagId` in source order; an anonymous struct or union member contributes its own
    * members (C11 anonymous members), and the member itself is not listed, nor is an unnamed bit field */
  @pure def membersOf(tagId: Z): ISZ[CSymbol] = {
    val r = Buffer.create[CSymbol]()
    def rec(t: Z, depth: Z): Unit = {
      for (s <- owned(t, (k: CSymbolKind.Type) => k == CSymbolKind.Field || k == CSymbolKind.Enumerator)) {
        if (s.name == "" && s.ref >= 0 && depth < 64) {
          rec(s.ref, depth + 1)
        } else if (s.name != "") {
          r.append(s)
        }
      }
    }
    rec(tagId, 0)
    return r.toIS
  }

  /** the fields of each struct or union with tag `owner` (each definition is a candidate) */
  @pure def fields(owner: String): ISZ[(CSymbol, ISZ[CSymbol])] = {
    return for (t <- struct(owner) if t.bodySpanOpt.nonEmpty) yield (t, membersOf(t.id))
  }

  @pure def field(owner: String, name: String): ISZ[(CSymbol, CSymbol)] = {
    val r = Buffer.create[(CSymbol, CSymbol)]()
    for (p <- fields(owner); f <- p._2 if f.name == name) {
      r.append((p._1, f))
    }
    return r.toIS
  }

  /** the parameters of function symbol `functionId`, in order */
  @pure def parameters(functionId: Z): ISZ[CSymbol] = {
    return owned(functionId, (k: CSymbolKind.Type) => k == CSymbolKind.Param)
  }

  /** the local declarations of function symbol `functionId` (those in `for` heads and statement expressions
    * included), in source order */
  @pure def locals(functionId: Z): ISZ[CSymbol] = {
    return owned(functionId, (k: CSymbolKind.Type) => k == CSymbolKind.Local)
  }

  /** the symbols named `name` visible in scope `scopeId`: those of the innermost scope out from it that declares
    * the name (all of them: duplicates and conditional candidates), tags excluded (another name space) */
  @pure def bindings(scopeId: Z, name: String): ISZ[CSymbol] = {
    val all = named(name, (k: CSymbolKind.Type) => !(k == CSymbolKind.Struct || k == CSymbolKind.Union ||
      k == CSymbolKind.Enum || k == CSymbolKind.Field || k == CSymbolKind.Label))
    var sc = scopeId
    while (sc >= 0) {
      val here: ISZ[CSymbol] = for (s <- all if s.scope == sc) yield s
      if (here.nonEmpty) {
        return here
      }
      sc = scopes(sc).parent
    }
    return ISZ()
  }

  @memoize def extents: SpanTree = {
    return SpanTree.create(for (s <- symbols) yield s.declSpan)
  }

  @memoize def scopeTree: SpanTree = {
    return SpanTree.create(for (s <- scopes) yield s.span)
  }

  /** the innermost symbol whose own extent (`declSpan`) contains `offset` */
  @pure def symbolAt(offset: Z): Option[CSymbol] = {
    val k = extents.innermost(offset)
    return if (k < 0) None() else Some(symbols(k))
  }

  /** the innermost scope containing `offset` (the file scope outside all others) */
  @pure def scopeAt(offset: Z): CScope = {
    val k = scopeTree.innermost(offset)
    return if (k < 0) scopes(0) else scopes(k)
  }

  @strictpure def allSymbols: ISZ[CSymbol] = symbols
}
