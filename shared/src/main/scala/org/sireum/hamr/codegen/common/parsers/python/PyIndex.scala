// #Sireum
package org.sireum.hamr.codegen.common.parsers.python

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{EditPolicyHeader, Marker, Placeholder, Region, SourceText, Span}
import org.sireum.hamr.codegen.common.parsers.rust.{ChainIndex, SpanTree}

@enum object PySymbolKind {
  /** `import a.b as c`: one symbol per name; `name` is the name it binds (`c`, or `a` for `import a.b`) */
  "Import"
  /** `from .x import y as z`: one symbol per name (`*` included); `name` is the name it binds (`z`, or `y`) */
  "ImportFrom"
  "Class"
  /** a function or method (`def`, `async def`); a method is a function whose owner is a class */
  "Function"
  "Parameter"
  /** a module- or class-level assignment target (`a = …`, `a, b = …`, `a: T = …`, `a: T`); one symbol per name */
  "Assignment"
  /** an instance attribute: a target `self.<name>` assigned (`=`, or annotated) in a method; its owner the method */
  "Attribute"
  /** a name of a `global` statement */
  "Global"
  /** a name of a `nonlocal` statement */
  "Nonlocal"
  /** `type X = …` (3.12) */
  "TypeAlias"
  /** a damaged statement, kept with its span */
  "Error"
}

@enum object PyParamKind {
  /** before a `/` */
  "PositionalOnly"
  "Normal"
  /** `*args` */
  "VarPositional"
  /** after a `*` or `*args` */
  "KeywordOnly"
  /** `**kwargs` */
  "VarKeyword"
}

/** One declaration of a Python file (`RobustParsers-requirements.md` §7.3). `name` is as written; `nameSpan` its span;
  * `span` the whole declaration: a class or function from `class`/`def` (`async` included; its decorators are not in
  * it, as in CPython's AST) through the last token of its body, a parameter from its `*` or name through its default,
  * an import, assignment, attribute, `global`, `nonlocal`, or type alias its whole statement. `headerSpan` is a class's
  * or function's header (through its `:`), else `span`. `owner` is the class or function it is declared in (-1 for the
  * module): a method's class, a parameter's function, an attribute's method. `decorators` are the spans of a class's or
  * function's decorator expressions (after `@`). `bases` and `keywords` are a class's arguments as written (positional
  * ones and `*x`; `k=v` and `**x`); `module` an import's module (`a.b`, `..x`, `.`); `target` what an import names
  * (`a.b` for `import a.b as c`, `y` for `from x import y as z`); `paramKind` a parameter's kind; `annotation` a
  * parameter's or annotated assignment's annotation as written (empty if none); `default` a parameter's default;
  * `returns` a function's return annotation; `isAsync` an `async def`; `docSpanOpt` a class's or function's docstring
  * (its string tokens; the module's is `PyIndex.moduleDocSpanOpt`); `uncertain` marks a declaration recovery touched
  * (inside a block whose header or indentation was damaged). */
@datatype class PySymbol(val id: Z,
                         val kind: PySymbolKind.Type,
                         val name: String,
                         val nameSpan: Span,
                         val span: Span,
                         val headerSpan: Span,
                         val owner: Z,
                         val decorators: ISZ[Span],
                         val bases: ISZ[String],
                         val keywords: ISZ[String],
                         val module: String,
                         val target: String,
                         val paramKind: PyParamKind.Type,
                         val annotation: String,
                         val default: String,
                         val returns: String,
                         val isAsync: B,
                         val docSpanOpt: Option[Span],
                         val uncertain: B)

@enum object PyStmtKind {
  "Expr"
  "Assign"
  "AugAssign"
  "AnnAssign"
  "Import"
  "ImportFrom"
  "Global"
  "Nonlocal"
  "Pass"
  "Break"
  "Continue"
  "Return"
  "Raise"
  "Del"
  "Assert"
  "TypeAlias"
  "If"
  "Elif"
  "Else"
  "For"
  "While"
  "Try"
  "Except"
  "Finally"
  "With"
  "FunctionDef"
  "ClassDef"
  "Match"
  "Case"
  /** a damaged statement */
  "Error"
}

/** One statement (§7.3: statement structure is parsed, expressions stay opaque). `span` is the statement through the
  * last token of its body (a compound statement's clauses, `elif`/`else`/`except`/`finally`/`case`, are statements of
  * their own, siblings in the same block); `headerSpan` a compound statement's header through its `:`, else `span`;
  * `parent` the statement whose body holds it (-1 at module level); `symbol` the class or function it defines (-1 if
  * none). */
@datatype class PyStmt(val kind: PyStmtKind.Type,
                       val span: Span,
                       val headerSpan: Span,
                       val parent: Z,
                       val symbol: Z)

/** The Python symbol table of one file (§7.3). Lookups return candidates in source order (duplicates included: §4). */
@datatype class PyIndex(val source: SourceText,
                        val tokens: PyTokens,
                        val symbols: ISZ[PySymbol],
                        val statements: ISZ[PyStmt],
                        val moduleDocSpanOpt: Option[Span],
                        val regions: ISZ[Region],
                        val markers: ISZ[Marker],
                        val placeholders: ISZ[Placeholder],
                        val headers: ISZ[EditPolicyHeader],
                        val lexErrors: Z,
                        val parseErrors: Z) {

  @strictpure def errorCount: Z = lexErrors + parseErrors

  @memoize def byName: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.name.hash)
  }

  @memoize def byOwner: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.owner)
  }

  /** the symbols named `name` of the kinds `ok`, in source order */
  @pure def named(name: String, ok: PySymbolKind.Type => B @pure): ISZ[PySymbol] = {
    val r = Buffer.create[PySymbol]()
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

  /** the symbols owned by `owner` (-1: the module) of the kinds `ok`, in source order */
  @pure def owned(owner: Z, ok: PySymbolKind.Type => B @pure): ISZ[PySymbol] = {
    val r = Buffer.create[PySymbol]()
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

  /** every class, nested ones included */
  @pure def classes: ISZ[PySymbol] = {
    return for (s <- symbols if s.kind == PySymbolKind.Class) yield s
  }

  /** the classes named `name` (nested ones included) */
  @pure def classNamed(name: String): ISZ[PySymbol] = {
    return named(name, (k: PySymbolKind.Type) => k == PySymbolKind.Class)
  }

  /** the methods of class `classId` */
  @pure def methods(classId: Z): ISZ[PySymbol] = {
    return owned(classId, (k: PySymbolKind.Type) => k == PySymbolKind.Function)
  }

  /** the methods of class `classId` named `name` (all candidates: a property's getter and setter, conditional
    * definitions) */
  @pure def method(classId: Z, name: String): ISZ[PySymbol] = {
    return for (m <- methods(classId) if m.name == name) yield m
  }

  /** the dotted path of symbol `id` through its owners (`A.m`, `f.g`) */
  @pure def pathOf(id: Z): String = {
    var parts = ISZ[String]()
    var k = id
    var n: Z = 0
    while (k >= 0 && n < 256) {
      parts = symbols(k).name +: parts
      k = symbols(k).owner
      n = n + 1
    }
    return st"${(parts, ".")}".render
  }

  /** the functions and methods whose dotted path (`f`, `A.m`, `f.g`, `A.B.m`) is `path` */
  @pure def function(path: String): ISZ[PySymbol] = {
    val parts = ops.StringOps(path).split((c: C) => c == '.')
    if (parts.isEmpty) {
      return ISZ()
    }
    return for (f <- named(parts(parts.size - 1), (k: PySymbolKind.Type) => k == PySymbolKind.Function)
                if pathOf(f.id) == path) yield f
  }

  /** the parameters of function `functionId`, in order */
  @pure def parameters(functionId: Z): ISZ[PySymbol] = {
    return owned(functionId, (k: PySymbolKind.Type) => k == PySymbolKind.Parameter)
  }

  /** the instance attributes of class `classId`: the `self.<name>` targets assigned in its methods, in source order
    * (a name assigned in several places once per assignment) */
  @pure def attributes(classId: Z): ISZ[PySymbol] = {
    val r = Buffer.create[PySymbol]()
    for (m <- methods(classId); a <- owned(m.id, (k: PySymbolKind.Type) => k == PySymbolKind.Attribute)) {
      r.append(a)
    }
    return r.toIS
  }

  /** the class-level assignments of class `classId` */
  @pure def classVariables(classId: Z): ISZ[PySymbol] = {
    return owned(classId, (k: PySymbolKind.Type) => k == PySymbolKind.Assignment)
  }

  /** every import (`import` and `from … import`), nested ones included */
  @pure def imports: ISZ[PySymbol] = {
    return for (s <- symbols if s.kind == PySymbolKind.Import || s.kind == PySymbolKind.ImportFrom) yield s
  }

  @memoize def extents: SpanTree = {
    return SpanTree.create(for (s <- symbols) yield s.span)
  }

  @memoize def nameExtents: SpanTree = {
    return SpanTree.create(for (s <- symbols) yield s.nameSpan)
  }

  @memoize def bySpan: ChainIndex = {
    return ChainIndex.create(for (s <- symbols) yield s.span.hash)
  }

  /** the declarations at `offset` (§4: candidates, never a silent choice; Codex p7a #2): the one whose name holds it,
    * else those whose span is the innermost holding it (several when one statement declares several names: `import a,
    * b`, `x, y = …`, `a = b = 0`), in source order */
  @pure def symbolsAt(offset: Z): ISZ[PySymbol] = {
    val n = nameExtents.innermost(offset)
    if (n >= 0) {
      return ISZ(symbols(n))
    }
    val k = extents.innermost(offset)
    if (k < 0) {
      return ISZ()
    }
    val sp = symbols(k).span
    val r = Buffer.create[PySymbol]()
    val ix = bySpan
    var j = ix.first(sp.hash)
    while (j >= 0) {
      if (symbols(j).span == sp) {
        r.append(symbols(j))
      }
      j = ix.nexts(j)
    }
    return r.toIS
  }

  /** the declaration at `offset` when there is exactly one (`symbolsAt`); none when there are none or several */
  @pure def symbolAt(offset: Z): Option[PySymbol] = {
    val c = symbolsAt(offset)
    return if (c.size == 1) Some(c(0)) else None()
  }

  @strictpure def allSymbols: ISZ[PySymbol] = symbols
}
