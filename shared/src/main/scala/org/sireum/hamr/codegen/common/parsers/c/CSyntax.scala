// #Sireum
package org.sireum.hamr.codegen.common.parsers.c

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{ParserLimits, Region, RegionKind, SourceText, Span}
import org.sireum.message.Reporter

/** Where a list of declarations or statements is parsed (and where a conditional group can be parsed branch by branch) */
@enum object CCtx {
  "File"
  /** the declarations of `extern "C" { … }` */
  "Linkage"
  "Members"
  "Block"
  "Enumerators"
}

/** Where specifiers are read; it decides how an unknown name is guessed (§6.2) */
@enum object CSpecCtx {
  "Decl"
  "Param"
  "TypeName"
}

/** A parsed declarator: `nameTok` is the index of its identifier (-1 for an abstract one); its tokens run from
  * `startTok` to `endTok` (exclusive), the pointer part before the name to `ptrEndTok`. `isFn`: it declares a
  * function, whose own parameters are `params` in prototype scope `protoScope`, written in the tokens from
  * `paramsStart` to `paramsEnd` (exclusive; -1 when none). */
@datatype class CDeclr(val name: String,
                       val nameTok: Z,
                       val startTok: Z,
                       val endTok: Z,
                       val ptrEndTok: Z,
                       val isFn: B,
                       val params: ISZ[Z],
                       val protoScope: Z,
                       val hasPointer: B,
                       val hasSuffix: B,
                       val paramsStart: Z,
                       val paramsEnd: Z)

/** Parsed declaration specifiers: the storage class words, qualifiers and function specifiers, attributes, and the
  * type words as written; `tagId` is the symbol of a tag they define (or -1), `tagRef` the token of a `struct T`
  * reference without a body (or -1); `guessed`: a name in them was taken as a type or a macro by guess. */
@datatype class CSpecs(val startTok: Z,
                       val storage: ISZ[String],
                       val quals: ISZ[String],
                       val attrs: ISZ[String],
                       val typeWords: ISZ[String],
                       val hasType: B,
                       val tagId: Z,
                       val tagRef: Z,
                       val tagKind: String,
                       val guessed: B,
                       val any: B) {

  @strictpure def isTypedef: B = ops.ISZOps(storage).contains("typedef")
}

/** A point to return to in a tentative parse */
@datatype class CMark(val tags: Z,
                      val tagMarks: Z,
                      val pos: Z,
                      val lastEnd: Z,
                      val lastTok: Z,
                      val limit: Z,
                      val cut: B,
                      val depth: Z,
                      val fbSeen: Z,
                      val guessNote: B,
                      val protoMacro: B,
                      val enumOwner: Z,
                      val lastMacroCall: Z,
                      val names: Z,
                      val syms: Z,
                      val scopes: Z,
                      val scopeMarks: Z,
                      val errs: Z,
                      val regions: Z,
                      val ambs: Z,
                      val trail: Z,
                      val scope: Z,
                      val fn: Z)

/** The C parser (`RobustParsers-requirements.md` §6): declarations, statements, and expressions of C17 with the GNU
  * extensions of §6.2, read without preprocessing, into the §6.3 symbol table (`CIndex`).
  *
  * Recovery envelope (§4). A damaged declaration or statement is skipped to the next `;` at its own nesting level, past a
  * brace group that starts in it, or up to a closer of the construct around it (`sync`), and recorded as a recovered
  * region; a list (file, `extern "C"`, members, block, enumerators) then goes on with its next item, and every item
  * after it is read as before (a stray `)` or `]` between items is reported and skipped: only `}` ends a list in
  * braces). That holds while the damage is lexically closed (the lexer ends no comment, string, or
  * character literal past it) and the braces around the item still balance. An unterminated comment or literal, or a
  * missing or extra brace, changes what the rest of the file is: the parser still ends, the token stream stays
  * lossless, the damage is reported, and every symbol of the damaged item and of anything read into it is marked
  * uncertain. Deeper nesting than `ParserLimits.maxNesting` is reported and skipped as one opaque region. Conditional
  * groups have their own envelope: a group is read branch by branch only when each branch is a whole list of items;
  * otherwise one branch is read with the source around it (`fallback`), and what was read across it is uncertain. A
  * construct damaged at its end (a missing `;`) right before a group can read into the group (C lets a group continue
  * a declaration), which then joins the damage: read with fallback, uncertain.
  *
  * Macros used as syntax (§6.2). An unknown name the file defines as a macro is read by its definition first
  * (`macroRoleOf`): one expanding to nothing, qualifiers, storage classes or attributes is an attribute of the
  * declaration around it, one expanding to a type is a type; other names are read by their spelling and position, and
  * what depends on such a reading is marked guessed. Tags are scoped like typedef names: a tag declared on some paths
  * through a conditional group only is declared again by a later mention (on the other paths), and a parameter list's
  * tags stay visible in the body of its function definition. */
object CSyntax {

  val kind: String = "CParser"

  val undecided: Z = -9
  val independent: Z = -1
  val takeNone: Z = -2

  @strictpure def isStorage(s: String): B =
    s == "typedef" || s == "extern" || s == "static" || s == "auto" || s == "register" ||
      s == "_Thread_local" || s == "__thread" || s == "thread_local" || s == "constexpr"

  @strictpure def isQualifier(s: String): B =
    s == "const" || s == "volatile" || s == "restrict" || s == "__restrict" || s == "__restrict__" ||
      s == "__const" || s == "__const__" || s == "__volatile" || s == "__volatile__" || s == "_Nonnull" ||
      s == "_Nullable" || s == "_Null_unspecified" || s == "__unaligned"

  @pure def isFuncSpec(s: String): B = {
    return s == "inline" || s == "__inline" || s == "__inline__" || s == "_Noreturn" || s == "noreturn"
  }

  @strictpure def isTypeKeyword(s: String): B =
    s == "void" || s == "char" || s == "short" || s == "int" || s == "long" || s == "float" || s == "double" ||
      s == "signed" || s == "unsigned" || s == "_Bool" || s == "_Complex" || s == "__complex__" || s == "_Imaginary" ||
      s == "__int128" || s == "__signed" || s == "__signed__" || s == "__unsigned" || s == "_Float16" ||
      s == "_Float32" || s == "_Float64" || s == "_Float128" || s == "_Float32x" || s == "_Float64x" ||
      s == "__float128" || s == "__fp16" || s == "_Decimal32" || s == "_Decimal64" || s == "_Decimal128" ||
      s == "__auto_type" || s == "__builtin_va_list" || s == "_BitInt"

  @strictpure def isTagKeyword(s: String): B =
    s == "struct" || s == "union" || s == "enum"

  @strictpure def isAttrKeyword(s: String): B =
    s == "__attribute__" || s == "__attribute" || s == "__declspec"

  @strictpure def isAsm(s: String): B =
    s == "asm" || s == "__asm" || s == "__asm__"

  @strictpure def isTypeof(s: String): B =
    s == "typeof" || s == "__typeof" || s == "__typeof__" || s == "typeof_unqual" || s == "__typeof_unqual__"

  @strictpure def isAlignas(s: String): B =
    s == "_Alignas" || s == "alignas"

  /** the words that are never an ordinary identifier */
  @pure def isKeyword(s: String): B = {
    return isStorage(s) || isQualifier(s) || isFuncSpec(s) || isTypeKeyword(s) || isTagKeyword(s) ||
      isAttrKeyword(s) || isAsm(s) || isTypeof(s) || isAlignas(s) || s == "_Atomic" || s == "if" || s == "else" ||
      s == "while" || s == "for" || s == "do" || s == "switch" || s == "case" || s == "default" || s == "break" ||
      s == "continue" || s == "return" || s == "goto" || s == "sizeof" || s == "_Alignof" || s == "alignof" ||
      s == "__alignof__" || s == "__alignof" || s == "_Generic" || s == "_Static_assert" || s == "static_assert" ||
      s == "__extension__" || s == "__label__" || s == "__real__" || s == "__imag__"
  }

  /** spelled like a macro: no lower-case letter, and at least one upper-case one */
  @pure def isMacroCase(s: String): B = {
    var upper = F
    for (c <- conversions.String.toCis(s)) {
      if ('a' <= c && c <= 'z') {
        return F
      }
      if ('A' <= c && c <= 'Z') {
        upper = T
      }
    }
    return upper
  }

  @strictpure def isAssignOp(p: String): B =
    p == "=" || p == "+=" || p == "-=" || p == "*=" || p == "/=" || p == "%=" || p == "<<=" || p == ">>=" ||
      p == "&=" || p == "^=" || p == "|="

  /** the precedence of binary operator `p` (higher binds tighter), -1 if it is none */
  @pure def prec(p: String): Z = {
    p match {
      case "||" => return 1
      case "&&" => return 2
      case "|" => return 3
      case "^" => return 4
      case "&" => return 5
      case "==" => return 6
      case "!=" => return 6
      case "<" => return 7
      case ">" => return 7
      case "<=" => return 7
      case ">=" => return 7
      case "<<" => return 8
      case ">>" => return 8
      case "+" => return 9
      case "-" => return 9
      case "*" => return 10
      case "/" => return 10
      case "%" => return 10
      case _ => return -1
    }
  }

  /** the logical spelling of punctuation, digraphs as their usual form */
  @pure def canon(p: String): String = {
    p match {
      case "<:" => return "["
      case ":>" => return "]"
      case "<%" => return "{"
      case "%>" => return "}"
      case "%:" => return "#"
      case "%:%:" => return "##"
      case _ => return p
    }
  }

  /** What a macro the file defines stands for where a declaration is read (§6.2 macros used as syntax), from its
    * replacement list `text`: (`empty`, "") when it expands to nothing; (`attr`, "") when it expands to qualifiers,
    * storage classes, function specifiers and attributes only (a prefix or suffix of a declaration, never its type or
    * name); (`comma`, "") when it expands to `,` and more (arguments or elements after an expression: lwIP's
    * `WRITE_DELAYED`); (`type`, "") for an
    * object-like macro whose expansion starts with a type; (`alias`, `w`) for an object-like macro that expands to the
    * one name `w` (a type when `w` is one); (`other`, "") otherwise (an expression, a declaration, …: the spelling
    * heuristics decide). */
  @pure def macroRoleOf(isFunctionLike: B, text: String): (String, String) = {
    val cs = conversions.String.toCis(text)
    @strictpure def isIdStart(c: C): B = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c == '_'
    @strictpure def isIdPart(c: C): B = isIdStart(c) || ('0' <= c && c <= '9')
    var i: Z = 0
    var words: Z = 0
    while (T) {
      while (i < cs.size && (cs(i) == ' ' || cs(i) == '\t')) {
        i = i + 1
      }
      if (i >= cs.size) {
        return if (words == 0) ("empty", "") else ("attr", "")
      }
      if (cs(i) == '[' && i + 1 < cs.size && cs(i + 1) == '[') {
        return ("attr", "")
      }
      if (cs(i) == ',' && words == 0) {
        return ("comma", "")
      }
      if (!isIdStart(cs(i))) {
        return ("other", "")
      }
      val b = i
      while (i < cs.size && isIdPart(cs(i))) {
        i = i + 1
      }
      val w = conversions.String.fromCis(ops.ISZOps(cs).slice(b, i))
      words = words + 1
      if (w == "typedef") {
        return ("other", "")
      } else if (isQualifier(w) || isFuncSpec(w) || isStorage(w) || w == "__extension__") {
        // (more words may follow)
      } else if (isAttrKeyword(w) || isAsm(w) || isAlignas(w)) {
        return ("attr", "")
      } else if (isTypeKeyword(w) || isTagKeyword(w) || isTypeof(w) || w == "_Atomic" ||
        ops.ISZOps(CTypeNames.standard).contains(w)) {
        return if (isFunctionLike) ("other", "") else ("type", "")
      } else if (!isFunctionLike && words == 1 && !isKeyword(w)) {
        var j = i
        while (j < cs.size && (cs(j) == ' ' || cs(j) == '\t')) {
          j = j + 1
        }
        return if (j >= cs.size) ("alias", w) else ("other", "")
      } else {
        return ("other", "")
      }
    }
    return ("other", "")
  }

  /** `c` in a canonical spelling: its preprocessing tokens without the space between them except between two words
    * (so `defined X` and `definedX` stay apart), `defined X` written `defined(X)`, and without parentheses around all
    * of it (one pass) */
  @pure def condNorm(c: String): String = {
    val cs = conversions.String.toCis(c)
    @strictpure def isWordC(ch: C): B = ('a' <= ch && ch <= 'z') || ('A' <= ch && ch <= 'Z') || ('0' <= ch && ch <= '9') ||
      ch == '_' || ch == '.'
    // the tokens: words (identifiers and numbers) and punctuators (two-character operators kept whole)
    val toks = Buffer.create[String]()
    val isWord = Buffer.create[B]()
    var i: Z = 0
    while (i < cs.size) {
      val ch = cs(i)
      if (ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r') {
        i = i + 1
      } else if (isWordC(ch)) {
        val b = i
        while (i < cs.size && isWordC(cs(i))) {
          i = i + 1
        }
        toks.append(conversions.String.fromCis(ops.ISZOps(cs).slice(b, i)))
        isWord.append(T)
      } else {
        val two: B = i + 1 < cs.size && ((ch == '&' && cs(i + 1) == '&') || (ch == '|' && cs(i + 1) == '|') ||
          (cs(i + 1) == '=' && (ch == '=' || ch == '!' || ch == '<' || ch == '>')) || (ch == '<' && cs(i + 1) == '<') ||
          (ch == '>' && cs(i + 1) == '>'))
        val n: Z = if (two) 2 else 1
        toks.append(conversions.String.fromCis(ops.ISZOps(cs).slice(i, i + n)))
        isWord.append(F)
        i = i + n
      }
    }
    // `defined X` as `defined(X)`
    val t2 = Buffer.create[String]()
    val w2 = Buffer.create[B]()
    var k: Z = 0
    while (k < toks.size) {
      if (toks.data(k) == "defined" && k + 1 < toks.size && isWord.data(k + 1)) {
        t2.append("defined")
        w2.append(T)
        t2.append("(")
        w2.append(F)
        t2.append(toks.data(k + 1))
        w2.append(T)
        t2.append(")")
        w2.append(F)
        k = k + 2
      } else {
        t2.append(toks.data(k))
        w2.append(isWord.data(k))
        k = k + 1
      }
    }
    // the parentheses around all of it: each `(` matched once, then stripped from both ends while they match
    val n = t2.size
    val matchOf = MSZ.create[Z](n, -1)
    val stack = Buffer.create[Z]()
    var j: Z = 0
    while (j < n) {
      if (t2.data(j) == "(") {
        stack.append(j)
      } else if (t2.data(j) == ")" && stack.size > 0) {
        matchOf(stack.data(stack.size - 1)) = j
        stack.len = stack.size - 1
      }
      j = j + 1
    }
    var lo: Z = 0
    var hi: Z = n - 1
    while (lo < hi && t2.data(lo) == "(" && matchOf(lo) == hi) {
      lo = lo + 1
      hi = hi - 1
    }
    val out = Buffer.create[String]()
    var q = lo
    while (q <= hi) {
      if (q > lo && w2.data(q) && w2.data(q - 1)) {
        out.append(" ")
      }
      out.append(t2.data(q))
      q = q + 1
    }
    return st"${(out.toIS, "")}".render
  }

  /** the operands of the top-level `op` (`&&` or `||`) of normalized `c` (`c` itself when there is none) */
  @pure def condSplit(c: String, op: C): ISZ[String] = {
    val cs = conversions.String.toCis(c)
    var r = ISZ[String]()
    var d: Z = 0
    var b: Z = 0
    var i: Z = 0
    while (i < cs.size) {
      val ch = cs(i)
      if (ch == '(') {
        d = d + 1
      } else if (ch == ')') {
        d = d - 1
      } else if (d == 0 && ch == op && i + 1 < cs.size && cs(i + 1) == op) {
        r = r :+ condNorm(conversions.String.fromCis(ops.ISZOps(cs).slice(b, i)))
        b = i + 2
        i = i + 1
      }
      i = i + 1
    }
    return r :+ condNorm(conversions.String.fromCis(ops.ISZOps(cs).slice(b, cs.size)))
  }

  /** normalized `c` has `ch` outside parentheses */
  @pure def condHasTop(c: String, ch: C): B = {
    var d: Z = 0
    for (x <- conversions.String.toCis(c)) {
      if (x == '(') {
        d = d + 1
      } else if (x == ')') {
        d = d - 1
      } else if (d == 0 && x == ch) {
        return T
      }
    }
    return F
  }

  /** the conjuncts normalized `c` certainly implies: its top-level `&&` operands, and `!a`, `!b` for `!(a || b)`,
    * recursively (a condition with a top-level `||` is one conjunct) */
  @pure def condConjuncts(c: String, depth: Z): ISZ[String] = {
    if (depth > 8) {
      return ISZ(c)
    }
    // (`||` binds weaker than `&&`: `A || B && C` is one disjunction, which implies none of its parts; `?:` and `,`
    // bind weaker still: a condition with one at its top level is one opaque conjunct)
    if (condSplit(c, '|').size > 1 || condHasTop(c, '?') || condHasTop(c, ',')) {
      return ISZ(c)
    }
    val ands = condSplit(c, '&')
    if (ands.size > 1) {
      var r = ISZ[String]()
      for (a <- ands) {
        r = r ++ condConjuncts(a, depth + 1)
      }
      return r
    }
    val so = ops.StringOps(c)
    if (so.startsWith("!") && condNorm(so.substring(1, so.size)) != so.substring(1, so.size)) {
      // `!( … )`
      val inner = condNorm(so.substring(1, so.size))
      val ors = condSplit(inner, '|')
      if (ors.size > 1) {
        var r = ISZ[String]()
        for (o <- ors) {
          r = r ++ condConjuncts(condNot(o), depth + 1)
        }
        return r
      }
      if (condSplit(inner, '&').size == 1) {
        return ISZ(condNot(inner))
      }
    }
    return ISZ(c)
  }

  /** `!c` for normalized `c`, normalized (`!!a` is `a`) */
  @pure def condNot(c: String): String = {
    val so = ops.StringOps(c)
    if (condSplit(c, '&').size == 1 && condSplit(c, '|').size == 1) {
      if (so.startsWith("!")) {
        val rest = condNorm(so.substring(1, so.size))
        if (condSplit(rest, '&').size == 1 && condSplit(rest, '|').size == 1) {
          return rest
        }
      }
      return st"!$c".render
    }
    return st"!($c)".render
  }

  /** a path with condition `m` certainly has condition `t` (both as `#if` conditions are written): `t` itself, or some
    * top-level `||` operand of `t` with all its conjuncts, is among the conjuncts `m` implies (`condConjuncts`);
    * syntactic, so `F` means only "not shown" */
  @pure def condImplies(m: String, t: String): B = {
    val mc = condConjuncts(condNorm(m), 0)
    val tn = condNorm(t)
    if (ops.ISZOps(mc).contains(tn)) {
      return T
    }
    if (condHasTop(tn, '?') || condHasTop(tn, ',')) {
      // (`A ? B : C || D` is no disjunction of `D` and more)
      return F
    }
    for (d <- condSplit(tn, '|')) {
      if (ops.ISZOps(condConjuncts(d, 0)).forall((x: String) => ops.ISZOps(mc).contains(x))) {
        return T
      }
    }
    return F
  }

  /** `c` or a branch around it is `#if 0` in `dirs` */
  @pure def inZeroBranchOf(dirs: CDirectives, c: CCond): B = {
    var d = c
    var n: Z = 0
    while (!d.isNone && n < 100000) {
      if (d.branch >= 0) {
        val own = dirs.groups(d.group).branches(d.branch).own
        if (own == "0" || own == "(0)") {
          return T
        }
      }
      d = dirs.groups(d.group).parent
      n = n + 1
    }
    return F
  }

  /** Parses C (§6) into its symbol table. Never halts; errors go to `reporter` (the first `maxReported`, all are
    * counted). */
  def parse(source: SourceText, reporter: Reporter): CIndex = {
    val lr = Reporter.create
    val toks = CLexer.lex(source, lr)
    val dr = Reporter.create
    val dirs = CDirectives.build(toks, dr)
    reporter.reports(lr.messages)
    reporter.reports(dr.messages)
    val p = CSyntaxParser.create(toks, dirs, ParserLimits.default)
    p.translationUnit()
    val max = ParserLimits.default.maxReported
    var k: Z = 0
    while (k < p.errs.size && k < max) {
      reporter.error(Some(source.pos(p.errs.data(k)._1)), kind, p.errs.data(k)._2)
      k = k + 1
    }
    if (p.errs.size > max) {
      reporter.error(None(), kind, s"More than $max parse errors; the rest are only counted")
    }
    val meta = CMeta.scan(toks, Reporter.create)
    val typeNames = Buffer.create[CTypeName]()
    var n: Z = 0
    while (n < p.names.names.size) {
      val e = p.names.top.data(n)
      if (e >= 0 && (p.names.eClass.data(e) == CNameClass.Guess || p.names.eClass.data(e) == CNameClass.CondTypedef)) {
        typeNames.append(CTypeName(name = p.names.names.data(n), cls = p.names.eClass.data(e), cond = p.names.eCond.data(e),
          guessed = p.names.eGuess.data(e)))
      }
      n = n + 1
    }
    return CIndex(source = source, tokens = toks, directives = dirs, symbols = p.syms.toIS, scopes = p.scopes.toIS,
      ambiguities = p.ambs.toIS, typeNames = typeNames.toIS, markers = meta.markers, placeholders = meta.placeholders,
      headers = meta.headers, lexErrors = toks.errorCount, directiveErrors = dr.errors.size, parseErrors = p.errs.size,
      regions = p.regions.toIS)
  }
}

object CSyntaxParser {

  def create(toks: CTokens, dirs: CDirectives, limits: ParserLimits): CSyntaxParser = {
    val ts = toks.tokens
    val n = ts.size
    val groups = dirs.groups
    val gFirst = MSZ.create[Z](n + 1, -1)
    val gNext = MSZ.create[Z](groups.size, -1)
    val decision = MSZ.create[Z](groups.size, CSyntax.undecided)
    // flat branch ids
    val base = MSZ.create[Z](groups.size + 1, 0)
    var g: Z = 0
    while (g < groups.size) {
      base(g + 1) = base(g) + groups(g).branches.size
      g = g + 1
    }
    val flatGroup = MSZ.create[Z](base(groups.size), 0)
    val flatBranch = MSZ.create[Z](base(groups.size), 0)
    val tokBranch = MSZ.create[Z](n + 1, -1)
    g = 0
    while (g < groups.size) {
      var j: Z = 0
      while (j < groups(g).branches.size) {
        flatGroup(base(g) + j) = g
        flatBranch(base(g) + j) = j
        j = j + 1
      }
      g = g + 1
    }
    // each token's innermost branch, in one sweep over the branches by start (an enclosing group's first: it has the lower
    // number); branches nest properly, and a stack holds the open ones
    val nb = base(groups.size)
    val ids = MSZ.create[Z](nb, 0)
    var q: Z = 0
    while (q < nb) {
      ids(q) = q
      q = q + 1
    }
    // (immutable copies for the comparison function)
    val idsI: ISZ[Z] = ids.toIS
    val fg: ISZ[Z] = flatGroup.toIS
    val fb: ISZ[Z] = flatBranch.toIS
    @strictpure def startOf(x: Z): Z = groups(fg(x)).branches(fb(x)).tokStart
    val byStart: ISZ[Z] = ops.ISZOps(idsI).sortWith((x: Z, y: Z) => startOf(x) < startOf(y) ||
      (startOf(x) == startOf(y) && fg(x) < fg(y)))
    val open = MSZ.create[Z](nb + 1, 0)
    var depthB: Z = 0
    var f: Z = 0
    var k: Z = 0
    while (k < n) {
      while (depthB > 0 && groups(flatGroup(open(depthB - 1))).branches(flatBranch(open(depthB - 1))).tokEnd <= k) {
        depthB = depthB - 1
      }
      while (f < nb && startOf(byStart(f)) <= k) {
        val b = groups(flatGroup(byStart(f))).branches(flatBranch(byStart(f)))
        if (b.tokEnd > k) {
          // close the open branches this one is not inside (a sibling's end at its start)
          while (depthB > 0 && groups(flatGroup(open(depthB - 1))).branches(flatBranch(open(depthB - 1))).tokEnd <= b.tokStart) {
            depthB = depthB - 1
          }
          open(depthB) = byStart(f)
          depthB = depthB + 1
        }
        f = f + 1
      }
      tokBranch(k) = if (depthB > 0) open(depthB - 1) else -1
      k = k + 1
    }
    // the groups that hold tokens, by their first token, outer (lower number) first
    g = groups.size - 1
    while (g >= 0) {
      val grp = groups(g)
      val start: Z = if (grp.branches.isEmpty) grp.tokEnd else grp.branches(0).tokStart
      if (grp.tokEnd > start) {
        gNext(g) = gFirst(start)
        gFirst(start) = g
      } else {
        decision(g) = CSyntax.takeNone
      }
      g = g - 1
    }
    val eofIdx = n - 1
    val chainHead = MSZ.create[Z](n + 1, -1)
    var c: Z = 0
    while (c <= n) {
      chainHead(c) = gFirst(c)
      c = c + 1
    }
    val mt = macroTable(dirs)
    val p = CSyntaxParser(toks = toks, dirs = dirs, limits = limits, ts = ts, eofIdx = eofIdx, pos = 0, limit = eofIdx,
      lastEnd = 0, jump = MSZ.create[Z](n + 1, -1), decision = decision, gFirst = gFirst, gNext = gNext,
      chainHead = chainHead,
      tokBranch = tokBranch, branchBase = base, flatGroup = flatGroup, flatBranch = flatBranch,
      uKind = Buffer.create[Z](), uIdx = Buffer.create[Z](), uOld = Buffer.create[Z](),
      names = CTypeNames.create(n / 2), tags = CTypeNames.createEmpty(n / 8), tagMarks = Buffer.create[Z](), syms = Buffer.create[CSymbol](), scopes = Buffer.create[CScope](),
      scopeMarks = Buffer.create[Z](), scope = -1, fn = -1, errs = Buffer.create[(Span, String)](),
      regions = Buffer.create[Region](), ambs = Buffer.create[CAmbiguity](), depth = 0, cut = F, lastTok = -1,
      enumOwner = -1, guessNote = F,
      lastMacroCall = -1, protoMacro = F, fbSeen = 0, standaloneTrial = F,
      protoTags = Buffer.create[ISZ[(String, CNameClass.Type, String, B)]](), macroNames = mt._1, macroEvs = mt._2,
      macroStart = mt._3, macroEnd = mt._4, memoLo = MSZ.create(mt._1.names.size, -1),
      memoGroup = MSZ.create(mt._1.names.size, -2), memoBranch = MSZ.create(mt._1.names.size, -2),
      memoRole = MSZ.create(mt._1.names.size, ""), memoWord = MSZ.create(mt._1.names.size, ""),
      memoFn = MSZ.create(mt._1.names.size, F))
    return p
  }

  /** the `#define`s and `#undef`s of the file (§6.2 macros used as syntax), outside `#if 0` branches: the macro names
    * interned, and the directives of name `i` at `evs(start(i) until end(i))` in source order, each (its offset, its
    * branch, its role and word (`CSyntax.macroRoleOf`; `undef` for `#undef`), whether it is function-like). A directive
    * the same as the one before it for its name is kept once. Built in linear time (a counting sort by name). */
  def macroTable(dirs: CDirectives): (CTypeNames, ISZ[(Z, CCond, String, String, B)], ISZ[Z], ISZ[Z]) = {
    val mnames = CTypeNames.createEmpty(dirs.directives.size)
    val ids = Buffer.create[Z]()
    val raw = Buffer.create[(Z, CCond, String, String, B)]()
    for (d <- dirs.directives if (d.kind == CDirectiveKind.Define || d.kind == CDirectiveKind.Undef) && d.name != "" &&
      !CSyntax.inZeroBranchOf(dirs, d.encl)) {
      val role: (String, String) = if (d.kind == CDirectiveKind.Undef) ("undef", "") else CSyntax.macroRoleOf(d.isFunctionLike, d.text)
      ids.append(mnames.intern(d.name))
      raw.append((d.span.offset, d.encl, role._1, role._2, d.kind == CDirectiveKind.Define && d.isFunctionLike))
    }
    val n = mnames.names.size
    val start = MSZ.create[Z](n + 1, 0)
    var i: Z = 0
    while (i < ids.size) {
      start(ids.data(i) + 1) = start(ids.data(i) + 1) + 1
      i = i + 1
    }
    i = 0
    while (i < n) {
      start(i + 1) = start(i + 1) + start(i)
      i = i + 1
    }
    val end = MSZ.create[Z](n, 0)
    i = 0
    while (i < n) {
      end(i) = start(i)
      i = i + 1
    }
    val out = MSZ.create[(Z, CCond, String, String, B)](raw.size, (0, CCond.none, "", "", F))
    i = 0
    while (i < raw.size) {
      val id = ids.data(i)
      val e = raw.data(i)
      var same = F
      if (end(id) > start(id)) {
        val last = out(end(id) - 1)
        same = last._2 == e._2 && last._3 == e._3 && last._4 == e._4 && last._5 == e._5
      }
      if (!same) {
        out(end(id)) = e
        end(id) = end(id) + 1
      }
      i = i + 1
    }
    return (mnames, out.toIS, start.toIS, end.toIS)
  }
}

@record class CSyntaxParser(val toks: CTokens,
                            val dirs: CDirectives,
                            val limits: ParserLimits,
                            val ts: ISZ[CToken],
                            val eofIdx: Z,
                            var pos: Z,
                            var limit: Z,
                            var lastEnd: Z,
                            val jump: MSZ[Z],
                            val decision: MSZ[Z],
                            val gFirst: MSZ[Z],
                            val gNext: MSZ[Z],
                            val chainHead: MSZ[Z],
                            val tokBranch: MSZ[Z],
                            val branchBase: MSZ[Z],
                            val flatGroup: MSZ[Z],
                            val flatBranch: MSZ[Z],
                            val uKind: Buffer[Z],
                            val uIdx: Buffer[Z],
                            val uOld: Buffer[Z],
                            val names: CTypeNames,
                            val tags: CTypeNames,
                            val tagMarks: Buffer[Z],
                            val syms: Buffer[CSymbol],
                            val scopes: Buffer[CScope],
                            val scopeMarks: Buffer[Z],
                            var scope: Z,
                            var fn: Z,
                            val errs: Buffer[(Span, String)],
                            val regions: Buffer[Region],
                            val ambs: Buffer[CAmbiguity],
                            var depth: Z,
                            var cut: B,
                            var lastTok: Z,
                            var enumOwner: Z,
                            var guessNote: B,
                            var lastMacroCall: Z,
                            var protoMacro: B,
                            var fbSeen: Z,
                            var standaloneTrial: B,
                            val protoTags: Buffer[ISZ[(String, CNameClass.Type, String, B)]],
                            val macroNames: CTypeNames,
                            val macroEvs: ISZ[(Z, CCond, String, String, B)],
                            val macroStart: ISZ[Z],
                            val macroEnd: ISZ[Z],
                            val memoLo: MSZ[Z],
                            val memoGroup: MSZ[Z],
                            val memoBranch: MSZ[Z],
                            val memoRole: MSZ[String],
                            val memoWord: MSZ[String],
                            val memoFn: MSZ[B]) {

  /** the role of the name at token `k` as a macro the file defines (`CSyntax.macroRoleOf`), and whether it is
    * function-like: `roleOf` of the name there. A name the file also declares (a variable, a typedef) has none, except a
    * function-like macro followed by `(` (C declarations do not hide macros, and only a call expands one). */
  def roleInfoAt(k: Z): (String, B) = {
    val t = tokAt(k)
    if (macroNames.names.size == 0 || t.kind != CTokenKind.Ident) {
      return ("other", F)
    }
    // (a declared name not followed by `(` needs no lookup)
    val declared: B = names.classOf(t.text) != CNameClass.Unknown
    if (declared && !tokIsP(tokAt(nextIdx(k)), "(")) {
      return ("other", F)
    }
    val r = roleOf(t.text, k, 0)
    if (declared && !r._2) {
      return ("other", F)
    }
    return r
  }

  def roleAt(k: Z): String = {
    return roleInfoAt(k)._1
  }

  /** the role of macro `name` at token `k`, from the `#define`s and `#undef`s before `k` (`macroTable`; `#if 0`
    * branches left out): the last one on every path to `k` (in a branch `k` is in, or in none) decides, and those after
    * it in groups `k` is not in add the roles they may give, unless a later one on every path through them replaces
    * them; directives in another branch of a group `k` is in do not apply. Undefined on some paths only, the defined
    * roles decide. Defined as `empty` and as `attr` it is `attr`, as `empty` and as `comma` it is `comma`, with other
    * different roles `other`. An alias is resolved by the same rules at `k` (`depth` bounds its chain). `empty`,
    * `attr`, `type`, `comma`, or `other` (also for a name not defined there), and whether every applicable definition is
    * function-like. Bounded: at most `roleWindow` directives are looked at (more undecided ones give `other`), and the
    * result before alias resolution is kept per name for the same last directive and branch. */
  def roleOf(name: String, k: Z, depth: Z): (String, B) = {
    val id = macroNames.find(name)
    if (id < 0) {
      return ("other", F)
    }
    val useOff = tokAt(k).span.offset
    // the last directive before `k`
    var lo = macroStart(id)
    var hi = macroEnd(id)
    while (lo < hi) {
      val mid = (lo + hi) / 2
      if (macroEvs(mid)._1 < useOff) {
        lo = mid + 1
      } else {
        hi = mid
      }
    }
    val c = condOf(k)
    if (!(memoLo(id) == lo && memoGroup(id) == c.group && memoBranch(id) == c.branch)) {
      val raw = roleRaw(id, lo, k)
      memoLo(id) = lo
      memoGroup(id) = c.group
      memoBranch(id) = c.branch
      memoRole(id) = raw._1
      memoWord(id) = raw._2
      memoFn(id) = raw._3
    }
    val r = memoRole(id)
    val w = memoWord(id)
    if (r == "") {
      return ("other", F)
    }
    if (r == "alias") {
      if (isKnownType(names.classOf(w))) {
        return ("type", F)
      }
      if (depth < 4 && roleOf(w, k, depth + 1)._1 == "type") {
        return ("type", F)
      }
      return ("other", F)
    }
    return (r, memoFn(id))
  }

  val roleWindow: Z = 256

  /** `roleOf`'s role, word, and function-likeness of macro `id` at token `k` from its directives before index `lo`
    * (role empty when undefined) */
  def roleRaw(id: Z, lo: Z, k: Z): (String, String, B) = {
    val ks = useChain(k)
    // backwards to the last one on every path to `k`; one that a later picked one replaces on every path is dropped
    val picked = Buffer.create[Z]()
    var i = lo - 1
    var decided = F
    var looked: Z = 0
    while (i >= macroStart(id) && !decided && looked < roleWindow) {
      val e = macroEvs(i)
      if (!otherBranch(e._2, ks)) {
        val ce = chainFrom(e._2)
        var replaced = F
        var q: Z = 0
        while (q < picked.size && !replaced) {
          if (onPath(macroEvs(picked.data(q))._2, ce)) {
            replaced = T
          }
          q = q + 1
        }
        if (!replaced) {
          picked.append(i)
        }
        if (onPath(e._2, ks)) {
          decided = T
        }
      }
      looked = looked + 1
      i = i - 1
    }
    if (!decided && i >= macroStart(id)) {
      // (more history than the window: not decided)
      return ("other", "", F)
    }
    var r: String = ""
    var w: String = ""
    var fl: B = T
    var j = picked.size - 1
    while (j >= 0) {
      val e = macroEvs(picked.data(j))
      if (e._3 == "undef") {
        if (onPath(e._2, ks)) {
          r = ""
          w = ""
          fl = T
        }
      } else if (r == "") {
        r = e._3
        w = e._4
        fl = e._5
      } else {
        fl = fl && e._5
        if ((r == "empty" || r == "attr") && (e._3 == "empty" || e._3 == "attr")) {
          if (r != e._3) {
            r = "attr"
          }
        } else if ((r == "empty" || r == "comma") && (e._3 == "empty" || e._3 == "comma")) {
          if (r != e._3) {
            r = "comma"
          }
        } else if (r != e._3 || w != e._4) {
          r = "other"
          w = ""
        }
      }
      j = j - 1
    }
    return (r, w, fl)
  }

  /** `c` and the branches around it, innermost first */
  def chainFrom(c: CCond): ISZ[CCond] = {
    val ks = Buffer.create[CCond]()
    var u = c
    var n: Z = 0
    while (!u.isNone && n < limits.maxNesting) {
      ks.append(u)
      u = dirs.groups(u.group).parent
      n = n + 1
    }
    return ks.toIS
  }

  /** the branches token `k` is in, innermost first */
  def useChain(k: Z): ISZ[CCond] = {
    return chainFrom(condOf(k))
  }

  /** branch `c` (with the branches around it) and the branches `ks` are different branches of one group */
  def otherBranch(c: CCond, ks: ISZ[CCond]): B = {
    var d = c
    var n: Z = 0
    while (!d.isNone && n < limits.maxNesting) {
      for (u <- ks) {
        if (u.group == d.group && u.branch != d.branch) {
          return T
        }
      }
      d = dirs.groups(d.group).parent
      n = n + 1
    }
    return F
  }

  /** every branch around `c` (and `c`) is one of `ks`: a directive there is on every path to the token of `ks` */
  def onPath(c: CCond, ks: ISZ[CCond]): B = {
    var d = c
    var n: Z = 0
    while (!d.isNone && n < limits.maxNesting) {
      if (!ops.ISZOps(ks).exists((u: CCond) => u.group == d.group && u.branch == d.branch)) {
        return F
      }
      d = dirs.groups(d.group).parent
      n = n + 1
    }
    return T
  }

  /** after a macro name at `k` the parser consumed: whether a following `(` is its argument list (not for an
    * object-like macro the file defines as an attribute, a qualifier, nothing, a type, or `, …`) */
  def macroTakesArgs(k: Z): B = {
    val r = roleInfoAt(k)
    return r._2 || !(r._1 == "attr" || r._1 == "empty" || r._1 == "comma" || r._1 == "type")
  }

  /** an unknown name the file defines as a macro expanding to nothing or to attributes and qualifiers only */
  def attrRole(k: Z): B = {
    val r = roleAt(k)
    return r == "attr" || r == "empty"
  }


  // ------------------------------------------------------------------------------------------------ cursor

  /** `k` after the jumps over conditional branches not taken */
  def follow(k0: Z): Z = {
    var k = k0
    while (k < limit && jump(k) > k) {
      k = jump(k)
    }
    return k
  }

  /** the first group starting at token `k` (before `limit`) that is still undecided, -1 if none */
  def undecidedAt(k: Z): Z = {
    if (k >= limit) {
      return -1
    }
    // (the groups starting at one token are decided outer first and undone in reverse: the decided ones are a prefix
    // of the chain, and `chainHead` points past it; the loop rarely runs)
    var g = chainHead(k)
    while (g >= 0 && decision(g) != CSyntax.undecided) {
      g = gNext(g)
    }
    return g
  }

  /** the first token of group `g` (where its chain starts) */
  def groupStart(g: Z): Z = {
    val grp = dirs.groups(g)
    return if (grp.branches.isEmpty) grp.tokEnd else grp.branches(0).tokStart
  }

  /** `k` after the jumps, deciding (best effort, `fallback`) the groups met there that are still undecided */
  def settleAt(k0: Z): Z = {
    var k = follow(k0)
    var g = undecidedAt(k)
    while (g >= 0) {
      fallback(g)
      k = follow(k)
      g = undecidedAt(k)
    }
    return k
  }

  def settle(): Unit = {
    pos = settleAt(pos)
  }

  def tokAt(k: Z): CToken = {
    return if (k >= limit) ts(eofIdx)(span = Span(ts(limit).span.offset, 0)) else ts(k)
  }

  def cur(): CToken = {
    settle()
    return tokAt(pos)
  }

  def here(): Z = {
    settle()
    return pos
  }

  def atEnd(): B = {
    settle()
    return pos >= limit
  }

  /** the index of the token after the one at `k`, without deciding a conditional group */
  def nextIdx(k: Z): Z = {
    // (lookahead decides no conditional group: past one still undecided it sees its first branch's tokens as they
    // are; only reading a token, `cur`, decides, §6.2)
    return if (k >= limit) k else follow(k + 1)
  }

  /** the `n`th token after the current one */
  def la(n: Z): CToken = {
    var k = here()
    var i: Z = 0
    while (i < n) {
      k = nextIdx(k)
      i = i + 1
    }
    return tokAt(k)
  }

  def advance(): Unit = {
    settle()
    if (pos < limit) {
      lastEnd = ts(pos).span.end
      lastTok = pos
      if (tokBranch(pos) >= 0 && inFallback(pos)) {
        // a token of a branch read with the source around it: what contains it is uncertain (§6.2)
        fbSeen = fbSeen + 1
      }
      pos = follow(pos + 1)
    }
  }

  /** the next token is `p`, without deciding a conditional group that starts there (an optional token after a
    * construct: a group there belongs to what follows, §6.2) */
  def peekP(p: String): B = {
    val k = follow(pos)
    return undecidedAt(k) < 0 && tokIsP(tokAt(k), p)
  }

  def isP(p: String): B = {
    val t = cur()
    return t.kind == CTokenKind.Punct && CSyntax.canon(t.text) == p
  }

  @strictpure def tokIsP(t: CToken, p: String): B =
    t.kind == CTokenKind.Punct && CSyntax.canon(t.text) == p

  /** the next token is the word `s`, without deciding a conditional group that starts there unless its first branch
    * starts with `s` (an `else` in `#ifdef`, which then belongs to the construct before the group) */
  def isIdNoDecide(s: String): B = {
    val k = follow(pos)
    if (undecidedAt(k) >= 0) {
      val t = tokAt(k)
      if (t.kind == CTokenKind.Ident && t.text == s) {
        settle()
        return isId(s)
      }
      return F
    }
    val t = tokAt(k)
    return t.kind == CTokenKind.Ident && t.text == s
  }

  def isId(s: String): B = {
    val t = cur()
    return t.kind == CTokenKind.Ident && t.text == s
  }

  /** an identifier that is not a keyword */
  @strictpure def isName(t: CToken): B =
    t.kind == CTokenKind.Ident && !CSyntax.isKeyword(t.text)

  def offsetOf(k: Z): Z = {
    return tokAt(k).span.offset
  }

  def spanFrom(k: Z): Span = {
    val o = offsetOf(k)
    return Span(o, if (lastEnd > o) lastEnd - o else 0)
  }

  /** the text of the tokens from `a` to `b` (exclusive) the parser sees, `skip` left out, spaces normalized */
  def textOf(a: Z, b: Z, skip: Z): String = {
    return textOmitting(a, b, skip, -1, -1)
  }

  /** as `textOf`, also leaving out the tokens from `from` to `until` (exclusive) */
  def textOmitting(a: Z, b: Z, skip: Z, from: Z, until: Z): String = {
    val r = Buffer.create[ST]()
    var k = follow(a)
    var first = T
    while (k < b && k < limit) {
      if (k != skip && !(from <= k && k < until)) {
        val t = ts(k)
        if (!first && t.triviaEnd > t.triviaStart) {
          r.append(st" ")
        }
        r.append(if (t.kind == CTokenKind.Ident || t.kind == CTokenKind.Punct) st"${t.text}" else st"${toks.source.text(t.span)}")
        first = F
      }
      k = follow(k + 1)
    }
    return st"${r.toIS}".render
  }

  // ------------------------------------------------------------------------------------------------ errors, marks

  def errHere(msg: String): Unit = {
    val t = cur()
    if (pos >= limit && limit < eofIdx) {
      // the branch ends inside a construct: it is not independently parseable (§6.2)
      cut = T
    }
    errs.append((t.span, msg))
  }

  def expect(p: String): B = {
    if (isP(p)) {
      advance()
      return T
    }
    errHere(s"Expected '$p'")
    return F
  }

  def mark(): CMark = {
    // (follows jumps only: a group starting here stays undecided)
    pos = follow(pos)
    return CMark(tags = tags.mark, tagMarks = tagMarks.size, pos = pos, lastEnd = lastEnd, lastTok = lastTok, limit = limit, cut = cut, depth = depth, fbSeen = fbSeen,
      guessNote = guessNote, protoMacro = protoMacro, enumOwner = enumOwner, lastMacroCall = lastMacroCall, names = names.mark, syms = syms.size, scopes = scopes.size,
      scopeMarks = scopeMarks.size, errs = errs.size, regions = regions.size, ambs = ambs.size, trail = uKind.size,
      scope = scope, fn = fn)
  }

  def reset(m: CMark): Unit = {
    while (uKind.size > m.trail) {
      val e = uKind.size - 1
      if (uKind.data(e) == 0) {
        decision(uIdx.data(e)) = uOld.data(e)
        if (uOld.data(e) == CSyntax.undecided && gFirst(groupStart(uIdx.data(e))) >= 0) {
          // (undone in reverse order: this group is the chain's first undecided one again)
          chainHead(groupStart(uIdx.data(e))) = uIdx.data(e)
        }
      } else {
        jump(uIdx.data(e)) = uOld.data(e)
      }
      uKind.len = e
      uIdx.len = e
      uOld.len = e
    }
    pos = m.pos
    lastEnd = m.lastEnd
    lastTok = m.lastTok
    limit = m.limit
    cut = m.cut
    depth = m.depth
    fbSeen = m.fbSeen
    guessNote = m.guessNote
    protoMacro = m.protoMacro
    enumOwner = m.enumOwner
    lastMacroCall = m.lastMacroCall
    names.undo(m.names)
    tags.undo(m.tags)
    tagMarks.len = m.tagMarks
    syms.len = m.syms
    scopes.len = m.scopes
    scopeMarks.len = m.scopeMarks
    errs.len = m.errs
    regions.len = m.regions
    ambs.len = m.ambs
    scope = m.scope
    fn = m.fn
  }

  def setDecision(g: Z, d: Z): Unit = {
    uKind.append(0)
    uIdx.append(g)
    uOld.append(decision(g))
    decision(g) = d
    if (d != CSyntax.undecided && chainHead(groupStart(g)) == g) {
      chainHead(groupStart(g)) = gNext(g)
    }
  }

  def setJump(from: Z, to: Z): Unit = {
    if (from < to && jump(from) < to) {
      uKind.append(1)
      uIdx.append(from)
      uOld.append(jump(from))
      jump(from) = to
    }
  }

  // ------------------------------------------------------------------------------------------------ conditional groups

  /** the conditional branch of token `k` */
  def condOf(k: Z): CCond = {
    val f: Z = if (k >= 0 && k < tokBranch.size) tokBranch(k) else -1
    return if (f < 0) CCond.none else CCond(flatGroup(f), flatBranch(f))
  }

  /** token `k` is in a branch of a group the parser could not parse branch by branch */
  def inFallback(k: Z): B = {
    var c = condOf(k)
    var n: Z = 0
    while (!c.isNone && n < limits.maxNesting) {
      n = n + 1
      if (decision(c.group) != CSyntax.independent) {
        return T
      }
      c = dirs.groups(c.group).parent
    }
    return F
  }

  @strictpure def isZero(own: String): B =
    own == "0" || own == "(0)"

  /** a branch whose content need not be C: `#if 0`, or one that requires C++ (`#ifdef __cplusplus`); with errors it is
    * kept opaque rather than reported */
  @pure def maybeForeign(own: String): B = {
    val so = ops.StringOps(own)
    return isZero(own) || (so.contains("__cplusplus") && !so.contains("!defined(__cplusplus)") && !so.contains("!__cplusplus"))
  }

  /** Best effort for group `g`, which the parser meets inside a construct or which is not parseable branch by branch
    * (§6.2): the parser reads the first branch whose condition is not literally 0 (none when there is no such branch)
    * together with the source around it, and records the other branches as opaque regions with their conditions. */
  def fallback(g: Z): Unit = {
    fallbackTake(g, defaultTake(g))
  }

  /** the first branch whose condition is not literally 0, or none */
  def defaultTake(g: Z): Z = {
    val grp = dirs.groups(g)
    var j: Z = 0
    while (j < grp.branches.size) {
      if (!isZero(grp.branches(j).own)) {
        return j
      }
      j = j + 1
    }
    return CSyntax.takeNone
  }

  /** At a boundary, a group not parseable branch by branch: the first branch (in the order of `defaultTake`, then the
    * others, then none when there is no `#else` and every branch may hold no C, `maybeForeign`) that parses without an
    * error together with the source up to the end of the construct that ends after the group; the default when none
    * does, its errors reported. Each try is undone. */
  def fallbackAtBoundary(g: Z, ctx: CCtx.Type): Unit = {
    val grp = dirs.groups(g)
    val first = defaultTake(g)
    val cands = Buffer.create[Z]()
    cands.append(first)
    var j: Z = 0
    while (j < grp.branches.size) {
      if (j != first && !isZero(grp.branches(j).own)) {
        cands.append(j)
      }
      j = j + 1
    }
    // (no branch at all only when every branch may hold no C: skipping C to avoid its errors would drop it silently)
    if (!grp.hasElse && first != CSyntax.takeNone && ops.ISZOps(grp.branches).forall((b: CBranch) => maybeForeign(b.own))) {
      cands.append(CSyntax.takeNone)
    }
    for (c <- cands.toIS) {
      val m = mark()
      val saveCut = cut
      cut = F
      fallbackTake(g, c)
      var done = F
      while (!done && follow(pos) < grp.tokEnd) {
        val k = follow(pos)
        done = itemStep(ctx, F)
        if (follow(pos) == k) {
          done = T
        }
      }
      val ok = errs.size == m.errs && !cut
      reset(m)
      cut = saveCut
      if (ok) {
        fallbackTake(g, c)
        return
      }
    }
    fallbackTake(g, first)
  }

  def fallbackTake(g: Z, take: Z): Unit = {
    val grp = dirs.groups(g)
    var j: Z = 0
    setDecision(g, take)
    val start = grp.branches(0).tokStart
    if (take == CSyntax.takeNone) {
      setJump(start, grp.tokEnd)
    } else {
      setJump(start, grp.branches(take).tokStart)
      setJump(grp.branches(take).tokEnd, grp.tokEnd)
    }
    j = 0
    while (j < grp.branches.size) {
      val b = grp.branches(j)
      // (the condition within the group, with the enclosing groups only counted: the full one grows with the nesting;
      // `CIndex.directives.conditionOf` gives it)
      val c: String = if (grp.parent.isNone) b.condition else st"${b.condition} (inside an enclosing #if)".render
      if (j == take) {
        regions.append(Region(RegionKind.Uncertain, b.region, s"conditional branch parsed with the source around it, not on its own (§6.2): #if $c"))
      } else if (b.region.length > 0) {
        regions.append(Region(RegionKind.Opaque, b.region, s"conditional branch not parsed (§6.2): #if $c"))
      }
      j = j + 1
    }
  }

  /** Group `g` starts where `ctx` expects a declaration, statement, member, or enumerator: each branch is parsed on its
    * own with the typedef state before the group (§6.2); if one does not end at its branch end (a construct runs past
    * it, or it closes a brace it did not open), the group falls back to `fallback`. After the group, a name's typedef
    * class is the join over the paths through it. */
  def groupAtBoundary(g: Z, ctx: CCtx.Type): Unit = {
    if (depth >= limits.maxNesting) {
      // nested too deep to parse branch by branch: best effort (§4 limits)
      fallback(g)
      return
    }
    depth = depth + 1
    groupBranches(g, ctx)
    depth = depth - 1
  }

  def groupBranches(g: Z, ctx: CCtx.Type): Unit = {
    val grp = dirs.groups(g)
    val m = mark()
    setDecision(g, CSyntax.independent)
    val before = names.mark
    val tagsBefore = tags.mark
    val saveLimit = limit
    val saveCut = cut
    var ok = T
    val deltas = Buffer.create[ISZ[(Z, CNameClass.Type, String, B)]]()
    val tagDeltas = Buffer.create[ISZ[(Z, CNameClass.Type, String, B)]]()
    var j: Z = 0
    while (ok && j < grp.branches.size) {
      val b = grp.branches(j)
      names.undo(before)
      tags.undo(tagsBefore)
      pos = b.tokStart
      limit = b.tokEnd
      cut = F
      val errsBefore = errs.size
      itemList(ctx, T)
      settle()
      if (cut || pos < limit || (maybeForeign(b.own) && errs.size > errsBefore)) {
        ok = F
      }
      val d = Buffer.create[(Z, CNameClass.Type, String, B)]()
      var e = before
      while (e < names.eName.size) {
        d.append((names.eName.data(e), names.eClass.data(e), names.eCond.data(e), names.eGuess.data(e)))
        e = e + 1
      }
      deltas.append(d.toIS)
      val td = Buffer.create[(Z, CNameClass.Type, String, B)]()
      var t = tagsBefore
      while (t < tags.eName.size) {
        td.append((tags.eName.data(t), tags.eClass.data(t), tags.eCond.data(t), tags.eGuess.data(t)))
        t = t + 1
      }
      tagDeltas.append(td.toIS)
      limit = saveLimit
      j = j + 1
    }
    cut = saveCut
    names.undo(before)
    tags.undo(tagsBefore)
    if (ok) {
      join(grp, deltas.toIS, F)
      // tags likewise: one declared on every path is declared after the group; one declared on some paths only is
      // declared under their conditions (`CondTypedef`), and a later mention declares it on the other paths
      join(grp, tagDeltas.toIS, T)
      pos = grp.tokEnd
      if (pos > 0 && pos - 1 < ts.size) {
        lastEnd = ts(pos - 1).span.end
        lastTok = pos - 1
      }
    } else {
      reset(m)
      fallbackAtBoundary(g, ctx)
    }
  }

  @strictpure def isTypeClass(c: CNameClass.Type): B =
    c == CNameClass.Typedef || c == CNameClass.Guess || c == CNameClass.CondTypedef

  def tnName(isTag: B, k: Z): String = {
    return if (isTag) tags.names.data(k) else names.names.data(k)
  }

  def tnClass(isTag: B, nm: String): CNameClass.Type = {
    return if (isTag) tags.classOf(nm) else names.classOf(nm)
  }

  def tnCond(isTag: B, nm: String): String = {
    return if (isTag) tags.condOf(nm) else names.condOf(nm)
  }

  def tnGuessed(isTag: B, nm: String): B = {
    return if (isTag) tags.isGuessed(nm) else names.isGuessed(nm)
  }

  def tnPush(isTag: B, nm: String, c: CNameClass.Type, cond: String, guessed: B): Unit = {
    if (isTag) {
      tags.push(name = nm, c = c, cond = cond, guessed = guessed)
    } else {
      names.push(name = nm, c = c, cond = cond, guessed = guessed)
    }
  }

  /** the typedef state (`isTag`: the tag state) after a group parsed branch by branch: per name, the conservative join
    * over the paths through the group (the branches, and no branch taken when there is no `#else`) (§6.2). Linear in
    * the entries: the paths a name has no entry in share its meaning before the group. A guess on any path keeps the
    * result marked guessed. In the tag table `Typedef` stands for a declared tag and `CondTypedef` for one declared
    * on some paths only. */
  def join(grp: CGroup, deltas: ISZ[ISZ[(Z, CNameClass.Type, String, B)]], isTag: B): Unit = {
    // (name, branch, position in the branch's entries): sorted, so each name's entries come together, last per branch last
    val rows = Buffer.create[(Z, Z, Z)]()
    var j: Z = 0
    while (j < deltas.size) {
      var q: Z = 0
      while (q < deltas(j).size) {
        rows.append((deltas(j)(q)._1, j, q))
        q = q + 1
      }
      j = j + 1
    }
    val sorted = ops.ISZOps(rows.toIS).sortWith((x: (Z, Z, Z), y: (Z, Z, Z)) =>
      x._1 < y._1 || (x._1 == y._1 && (x._2 < y._2 || (x._2 == y._2 && x._3 < y._3))))
    val nPaths: Z = deltas.size + (if (grp.hasElse) 0 else 1)
    var i: Z = 0
    while (i < sorted.size) {
      val k = sorted(i)._1
      // the last entry of each branch for name k
      val last = Buffer.create[(Z, CNameClass.Type, String, B)]()
      while (i < sorted.size && sorted(i)._1 == k) {
        val r = sorted(i)
        if (i + 1 >= sorted.size || sorted(i + 1)._1 != k || sorted(i + 1)._2 != r._2) {
          val e = deltas(r._2)(r._3)
          last.append((r._2, e._2, e._3, e._4))
        }
        i = i + 1
      }
      val entries = last.toIS
      val nm = tnName(isTag, k)
      val c0 = tnClass(isTag, nm)
      val cond0 = tnCond(isTag, nm)
      val g0 = tnGuessed(isTag, nm)
      val others: Z = nPaths - entries.size
      val allTypedef: B = ops.ISZOps(entries).forall((e: (Z, CNameClass.Type, String, B)) => e._2 == CNameClass.Typedef && !e._4) &&
        (others == 0 || (c0 == CNameClass.Typedef && !g0))
      val allTypeish: B = ops.ISZOps(entries).forall((e: (Z, CNameClass.Type, String, B)) => e._2 == CNameClass.Typedef || e._2 == CNameClass.Guess) &&
        (others == 0 || c0 == CNameClass.Typedef || c0 == CNameClass.Guess)
      val noneTypeish: B = ops.ISZOps(entries).forall((e: (Z, CNameClass.Type, String, B)) => !isTypeClass(e._2)) &&
        (others == 0 || !isTypeClass(c0))
      val guessed: B = ops.ISZOps(entries).exists((e: (Z, CNameClass.Type, String, B)) => e._4) || (others > 0 && g0)
      if (allTypedef) {
        tnPush(isTag, nm, CNameClass.Typedef, "", F)
      } else if (allTypeish) {
        tnPush(isTag, nm, CNameClass.Guess, "", T)
      } else if (noneTypeish) {
        if (ops.ISZOps(entries).exists((e: (Z, CNameClass.Type, String, B)) => e._2 == CNameClass.Ordinary) ||
          (others > 0 && c0 == CNameClass.Ordinary)) {
          tnPush(isTag, nm, CNameClass.Ordinary, "", F)
        }
      } else {
        @strictpure def pathCond(e: (Z, CNameClass.Type, String, B)): String = {
          val c = grp.branches(e._1).condition
          if (e._2 == CNameClass.CondTypedef && e._3 != "") st"(${if (c == "") "1" else c}) && (${e._3})".render
          else if (c == "") "1" else c
        }
        val parts = Buffer.create[String]()
        if (others > 0 && isTypeClass(c0)) {
          // a typedef on the paths without an entry: those are the paths through none of the entries' branches
          val notIn: String = st"!(${(for (e <- entries) yield st"(${if (grp.branches(e._1).condition == "") "1" else grp.branches(e._1).condition})", " || ")})".render
          parts.append(if (c0 == CNameClass.CondTypedef && cond0 != "") st"$notIn && ($cond0)".render else notIn)
        }
        for (e <- entries if isTypeClass(e._2)) {
          parts.append(pathCond(e))
        }
        val ps = parts.toIS
        tnPush(isTag, nm, CNameClass.CondTypedef,
          if (ps.size == 1) ps(0) else st"${(for (c <- ps) yield st"($c)", " || ")}".render, guessed)
      }
    }
  }

  // ------------------------------------------------------------------------------------------------ scopes and symbols

  def openScope(kind: CScopeKind.Type, owner: Z): Z = {
    val id = scopes.size
    // (the offset without settling: a conditional group there is not decided early)
    scopes.append(CScope(id = id, kind = kind, span = Span(tokAt(follow(pos)).span.offset, 0), parent = scope, owner = owner))
    scopeMarks.append(names.mark)
    tagMarks.append(tags.mark)
    scope = id
    return id
  }

  def closeScope(id: Z): Unit = {
    val s = scopes.data(id)
    scopes.data(id) = s(span = Span(s.span.offset, if (lastEnd > s.span.offset) lastEnd - s.span.offset else 0))
    // a guessed type name comes from a header: it stays known after the scope where it was guessed (§6.2); and a member
    // list declares no ordinary name of its own: its enumerators (`struct S { enum { A } e; }`) belong to the scope
    // around it
    val m = scopeMarks.data(scopeMarks.size - 1)
    val carried = Buffer.create[(String, CNameClass.Type, String, B)]()
    var e = m
    while (e < names.eName.size) {
      if (s.kind == CScopeKind.Members || (names.eGuess.data(e) && isTypeClass(names.eClass.data(e)))) {
        carried.append((names.names.data(names.eName.data(e)), names.eClass.data(e), names.eCond.data(e), names.eGuess.data(e)))
      }
      e = e + 1
    }
    names.undo(m)
    for (c <- carried.toIS if s.kind == CScopeKind.Members || names.classOf(c._1) == CNameClass.Unknown) {
      names.push(name = c._1, c = c._2, cond = c._3, guessed = c._4)
    }
    // tags likewise: a member list's tags belong to the scope around it (C puts nested struct tags there)
    val tm = tagMarks.data(tagMarks.size - 1)
    val carriedTags = Buffer.create[(String, CNameClass.Type, String, B)]()
    if (s.kind == CScopeKind.Prototype) {
      // a parameter list's tags are visible in the body of a function definition it belongs to (C17 6.2.1p4):
      // `functionDefinition` declares them again there (the latest close of a scope id wins, after a reset too)
      if (tm < tags.eName.size) {
        val pt = Buffer.create[(String, CNameClass.Type, String, B)]()
        var t = tm
        while (t < tags.eName.size) {
          pt.append((tags.names.data(tags.eName.data(t)), tags.eClass.data(t), tags.eCond.data(t), tags.eGuess.data(t)))
          t = t + 1
        }
        setProtoTags(id, pt.toIS)
      } else if (id < protoTags.size) {
        setProtoTags(id, ISZ())
      }
    }
    if (s.kind == CScopeKind.Members) {
      var t = tm
      while (t < tags.eName.size) {
        carriedTags.append((tags.names.data(tags.eName.data(t)), tags.eClass.data(t), tags.eCond.data(t), tags.eGuess.data(t)))
        t = t + 1
      }
    }
    tags.undo(tm)
    tagMarks.len = tagMarks.len - 1
    for (t <- carriedTags.toIS) {
      tags.push(name = t._1, c = t._2, cond = t._3, guessed = t._4)
    }
    scopeMarks.len = scopeMarks.len - 1
    scope = s.parent
  }

  /** the tags of prototype scope `id` (indexed by scope id; a slot is written at every close of its scope) */
  def setProtoTags(id: Z, pt: ISZ[(String, CNameClass.Type, String, B)]): Unit = {
    while (protoTags.size <= id) {
      protoTags.append(ISZ())
    }
    protoTags.data(id) = pt
  }

  /** the scope ordinary names (and tags) declared here go to: the current one outside member lists */
  def ordScope(): Z = {
    var s = scope
    while (s > 0 && scopes.data(s).kind == CScopeKind.Members) {
      s = scopes.data(s).parent
    }
    return s
  }

  def addSym(kind: CSymbolKind.Type, name: String, nameTok: Z, nameSpan: Span, declSpan: Span, span: Span,
             typeText: String, specs: CSpecs, hasInit: B, scopeId: Z, owner: Z, ref: Z, guessed: B): Z = {
    val id = syms.size
    syms.append(CSymbol(id = id, kind = kind, name = name, nameSpan = nameSpan, declSpan = declSpan, span = span,
      sigSpanOpt = None(), bodySpanOpt = None(), isDefinition = F, typeText = typeText,
      storage = st"${(specs.storage, " ")}".render, qualifiers = specs.quals, attributes = specs.attrs, hasInit = hasInit,
      scope = scopeId, owner = owner, ref = ref, cond = condOf(nameTok), uncertain = inFallback(nameTok),
      guessed = guessed || specs.guessed, ambiguous = F))
    return id
  }

  /** a guess (a macro taken as syntax) was made inside the declaration being parsed */
  def markGuess(): Unit = {
    guessNote = T
  }

  /** marks the symbols from `from` on as touched by recovery when errors were reported since `errsBefore` */
  def markUncertain(from: Z, errsBefore: Z): Unit = {
    if (errs.size > errsBefore) {
      var k = from
      while (k < syms.size) {
        syms.data(k) = syms.data(k)(uncertain = T)
        k = k + 1
      }
    }
  }

  // ------------------------------------------------------------------------------------------------ nesting, recovery

  def enter(): B = {
    depth = depth + 1
    if (depth > limits.maxNesting) {
      val k = here()
      errHere(s"Nesting deeper than ${limits.maxNesting}")
      skipBalanced()
      if (here() == k) {
        advance()
      }
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "nesting limit (§4)"))
      depth = depth - 1
      return F
    }
    return T
  }

  def leave(): Unit = {
    depth = depth - 1
  }

  @strictpure def isOpener(t: CToken): B =
    tokIsP(t, "(") || tokIsP(t, "[") || tokIsP(t, "{")

  @strictpure def isCloser(t: CToken): B =
    tokIsP(t, ")") || tokIsP(t, "]") || tokIsP(t, "}")

  @strictpure def closerOf(t: CToken): String = if (tokIsP(t, "(")) ")" else if (tokIsP(t, "[")) "]" else "}"

  /** At an opener: past its matching closer (or to the end); elsewhere: past one token. Brackets match by kind: a closer
    * that matches an opener deeper in the group abandons the unclosed ones above it (`f( { … ) }`), and one that matches
    * none (the `}` of an enclosing body, after an unclosed `(`) ends the skip before it. */
  def skipBalanced(): Unit = {
    if (!isOpener(cur())) {
      advance()
      return
    }
    val stack = Buffer.create[String]()
    var done = F
    while (!done && !atEnd()) {
      val t = cur()
      if (isOpener(t)) {
        stack.append(closerOf(t))
        advance()
      } else if (isCloser(t)) {
        val c = CSyntax.canon(t.text)
        var k = stack.size - 1
        while (k >= 0 && stack.size - k <= limits.maxSearch && stack.data(k) != c) {
          k = k - 1
        }
        if (k >= 0 && stack.data(k) == c) {
          stack.len = k
          advance()
          done = k == 0
        } else {
          done = T
        }
      } else {
        advance()
      }
    }
  }

  /** recovery after a damaged declaration or statement: past the next `;` at this level, or past a brace group that
    * started here, stopping before a closer of an enclosing construct */
  def sync(): Unit = {
    val start = here()
    var done = F
    while (!done && !atEnd()) {
      val t = cur()
      if (tokIsP(t, ";")) {
        advance()
        done = T
      } else if (isCloser(t)) {
        done = T
      } else if (tokIsP(t, "{")) {
        skipBalanced()
        done = T
      } else if (isOpener(t)) {
        skipBalanced()
      } else {
        advance()
      }
    }
    // (`follow`, not `here()`: a conditional group after the skipped text is not decided early, §6.2)
    if (follow(pos) > start) {
      regions.append(Region(RegionKind.Recovered, spanFrom(start), "skipped by error recovery"))
    }
  }

  // ------------------------------------------------------------------------------------------------ lists

  def translationUnit(): Unit = {
    val s = openScope(CScopeKind.File, -1)
    scopes.data(s) = scopes.data(s)(span = Span(0, toks.source.size))
    itemList(CCtx.File, F)
    // whatever is left (a stray closer) is skipped
    while (!atEnd()) {
      errHere(s"Unexpected '${cur().text}'")
      advance()
      itemList(CCtx.File, F)
    }
  }

  /** a list of declarations (`File`, `Linkage`, `Members`), block items (`Block`), or enumerators, up to its closer or
    * the end; `branch`: the list of one conditional branch (a closer then means it is not parseable on its own) */
  def itemList(ctx: CCtx.Type, branch: B): Unit = {
    var done = F
    while (!done) {
      done = itemStep(ctx, branch)
    }
  }

  /** one step of `itemList`: a conditional group at the boundary, or one item; T when the list ends */
  def itemStep(ctx: CCtx.Type, branch: B): B = {
    pos = follow(pos)
    val g = undecidedAt(pos)
    if (g >= 0) {
      groupAtBoundary(g, ctx)
      return F
    }
    if (atEnd()) {
      return T
    }
    val t = cur()
    if (isCloser(t)) {
      if (branch) {
        cut = T
        return T
      } else if (ctx == CCtx.File || !tokIsP(t, "}")) {
        // (a list inside braces ends only at its `}`: a stray `)` or `]` is skipped, not taken for the end)
        errHere(s"Unexpected '${t.text}'")
        advance()
        return F
      }
      return T
    }
    val k = here()
    val symStart = syms.size
    val errStart = errs.size
    ctx match {
      case CCtx.File => externalDeclaration()
      case CCtx.Linkage => externalDeclaration()
      case CCtx.Members => memberDeclaration()
      case CCtx.Block => blockItem()
      case CCtx.Enumerators => enumerator()
    }
    markUncertain(symStart, errStart)
    // (not `here()`: that would decide a conditional group that starts after the item, §6.2)
    if (follow(pos) == k && k < limit && undecidedAt(k) < 0 && !isCloser(tokAt(k))) {
      // no progress: skip a token so the list always advances
      advance()
    }
    return F
  }

  // ------------------------------------------------------------------------------------------------ declarations

  def externalDeclaration(): Unit = {
    if (isP(";")) {
      advance()
      return
    }
    if (isId("_Static_assert") || isId("static_assert")) {
      staticAssert()
      return
    }
    if (CSyntax.isAsm(cur().text) && cur().kind == CTokenKind.Ident) {
      asmStatement()
      return
    }
    if (isId("extern") && la(1).kind == CTokenKind.Str && tokIsP(la(2), "{")) {
      // `extern "C" { … }`
      advance()
      advance()
      advance()
      itemList(CCtx.Linkage, F)
      expect("}")
      return
    }
    if (isId("extern") && la(1).kind == CTokenKind.Str) {
      advance()
      advance()
    }
    declaration(CCtx.File)
  }

  def memberDeclaration(): Unit = {
    if (isP(";")) {
      advance()
      return
    }
    if (isId("_Static_assert") || isId("static_assert")) {
      staticAssert()
      return
    }
    declaration(CCtx.Members)
  }

  def staticAssert(): Unit = {
    advance()
    if (expect("(")) {
      condExpr()
      if (isP(",")) {
        advance()
        while (cur().kind == CTokenKind.Str) {
          advance()
        }
      }
      expect(")")
    }
    expect(";")
  }

  /** an attribute: `__attribute__((…))`, `__declspec(…)`, or `[[…]]`; its text */
  def attribute(): String = {
    val k = here()
    if (isP("[")) {
      skipBalanced()
    } else {
      advance()
      if (isP("(")) {
        skipBalanced()
      }
    }
    return textOf(k, here(), -1)
  }

  /** an attribute starts at token `k`: `__attribute__`, `__declspec`, or `[[` (the second `[` is looked at only after
    * a first, so that no conditional group after the construct is decided early) */
  def attrAt(k: Z): B = {
    val t = tokAt(k)
    return (t.kind == CTokenKind.Ident && CSyntax.isAttrKeyword(t.text)) || (tokIsP(t, "[") && tokIsP(tokAt(nextIdx(k)), "["))
  }

  def attrHere(): B = {
    // (decides no conditional group: an attribute is optional where it is looked for)
    val k = follow(pos)
    return undecidedAt(k) < 0 && attrAt(k)
  }

  /** the index after the balanced group starting at `k` (an opener), or `k`'s next */
  def skipFrom(k: Z): Z = {
    // (brackets match by kind, as in `skipBalanced`)
    if (!isOpener(tokAt(k))) {
      return nextIdx(k)
    }
    val stack = Buffer.create[String]()
    var i = k
    var done = F
    while (!done && i < limit) {
      val t = tokAt(i)
      if (isOpener(t)) {
        stack.append(closerOf(t))
        i = nextIdx(i)
      } else if (isCloser(t)) {
        val c = CSyntax.canon(t.text)
        var j = stack.size - 1
        while (j >= 0 && stack.size - j <= limits.maxSearch && stack.data(j) != c) {
          j = j - 1
        }
        if (j >= 0 && stack.data(j) == c) {
          stack.len = j
          i = nextIdx(i)
          done = j == 0
        } else {
          done = T
        }
      } else {
        i = nextIdx(i)
      }
    }
    return i
  }

  /** the parenthesized group at `k` is a macro call, not a parameter list: one of its arguments starts with `(`, a
    * literal, or is empty between commas (`EXFUN(f, (double))`, `__P((int n))`, `__nonnull((1))`) */
  def macroArgsAt(k: Z): B = {
    if (!tokIsP(tokAt(k), "(")) {
      return F
    }
    var i = nextIdx(k)
    var argStart = T
    var d: Z = 1
    while (i < limit && d > 0) {
      val t = tokAt(i)
      if (d == 1 && argStart && (tokIsP(t, "(") || t.kind == CTokenKind.Number || t.kind == CTokenKind.Str ||
        t.kind == CTokenKind.Char)) {
        return T
      }
      argStart = F
      if (isOpener(t)) {
        d = d + 1
      } else if (isCloser(t)) {
        d = d - 1
      } else if (d == 1 && tokIsP(t, ",")) {
        argStart = T
      }
      i = nextIdx(i)
    }
    return F
  }

  /** after an unknown name at `k`: the index past qualifiers, storage classes, function specifiers, attributes, and
    * one macro call's arguments */
  def pastSpecifierNoise(k0: Z): Z = {
    var k = k0
    var more = T
    while (more && k < limit) {
      val t = tokAt(k)
      if (t.kind == CTokenKind.Ident && (CSyntax.isQualifier(t.text) || CSyntax.isStorage(t.text) || CSyntax.isFuncSpec(t.text) || t.text == "__extension__")) {
        k = nextIdx(k)
      } else if (t.kind == CTokenKind.Ident && CSyntax.isAttrKeyword(t.text)) {
        k = skipFrom(nextIdx(k))
      } else if (isName(t) && attrRole(k)) {
        // a macro the file defines as an attribute or qualifier (with its arguments when it is function-like)
        val fl = roleInfoAt(k)._2
        k = nextIdx(k)
        if (fl && tokIsP(tokAt(k), "(")) {
          k = skipFrom(k)
        }
      } else {
        more = F
      }
    }
    return k
  }

  /** at `k`: a macro producing a type, `DL_IMPORT(PyTypeObject) x`: an unknown name spelled like a macro, its arguments,
    * then what starts a declarator */
  def typeMacroAt(k: Z): B = {
    val t = tokAt(k)
    if (!(isName(t) && CSyntax.isMacroCase(t.text) && names.classOf(t.text) == CNameClass.Unknown)) {
      return F
    }
    val k1 = nextIdx(k)
    if (!tokIsP(tokAt(k1), "(")) {
      return F
    }
    if (macroArgsAt(k1)) {
      // literal arguments: an attribute (`SEL4_DEPRECATED("…") T f()`)
      return F
    }
    val after = skipFrom(k1)
    val a = tokAt(after)
    // on the line of the `)` (a macro call alone on its line is a statement-like macro, `ROUND_TRIP_CHECK(…)`), and a
    // name that ends there (`DL_IMPORT(T) x;`, not `M(…) T x`)
    val src = toks.source
    if (!(lastTokBefore(after) >= 0 && src.lineOf(a.span.offset) == src.lineOf(tokAt(lastTokBefore(after)).span.offset))) {
      return F
    }
    if (tokIsP(a, "*")) {
      return T
    }
    val b = tokAt(nextIdx(after))
    return isName(a) && (tokIsP(b, ";") || tokIsP(b, ",") || tokIsP(b, "=") || tokIsP(b, "[") || tokIsP(b, "(") ||
      tokIsP(b, ")"))
  }

  /** the index of the token the parser sees before `k` (scanning back over skipped branches), -1 if none */
  def lastTokBefore(k: Z): Z = {
    var i = k - 1
    while (i >= 0 && (inSkipped(i))) {
      i = i - 1
    }
    return i
  }

  /** token `i` is in a branch the parser skips (a jump passes over it) */
  def inSkipped(i: Z): B = {
    val c = condOf(i)
    if (c.isNone) {
      return F
    }
    val d = decision(c.group)
    return d != CSyntax.undecided && d != CSyntax.independent && d != c.branch
  }

  /** from `k0`, unknown names (each with a macro call's arguments) and specifier noise lead to a type; `fromName`: `k0`
    * is itself one of the unknown names (it is not the type) */
  def macroRunToType(k0: Z, fromName: B): B = {
    var k = k0
    var n: Z = 0
    if (fromName) {
      // (stepped over here: the noise skipped below would also skip a macro the file defines as an attribute)
      if (!(isName(tokAt(k)) && names.classOf(tokAt(k).text) == CNameClass.Unknown)) {
        return F
      }
      k = nextIdx(k)
      if (tokIsP(tokAt(k), "(")) {
        k = skipFrom(k)
      }
      n = 1
    }
    while (n < 6) {
      k = pastSpecifierNoise(k)
      val t = tokAt(k)
      if ((n > 0 || !fromName) && (startsType(k) || typeMacroAt(k))) {
        return T
      }
      if (!(isName(t) && names.classOf(t.text) == CNameClass.Unknown)) {
        return F
      }
      k = nextIdx(k)
      if (tokIsP(tokAt(k), "(")) {
        k = skipFrom(k)
      }
      n = n + 1
    }
    return F
  }

  @strictpure def isKnownType(c: CNameClass.Type): B =
    c == CNameClass.Typedef || c == CNameClass.Guess || c == CNameClass.CondTypedef

  /** the token at `k` certainly starts a type: a type keyword, a tag, `typeof`, `_Atomic`, a known type name, or a
    * macro the file defines as a type */
  def startsType(k: Z): B = {
    val t = tokAt(k)
    if (t.kind != CTokenKind.Ident) {
      return F
    }
    return CSyntax.isTypeKeyword(t.text) || CSyntax.isTagKeyword(t.text) || CSyntax.isTypeof(t.text) ||
      t.text == "_Atomic" || (!CSyntax.isKeyword(t.text) && (isKnownType(names.classOf(t.text)) || roleAt(k) == "type"))
  }

  /** An unknown name at `pos` where specifiers may continue and no type was seen: `macro` when it stands for a
    * qualifier or attribute (a type follows, §6.2 macros used as syntax), `type` when only a declarator can follow it
    * (§6.2 typedef guess), `none` otherwise. A macro the file defines is classified by its definition (`roleAt`)
    * before its spelling is considered. */
  def classifyUnknown(sctx: CSpecCtx.Type): String = {
    val k = here()
    val k1 = nextIdx(k)
    // a macro the file defines: its definition decides (an attribute or qualifier, or a type)
    val role = roleAt(k)
    if (role == "attr" || role == "empty") {
      return "macro"
    }
    if (role == "type" && !tokIsP(tokAt(k1), "(")) {
      return "type"
    }
    // `T (*f)(…)`: a function pointer declarator, not a macro call
    if (tokIsP(tokAt(k1), "(") && (tokIsP(tokAt(nextIdx(k1)), "*") || tokIsP(tokAt(nextIdx(k1)), "^"))) {
      return "type"
    }
    val afterArgs: Z = if (tokIsP(tokAt(k1), "(")) skipFrom(k1) else k1
    val x = pastSpecifierNoise(afterArgs)
    val tx = tokAt(x)
    // a known type name followed by what ends a declarator is the declared name (`typedef _JBTYPE jmp_buf[…];`)
    val tn0 = tokAt(nextIdx(x))
    val redeclared: B = isName(tx) && (tokIsP(tn0, ";") || tokIsP(tn0, "[") || tokIsP(tn0, ",") || tokIsP(tn0, "=") ||
      tokIsP(tn0, ")"))
    if (startsType(x) && !redeclared) {
      return "macro"
    }
    if (!redeclared && macroRunToType(x, F)) {
      // `XML_DEPRECATED XMLPUBFUN void f(…)`, `VISIBLE ALIGN(8) char s[…]`: all are macros
      return "macro"
    }
    if (isName(tx) && names.classOf(tx.text) == CNameClass.Unknown) {
      val tn = tokAt(nextIdx(x))
      if (isName(tn) || tokIsP(tn, "*") || (tn.kind == CTokenKind.Ident && CSyntax.isQualifier(tn.text))) {
        // `A B c`: one of A and B is a macro; the one spelled like a macro (`T CONST f(…)`, `STACK_FRAME Z port`); but
        // when c is spelled like a macro and called or ends the declaration, A is the type, B the name, and c a trailing
        // attribute macro (`typedef T U SEL4_DEPRECATED("…");`)
        val s = tokAt(k).text
        val c3 = nextIdx(x)
        val tc = tokAt(c3)
        val trailing: B = isName(tc) && (attrRole(c3) || (CSyntax.isMacroCase(tc.text) &&
          !CSyntax.isMacroCase(tx.text) && !attrRole(x))) &&
          (tokIsP(tokAt(nextIdx(c3)), "(") || tokIsP(tokAt(nextIdx(c3)), ";"))
        // (B defined as an attribute: A is the type)
        return if (afterArgs == k1 && (trailing || attrRole(x) ||
          (CSyntax.isMacroCase(tx.text) && !CSyntax.isMacroCase(s)))) "type" else "macro"
      }
    }
    // with arguments, the name is a macro call (or a function); without, look at what follows it
    if (afterArgs != k1) {
      return "none"
    }
    val t1 = tokAt(k1)
    if (isName(t1) || tokIsP(t1, "*") || (t1.kind == CTokenKind.Ident && (CSyntax.isQualifier(t1.text) ||
      CSyntax.isAttrKeyword(t1.text) || CSyntax.isFuncSpec(t1.text)))) {
      return "type"
    }
    if (sctx != CSpecCtx.Decl && (tokIsP(t1, ",") || tokIsP(t1, ")") || tokIsP(t1, "["))) {
      return "type"
    }
    return "none"
  }

  def specifiers(sctx: CSpecCtx.Type): CSpecs = {
    val start = here()
    val storage = Buffer.create[String]()
    val quals = Buffer.create[String]()
    val attrs = Buffer.create[String]()
    val words = Buffer.create[String]()
    var hasType = F
    var tagId: Z = -1
    var tagRef: Z = -1
    var tagKind: String = ""
    var guessed = F
    var any = F
    var done = F
    while (!done) {
      val t = cur()
      val s = t.text
      if (t.kind == CTokenKind.Ident) {
        if (CSyntax.isStorage(s)) {
          storage.append(s)
          advance()
        } else if (s == "_Atomic" && tokIsP(la(1), "(")) {
          // `_Atomic ( type-name )`: the type name is parsed (a tag defined there is declared)
          val k = here()
          advance()
          advance()
          typeName()
          expect(")")
          words.append(textOf(k, here(), -1))
          hasType = T
        } else if (CSyntax.isQualifier(s) || s == "_Atomic") {
          quals.append(s)
          words.append(s)
          advance()
        } else if (CSyntax.isFuncSpec(s)) {
          quals.append(s)
          advance()
        } else if (s == "__extension__") {
          advance()
        } else if (CSyntax.isAttrKeyword(s)) {
          attrs.append(attribute())
        } else if (CSyntax.isAlignas(s)) {
          val k = here()
          advance()
          skipBalanced()
          attrs.append(textOf(k, here(), -1))
        } else if (CSyntax.isTypeKeyword(s)) {
          words.append(s)
          hasType = T
          advance()
          if (s == "_BitInt" && isP("(")) {
            skipBalanced()
          }
        } else if (CSyntax.isTypeof(s)) {
          // `typeof ( type-name )` or `typeof ( expression )`: parsed (a statement expression's locals are declared)
          val k = here()
          advance()
          if (isP("(") && parenTypeAhead()) {
            advance()
            typeName()
            expect(")")
          } else if (expect("(")) {
            expr()
            expect(")")
          }
          words.append(textOf(k, here(), -1))
          hasType = T
        } else if (CSyntax.isTagKeyword(s)) {
          val r = tagSpecifier()
          tagId = r._1
          tagRef = r._2
          tagKind = s
          words.append(r._3)
          hasType = T
        } else if (CSyntax.isKeyword(s)) {
          done = T
        } else if (names.classOf(s) != CNameClass.Unknown && tokIsP(la(1), "(") && attrRole(here())) {
          // a function-like macro the file defines as an attribute, called, though the file also declares the name
          // (`int align;` … `align(16) void f(void)`: a declaration does not hide a macro)
          val k = here()
          advance()
          skipBalanced()
          attrs.append(textOf(k, here(), -1))
          guessed = T
        } else if (!hasType) {
          val c = names.classOf(s)
          if (isKnownType(c)) {
            if (c == CNameClass.Guess || names.isGuessed(s)) {
              guessed = T
            }
            words.append(s)
            hasType = T
            advance()
          } else if (c == CNameClass.Ordinary) {
            done = T
          } else if (typeMacroAt(here())) {
            // `DL_IMPORT(PyTypeObject) x`: the macro call stands for the type (§6.2)
            val k = here()
            advance()
            skipBalanced()
            words.append(textOf(k, here(), -1))
            hasType = T
            guessed = T
          } else {
            val how = classifyUnknown(sctx)
            if (how == "macro") {
              val k = here()
              advance()
              if (isP("(") && macroTakesArgs(k)) {
                skipBalanced()
              }
              attrs.append(textOf(k, here(), -1))
              guessed = T
            } else if (how == "type") {
              // (a bare name in a parameter list, `f(x)`, may be a K&R parameter: not recorded as a type)
              if (!(sctx == CSpecCtx.Param && (tokIsP(la(1), ",") || tokIsP(la(1), ")")))) {
                names.push(name = s, c = CNameClass.Guess, cond = "", guessed = T)
              }
              words.append(s)
              hasType = T
              guessed = T
              advance()
            } else {
              done = T
            }
          }
        } else {
          // after the type: a name followed by another name is a macro standing for an attribute (`void NORETURN f()`),
          // unless the second is the macro (`int x UNUSED;`, `int select __P((int n));`)
          val n1 = la(1)
          // (or a trailing attribute of a parameter: `memory_order __order __unused)`)
          val n2 = tokAt(nextIdx(nextIdx(here())))
          // (macros the file defines decide by their definitions: `void f(int API value)`, `int value API;`)
          val sRole = roleAt(here())
          val secondIsMacro: B = isName(n1) && sRole != "attr" && sRole != "empty" && (attrRole(nextIdx(here())) ||
            (CSyntax.isMacroCase(n1.text) && !CSyntax.isMacroCase(s)) ||
            macroArgsAt(nextIdx(nextIdx(here()))) || tokIsP(n2, ")") || tokIsP(n2, ","))
          if (names.classOf(s) == CNameClass.Unknown && ((isName(n1) && !secondIsMacro) || tokIsP(n1, "*") || (tokIsP(n1, "(") &&
            (CSyntax.isMacroCase(s) || sRole == "attr" || sRole == "empty") && isName(tokAt(skipFrom(nextIdx(here()))))))) {
            val k = here()
            advance()
            if (isP("(") && macroTakesArgs(k)) {
              skipBalanced()
            }
            attrs.append(textOf(k, here(), -1))
            guessed = T
          } else {
            done = T
          }
        }
      } else if (attrHere()) {
        attrs.append(attribute())
      } else {
        done = T
      }
      if (!done) {
        any = T
      }
    }
    return CSpecs(startTok = start, storage = storage.toIS, quals = quals.toIS, attrs = attrs.toIS, typeWords = words.toIS,
      hasType = hasType, tagId = tagId, tagRef = tagRef, tagKind = tagKind, guessed = guessed, any = any)
  }

  /** `struct`/`union`/`enum` with its tag and body: (the symbol of a definition or -1, the tag token of a reference
    * without a body or -1, the type text) */
  def tagSpecifier(): (Z, Z, String) = {
    val kwTok = here()
    if (!enter()) {
      return (-1, -1, cur().text)
    }
    val r = tagSpecifierIn(kwTok)
    leave()
    return r
  }

  def tagSpecifierIn(kwTok: Z): (Z, Z, String) = {
    val kw = cur().text
    val fb0 = fbSeen
    val attrs = Buffer.create[String]()
    advance()
    while (attrHere()) {
      attrs.append(attribute())
    }
    var nameTok: Z = -1
    // `struct PACKED tag {`: a macro standing for an attribute before the tag (§6.2); with `:`, only before a fixed
    // underlying type (`enum PACKED E : int {`), not before a bit field (`enum E x : 1;`)
    while (isName(cur()) && isName(la(1)) && (tokIsP(la(2), "{") || isName(la(2)) ||
      (tokIsP(la(2), ":") && kw == "enum" && startsType(nextIdx(nextIdx(nextIdx(here()))))))) {
      attrs.append(cur().text)
      advance()
      markGuess()
    }
    if (isName(cur())) {
      nameTok = here()
      advance()
    }
    // enum with a fixed underlying type (C23): `:` and a type, then `{` or `;`
    if (kw == "enum" && isP(":") && startsType(nextIdx(here()))) {
      advance()
      specifiers(CSpecCtx.TypeName)
    }
    val nm: String = if (nameTok >= 0) ts(nameTok).text else ""
    val text: String = if (nameTok >= 0) st"$kw $nm".render else kw
    if (!isP("{")) {
      if (nameTok < 0) {
        errHere(s"Expected a tag name or '{' after '$kw'")
        return (-1, nameTok, text)
      }
      val tc = tags.classOf(nm)
      if (tc == CNameClass.Unknown || (tc == CNameClass.CondTypedef &&
        !CSyntax.condImplies(dirs.conditionOf(condOf(nameTok)), tags.condOf(nm)))) {
        // the first mention of a tag the file has not declared declares it, as an incomplete type (C17 6.7.2.3):
        // a non-definition, as `struct T;` would be; a guess, since a header the parser does not see may declare it.
        // After a declaration on some paths through a conditional group only, the mention declares it on the others
        // (on those paths it is the first mention), unless its own condition implies the declaration's
        val kind0: CSymbolKind.Type = if (kw == "struct") CSymbolKind.Struct else if (kw == "union") CSymbolKind.Union else CSymbolKind.Enum
        val id = addSym(kind = kind0, name = nm, nameTok = nameTok, nameSpan = ts(nameTok).span, declSpan = spanFrom(kwTok),
          span = spanFrom(kwTok), typeText = "", specs = noSpecs(kwTok), hasInit = F, scopeId = ordScope(), owner = -1,
          ref = -1, guessed = T)
        tags.push(name = nm, c = CNameClass.Typedef, cond = "", guessed = F)
        return (id, nameTok, text)
      }
      return (-1, nameTok, text)
    }
    val kind: CSymbolKind.Type = if (kw == "struct") CSymbolKind.Struct else if (kw == "union") CSymbolKind.Union else CSymbolKind.Enum
    val nameSpan: Span = if (nameTok >= 0) ts(nameTok).span else ts(kwTok).span
    val tid = addSym(kind = kind, name = nm, nameTok = if (nameTok >= 0) nameTok else kwTok, nameSpan = nameSpan,
      declSpan = nameSpan, span = nameSpan, typeText = "", specs = noSpecs(kwTok), hasInit = F, scopeId = ordScope(),
      owner = -1, ref = -1, guessed = F)
    if (nm != "") {
      tags.push(name = nm, c = CNameClass.Typedef, cond = "", guessed = F)
    }
    val bodyStart = here()
    advance()
    if (kind == CSymbolKind.Enum) {
      val saveOwner = enumOwner
      enumOwner = tid
      itemList(CCtx.Enumerators, F)
      enumOwner = saveOwner
    } else {
      val sc = openScope(CScopeKind.Members, tid)
      itemList(CCtx.Members, F)
      closeScope(sc)
    }
    expect("}")
    val body = spanFrom(bodyStart)
    while (attrHere()) {
      attrs.append(attribute())
    }
    // (`span` becomes the whole declaration when the declaration around it ends: `wholeTagSpan`)
    syms.data(tid) = syms.data(tid)(declSpan = spanFrom(kwTok), span = spanFrom(kwTok), bodySpanOpt = Some(body),
      isDefinition = T, attributes = attrs.toIS, guessed = guessNote, uncertain = syms.data(tid).uncertain || fbSeen > fb0)
    return (tid, -1, text)
  }

  def enumerator(): Unit = {
    if (isP(",")) {
      errHere("Expected an enumerator")
      advance()
      return
    }
    if (!isName(cur())) {
      errHere("Expected an enumerator")
      sync()
      return
    }
    val k = here()
    if (tokIsP(la(1), "(")) {
      // a macro producing enumerators: `SEL4_FORCE_LONG_ENUM(seL4_Syscall_ID)` (§6.2)
      advance()
      skipBalanced()
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as an enumerator (§6.2)"))
      if (isP(",")) {
        advance()
      }
      return
    }
    advance()
    while (attrHere()) {
      attribute()
    }
    var hasInit = F
    if (isP("=")) {
      advance()
      condExpr()
      hasInit = T
    }
    val nm = ts(k).text
    addSym(kind = CSymbolKind.Enumerator, name = nm, nameTok = k, nameSpan = ts(k).span, declSpan = spanFrom(k),
      span = spanFrom(k), typeText = "", specs = noSpecs(k), hasInit = hasInit, scopeId = ordScope(),
      owner = enumOwner, ref = -1, guessed = F)
    names.push(name = nm, c = CNameClass.Ordinary, cond = "", guessed = F)
    if (peekP(",")) {
      advance()
    } else if (undecidedAt(follow(pos)) < 0 && !isP("}") && !atEnd()) {
      errHere("Expected ',' or '}'")
    }
  }

  def noSpecs(k: Z): CSpecs = {
    return CSpecs(startTok = k, storage = ISZ(), quals = ISZ(), attrs = ISZ(), typeWords = ISZ(), hasType = F,
      tagId = -1, tagRef = -1, tagKind = "", guessed = F, any = F)
  }

  /** a macro invocation where a declaration was expected (`DEFINE_MODULE(x)`, `DECLARE_X(name);`): kept opaque, with
    * or without `;` (§6.2 macros used as syntax) */
  def macroInvocation(): Unit = {
    val k = here()
    advance()
    skipBalanced()
    if (peekP(";")) {
      advance()
    }
    regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as a declaration (§6.2)"))
    if (peekP("{")) {
      // a definition whose head is a macro: its body is parsed as a function body without a function
      val sc = openScope(CScopeKind.Function, -1)
      compound(F)
      closeScope(sc)
    }
  }

  /** after a declarator: attributes, an asm label, and macros taken as attributes (`void f(void) __THROW;`) */
  def declaratorTail(): ISZ[String] = {
    val r = Buffer.create[String]()
    var more = T
    while (more) {
      val t = cur()
      if (attrHere()) {
        r.append(attribute())
      } else if (t.kind == CTokenKind.Ident && CSyntax.isAsm(t.text)) {
        val k = here()
        advance()
        while (cur().kind == CTokenKind.Ident && (CSyntax.isQualifier(cur().text) || cur().text == "goto" || cur().text == "inline")) {
          advance()
        }
        skipBalanced()
        r.append(textOf(k, here(), -1))
      } else if (isName(t) && !isKnownType(names.classOf(t.text)) && !(lastTok >= 0 &&
        toks.source.lineOf(t.span.offset) > toks.source.lineOf(ts(lastTok).span.offset) && (isName(la(1)) || tokIsP(la(1), "*")))) {
        // no name can follow a complete declarator: a macro standing for attributes (`… __THROW;`, §6.2); not a name
        // that starts a declaration on a new line (`eap_state *esp;` of a K&R definition). A macro whose argument is a
        // parenthesized list supplies a parameter list (`int select __P((int n));`)
        if (tokIsP(la(1), "(") && tokIsP(la(2), "(")) {
          protoMacro = T
        }
        val k = here()
        advance()
        if (isP("(") && macroTakesArgs(k)) {
          skipBalanced()
        }
        r.append(textOf(k, here(), -1))
        markGuess()
      } else {
        more = F
      }
    }
    return r.toIS
  }

  /** a declaration in `ctx` (`File`, `Linkage`, `Members`, or `Block`, which also reads a `for` declaration), up to and
    * with its `;`, or a function definition at file scope; an object-like macro alone on its line is kept opaque */
  def declaration(ctx: CCtx.Type): Unit = {
    val start = here()
    if (standaloneMacro(ctx)) {
      return
    }
    val fb0 = fbSeen
    val specs = specifiers(CSpecCtx.Decl)
    if (!specs.any) {
      if (isName(cur()) && tokIsP(la(1), "(") && (ctx == CCtx.File || ctx == CCtx.Linkage || ctx == CCtx.Members)) {
        macroInvocation()
        return
      }
      errHere("Expected a declaration")
      sync()
      addError(start)
      return
    }
    if (isP(";")) {
      // only specifiers: a tag declaration, or an anonymous member
      advance()
      wholeTagSpan(specs, start, fb0)
      if (specs.tagId >= 0 && specs.tagRef >= 0 && !syms.data(specs.tagId).isDefinition && specs.typeWords.size == 1) {
        // `struct T;` as the first mention of `T`: an explicit forward declaration, not one inferred from a use
        syms.data(specs.tagId) = syms.data(specs.tagId)(guessed = F)
      }
      if (ctx == CCtx.Members && specs.tagId >= 0 && syms.data(specs.tagId).name == "") {
        val tagSym = syms.data(specs.tagId)
        addSym(kind = CSymbolKind.Field, name = "", nameTok = specs.tagId, nameSpan = tagSym.nameSpan,
          declSpan = spanFrom(start), span = spanFrom(start), typeText = st"${(specs.typeWords, " ")}".render,
          specs = specs, hasInit = F, scopeId = scope, owner = scopes.data(scope).owner, ref = specs.tagId,
          guessed = F)
      } else if (specs.tagRef >= 0 && specs.tagId < 0 && specs.typeWords.size == 1) {
        // (a tag already declared, redeclared by `struct T;`)
        // `struct T;`: a forward declaration
        val kind: CSymbolKind.Type = if (specs.tagKind == "struct") CSymbolKind.Struct else if (specs.tagKind == "union") CSymbolKind.Union else CSymbolKind.Enum
        addSym(kind = kind, name = ts(specs.tagRef).text, nameTok = specs.tagRef, nameSpan = ts(specs.tagRef).span,
          declSpan = spanFrom(start), span = spanFrom(start), typeText = "", specs = specs, hasInit = F,
          scopeId = ordScope(), owner = -1, ref = -1, guessed = F)
      }
      return
    }
    val specText = st"${(specs.typeWords, " ")}".render
    val declSyms = Buffer.create[Z]()
    var first = T
    var more = T
    while (more) {
      val dStart = here()
      guessNote = F
      protoMacro = F
      val d = declarator(F)
      val tail = declaratorTail()
      val macroDeclarator: B = d.nameTok < 0 && guessNote && d.endTok > dStart
      if (!macroDeclarator && d.nameTok < 0 && !(ctx == CCtx.Members && isP(":"))) {
        errHere("Expected a declarator")
        sync()
        return
      }
      if (!macroDeclarator) {
        if ((ctx == CCtx.File || ctx == CCtx.Linkage) && first && d.isFn && !isP("{") && !isP(";") && !isP(",") &&
          !isP("=") && d.params.nonEmpty && knrParams(d.params) && startsKnRDecl()) {
          // a K&R definition (§6.2 needs none; recovered): the declarations give the parameters their types
          knrDeclarations(d)
        }
        if ((ctx == CCtx.File || ctx == CCtx.Linkage) && first && d.isFn && isP("{")) {
          functionDefinition(start = start, specs = specs, specText = specText, d = d, tail = tail, fb0 = fb0)
          return
        }
        if (ctx == CCtx.Members && isP(":")) {
          advance()
          condExpr()
        }
        while (attrHere()) {
          attribute()
        }
        val isTypedef = specs.isTypedef
        val isFn: B = d.isFn || (protoMacro && !d.hasSuffix)
        val kind: CSymbolKind.Type =
          if (isTypedef) CSymbolKind.Typedef
          else if (ctx == CCtx.Members) CSymbolKind.Field
          else if (isFn) CSymbolKind.Function
          else if (ctx == CCtx.File || ctx == CCtx.Linkage) CSymbolKind.Global
          else CSymbolKind.Local
        val nameTok: Z = if (d.nameTok >= 0) d.nameTok else dStart
        val typeText: String = typeTextOf(specText, d)
        val owner: Z = if (ctx == CCtx.Members) scopes.data(scope).owner else if (kind == CSymbolKind.Local) fn else -1
        val sc: Z = if (ctx == CCtx.Members) scope else ordScope()
        // (the symbol and its name come before the initializer: C puts the name in scope there, and its locals, in a
        // statement expression, come after it in source order)
        val id = addSym(kind = kind, name = d.name, nameTok = nameTok,
          nameSpan = if (d.nameTok >= 0) ts(d.nameTok).span else Span(offsetOf(dStart), 0), declSpan = spanFrom(dStart),
          span = spanFrom(start), typeText = typeText, specs = specs(attrs = specs.attrs ++ tail), hasInit = F,
          scopeId = sc, owner = owner, ref = specs.tagId, guessed = guessNote)
        if (d.name != "" && ctx != CCtx.Members) {
          names.push(name = d.name, c = if (isTypedef) CNameClass.Typedef else CNameClass.Ordinary, cond = "", guessed = F)
        }
        if (isP("=")) {
          advance()
          initializer()
          syms.data(id) = syms.data(id)(hasInit = T, declSpan = spanFrom(dStart))
        }
        if (d.isFn) {
          for (p <- d.params) {
            syms.data(p) = syms.data(p)(owner = id)
          }
          if (d.protoScope >= 0) {
            scopes.data(d.protoScope) = scopes.data(d.protoScope)(owner = id)
          }
          syms.data(id) = syms.data(id)(sigSpanOpt = Some(spanFrom(start)))
        }
        // (`extern int x = 1;` defines x: an initializer makes a definition)
        if (kind == CSymbolKind.Global || kind == CSymbolKind.Local || kind == CSymbolKind.Typedef) {
          syms.data(id) = syms.data(id)(isDefinition = !ops.ISZOps(specs.storage).contains("extern") || syms.data(id).hasInit)
        }
        declSyms.append(id)
      }
      first = F
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    val after = follow(pos)
    if (undecidedAt(after) >= 0) {
      // a missing `;` before a conditional group: reported there, and the group is left to the list (§6.2)
      errs.append((tokAt(after).span, "Expected ';'"))
    } else if (!isP(";") && ctx == CCtx.File && here() > start && isName(cur()) &&
      toks.source.lineOf(cur().span.offset) > toks.source.lineOf(lastEnd)) {
      // a declaration generated by a macro that supplies the `;`
      regions.append(Region(RegionKind.Uncertain, spanFrom(start), "declaration without ';' (a macro may supply it)"))
    } else {
      expect(";")
    }
    // read across a conditional branch taken with the source around it: uncertain (§6.2)
    val fb = fbSeen > fb0
    for (id <- declSyms.toIS) {
      syms.data(id) = syms.data(id)(span = spanFrom(start), uncertain = syms.data(id).uncertain || fb)
    }
    wholeTagSpan(specs, start, fb0)
  }

  /** a tag defined in the specifiers of a declaration: its `span` is the whole declaration (its `declSpan` stays its
    * specifier), and it is uncertain when the declaration was read across a fallback branch */
  def wholeTagSpan(specs: CSpecs, start: Z, fb0: Z): Unit = {
    if (specs.tagId >= 0) {
      val t = syms.data(specs.tagId)
      syms.data(specs.tagId) = t(span = spanFrom(start), uncertain = t.uncertain || fbSeen > fb0)
    }
  }

  /** an unknown name alone on its line where a declaration starts: an object-like macro (`__BEGIN_DECLS`,
    * `_END_STD_C`), kept opaque (§6.2); not when a name and `(` follow it (`T` on its own line before `f(…)`), and not
    * when a name not spelled like a macro starts a declaration that parses without an error (`fenv_t` on its own line,
    * then `env;`), and never for a macro the file defines as an attribute or a type (`roleAt`) */
  def standaloneMacro(ctx: CCtx.Type): B = {
    val t = cur()
    val role = roleAt(here())
    if (standaloneTrial || !isName(t) || role == "attr" || role == "type") {
      // (a macro the file defines as an attribute or a type belongs to the declaration after it: `align(16)` on its
      // own line before `void f(void)`)
      return F
    }
    if (names.classOf(t.text) != CNameClass.Unknown) {
      return F
    }
    val src = toks.source
    val line = src.lineOf(t.span.offset)
    if ((CSyntax.isMacroCase(t.text) || ctx == CCtx.File || ctx == CCtx.Linkage) && tokIsP(la(1), "(") &&
      (lastTok < 0 || src.lineOf(ts(lastTok).span.end) < line)) {
      // `DEFINE_MODULE(x)` or `compile_assert(n, e)` alone on its line, without `;` (§6.2): a macro invocation, not an
      // attribute of what follows (at file scope no call stands alone in C99, whatever its spelling)
      val after = skipFrom(nextIdx(here()))
      val a = tokAt(after)
      val endLine = src.lineOf(tokAt(lastTokBefore(after)).span.offset)
      if (after >= limit || a.kind == CTokenKind.Eof || src.lineOf(a.span.offset) > endLine) {
        macroInvocation()
        return T
      }
    }
    val n1 = la(1)
    if (lastTok >= 0 && src.lineOf(ts(lastTok).span.end) >= line && !(tokIsP(n1, "}") && tokIsP(ts(lastTok), "{"))) {
      return F
    }
    if (!atEnd() && n1.kind != CTokenKind.Eof && src.lineOf(n1.span.offset) == line && !tokIsP(n1, ";") &&
      !tokIsP(n1, "}")) {
      return F
    }
    // `T` on its own line before `f(…)` (a return type), unless it is spelled like a macro or a macro call follows
    if (isName(n1) && tokIsP(la(2), "(") && !CSyntax.isMacroCase(t.text) && !macroArgsAt(nextIdx(nextIdx(here())))) {
      return F
    }
    if (!CSyntax.isMacroCase(t.text) && isName(n1)) {
      // a declaration that parses: a type on its own line
      val m = mark()
      standaloneTrial = T
      declaration(ctx)
      standaloneTrial = F
      val ok = errs.size == m.errs && syms.size > m.syms
      reset(m)
      if (ok) {
        return F
      }
    }
    val k = here()
    advance()
    if (peekP(";")) {
      advance()
    }
    regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro on its own line used as a declaration (§6.2)"))
    return T
  }

  /** the parameters are bare names (`f(a, b)`): read as unnamed parameters of a guessed type, or as names without a
    * type when the name is an ordinary identifier already */
  def knrParams(ps: ISZ[Z]): B = {
    for (p <- ps) {
      val x = syms.data(p)
      val bareType: B = x.name == "" && x.typeText != "" && !ops.StringOps(x.typeText).contains(" ")
      val bareName: B = x.name != "" && x.typeText == ""
      if (!bareType && !bareName) {
        return F
      }
    }
    return T
  }

  def startsKnRDecl(): B = {
    val t = cur()
    return t.kind == CTokenKind.Ident && (CSyntax.isTypeKeyword(t.text) || CSyntax.isTagKeyword(t.text) ||
      CSyntax.isQualifier(t.text) || t.text == "register" || (isName(t) && isKnownType(names.classOf(t.text))) ||
      (isName(t) && (isName(la(1)) || tokIsP(la(1), "*"))))
  }

  /** the declaration list of a K&R definition, up to its body: each declared name types the parameter of that name */
  def knrDeclarations(d: CDeclr): Unit = {
    while (!isP("{") && !atEnd() && startsKnRDecl()) {
      val k = here()
      val specs = specifiers(CSpecCtx.Decl)
      val specText = st"${(specs.typeWords, " ")}".render
      var more = T
      while (more) {
        val pd = declarator(F)
        for (p <- d.params if pd.name != "" && ((syms.data(p).name == "" && syms.data(p).typeText == pd.name) ||
          (syms.data(p).name == pd.name && syms.data(p).typeText == ""))) {
          val x = syms.data(p)
          syms.data(p) = x(name = pd.name, nameSpan = x.declSpan, typeText = typeTextOf(specText, pd), guessed = F)
        }
        if (isP(",")) {
          advance()
        } else {
          more = F
        }
      }
      expect(";")
      if (here() == k) {
        return
      }
    }
  }

  def addError(start: Z): Unit = {
    if (ordScope() == 0 && follow(pos) > start) {
      val sp = spanFrom(start)
      addSym(kind = CSymbolKind.Error, name = "", nameTok = start, nameSpan = Span(sp.offset, 0), declSpan = sp,
        span = sp, typeText = "", specs = noSpecs(start), hasInit = F, scopeId = 0, owner = -1, ref = -1,
        guessed = F)
    }
  }

  /** the declared type: the specifiers and the declarator without its name (a function's: its return type) */
  def typeTextOf(specText: String, d: CDeclr): String = {
    // a function's: its declarator without its name and its own parameter list (`int (*f(void))(int)`: `int (*)(int)`)
    val dt: String = if (d.isFn && d.paramsStart >= 0) textOmitting(d.startTok, d.endTok, d.nameTok, d.paramsStart, d.paramsEnd)
      else if (d.isFn) textOf(d.startTok, d.ptrEndTok, -1) else textOf(d.startTok, d.endTok, d.nameTok)
    return if (dt == "") specText else if (specText == "") dt else st"$specText $dt".render
  }

  /** a function definition; `fb0`: `fbSeen` at its start (its signature read across a fallback branch makes it
    * uncertain; its body's declarations are judged on their own) */
  def functionDefinition(start: Z, specs: CSpecs, specText: String, d: CDeclr, tail: ISZ[String], fb0: Z): Unit = {
    val sig = spanFrom(start)
    val sigFallback: B = fbSeen > fb0
    val fid = addSym(kind = CSymbolKind.Function, name = d.name, nameTok = d.nameTok, nameSpan = ts(d.nameTok).span,
      declSpan = spanFrom(d.startTok), span = sig, typeText = typeTextOf(specText, d),
      specs = specs(attrs = specs.attrs ++ tail), hasInit = F, scopeId = ordScope(), owner = -1,
      ref = specs.tagId, guessed = guessNote)
    for (p <- d.params) {
      syms.data(p) = syms.data(p)(owner = fid)
    }
    names.push(name = d.name, c = CNameClass.Ordinary, cond = "", guessed = F)
    val saveScope = scope
    if (d.protoScope >= 0) {
      scopes.data(d.protoScope) = scopes.data(d.protoScope)(owner = fid)
      // the body sees the parameters: its scope is inside the prototype scope
      scope = d.protoScope
    }
    val sc = openScope(CScopeKind.Function, fid)
    for (p <- d.params if syms.data(p).name != "") {
      names.push(name = syms.data(p).name, c = CNameClass.Ordinary, cond = "", guessed = F)
    }
    if (d.protoScope >= 0 && d.protoScope < protoTags.size) {
      for (t <- protoTags.data(d.protoScope)) {
        tags.push(name = t._1, c = t._2, cond = t._3, guessed = t._4)
      }
    }
    val saveFn = fn
    fn = fid
    val bodyStart = here()
    compound(F)
    fn = saveFn
    closeScope(sc)
    scope = saveScope
    syms.data(fid) = syms.data(fid)(declSpan = spanFrom(d.startTok), span = spanFrom(start), sigSpanOpt = Some(sig),
      bodySpanOpt = Some(spanFrom(bodyStart)), isDefinition = T, uncertain = syms.data(fid).uncertain || sigFallback)
    wholeTagSpan(specs, start, fb0)
  }

  /** `(` in a declarator starts a nested declarator (not a parameter list) */
  def nestedDeclaratorAt(abstractOk: B): B = {
    val t1 = la(1)
    if (tokIsP(t1, "*") || tokIsP(t1, "^") || attrAt(nextIdx(here()))) {
      return T
    }
    if (tokIsP(t1, "(") || tokIsP(t1, "[")) {
      return !abstractOk
    }
    if (isName(t1)) {
      return !isKnownType(names.classOf(t1.text)) || !abstractOk
    }
    return F
  }

  /** the token at `k` continues a declarator: a pointer, a nested declarator or parameter list, or a name */
  def declaratorAfter(k: Z): B = {
    val a = tokAt(k)
    return tokIsP(a, "*") || tokIsP(a, "^") || tokIsP(a, "(") || isName(a)
  }

  def declarator(abstractOk: B): CDeclr = {
    val start = here()
    if (!enter()) {
      return CDeclr(name = "", nameTok = -1, startTok = start, endTok = here(), ptrEndTok = start, isFn = F,
        params = ISZ(), protoScope = -1, hasPointer = F, hasSuffix = F, paramsStart = -1, paramsEnd = -1)
    }
    // a macro standing for an attribute before the rest of the declarator: `(LIBXML_ATTR_ALLOC_SIZE(1) *f)(…)` (§6.2;
    // a macro call with nothing after it is the declarator itself, below)
    var attrMore = T
    while (attrMore) {
      if (isName(cur()) && tokIsP(la(1), "(") && ((attrRole(here()) && roleInfoAt(here())._2) ||
        (names.classOf(cur().text) == CNameClass.Unknown && CSyntax.isMacroCase(cur().text) && macroArgsAt(nextIdx(here())) &&
          declaratorAfter(skipFrom(nextIdx(here())))))) {
        advance()
        skipBalanced()
        markGuess()
      } else if (isName(cur()) && attrRole(here()) && !roleInfoAt(here())._2 && declaratorAfter(nextIdx(here()))) {
        // an object-like one: only its name (`API (*f)(void)`)
        advance()
        markGuess()
      } else {
        attrMore = F
      }
    }
    var hasPointer = F
    while (isP("*") || isP("^")) {
      hasPointer = T
      advance()
      var q = T
      while (q) {
        val t = cur()
        if (t.kind == CTokenKind.Ident && (CSyntax.isQualifier(t.text) || t.text == "_Atomic")) {
          advance()
        } else if (attrHere()) {
          attribute()
        } else if (isName(t) && tokIsP(la(1), "(") && attrRole(here()) && roleInfoAt(here())._2) {
          // a called function-like macro the file defines as an attribute, though the file may declare the name
          // (`int align;` … `int *align(16) p;`)
          advance()
          skipBalanced()
          markGuess()
        } else if (isName(t) && names.classOf(t.text) == CNameClass.Unknown && ((isName(la(1)) &&
          (attrRole(here()) || (!attrRole(nextIdx(here())) &&
            !(CSyntax.isMacroCase(la(1).text) && !CSyntax.isMacroCase(t.text))))) || tokIsP(la(1), "*") ||
          (tokIsP(la(1), "(") && (macroArgsAt(nextIdx(here())) || attrRole(here()))))) {
          // (`* A B`: A is the macro unless B is spelled like one and A is not: `cte_t *rootSlot UNUSED;`; macros the
          // file defines decide by their definitions)
          // a macro standing for a qualifier or attribute: `tcb_t *UNUSED p`, `char *__nonnull((1)) f(…)` (§6.2)
          val k = here()
          advance()
          if (isP("(") && macroTakesArgs(k)) {
            skipBalanced()
          }
          markGuess()
        } else {
          q = F
        }
      }
    }
    val ptrEnd = here()
    var name: String = ""
    var nameTok: Z = -1
    var isFn = F
    var params = ISZ[Z]()
    var protoScope: Z = -1
    var inner: Option[CDeclr] = None()
    if (isName(cur()) && CSyntax.isMacroCase(cur().text) && tokIsP(la(1), "(") && macroArgsAt(nextIdx(here()))) {
      // a macro producing the declarator: `double EXFUN(fast_sin, (double));` (§6.2); no name is known
      val k = here()
      advance()
      skipBalanced()
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as a declarator (§6.2)"))
      markGuess()
      leave()
      return CDeclr(name = "", nameTok = -1, startTok = start, endTok = here(), ptrEndTok = ptrEnd, isFn = F,
        params = ISZ(), protoScope = -1, hasPointer = hasPointer, hasSuffix = F, paramsStart = -1, paramsEnd = -1)
    } else if (isName(cur())) {
      nameTok = here()
      name = cur().text
      advance()
    } else if (isP("(") && nestedDeclaratorAt(abstractOk)) {
      advance()
      val d = declarator(abstractOk)
      expect(")")
      inner = Some(d)
      name = d.name
      nameTok = d.nameTok
    }
    var hasSuffix = F
    var firstSuffix = T
    var paramsStart: Z = -1
    var paramsEnd: Z = -1
    var more = T
    while (more) {
      if (isP("[")) {
        advance()
        while (cur().kind == CTokenKind.Ident && (CSyntax.isQualifier(cur().text) || cur().text == "static")) {
          advance()
        }
        if (isP("*") && tokIsP(la(1), "]")) {
          advance()
        } else if (!isP("]")) {
          assignExpr()
        }
        expect("]")
        hasSuffix = T
        firstSuffix = F
      } else if (isP("(")) {
        val ps = here()
        val r = parameterList()
        if (firstSuffix) {
          inner match {
            case Some(d) if d.hasPointer || d.hasSuffix =>
            case _ =>
              isFn = T
              params = r._1
              protoScope = r._2
              paramsStart = ps
              paramsEnd = here()
          }
        }
        hasSuffix = T
        firstSuffix = F
      } else if (isName(cur()) && attrRole(here()) && !roleInfoAt(here())._2 && (tokIsP(la(1), "(") || tokIsP(la(1), "["))) {
        // an object-like macro the file defines as nothing or an attribute, before the rest of the declarator
        // (`int f E(int x);`): only its name
        advance()
        markGuess()
      } else {
        more = F
      }
    }
    inner match {
      case Some(d) if d.isFn =>
        isFn = T
        params = d.params
        protoScope = d.protoScope
        paramsStart = d.paramsStart
        paramsEnd = d.paramsEnd
      case _ =>
    }
    leave()
    val innerPointer: B = inner.nonEmpty && inner.get.hasPointer
    return CDeclr(name = name, nameTok = nameTok, startTok = start, endTok = here(), ptrEndTok = ptrEnd, isFn = isFn,
      params = params, protoScope = protoScope, hasPointer = hasPointer || innerPointer, hasSuffix = hasSuffix,
      paramsStart = paramsStart, paramsEnd = paramsEnd)
  }

  /** `( … )` of a function declarator: (its parameter symbols, its prototype scope) */
  def parameterList(): (ISZ[Z], Z) = {
    val saveGuess = guessNote
    advance()
    val sc = openScope(CScopeKind.Prototype, -1)
    val ps = Buffer.create[Z]()
    if (isId("void") && tokIsP(la(1), ")")) {
      advance()
    }
    var more = !isP(")")
    while (more && !atEnd()) {
      if (isP("...")) {
        advance()
      } else if (isName(cur()) && CSyntax.isMacroCase(cur().text) && names.classOf(cur().text) == CNameClass.Unknown &&
        tokIsP(la(1), "(") && !tokIsP(la(2), "*")) {
        // a macro producing parameters (`MCS_COND(seL4_Word reply, seL4_Word *mr2)`, §6.2)
        val k = here()
        advance()
        skipBalanced()
        regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as parameters (§6.2)"))
      } else {
        val k = here()
        val specs = specifiers(CSpecCtx.Param)
        if (!specs.any) {
          if (isName(cur()) && (tokIsP(la(1), ",") || tokIsP(la(1), ")"))) {
            // a K&R identifier list
            val nm = cur().text
            val nt = here()
            advance()
            ps.append(addSym(kind = CSymbolKind.Param, name = nm, nameTok = nt, nameSpan = ts(nt).span, declSpan = spanFrom(nt),
              span = spanFrom(nt), typeText = "", specs = noSpecs(nt), hasInit = F, scopeId = sc, owner = -1,
              ref = -1, guessed = F))
          } else {
            errHere("Expected a parameter declaration")
            while (!isP(",") && !isP(")") && !atEnd()) {
              skipBalanced()
            }
          }
        } else {
          guessNote = F
          val d = declarator(T)
          val ptail = declaratorTail()
          val specText = st"${(specs.typeWords, " ")}".render
          val id = addSym(kind = CSymbolKind.Param, name = d.name, nameTok = if (d.nameTok >= 0) d.nameTok else k,
            nameSpan = if (d.nameTok >= 0) ts(d.nameTok).span else Span(offsetOf(here()), 0),
            declSpan = spanFrom(k), span = spanFrom(k), typeText = typeTextOf(specText, d(isFn = F)),
            specs = specs(attrs = specs.attrs ++ ptail), hasInit = F, scopeId = sc, owner = -1, ref = specs.tagId, guessed = guessNote)
          ps.append(id)
          if (d.name != "") {
            names.push(name = d.name, c = CNameClass.Ordinary, cond = "", guessed = F)
          }
        }
      }
      if (isP(",")) {
        advance()
      } else {
        more = F
      }
    }
    expect(")")
    closeScope(sc)
    guessNote = saveGuess
    return (ps.toIS, sc)
  }

  def typeName(): Unit = {
    specifiers(CSpecCtx.TypeName)
    declarator(T)
  }

  def initializer(): Unit = {
    if (isP("{")) {
      initializerList()
    } else {
      assignExpr()
    }
  }

  def initializerList(): Unit = {
    if (!enter()) {
      return
    }
    advance()
    var more = !isP("}")
    while (more && !atEnd()) {
      // designators
      var desig = F
      var d = T
      while (d) {
        if (isP(".") && isName(la(1))) {
          advance()
          advance()
          desig = T
        } else if (isP("[")) {
          advance()
          condExpr()
          if (isP("...")) {
            advance()
            condExpr()
          }
          expect("]")
          desig = T
        } else {
          d = F
        }
      }
      if (desig) {
        if (isP("=")) {
          advance()
        }
      } else if (isName(cur()) && tokIsP(la(1), ":")) {
        // GNU `field: value`
        advance()
        advance()
      }
      initializer()
      if (isP(",")) {
        advance()
        more = !isP("}")
      } else {
        more = F
      }
    }
    expect("}")
    leave()
  }

  // ------------------------------------------------------------------------------------------------ statements

  /** what a block item starting with an identifier is (§6.2 typedef ambiguity): `decl`, `expr`, or `ambiguous` */
  def blockItemKind(): String = {
    val t = cur()
    if (t.kind != CTokenKind.Ident) {
      return if (attrHere()) "decl" else "expr"
    }
    val s = t.text
    if (CSyntax.isStorage(s) || CSyntax.isQualifier(s) || CSyntax.isFuncSpec(s) || CSyntax.isTypeKeyword(s) ||
      CSyntax.isTagKeyword(s) || CSyntax.isTypeof(s) || CSyntax.isAlignas(s) || s == "_Atomic") {
      return "decl"
    }
    if (CSyntax.isAttrKeyword(s)) {
      // `__attribute__((fallthrough));` is a statement
      val k = skipFrom(nextIdx(here()))
      return if (tokIsP(tokAt(k), ";")) "expr" else "decl"
    }
    if (s == "__extension__") {
      return if (startsType(nextIdx(here())) || CSyntax.isStorage(la(1).text)) "decl" else "expr"
    }
    if (CSyntax.isKeyword(s)) {
      return "expr"
    }
    val n1 = la(1)
    if (tokIsP(n1, ":")) {
      return "expr"
    }
    val c = names.classOf(s)
    if (c == CNameClass.Ordinary) {
      return "expr"
    }
    val followsAsType: B = isName(n1) || tokIsP(n1, "*") || tokIsP(n1, "(") || attrAt(nextIdx(here())) ||
      (n1.kind == CTokenKind.Ident && (CSyntax.isQualifier(n1.text) || CSyntax.isStorage(n1.text)))
    if (c == CNameClass.Typedef || c == CNameClass.Guess) {
      return if (followsAsType) "decl" else "expr"
    }
    if (c == CNameClass.CondTypedef) {
      return if (followsAsType) "ambiguous" else "expr"
    }
    // unknown: a guess only where an expression would make no sense
    if (isName(n1) || (n1.kind == CTokenKind.Ident && (CSyntax.isQualifier(n1.text) || CSyntax.isStorage(n1.text))) ||
      macroRunToType(here(), T)) {
      return "decl"
    }
    if (tokIsP(n1, "*")) {
      var k = nextIdx(here())
      while (tokIsP(tokAt(k), "*")) {
        k = nextIdx(k)
      }
      // names after the pointers: the declared name, after macros standing for qualifiers (`T *UNUSED p`)
      var names = 0
      while (isName(tokAt(k)) && names < 4) {
        k = nextIdx(k)
        names = names + 1
      }
      if (names > 0) {
        val a = tokAt(k)
        if (tokIsP(a, ";") || tokIsP(a, "=") || tokIsP(a, ",") || tokIsP(a, "[")) {
          return "decl"
        }
      }
    }
    return "expr"
  }

  def blockItem(): Unit = {
    if (isId("_Static_assert") || isId("static_assert")) {
      staticAssert()
      return
    }
    blockItemKind() match {
      case "decl" => declaration(CCtx.Block)
      case "ambiguous" => ambiguousItem()
      case _ => statement()
    }
  }

  /** a block item whose first name is a typedef under some conditions only (§6.2): both readings when both parse */
  def ambiguousItem(): Unit = {
    val nameTok = here()
    val nm = cur().text
    // (the condition before either reading: the declaration reading may redeclare the name, `T(T);`)
    val cond = names.condOf(nm)
    val m = mark()
    val saveCut = cut
    statement()
    val exprOk = errs.size == m.errs
    val exprEnd = here()
    reset(m)
    cut = saveCut
    val symStart = syms.size
    declaration(CCtx.Block)
    val declOk = errs.size == m.errs
    if (declOk && exprOk && here() == exprEnd) {
      var k = symStart
      while (k < syms.size) {
        syms.data(k) = syms.data(k)(ambiguous = T)
        k = k + 1
      }
      ambs.append(CAmbiguity(span = spanFrom(nameTok), name = nm, nameSpan = ts(nameTok).span,
        typedefCond = cond, readings = ISZ("declaration", "expression")))
    } else if (!declOk && exprOk) {
      reset(m)
      cut = saveCut
      statement()
    }
  }

  def compound(newScope: B): Unit = {
    if (!expect("{")) {
      return
    }
    val sc: Z = if (newScope) openScope(CScopeKind.Block, fn) else -1
    itemList(CCtx.Block, F)
    expect("}")
    if (sc >= 0) {
      closeScope(sc)
    }
  }

  def statement(): Unit = {
    if (!enter()) {
      return
    }
    val t = cur()
    if (t.kind == CTokenKind.Ident) {
      t.text match {
        case "if" =>
          advance()
          parenExpr()
          statement()
          if (isIdNoDecide("else")) {
            advance()
            statement()
          }
        case "while" =>
          advance()
          parenExpr()
          statement()
        case "do" =>
          advance()
          statement()
          if (isId("while")) {
            advance()
          } else {
            errHere("Expected 'while'")
          }
          parenExpr()
          expectSemi()
        case "for" => forStatement()
        case "switch" =>
          advance()
          parenExpr()
          statement()
        case "case" =>
          advance()
          condExpr()
          if (isP("...")) {
            advance()
            condExpr()
          }
          expect(":")
          labeledRest()
        case "default" =>
          advance()
          expect(":")
          labeledRest()
        case "goto" =>
          advance()
          if (isP("*")) {
            advance()
            expr()
          } else if (isName(cur())) {
            advance()
          } else {
            errHere("Expected a label")
          }
          expectSemi()
        case "continue" =>
          advance()
          expectSemi()
        case "break" =>
          advance()
          expectSemi()
        case "return" =>
          advance()
          if (!isP(";")) {
            expr()
          }
          expectSemi()
        case "else" =>
          // the `else` of an `if` in another conditional branch (`#if A … if (x) … #endif #if B else #endif`)
          val k = here()
          val c = condOf(k)
          val atBranchStart: B = !c.isNone && dirs.groups(c.group).branches(c.branch).tokStart == k
          if (!atBranchStart) {
            errHere("'else' without 'if'")
          }
          advance()
          regions.append(Region(RegionKind.Uncertain, spanFrom(k), "'else' whose 'if' is in another conditional branch (§6.2)"))
          if (!isP("}") && !atEnd()) {
            statement()
          }
        case "__label__" =>
          advance()
          while (isName(cur()) || isP(",")) {
            advance()
          }
          expectSemi()
        case _ =>
          if (CSyntax.isAsm(t.text)) {
            asmStatement()
          } else if (isName(t) && tokIsP(la(1), ":")) {
            val k = here()
            advance()
            advance()
            addSym(kind = CSymbolKind.Label, name = t.text, nameTok = k, nameSpan = t.span, declSpan = spanFrom(k),
              span = spanFrom(k), typeText = "", specs = noSpecs(k), hasInit = F, scopeId = scope, owner = fn,
              ref = -1, guessed = F)
            while (attrHere()) {
              attribute()
            }
            labeledRest()
          } else {
            expressionStatement()
          }
      }
    } else if (isP("{")) {
      compound(T)
    } else if (isP(";")) {
      advance()
    } else {
      expressionStatement()
    }
    leave()
  }

  /** the statement after a label; C23 allows a label before a declaration or `}` */
  def labeledRest(): Unit = {
    if (isP("}") || atEnd()) {
      return
    }
    if (blockItemKind() == "decl") {
      declaration(CCtx.Block)
    } else {
      statement()
    }
  }

  def parenExpr(): Unit = {
    if (expect("(")) {
      expr()
      expect(")")
    }
  }

  def expectSemi(): Unit = {
    if (!isP(";")) {
      errHere("Expected ';'")
      return
    }
    advance()
  }

  def expressionStatement(): Unit = {
    val k = here()
    expr()
    if (isP(";")) {
      advance()
    } else if (lastTok >= 0 && lastTok == lastMacroCall && isP("{")) {
      // a macro acting as a loop or `if` head (`NETIF_FOREACH(netif) { … }`): its block is parsed (§6.2)
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro used as a statement head (§6.2)"))
      compound(T)
    } else if (here() > k && lastTok >= 0 && tokIsP(ts(lastTok), ")") && !atEnd() &&
      toks.source.lineOf(cur().span.offset) > toks.source.lineOf(lastEnd) && !isCloser(cur())) {
      // a macro statement without `;` (§6.2): `FOO(x)` on its own line
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as a statement without ';' (§6.2)"))
    } else if (here() > k && lastTok >= 0 && tokIsP(ts(lastTok), ")") && isP("}")) {
      regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation used as a statement without ';' (§6.2)"))
    } else {
      errHere("Expected ';'")
      if (here() == k) {
        sync()
      }
    }
  }

  def forStatement(): Unit = {
    advance()
    if (!expect("(")) {
      return
    }
    val sc = openScope(CScopeKind.For, fn)
    val kind: String = if (isP(";")) "" else blockItemKind()
    if (isP(";")) {
      advance()
    } else if (kind == "decl" || (kind == "ambiguous" && isName(la(1)))) {
      // (a name typedef'd on some paths only, then a name: no expression reads `T x`)
      declaration(CCtx.Block)
    } else {
      expr()
      expectSemi()
    }
    if (!isP(";")) {
      expr()
    }
    expectSemi()
    if (!isP(")")) {
      expr()
    }
    expect(")")
    statement()
    closeScope(sc)
  }

  def asmStatement(): Unit = {
    advance()
    while (cur().kind == CTokenKind.Ident && (CSyntax.isQualifier(cur().text) || cur().text == "goto" || cur().text == "inline")) {
      advance()
    }
    if (isP("(")) {
      skipBalanced()
    } else {
      errHere("Expected '('")
    }
    expectSemi()
  }

  // ------------------------------------------------------------------------------------------------ expressions

  def expr(): Unit = {
    assignExpr()
    while (isP(",")) {
      advance()
      assignExpr()
    }
  }

  def assignExpr(): Unit = {
    if (!enter()) {
      return
    }
    condExpr()
    val t = cur()
    if (t.kind == CTokenKind.Punct && CSyntax.isAssignOp(t.text)) {
      advance()
      assignExpr()
    }
    leave()
  }

  def condExpr(): Unit = {
    if (!enter()) {
      return
    }
    binExpr(1)
    if (isP("?")) {
      advance()
      if (!isP(":")) {
        expr()
      }
      expect(":")
      condExpr()
    }
    leave()
  }

  def binExpr(minPrec: Z): Unit = {
    castExpr()
    var more = T
    while (more) {
      // an operand right after a macro call (`SMP_COND_STATEMENT(a ||) b`): the macro supplied the operator (§6.2)
      if (lastTok >= 0 && lastTok == lastMacroCall && minPrec <= 1) {
        val t0 = cur()
        if (isName(t0) || t0.kind == CTokenKind.Number || tokIsP(t0, "(") || tokIsP(t0, "!")) {
          binExpr(1)
        }
      }
      // a macro where an operator is expected (`a != b SMP_COND_STATEMENT(|| c)`): kept opaque (§6.2)
      while (isName(cur()) && CSyntax.isMacroCase(cur().text) && tokIsP(la(1), "(")) {
        val k = here()
        advance()
        skipBalanced()
        regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro invocation between operands (§6.2)"))
      }
      val t = cur()
      val p: Z = if (t.kind == CTokenKind.Punct) CSyntax.prec(CSyntax.canon(t.text)) else -1
      if (p >= minPrec) {
        advance()
        if (!enter()) {
          return
        }
        binExpr(p + 1)
        leave()
      } else {
        more = F
      }
    }
  }

  /** `(` at the current token starts a type name (a cast, compound literal, or `sizeof`/`_Alignof` operand) */
  def parenTypeAhead(): B = {
    val t1 = la(1)
    if (t1.kind != CTokenKind.Ident) {
      return F
    }
    val s = t1.text
    if (CSyntax.isTypeKeyword(s) || CSyntax.isTagKeyword(s) || CSyntax.isTypeof(s) || CSyntax.isQualifier(s) ||
      s == "_Atomic" || CSyntax.isAttrKeyword(s) || s == "__extension__" && startsType(nextIdx(nextIdx(here())))) {
      return T
    }
    if (CSyntax.isKeyword(s)) {
      return F
    }
    val c = names.classOf(s)
    if (c == CNameClass.Typedef || c == CNameClass.Guess || c == CNameClass.CondTypedef) {
      // `(T)` with T also a variable name in scope is not a cast: an ordinary name shadows (classOf says Ordinary)
      return T
    }
    if (c == CNameClass.Unknown) {
      // `(X)` followed by what can only start an operand, or `(X *)`: a cast by guess
      val k2 = nextIdx(nextIdx(here()))
      val t2 = tokAt(k2)
      if (tokIsP(t2, ")")) {
        val t3 = tokAt(nextIdx(k2))
        return isName(t3) || t3.kind == CTokenKind.Number || t3.kind == CTokenKind.Char || t3.kind == CTokenKind.Str ||
          tokIsP(t3, "{") || tokIsP(t3, "~") || tokIsP(t3, "!") || (tokIsP(t3, "(") && startsType(nextIdx(nextIdx(k2)))) ||
          (t3.kind == CTokenKind.Ident && (t3.text == "sizeof" ||
          t3.text == "_Alignof" || t3.text == "alignof" || t3.text == "__alignof__"))
      }
      if (tokIsP(t2, "*")) {
        var k = k2
        while (tokIsP(tokAt(k), "*")) {
          k = nextIdx(k)
        }
        return tokIsP(tokAt(k), ")")
      }
    }
    return F
  }

  def castExpr(): Unit = {
    if (!enter()) {
      return
    }
    val nm = la(1)
    if (isP("(") && parenTypeAhead() && nm.kind == CTokenKind.Ident && names.classOf(nm.text) == CNameClass.CondTypedef) {
      // `(T)(x)` with T a typedef under some conditions only (§6.2): both readings, each tried on its own
      val k = here()
      val cond = names.condOf(nm.text)
      val m = mark()
      unaryExpr()
      val exprOk = errs.size == m.errs
      val exprEnd = here()
      reset(m)
      castRest()
      val castOk = errs.size == m.errs
      if (castOk && exprOk && here() == exprEnd) {
        ambs.append(CAmbiguity(span = spanFrom(k), name = nm.text, nameSpan = nm.span, typedefCond = cond,
          readings = ISZ("cast", "expression")))
      } else if (!castOk && exprOk) {
        reset(m)
        unaryExpr()
      }
    } else if (isP("(") && parenTypeAhead()) {
      castRest()
    } else {
      unaryExpr()
    }
    leave()
  }

  /** at `(` of a cast or compound literal: the type name, `)`, and the operand or initializer list */
  def castRest(): Unit = {
    advance()
    typeName()
    expect(")")
    if (isP("{")) {
      initializerList()
      postfixRest()
    } else {
      castExpr()
    }
  }

  def unaryExpr(): Unit = {
    if (!enter()) {
      return
    }
    unaryExprIn()
    leave()
  }

  def unaryExprIn(): Unit = {
    val t = cur()
    if (t.kind == CTokenKind.Punct) {
      val p = CSyntax.canon(t.text)
      if (p == "++" || p == "--") {
        advance()
        unaryExpr()
        return
      }
      if (p == "&" || p == "*" || p == "+" || p == "-" || p == "~" || p == "!") {
        advance()
        castExpr()
        return
      }
      if (p == "&&") {
        // GNU label address
        advance()
        if (isName(cur())) {
          advance()
        } else {
          errHere("Expected a label")
        }
        return
      }
    } else if (t.kind == CTokenKind.Ident) {
      val s = t.text
      if (s == "sizeof" || s == "_Alignof" || s == "alignof" || s == "__alignof__" || s == "__alignof") {
        val k = here()
        advance()
        if (isP("(") && parenTypeAhead()) {
          val nm = la(1)
          val condTypedef: B = nm.kind == CTokenKind.Ident && names.classOf(nm.text) == CNameClass.CondTypedef
          val cond: String = if (condTypedef) names.condOf(nm.text) else ""
          advance()
          typeName()
          expect(")")
          if (isP("{")) {
            initializerList()
            postfixRest()
          } else if (condTypedef) {
            // `sizeof(T)`: the size of the type T or of the object T, by condition (§6.2); the tokens read alike
            ambs.append(CAmbiguity(span = spanFrom(k), name = nm.text, nameSpan = nm.span, typedefCond = cond,
              readings = ISZ("type", "expression")))
          }
        } else {
          unaryExpr()
        }
        return
      }
      if (s == "__real__" || s == "__imag__" || s == "__extension__") {
        advance()
        castExpr()
        return
      }
    }
    primary()
    postfixRest()
  }

  def postfixRest(): Unit = {
    var more = T
    while (more) {
      if (isP("[")) {
        advance()
        expr()
        expect("]")
      } else if (isP("(")) {
        val macroCallee: B = lastTok >= 0 && isName(ts(lastTok)) && CSyntax.isMacroCase(ts(lastTok).text)
        if (macroCallee) {
          // a macro's arguments need not be expressions (`SMP_COND_STATEMENT(a ||)`): opaque when they do not parse
          val m = mark()
          val saveCut = cut
          arguments()
          if (errs.size > m.errs) {
            reset(m)
            cut = saveCut
            val k = here()
            skipBalanced()
            regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro arguments that are not expressions (§6.2)"))
          }
          lastMacroCall = lastTok
        } else {
          arguments()
        }
      } else if ((isP(".") || isP("->")) ) {
        advance()
        if (isName(cur()) || cur().kind == CTokenKind.Ident) {
          advance()
        } else {
          errHere("Expected a member name")
        }
      } else if (isP("++") || isP("--")) {
        advance()
      } else if (isName(cur()) && (roleAt(here()) == "empty" || roleAt(here()) == "comma")) {
        // a macro the file defines as nothing or as `, …` after an expression (`f(conn WRITE_DELAYED)`, an element
        // list ending in `EXTRA_OPTIONS`, §6.2): read as its definition says, opaque (the arguments of a function-like
        // one with it; after an object-like one, a `(` is the expression's own)
        val k = here()
        val fl = roleInfoAt(k)._2
        advance()
        if (fl && isP("(")) {
          skipBalanced()
        }
        markGuess()
        regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro expanding to nothing or to more elements (§6.2)"))
      } else {
        more = F
      }
    }
  }

  /** a call's arguments: expressions, or type names where a macro or builtin takes a type (`va_arg(ap, int)`,
    * `offsetof(struct S, f)`, `container_of(p, struct T, m)`) */
  def arguments(): Unit = {
    val m = mark()
    val saveCut = cut
    advance()
    var more = !isP(")")
    var firstArg = T
    while (more && !atEnd()) {
      val t = cur()
      if (t.kind == CTokenKind.Ident && (CSyntax.isTypeKeyword(t.text) || CSyntax.isTagKeyword(t.text) ||
        CSyntax.isQualifier(t.text) || CSyntax.isTypeof(t.text))) {
        typeName()
      } else if (isName(t) && isKnownType(names.classOf(t.text)) && typeArgAhead()) {
        typeName()
      } else if (tokIsP(t, "{")) {
        // a block passed to a macro (`MCS_DO_IF_BUDGET({ … })`): statements when they parse, else opaque (§6.2)
        val bm = mark()
        val blockCut = cut
        compound(T)
        if (errs.size > bm.errs) {
          reset(bm)
          cut = blockCut
          val bk = here()
          skipBalanced()
          regions.append(Region(RegionKind.Opaque, spanFrom(bk), "braces passed to a macro (§6.2)"))
        }
      } else if ((firstArg || CSyntax.isMacroCase(t.text)) && isName(t) && names.classOf(t.text) == CNameClass.Unknown &&
        macroPrefixArg()) {
        // a macro supplying a leading argument, like arsit's `SF` (§6.2 macros used as syntax)
        val k = here()
        advance()
        regions.append(Region(RegionKind.Opaque, spanFrom(k), "macro taken as a leading argument (§6.2)"))
        assignExpr()
      } else {
        assignExpr()
      }
      firstArg = F
      if (isP(",")) {
        advance()
      } else if (isP(";")) {
        // statements passed to a macro (`SMP_COND_STATEMENT(f(x);)`): kept opaque (§6.2)
        reset(m)
        cut = saveCut
        val sk = here()
        skipBalanced()
        regions.append(Region(RegionKind.Opaque, spanFrom(sk), "statements passed to a macro (§6.2)"))
        return
      } else {
        more = F
      }
    }
    expect(")")
  }

  /** a known type name at the current token is a type argument: `T`, `T *`, `T **` before `,` or `)` */
  def typeArgAhead(): B = {
    var k = nextIdx(here())
    while (tokIsP(tokAt(k), "*")) {
      k = nextIdx(k)
    }
    val t = tokAt(k)
    return (tokIsP(t, ",") || tokIsP(t, ")")) && k != nextIdx(here())
  }

  /** an unknown name directly followed by what starts an operand (not an operator): `SF dest, src`, or by a cast:
    * `CALLER (T) this` (two operands side by side are no expression) */
  def macroPrefixArg(): B = {
    val n1 = la(1)
    if (tokIsP(n1, "(")) {
      val t = tokAt(skipFrom(nextIdx(here())))
      return isName(t) || t.kind == CTokenKind.Number || t.kind == CTokenKind.Str || t.kind == CTokenKind.Char ||
        tokIsP(t, "(")
    }
    return isName(n1) || n1.kind == CTokenKind.Number || n1.kind == CTokenKind.Str || n1.kind == CTokenKind.Char
  }

  def primary(): Unit = {
    val t = cur()
    t.kind match {
      case CTokenKind.Ident =>
        val s = t.text
        if (s == "_Generic") {
          generic()
        } else if (s == "__builtin_offsetof" || s == "offsetof" || s == "__builtin_va_arg" ||
          s == "__builtin_types_compatible_p") {
          builtinWithTypes(s)
        } else if (CSyntax.isKeyword(s) && !(s == "__extension__")) {
          errHere(s"Expected an expression, found '$s'")
        } else {
          advance()
          // `"a" PRIu32 "b"`: a macro between string literals
          if (cur().kind == CTokenKind.Str && t.kind == CTokenKind.Ident) {
            stringRun()
          }
        }
      case CTokenKind.Number => advance()
      case CTokenKind.Char => advance()
      case CTokenKind.Str => stringRun()
      case _ =>
        if (isP("(")) {
          if (tokIsP(la(1), "{")) {
            // GNU statement expression
            advance()
            compound(T)
            expect(")")
          } else {
            advance()
            expr()
            expect(")")
          }
        } else {
          errHere(if (atEnd()) "Expected an expression" else s"Expected an expression, found '${t.text}'")
        }
    }
  }

  def stringRun(): Unit = {
    var more = T
    while (more) {
      if (cur().kind == CTokenKind.Str) {
        advance()
      } else if (isName(cur()) && (la(1).kind == CTokenKind.Str || (CSyntax.isMacroCase(cur().text) &&
        (tokIsP(la(1), ")") || tokIsP(la(1), ",") || tokIsP(la(1), ";") || (isName(la(1)) && CSyntax.isMacroCase(la(1).text)))))) {
        // a macro inside a string literal run (`"a" PRIu32 "b"`, `"usage" NEWLINE)`)
        advance()
      } else {
        more = F
      }
    }
  }

  def generic(): Unit = {
    advance()
    if (!expect("(")) {
      return
    }
    assignExpr()
    while (isP(",")) {
      advance()
      if (isId("default")) {
        advance()
      } else {
        typeName()
      }
      expect(":")
      assignExpr()
    }
    expect(")")
  }

  def builtinWithTypes(s: String): Unit = {
    advance()
    if (!expect("(")) {
      return
    }
    if (s == "__builtin_va_arg") {
      assignExpr()
      expect(",")
      typeName()
    } else if (s == "__builtin_types_compatible_p") {
      typeName()
      expect(",")
      typeName()
    } else {
      typeName()
      expect(",")
      // a member designator: `a.b[1].c`
      if (isName(cur())) {
        advance()
      }
      var more = T
      while (more) {
        if (isP(".") && isName(la(1))) {
          advance()
          advance()
        } else if (isP("[")) {
          advance()
          expr()
          expect("]")
        } else {
          more = F
        }
      }
    }
    expect(")")
  }
}
