// #Sireum
package org.sireum.hamr.codegen.common.parsers.rust

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.{Span, TriviaKind}

/** A token stream with its delimiter and angle-bracket matches, shared by the item and body
  * parsers. It is the only place that decides where an item can start (`beginsItem`) and where a
  * generic list ends (`angleIdx`), so recovery at every level agrees (§4). Read-only. */
@datatype class RustStream(val toks: RustTokens,
                           /** the matching delimiter of each `(`, `[`, `{` and closer, -1 if none */
                           val matchIdx: ISZ[Z],
                           /** the closing `>` of each `<`, if read as a generic list, -1 if none; for
                             * `<<` that of the outer list. Only meaningful where the grammar expects
                             * a generic list: a comparison's `<` may have an entry too */
                           val angleIdx: ISZ[Z],
                           /** for an unclosed `(` or `[`, where its contents stop: the first item start
                             * after it in its enclosing group, or that group's end; -1 otherwise */
                           val stopIdx: ISZ[Z],
                           /** whether an item starts at each token, in plain Rust and in Verus */
                           val itemStarts: ISZ[B],
                           val verusItemStarts: ISZ[B]) {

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

  @pure def spanOf(a: Z, b: Z): Span = {
    if (b <= a) {
      return Span(tok(a).span.offset, 0)
    }
    val first = tok(a).span
    val last = tok(b - 1).span
    return Span(first.offset, last.offset + last.length - first.offset)
  }

  @pure def textOf(a: Z, b: Z): String = {
    return toks.source.text(spanOf(a, b))
  }

  /** The path or type in the tokens `[a, b)`, written the same whatever its spaces and comments are: a space is
    * after a comma, between two words, inside braces, and around `as`, `for`, `=`, `+`, and `->` only. */
  @pure def nameText(a: Z, b: Z): String = {
    val r = Buffer.create[String]()
    var i = a
    while (i < b) {
      val t = tok(i)
      val text: String = if (t.kind == RustTokenKind.Ident || t.kind == RustTokenKind.Punct) t.text else toks.source.text(t.span)
      if (i > a) {
        val p = tok(i - 1)
        val words = p.kind != RustTokenKind.Punct && t.kind != RustTokenKind.Punct
        val apart = t.isIdent("as") || t.isIdent("for") || p.isIdent("as") || p.isIdent("for") || isP(i, "=") || isP(i - 1, "=") || isP(i, "+") || isP(i - 1, "+") || isP(i, "->") || isP(i - 1, "->")
        val braces = (isP(i - 1, "{") && !isP(i, "}")) || (isP(i, "}") && !isP(i - 1, "{"))
        if (words || apart || braces || isP(i - 1, ",") || isP(i - 1, ";") || (isP(i - 1, ":") && !isP(i, ":"))) {
          r.append(" ")
        }
      }
      r.append(text)
      i = i + 1
    }
    return st"${(r.toIS, "")}".render
  }

  @pure def isOpener(i: Z): B = {
    return RustItemParser.isOpener(tok(i))
  }

  /** index just past the token tree starting at `i`, never beyond `limit` */
  @pure def skipTree(i: Z, limit: Z): Z = {
    if (isOpener(i)) {
      val m = matchIdx(i)
      return if (m >= 0 && m < limit) m + 1 else closeOf(i, limit)
    }
    return i + 1
  }

  /** Index of the closer for the opener at `i`, or `limit` when unclosed within `limit`. An unclosed
    * `(` or `[` stops before the next item, `;`, or `let` statement, so damage in a header or an
    * expression does not hide the items and statements after it. Use `skipTree` for the index after the group: there may be no closer. */
  @pure def closeOf(i: Z, limit: Z): Z = {
    val m = matchIdx(i)
    val e: Z = if (m >= 0) m else stopIdx(i)
    return if (e >= 0 && e < limit) e else limit
  }

  /** `<`, or `<<` opening a generic list whose first argument is a qualified path
    * (`Option<<I as Iterator>::Item>`) */
  @pure def isAngleOpen(k: Z): B = {
    return isP(k, "<") || isP(k, "<<")
  }

  /** index just past the generic list starting at `i`, or -1 when it is not closed before `limit` */
  @pure def angleEnd(i: Z, limit: Z): Z = {
    val m = angleIdx(i)
    return if (m >= 0 && m < limit) m + 1 else -1
  }

  /** an identifier that can name something: not a reserved word */
  @pure def nameable(i: Z): B = {
    val t = tok(i)
    return t.kind == RustTokenKind.RawIdent || (t.kind == RustTokenKind.Ident && !RustStream.isReserved(t.text))
  }

  /** an identifier that can name something here: not a reserved word, nor the start of an item whose
    * first word is only a keyword in context (`pub fn` before `proof fn next`) */
  @pure def namesHere(i: Z, verus: B): B = {
    return nameable(i) && !beginsItem(i, verus)
  }

  /** A word that starts a clause is at `k`, and not as a path segment (`invariant::Alignment`, unlike the entry
    * of `ensures ::core::f()`) or a member (`f.requires((x,))`). `by`, `with`, and `atomically` are ordinary names unless what follows can follow
    * the clause. */
  @pure def isSpecKeyword(k: Z): B = {
    val t = tok(k)
    if (t.kind != RustTokenKind.Ident || !RustStream.isSpecWord(t.text) || (isP(k + 1, "::") && tok(k + 1).span.offset == t.span.end) || isP(k - 1, "::") || isP(k - 1, ".")) {
      return F
    }
    val w = t.text
    if (w == "by") {
      return isP(k + 1, "(")
    }
    if (w == "atomically") {
      return isP(k + 1, "(") || isP(k + 1, "|") || isId(k + 1, "loop")
    }
    if (w == "with") {
      // (a group is a pattern with a type, not the arguments of a call)
      return tok(k + 1).isIdentLike || isP(k + 1, "->") || isP(k + 1, "#") || isP(k + 1, "&") || (isP(k + 1, "(") && matchIdx(k + 1) > 0 && isP(matchIdx(k + 1) + 1, ":"))
    }
    return T
  }

  /** A clause keyword that is no name in a contract or the rest of a signature is at `k`: one of those whose
    * entries are lists, so it ends an entry or a type even where an operand or the type is missing. */
  @pure def isClauseWord(k: Z): B = {
    return isSpecKeyword(k) && !isId(k, "by") && !isId(k, "with") && !isId(k, "atomically")
  }

  /** a line break is between token `k` and the one before it */
  @pure def startsLine(k: Z): B = {
    var i: Z = if (k > 0) tok(k - 1).span.end else 0
    val end = tok(k).span.offset
    while (i < end) {
      if (toks.source.cis(i) == '\n') {
        return T
      }
      i = i + 1
    }
    return k == 0
  }

  /** index past the attribute `#[…]` or `#![…]` at `i`, or `i` when there is none */
  @pure def attrEnd(i: Z, limit: Z): Z = {
    if (i + 1 < limit && isP(i, "#")) {
      if (isP(i + 1, "[")) {
        return skipTree(i + 1, limit)
      }
      if (isP(i + 1, "!") && isP(i + 2, "[")) {
        return skipTree(i + 2, limit)
      }
    }
    return i
  }

  /** index past the attributes starting at `i` */
  @pure def attrsEnd(i: Z, limit: Z): Z = {
    var k = i
    var n = attrEnd(k, limit)
    while (n > k) {
      k = n
      n = attrEnd(k, limit)
    }
    return k
  }

  /** index past the visibility at `i`, or `i` when there is none */
  @pure def visEnd(i: Z, limit: Z): Z = {
    if (!isId(i, "pub")) {
      return i
    }
    // `pub (crate)`, but not a tuple field's type `pub (crate::A, u8)`
    if (isP(i + 1, "(") && (isId(i + 2, "in") || ((isId(i + 2, "crate") || isId(i + 2, "super") || isId(i + 2, "self")) && isP(i + 3, ")")))) {
      return skipTree(i + 1, limit)
    }
    return i + 1
  }

  /** Index past the item qualifier at `j`, or `j` when there is none: a word of
    * `isQualifierWord`, with the argument of `open(…)`, `closed(…)`, `spec(checked)`, or the ABI
    * of `extern "C"`, that is followed by another qualifier or an item keyword (or `{` for an
    * extern block). So `const C: T`, `unsafe { … }`, `async move`, and a variable named `proof` are
    * not qualifiers. */
  @pure def qualifierEnd(j: Z, verus: B, limit: Z): Z = {
    val t = tok(j)
    if (j >= limit || t.kind != RustTokenKind.Ident || !RustStream.isQualifierWord(t.text, verus)) {
      return j
    }
    val w = t.text
    var k = j + 1
    if (w == "extern" && (tok(k).kind == RustTokenKind.Str || tok(k).kind == RustTokenKind.RawStr)) {
      k = k + 1
    } else if ((w == "open" || w == "closed" || w == "spec") && isP(k, "(")) {
      k = skipTree(k, limit)
    }
    if (w == "extern" && isP(k, "{")) {
      return k
    }
    val n = tok(k)
    val follows = k < limit && n.kind == RustTokenKind.Ident &&
      (RustStream.isQualifierWord(n.text, verus) || RustStream.isQualifiedItemWord(n.text))
    // `broadcast group`/`broadcast use` are items of their own, and `const`/`broadcast` needs `fn`
    return if (follows && !isP(k + 1, ":") && !(w == "const" && n.text == "const")) k else j
  }

  /** the item keyword after the attributes, visibility, and qualifiers starting at `k`; the run is
    * examined at most `RustStream.maxPrefix` parts far, so asking at every token stays linear */
  @pure def itemKeyword(k: Z, verus: B): Z = {
    val limit = toks.tokens.size
    var j = k
    var n: Z = 0
    var next = attrEnd(j, limit)
    while (next > j && n < RustStream.maxPrefix) {
      j = next
      n = n + 1
      next = attrEnd(j, limit)
    }
    j = visEnd(j, limit)
    next = qualifierEnd(j, verus, limit)
    while (next > j && n < RustStream.maxPrefix) {
      j = next
      n = n + 1
      next = qualifierEnd(j, verus, limit)
    }
    return j
  }

  /** whether token `kw` is an item keyword with the token after it that makes it one, after
    * qualifiers when `qualified` */
  @pure def isItemKeyword(kw: Z, verus: B, qualified: B): B = {
    val t = tok(kw)
    if (t.isPunct("{")) {
      return qualified && (isId(kw - 1, "extern") || isId(kw - 2, "extern"))
    }
    if (t.kind != RustTokenKind.Ident) {
      return F
    }
    t.text match {
      case "fn" => return nameable(kw + 1)
      case "struct" => return nameable(kw + 1)
      case "enum" => return nameable(kw + 1)
      case "trait" => return nameable(kw + 1)
      case "mod" => return nameable(kw + 1)
      case "type" => return nameable(kw + 1)
      case "union" => return nameable(kw + 1) && (isP(kw + 2, "{") || isP(kw + 2, "<") || isId(kw + 2, "where"))
      case "static" => return nameable(kw + 1) || isId(kw + 1, "mut")
      case "const" => return nameable(kw + 1) && isP(kw + 2, ":")
      case "impl" => return T
      case "use" => return nameable(kw + 1) || isP(kw + 1, "::") || isP(kw + 1, "{") || isP(kw + 1, "*")
      case "extern" => return isId(kw + 1, "crate")
      case "macro_rules" => return isP(kw + 1, "!")
      case "verus" => return isP(kw + 1, "!") && isP(kw + 2, "{") && !isP(kw - 1, "::")
      case "broadcast" => return verus && (isId(kw + 1, "group") || isId(kw + 1, "use"))
      case "global" => return verus && (isId(kw + 1, "size_of") || isId(kw + 1, "layout"))
      case "assume_specification" => return verus && (isP(kw + 1, "[") || isP(kw + 1, "<"))
      case _ => return F
    }
  }

  /** Whether an item starts at `k`, its attributes, visibility, and qualifiers included (looked up;
    * see `computeBeginsItem`). Where a type may start, use `beginsItemNotType`. */
  @pure def beginsItem(k: Z, verus: B): B = {
    if (k < 0 || k >= itemStarts.size) {
      return F
    }
    return if (verus) verusItemStarts(k) else itemStarts(k)
  }

  /** a `let` statement, rather than a `let` condition, starts at `k` */
  @pure def beginsLet(k: Z): B = {
    return isId(k, "let") && !isId(k - 1, "if") && !isId(k - 1, "while") && !isP(k - 1, "&&") && !isP(k - 1, "||") && !isP(k - 1, "(")
  }

  /** Whether the `impl` at `k`, inside an unclosed group that ends before `limit`, is a type
    * (`a: impl Tr, …`) rather than the next item (`a:` and then `impl Z { … }`): a type follows a token
    * that can precede one, and is not followed by `for`, `where`, or a block of items. */
  @pure def implIsType(k: Z, limit: Z): B = {
    if (k <= 0 || !isId(k, "impl")) {
      return F
    }
    val p = tok(k - 1)
    if (!(p.kind == RustTokenKind.Lifetime || p.isIdent("mut") || p.isPunct(":") || p.isPunct(",") || p.isPunct("&") || p.isPunct("(") ||
      p.isPunct("<") || p.isPunct("->") || p.isPunct("+") || p.isPunct("="))) {
      return F
    }
    var j = k + 1
    while (j < limit) {
      if (isP(j, ",") || isP(j, ")") || isP(j, ";")) {
        return T
      }
      if ((isId(j, "for") && !isP(j + 1, "<")) || isId(j, "where")) {
        return F
      }
      if (isP(j, "{")) {
        return !isP(j + 1, "}") && !isP(j + 1, "#") && !beginsItem(j + 1, T)
      }
      if (beginsItem(j, T)) {
        return T
      }
      val e: Z = if (isAngleOpen(j)) angleEnd(j, limit) else -1
      j = if (e >= 0) e else skipTree(j, limit)
    }
    return T
  }

  /** whether a GUMBO id comment (§5.4) directly precedes token `k` */
  @pure def gumboLabel(k: Z): B = {
    val t = tok(k)
    var i = t.triviaStart
    while (i < t.triviaEnd) {
      val tr = toks.trivia(i)
      if (tr.kind == TriviaKind.LineComment && RustItemParser.gumboIdOf(RustItemParser.lineCommentBody(toks.source, tr)).nonEmpty) {
        return T
      }
      i = i + 1
    }
    return F
  }

  /** `beginsItem` where a type may also start: a bare `impl` is then a type */
  @pure def beginsItemNotType(k: Z, verus: B): B = {
    return beginsItem(k, verus) && !isId(k, "impl")
  }

  /** whether `k` starts the path of a `path::verus! { … }` invocation, whose items are parsed like those
    * of a plain `verus! { … }` */
  @pure def verusPath(k: Z): B = {
    if (isP(k, "::")) {
      if (nameable(k - 1) || isP(k - 1, ">")) {
        return F
      }
    } else if (!isP(k + 1, "::") || !nameable(k) || isP(k - 1, "::")) {
      return F
    }
    val bang = macroBang(k)
    return bang >= 0 && isId(bang - 1, "verus") && isP(bang + 1, "{")
  }

  /** Whether an item starts at `k`. Tokens that types and expressions also use are not mistaken for
    * one: `fn(u8)`, `unsafe { … }`. `impl` always counts: only a type can start with it too. The
    * first `const` parameter of a generic list is excluded in `create`. */
  @pure def computeBeginsItem(k: Z, verus: B): B = {
    val t = tok(k)
    if (t.isPunct("#")) {
      val kw = itemKeyword(k, verus)
      return isP(k + 1, "[") && kw > k && (isItemKeyword(kw, verus, T) || verusPath(kw))
    }
    if (verusPath(k)) {
      return T
    }
    if (t.kind != RustTokenKind.Ident || !RustStream.isItemWord(t.text, verus)) {
      return F
    }
    val kw = itemKeyword(k, verus)
    return isItemKeyword(kw, verus, kw > k)
  }

  /** `beginsItem`, or a macro invocation `path!(…)` that the code before it does not continue into.
    * For recovery only: valid types and expressions contain macro invocations. */
  @pure def beginsItemOrMacro(k: Z, verus: B): B = {
    if (beginsItem(k, verus)) {
      return T
    }
    var j = k
    if (isP(j, "#")) {
      j = itemKeyword(k, verus)
    }
    if (isP(j, "::") && k > 0 && (isP(k - 1, ";") || isP(k - 1, "}"))) {
      j = j + 1
    } else if (!nameable(j) || expectsOperand(j)) {
      return F
    }
    return macroBang(j) >= 0 && isOpener(macroBang(j) + 1)
  }

  /** the index of the `!` of a macro invocation whose path starts at `j`, or -1 */
  @pure def macroBang(j0: Z): Z = {
    var j: Z = if (isP(j0, "::")) j0 + 1 else j0
    var n: Z = 0
    while (n < RustStream.maxPrefix && nameable(j) && isP(j + 1, "::")) {
      j = j + 2
      n = n + 1
    }
    return if (nameable(j) && isP(j + 1, "!")) j + 1 else -1
  }

  /** whether the token before `k` leaves a type or expression incomplete, so `k` continues it */
  @pure def expectsOperand(k: Z): B = {
    if (k <= 0) {
      return F
    }
    val p = tok(k - 1)
    if (p.kind == RustTokenKind.Punct) {
      return !(p.text == ")" || p.text == "]" || p.text == "}" || p.text == "{" || p.text == ">" || p.text == "?" || p.text == ";")
    }
    if (p.kind == RustTokenKind.Lifetime) {
      return T
    }
    if (p.kind != RustTokenKind.Ident) {
      return F
    }
    p.text match {
      case "mut" => return T
      case "dyn" => return T
      case "impl" => return T
      case "for" => return T
      case "as" => return T
      case "in" => return T
      case "if" => return T
      case "match" => return T
      case "while" => return T
      case "return" => return T
      case "break" => return T
      case "else" => return T
      case "move" => return T
      case "unsafe" => return T
      case "where" => return T
      case "tracked" => return T
      case "ghost" => return T
      case "const" => return T
      case _ => return F
    }
  }

  /** Split `[a, b)` at top-level `sep` tokens; a closed generic list counts as nesting, and an
    * unclosed `<` does not, so damage in one element leaves the others. */
  @pure def splitTop(a: Z, b: Z, sep: String): ISZ[(Z, Z)] = {
    val r = Buffer.create[(Z, Z)]()
    var start = a
    var k = a
    while (k < b) {
      if (isP(k, sep)) {
        r.append((start, k))
        start = k + 1
        k = k + 1
      } else {
        val e: Z = if (isAngleOpen(k)) angleEnd(k, b) else -1
        k = if (e >= 0) e else skipTree(k, b)
      }
    }
    if (start < b) {
      r.append((start, b))
    }
    return r.toIS
  }

  /** first index in `[a, b)` of a top-level punctuation token `p`, or `b` */
  @pure def findPunct(a: Z, b: Z, p: String): Z = {
    var k = a
    while (k < b && !isP(k, p)) {
      k = skipTree(k, b)
    }
    return k
  }
}

/** A use of an attribute macro (`RustStream.attrMacros`): the tokens of its name and of the opener of its argument,
  * or -1 without one, and where it ends at the latest: the attribute's `]`, or in a `cfg_attr` (`isGated`) the
  * end of its part there. */
@datatype class AttrMacro(val name: Z, val open: Z, val limit: Z, val isGated: B)

object RustStream {

  /** how many attributes and qualifiers are examined to find an item's keyword */
  val maxPrefix: Z = 64

  /** `unclosed`: the unclosed openers with the end of their enclosing group, by increasing index */
  def create(toks: RustTokens, matchIdx: ISZ[Z], unclosed: ISZ[(Z, Z)]): RustStream = {
    val n = toks.tokens.size
    val none = MSZ.create[Z](n, -1)
    val unset: ISZ[Z] = none.toIS
    val base = RustStream(toks = toks, matchIdx = matchIdx, angleIdx = unset, stopIdx = unset, itemStarts = ISZ(), verusItemStarts = ISZ())
    val plain = MSZ.create[B](n, F)
    val inVerus = MSZ.create[B](n, F)
    var i: Z = 0
    while (i < n) {
      // Verus only adds item starts
      inVerus(i) = base.computeBeginsItem(i, T)
      if (inVerus(i)) {
        plain(i) = base.computeBeginsItem(i, F)
      }
      i = i + 1
    }
    val angleIdx = matchAngles(toks.tokens, matchIdx, inVerus.toIS)
    // the `const` parameter of a generic list is not an item
    i = 1
    while (i < n) {
      if (toks.tokens(i).isIdent("const") && toks.tokens(i - 1).isPunct("<") && angleIdx(i - 1) >= 0) {
        plain(i) = F
        inVerus(i) = F
      }
      i = i + 1
    }
    val view = base(angleIdx = angleIdx, itemStarts = plain.toIS, verusItemStarts = inVerus.toIS)
    // the last unclosed opener first: one before it that reaches it stops where it stops, so each
    // token is scanned once
    val stop = MSZ.create[Z](n, -1)
    var u = unclosed.size - 1
    while (u >= 0) {
      val (o, groupEnd) = unclosed(u)
      if (!toks.tokens(o).isPunct("{")) {
        var k = o + 1
        var found: Z = -1
        // the `;` of an array `[e; n` inside another closed group is the array's own
        var arraySemi = toks.tokens(o).isPunct("[") && (toks.tokens(groupEnd).isPunct(")") || toks.tokens(groupEnd).isPunct("]"))
        while (found < 0 && k < groupEnd) {
          if (inVerus(k) && !view.implIsType(k, groupEnd)) {
            found = k
          } else if (arraySemi && toks.tokens(k).isPunct(";")) {
            arraySemi = F
            k = k + 1
          } else if (toks.tokens(k).isPunct(";") || view.beginsLet(k)) {
            found = k
          } else if (stop(k) >= 0) {
            found = stop(k)
          } else {
            k = if (matchIdx(k) > k) matchIdx(k) + 1 else k + 1
          }
        }
        stop(o) = if (found >= 0) found else groupEnd
      }
      u = u - 1
    }
    return view(stopIdx = stop.toIS)
  }

  /** Match `<` with `>` inside each delimiter group, in one linear pass. An angle list never spans a
    * `;`, a block, or the start of an item (`itemStarts`, where `impl` and `const` may also belong to
    * a type or parameter); a `{` directly after `<`, `,`, or `=` is a const argument inside it. */
  @pure def matchAngles(tokens: ISZ[RustToken], matchIdx: ISZ[Z], itemStarts: ISZ[B]): ISZ[Z] = {
    val r = MSZ.create[Z](tokens.size, -1)
    // open `<` indices; -1 marks the start of a delimiter group, and -2 the inner `<` of `<<`
    val stack = Buffer.createWithCapacity[Z](64, 0)
    var i: Z = 0
    while (i < tokens.size) {
      val t = tokens(i)
      if (itemStarts(i) && !t.isIdent("impl") && !t.isIdent("const")) {
        clearGroup(stack)
      }
      if (t.kind == RustTokenKind.Punct) {
        if (t.text == "<") {
          stack.append(i)
        } else if (t.text == "<<") {
          stack.append(i)
          stack.append(-2)
        } else if (t.text == ">") {
          if (stack.size > 0 && stack.data(stack.size - 1) != -1) {
            val o = stack.data(stack.size - 1)
            if (o >= 0) {
              r(o) = i
            }
            stack.len = stack.size - 1
          }
        } else if (t.text == ";") {
          clearGroup(stack)
        } else if (matchIdx(i) >= 0) {
          if (RustItemParser.isOpener(t)) {
            val constArg = i > 0 && (tokens(i - 1).isPunct("<") || tokens(i - 1).isPunct(",") || tokens(i - 1).isPunct("="))
            if (t.text == "{" && !constArg) {
              clearGroup(stack)
            }
            stack.append(-1)
          } else {
            clearGroup(stack)
            if (stack.size > 0) {
              stack.len = stack.size - 1
            }
          }
        }
      }
      i = i + 1
    }
    return r.toIS
  }

  /** drop the open `<` of the innermost delimiter group */
  def clearGroup(stack: Buffer[Z]): Unit = {
    while (stack.size > 0 && stack.data(stack.size - 1) != -1) {
      stack.len = stack.size - 1
    }
  }

  /** words that start an item or its qualifiers */
  @pure def isItemWord(w: String, verus: B): B = {
    return w == "pub" || w == "use" || w == "mod" || w == "macro_rules" || w == "verus" || (verus && (w == "assume_specification" || w == "global")) ||
      isQualifierWord(w, verus) || isQualifiedItemWord(w)
  }

  /** the index after `verus_spec` in the attribute `a` (`#[verus_spec…]`, also with a path before the name), which
    * is the opener of its contract or the `]`; -1 for another attribute */
  @pure def verusSpecEnd(stream: RustStream, a: (Z, Z)): Z = {
    var k: Z = if (stream.isP(a._1 + 1, "!")) a._1 + 3 else a._1 + 2
    while (k + 1 < a._2 && stream.isP(k + 1, "::")) {
      k = k + 2
    }
    return if (k < a._2 && stream.isId(k, "verus_spec")) k + 1 else -1
  }

  /** the uses of the attribute macro `name` (`verus_spec`, `verus_verify`), also with a path before it, in the
    * attributes in the tokens `[a, b)`, those in a `cfg_attr` included */
  @pure def attrMacros(stream: RustStream, a: Z, b: Z, name: String): ISZ[AttrMacro] = {
    val r = Buffer.create[AttrMacro]()
    var k = a
    var n = stream.attrEnd(k, b)
    while (n > k) {
      // what is left to look at, the next on top: the start and the limit of a path, and whether it is in a `cfg_attr`
      val todo = Buffer.create[(Z, Z, B)]()
      todo.append((if (stream.isP(k + 1, "!")) k + 3 else k + 2, n - 1, F))
      while (todo.size > 0) {
        val (first, limit, isGated) = todo.data(todo.size - 1)
        todo.len = todo.size - 1
        var m = first
        while (m + 1 < limit && stream.isP(m + 1, "::")) {
          m = m + 2
        }
        if (m < limit && stream.isId(m, name)) {
          r.append(AttrMacro(name = m, open = if (m + 1 < limit && stream.isOpener(m + 1)) m + 1 else -1, limit = limit, isGated = isGated))
        } else if (m == first && stream.isId(m, "cfg_attr") && m + 1 < limit && stream.isP(m + 1, "(")) {
          val args = stream.splitTop(m + 2, stream.closeOf(m + 1, limit), ",")
          var i = args.size - 1
          while (i >= 1) {
            if (args(i)._2 > args(i)._1) {
              todo.append((args(i)._1, args(i)._2, T))
            }
            i = i - 1
          }
        }
      }
      k = n
      n = stream.attrEnd(k, b)
    }
    return r.toIS
  }

  /** macros whose contents are Verus syntax (inventory §4.J), except state machines and contrib ones */
  @pure def isVerusContainer(name: String): B = {
    name match {
      case "calc" => return T
      case "seq" => return T
      case "set" => return T
      case "map" => return T
      case "imap" => return T
      case "iset" => return T
      case "assert_by_contradiction" => return T
      case "assert_seqs_equal" => return T
      case "assert_sets_equal" => return T
      case "assert_maps_equal" => return T
      case "assert_multisets_equal" => return T
      case "assert_imaps_equal" => return T
      case "assert_isets_equal" => return T
      case "open_atomic_invariant" => return T
      case "open_atomic_invariant_in_proof" => return T
      case "open_local_invariant" => return T
      case "open_local_invariant_in_proof" => return T
      case "open_atomic_update" => return T
      case "try_open_atomic_update" => return T
      case "peek_atomic_update" => return T
      case "open_atomic_update_in_proof" => return T
      case "try_open_atomic_update_in_proof" => return T
      case "peek_atomic_update_in_proof" => return T
      case "atomic_with_ghost" => return T
      case "struct_with_invariants" => return T
      case _ => return F
    }
  }

  /** item keywords that can follow a qualifier */
  @pure def isQualifiedItemWord(w: String): B = {
    w match {
      case "fn" => return T
      case "struct" => return T
      case "enum" => return T
      case "union" => return T
      case "trait" => return T
      case "impl" => return T
      case "type" => return T
      case "static" => return T
      case "const" => return T
      case _ => return F
    }
  }

  @pure def isQualifierWord(w: String, verus: B): B = {
    w match {
      case "const" => return T
      case "async" => return T
      case "unsafe" => return T
      case "safe" => return T
      case "extern" => return T
      case "default" => return T
      case "auto" => return T
      case "open" => return verus
      case "closed" => return verus
      case "uninterp" => return verus
      case "spec" => return verus
      case "proof" => return verus
      case "exec" => return verus
      case "axiom" => return verus
      case "tracked" => return verus
      case "ghost" => return verus
      case "broadcast" => return verus
      case _ => return F
    }
  }

  /** spec keywords that start a clause after a signature (§5.3) or inside `#[verus_spec]` */
  @pure def isSpecWord(w: String): B = {
    w match {
      case "requires" => return T
      case "recommends" => return T
      case "ensures" => return T
      case "default_ensures" => return T
      case "returns" => return T
      case "decreases" => return T
      case "opens_invariants" => return T
      case "no_unwind" => return T
      case "invariant" => return T
      case "invariant_except_break" => return T
      case "invariant_ensures" => return T
      case "with" => return T
      case "by" => return T
      case "atomically" => return T
      case "outer_mask" => return T
      case "inner_mask" => return T
      case _ => return F
    }
  }

  /** Rust's strict keywords that cannot be a name or a path segment */
  @pure def isReserved(w: String): B = {
    w match {
      case "as" => return T
      case "async" => return T
      case "await" => return T
      case "break" => return T
      case "const" => return T
      case "continue" => return T
      case "dyn" => return T
      case "else" => return T
      case "enum" => return T
      case "extern" => return T
      case "fn" => return T
      case "for" => return T
      case "if" => return T
      case "impl" => return T
      case "in" => return T
      case "let" => return T
      case "loop" => return T
      case "match" => return T
      case "mod" => return T
      case "move" => return T
      case "mut" => return T
      case "pub" => return T
      case "ref" => return T
      case "return" => return T
      case "static" => return T
      case "struct" => return T
      case "trait" => return T
      case "type" => return T
      case "unsafe" => return T
      case "use" => return T
      case "where" => return T
      case "while" => return T
      case _ => return F
    }
  }
}

/** what follows the `->` of a function, as token ranges: all of it, the pattern of a named return value (empty
  * without one), and its type */
@datatype class ReturnHead(val all: (Z, Z), val pattern: (Z, Z), val typ: (Z, Z), val tracked: B)

/** a field of a struct, union, or enum variant, as token indices; `mode` and `name` are -1 where there is none */
@datatype class FieldHead(val all: (Z, Z), val vis: (Z, Z), val mode: Z, val name: Z, val typ: (Z, Z))

/** a variant of an enum, as token indices: its name, the opener of its fields or -1, and its discriminant */
@datatype class VariantHead(val all: (Z, Z), val name: Z, val open: Z, val fields: ISZ[FieldHead], val value: (Z, Z))

/** The structure of an item's header and its extent, as token indices (-1 or an empty range where
  * a part is absent). Computed by `RustBodyParser.itemHead` for items at every level. */
@datatype class ItemHead(val kind: RustItemKind.Type,
                         /** a transparent `verus! { … }` block */
                         val verusBlock: B,
                         /** something unexpected is before its keyword */
                         val isDamaged: B,
                         val attrs: ISZ[(Z, Z)],
                         val vis: (Z, Z),
                         val quals: ISZ[(Z, Z)],
                         val keyword: Z,
                         val name: Z,
                         /** a function's `(` */
                         val paramsOpen: Z,
                         /** its `)`, or where the parameters stop when it is missing */
                         val paramsClose: Z,
                         /** the whole parameters, as ranges inside them */
                         val params: ISZ[(Z, Z)],
                         /** the generic parameters, from the `<` past the `>` */
                         val generics: (Z, Z),
                         val retOpt: Option[ReturnHead],
                         /** the type of a constant, or what a type alias stands for */
                         val typ: (Z, Z),
                         /** an impl's trait and self type */
                         val implTrait: (Z, Z),
                         val implSelf: (Z, Z),
                         /** The paths of a `broadcast use` or `broadcast group`, or the target path of an
                           * `assume_specification`; or the type, size, and optional alignment of a `global`. */
                         val parts: ISZ[(Z, Z)],
                         /** the `{` of a body or member list, or a tuple struct's `(` */
                         val bodyOpen: Z,
                         /** a `const` or `static` initializer or block */
                         val init: (Z, Z),
                         /** index just past the item */
                         val end: Z)
