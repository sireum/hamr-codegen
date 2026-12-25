// #Sireum
package org.sireum.hamr.codegen.common.gumboc

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, Store}
import org.sireum.hamr.codegen.common.gumboc.GumboCEmit._
import org.sireum.hamr.codegen.common.gumboc.GumboCNorm._
import org.sireum.hamr.codegen.common.gumboc.GumboCTyping.CTy
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArraySizeKind, ArrayType, RecordType}
import org.sireum.hamr.ir
import org.sireum.lang.{ast => AST}
import org.sireum.message.Reporter

/** The C GUMBOX predicates (milestone 1, step 2c; ~/devel/archive/ros2-unit-testing/m1/step2/PLAN.md,
  * "2c design"). arsit's GumboX predicate set (`arsit/gcl/GumboXGen.scala`) -- its names, the
  * conditions under which each exists, its parameters (arsit's sets, sorted by arsit's symbol kind and
  * name) and the order in which aggregates evaluate their constituents -- over the C core of 2b:
  * - per model, the portable types and the datatype invariants (`hamr_gx_D_Inv_<T>`);
  * - per thread, `<P>_gumbox.{h,c}` (`<P>` = `gx_` + the mangled thread path): its clauses, their
  *   aggregates and guards, and its pre/post-state containers with container-taking wrappers.
  * Every predicate returns a `hamr_gx_result` (verdict, first false clause, first error with its
  * clause and site, first NaN observation). A public predicate validates its inputs, then calls its
  * unvalidated `_u` form; aggregates call `_u` forms, so inputs are validated once. */
object GumboCGen {

  val toolName: String = GumboCTypes.toolName

  /** arsit's parameter kinds, in its sort order (`GumboXGenUtil.SymbolKind`) */
  @enum object Kind {
    "Integration"
    "StateVarPre"
    "StateVar"
    "InEvent"
    "InEventData"
    "InData"
    "OutEvent"
    "OutEventData"
    "OutData"
  }

  /** A predicate's parameter: arsit's kind and name, its C name, whether a presence flag
    * `<cName>_present` precedes its value, and its value's type (none for a pure event). */
  @datatype class Param(val kind: Kind.Type,
                        val arsitName: String,
                        val cName: String,
                        val presence: B,
                        val valueType: Option[AadlType]) {

    @strictpure def ty: CTy = valueType match {
      case Some(t) => aadlCTy(t)
      case _ => CTy.Empty()
    }

    /** the C names it declares */
    @strictpure def names: ISZ[String] =
      (if (presence) ISZ[String](s"${cName}_present") else ISZ[String]()) ++
        (if (valueType.nonEmpty) ISZ[String](cName) else ISZ[String]())

    @strictpure def decls: ISZ[ST] =
      (if (presence) ISZ[ST](st"bool ${cName}_present") else ISZ[ST]()) ++
        (if (valueType.isEmpty) ISZ[ST]()
        else if (byPtr(ty)) ISZ[ST](st"const ${GumboCTypes.cName(valueType.get)} *$cName")
        else ISZ[ST](st"${GumboCTypes.cName(valueType.get)} $cName"))

    /** its arguments, read from a container `c` (a pointer): an absent event's scalar payload is
      * not read (its storage may hold anything, e.g. a bool that is neither 0 nor 1), 0 is passed */
    @strictpure def fromContainer(c: String): ISZ[ST] =
      (if (presence) ISZ[ST](st"$c->${cName}_present") else ISZ[ST]()) ++
        (if (valueType.isEmpty) ISZ[ST]()
        else if (byPtr(ty)) ISZ[ST](st"&$c->$cName")
        else if (presence) ISZ[ST](st"($c->${cName}_present ? $c->$cName : 0)")
        else ISZ[ST](st"$c->$cName"))

    /** a container's fields for it */
    @strictpure def fields: ISZ[ST] =
      (if (presence) ISZ[ST](st"bool ${cName}_present;") else ISZ[ST]()) ++
        (if (valueType.isEmpty) ISZ[ST]() else ISZ[ST](st"${GumboCTypes.cName(valueType.get)} $cName;"))

    /** whether its value is valid (an absent event's payload always is), if any check is needed */
    @strictpure def validity: Option[ST] = valueType match {
      case Some(t) =>
        GumboCTypes.validExp(t, if (byPtr(ty)) s"(*$cName)" else cName) match {
          case Some(v) => if (presence) Some(st"(!${cName}_present || $v)") else Some(v)
          case _ => None()
        }
      case _ => None()
    }
  }

  @strictpure def argsOf(ps: ISZ[Param]): ISZ[ST] = for (p <- ps; n <- p.names) yield st"$n"

  @strictpure def declsOf(ps: ISZ[Param]): ST =
    if (ps.isEmpty) st"void" else st"${(for (p <- ps; d <- p.decls) yield d, ", ")}"

  /** arsit's `sortParam`: by kind, then by arsit's name */
  @pure def sortParams(ps: ISZ[Param]): ISZ[Param] = {
    var r = ISZ[Param]()
    for (k <- Kind.elements) {
      r = r ++ ops.ISZOps(ops.ISZOps(ps).filter((p: Param) => p.kind == k)).sortWith((a: Param, b: Param) => a.arsitName <= b.arsitName)
    }
    return r
  }

  /** the parameters of a and b, each once */
  @pure def union(a: ISZ[Param], b: ISZ[Param]): ISZ[Param] = {
    var r = a
    for (p <- b if !ops.ISZOps(r).contains(p)) {
      r = r :+ p
    }
    return r
  }

  /** a call of a predicate's or invariant's `_u` form */
  @datatype class Call(val fn: String, val args: ISZ[ST])

  /** a commented group of an aggregate's calls, in evaluation order */
  @datatype class Segment(val comment: String, val calls: ISZ[Call])

  /** A clause: its descriptor (`<name>_clause`), and the C function of its body. */
  @datatype class Leaf(val owner: String, val kind: String, val id: String, val body: CFun)

  /** A predicate `name` (its C name) over sorted `params`: a clause (`leaf`), or an aggregate that
    * holds when `guard` (a presence flag) is false and otherwise combines its segments' calls. */
  @datatype class Pred(val name: String,
                       val doc: String,
                       val params: ISZ[Param],
                       val leaf: Option[Leaf],
                       val guard: Option[String],
                       val segments: ISZ[Segment]) {
    @strictpure def call: Call = Call(s"${name}_u", argsOf(params))
  }

  /** A thread's files: `<prefix>_gumbox.h` and `.c`, the C++ facade `<prefix>_gumbox.hpp`, and its
    * containers' codec wrappers `<prefix>_codec.h`; its classifier and its containers' sorted
    * parameters (for the descriptors); and which container predicates it has
    * (`initialize_IEP_Post_Container`, `compute_CEP_Pre_Container`, `compute_CEP_Post_Container`: each only when
    * the thread has contracts of that kind); and the compute cases whose assume has a pre-state container wrapper,
    * `compute_case_<id>_assume_Container` (generateFor only: the ROS 2 property tests' case coverage). */
  @datatype class ThreadFiles(val path: IdPath, val classifier: String, val prefix: String, val header: ST, val source: ST,
                              val cppHeader: ST, val codecHeader: ST, val predicates: Z, val clauses: Z, val preds: ISZ[Pred],
                              val pre: ISZ[Param], val post: ISZ[Param],
                              val hasIepPost: B, val hasCepPre: B, val hasCepPost: B, val caseCoverage: ISZ[String])

  /** The model's C GUMBOX: the portable types, the C++ facade's common header `hamr_gumbox.hpp`, the
    * datatype invariants (if any type has one, with their C++ facade), the files of each thread
    * that generated without error, and, if any did, the value descriptors of their containers
    * (`hamr_gumbox_desc.{h,c}`, the schema text) and each codec backend's output. */
  @datatype class Files(val types: ST,
                        val stringCapacity: Z,
                        val cppHeader: ST,
                        val invariantsHeader: Option[ST],
                        val invariantsSource: Option[ST],
                        val invariantsCppHeader: Option[ST],
                        val threads: ISZ[ThreadFiles],
                        val summary: ST,
                        val invariants: ISZ[(AadlType, ISZ[Pred])],
                        val descModel: Option[GumboCDesc.Model],
                        val descHeader: Option[ST],
                        val descSource: Option[ST],
                        val codecs: ISZ[GumboCCodecGen.Output])

  val invariantsName: String = "hamr_gumbox_invariants"

  /** The C++ facade's model-independent header `hamr_gumbox.hpp`: the result and its error kinds. */
  val cppCommon: ST =
    st"""/* The C++ facade of the C GUMBOX: a predicate's result. Do not edit: generated by HAMR codegen. */
        |#ifndef HAMR_GUMBOX_HPP
        |#define HAMR_GUMBOX_HPP
        |
        |#include <cstdint>
        |#include <string>
        |#include "hamr_gumbox_types.h"
        |
        |namespace hamr::gumbox {
        |
        |/* HAMR_GX_ERR_* (hamr_gumbox_rt.h) */
        |enum class Error : std::uint32_t {
        |  Ok = HAMR_GX_OK,
        |  DivByZero = HAMR_GX_ERR_DIV_BY_ZERO,
        |  ZLimit = HAMR_GX_ERR_Z_LIMIT,
        |  TypeRange = HAMR_GX_ERR_TYPE_RANGE,
        |  ConversionRange = HAMR_GX_ERR_CONVERSION_RANGE,
        |  IndexRange = HAMR_GX_ERR_INDEX_RANGE,
        |  AbsentEvent = HAMR_GX_ERR_ABSENT_EVENT,
        |  InvalidInput = HAMR_GX_ERR_INVALID_INPUT
        |};
        |
        |inline const char *to_string(Error e) {
        |  switch (e) {
        |    case Error::Ok: return "ok";
        |    case Error::DivByZero: return "integer division or remainder by zero";
        |    case Error::ZLimit: return "a value beyond the C core's 64-bit limit";
        |    case Error::TypeRange: return "a result outside its type";
        |    case Error::ConversionRange: return "a conversion's argument outside the target type";
        |    case Error::IndexRange: return "an array index outside the array";
        |    case Error::AbsentEvent: return "the payload of an absent event";
        |    case Error::InvalidInput: return "an input outside its type";
        |  }
        |  return "unknown error";
        |}
        |
        |/* a clause's owner, kind and id ("" for none) */
        |inline const char *clauseOwner(const hamr_gx_clause *c) { return c != nullptr ? c->owner : ""; }
        |inline const char *clauseKind(const hamr_gx_clause *c) { return c != nullptr ? c->kind : ""; }
        |inline const char *clauseId(const hamr_gx_clause *c) { return c != nullptr ? c->id : ""; }
        |
        |/* hamr_gx_result (hamr_gumbox_rt.h): the verdict, the first false clause, the first error with its
        | * clause and site, the first NaN observation */
        |class Result {
        | public:
        |  explicit Result(const hamr_gx_result &r) : r_(r) {}
        |  /* no evaluation error */
        |  bool ok() const { return r_.error == HAMR_GX_OK; }
        |  /* no error, and every clause holds */
        |  bool holds() const { return ok() && r_.holds; }
        |  Error error() const { return static_cast<Error>(r_.error); }
        |  /* the first false clause, or the one whose evaluation failed; nullptr if it holds */
        |  const hamr_gx_clause *clause() const { return r_.clause; }
        |  /* the error's site, numbered in the clause's file (INVALID_INPUT: the parameter's position) */
        |  std::uint32_t site() const { return r_.site; }
        |  const hamr_gx_clause *nanClause() const { return r_.nan_clause; }
        |  /* -1: no NaN observation */
        |  std::int32_t nanSite() const { return r_.nan_site; }
        |  const hamr_gx_result &raw() const { return r_; }
        |
        | private:
        |  hamr_gx_result r_;
        |};
        |
        |/* The site lookups, in C++: the C runtime's (hamr_gx_error_site, hamr_gx_nan_observation) are
        | * static inline, a different function in each translation unit, which an inline function with
        | * external linkage such as describe may not call (the one-definition rule). */
        |inline const hamr_gx_site *findSite(const hamr_gx_site *ss, std::uint32_t n, std::uint32_t id) {
        |  for (std::uint32_t i = 0; i < n; i++) {
        |    if (ss[i].id == id) {
        |      return &ss[i];
        |    }
        |  }
        |  return nullptr;
        |}
        |
        |/* where a result's error happened (nullptr if unknown, or for an invalid input) */
        |inline const hamr_gx_site *errorSite(const Result &r) {
        |  return r.clause() != nullptr ? findSite(r.clause()->sites, r.clause()->n_sites, r.site()) : nullptr;
        |}
        |
        |/* where a result's first NaN observation happened (nullptr if none or unknown) */
        |inline const hamr_gx_site *nanObservation(const Result &r) {
        |  return r.nanClause() != nullptr && r.nanSite() >= 0
        |    ? findSite(r.nanClause()->nan_sites, r.nanClause()->n_nan_sites, static_cast<std::uint32_t>(r.nanSite()))
        |    : nullptr;
        |}
        |
        |/* a site as <file>:<line>:<column> (<what>) */
        |inline std::string describe(const hamr_gx_site &s) {
        |  return std::string(s.file) + ":" + std::to_string(s.line) + ":" + std::to_string(s.column) + " (" + s.what + ")";
        |}
        |
        |/* a result in words: which clause is false or failed, where, and where a NaN was observed */
        |inline std::string describe(const Result &r) {
        |  std::string s;
        |  if (r.error() == Error::InvalidInput) {
        |    s = "invalid input: parameter " + std::to_string(r.site()) + " is outside its type";
        |  } else if (r.holds()) {
        |    s = "holds";
        |  } else {
        |    s = std::string(clauseKind(r.clause())) + " " + clauseId(r.clause()) + " of " + clauseOwner(r.clause());
        |    if (r.ok()) {
        |      s += " is false";
        |    } else {
        |      s += " failed: " + std::string(to_string(r.error()));
        |      const hamr_gx_site *e = errorSite(r);
        |      if (e != nullptr) {
        |        s += " at " + describe(*e);
        |      }
        |    }
        |  }
        |  if (r.nanSite() >= 0) {
        |    s += "; a NaN was observed";
        |    const hamr_gx_site *n = nanObservation(r);
        |    if (n != nullptr) {
        |      s += " at " + describe(*n);
        |    }
        |    s += " in " + std::string(clauseKind(r.nanClause())) + " " + clauseId(r.nanClause()) + " (the verdict may differ from the JVM's)";
        |  }
        |  return s;
        |}
        |
        |} // namespace hamr::gumbox
        |
        |#endif
        |"""

  @pure def dInvName(t: AadlType): String = {
    return s"hamr_gx_D_Inv_${GumboCTypes.mangle(t.classifier)}"
  }

  @pure def dInvGuardName(t: AadlType): String = {
    return s"hamr_gx_D_Inv_Guard_${GumboCTypes.mangle(t.classifier)}"
  }

  /** arsit's `GumboGen.convertToMethodName`: an id's characters other than letters and 1..9 become
    * `_`, and a leading digit gets a `_` before it */
  @pure def methodName(s: String): String = {
    var cis = ISZ[C]()
    for (c <- conversions.String.toCis(s)) {
      cis = cis :+ (if ((c >= '1' && c <= '9') || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')) c else '_')
    }
    if (cis.nonEmpty && cis(0) >= '1' && cis(0) <= '9') {
      cis = '_' +: cis
    }
    return conversions.String.fromCis(cis)
  }

  @pure def cString(s: String): String = {
    return ops.StringOps(ops.StringOps(s).replaceAllLiterally("\\", "\\\\")).replaceAllLiterally("\"", "\\\"")
  }

  /** The C GUMBOX of a model, with the sergen JSON codec backend. */
  def generate(symbolTable: SymbolTable, aadlTypes: AadlTypes, store: Store, maxStringSize: Z, reporter: Reporter): Files = {
    return generateWith(symbolTable = symbolTable, aadlTypes = aadlTypes, store = store, maxStringSize = maxStringSize,
      codecs = ISZ(SergenJsonCodecGen()), reporter = reporter)
  }

  /** The C GUMBOX of a model, with the given codec backends' generated files. */
  def generateWith(symbolTable: SymbolTable, aadlTypes: AadlTypes, store: Store, maxStringSize: Z,
                   codecs: ISZ[GumboCCodecGen], reporter: Reporter): Files = {
    return GumboCGenerator(symbolTable = symbolTable, aadlTypes = aadlTypes, store = store, maxStringSize = maxStringSize,
      codecs = codecs, only = None(), reporter = reporter).generate()
  }

  /** The C GUMBOX of a model with the sergen JSON codec backend, its thread files for `threads` only (a
    * platform's nodes: the ROS 2 C++ package's).  The portable types and the datatype invariants are the whole
    * model's; the other threads get no files, are not in the summary, and their devices are not reported. */
  def generateFor(symbolTable: SymbolTable, aadlTypes: AadlTypes, store: Store, maxStringSize: Z,
                  threads: ISZ[IdPath], reporter: Reporter): Files = {
    return GumboCGenerator(symbolTable = symbolTable, aadlTypes = aadlTypes, store = store, maxStringSize = maxStringSize,
      codecs = ISZ(SergenJsonCodecGen()), only = Some(threads), reporter = reporter).generate()
  }
}

import GumboCGen._

/** One generation run over a model (`GumboCGen.generate`); `only`, if given, the threads that get files. */
@record class GumboCGenerator(val symbolTable: SymbolTable,
                              val aadlTypes: AadlTypes,
                              val store: Store,
                              val maxStringSize: Z,
                              val codecs: ISZ[GumboCCodecGen],
                              val only: Option[ISZ[IdPath]],
                              val reporter: Reporter) {

  /** whether a thread is one this run generates files for */
  @pure def wanted(t: AadlThread): B = {
    only match {
      case Some(ps) => return ops.ISZOps(ps).contains(t.path)
      case _ => return T
    }
  }

  // the model types the emitted expressions name, and whether they name hamr_String (every emitter's)
  var exprTypes: ISZ[AadlType] = ISZ()
  var usesString: B = F

  // the types with a D_Inv (arsit's set), and those whose D_Inv generated
  var invTypes: ISZ[AadlType] = ISZ()
  var invOk: ISZ[String] = ISZ()
  // the types whose D_Inv generated, with their own clauses
  var invGood: ISZ[(AadlType, ISZ[Pred])] = ISZ()

  def generate(): Files = {
    // every type of arsit's set gets its invariant, whether or not a thread uses it (it is defined
    // like a type an expression names: it does not change the String capacity)
    val arsitSet = arsitInvariantTypes()
    var invRoots = ISZ[AadlType]()
    for (n <- arsitSet) {
      val t = aadlTypes.typeMap.get(n).get
      GumboCTypes.outsideProfile(t) match {
        case Some(why) =>
          if (datatypeAnnex(t).nonEmpty) {
            reporter.warn(typePos(t), GumboCGen.toolName, s"${t.name} uses $why, outside the C GUMBOX profile: it has no datatype invariant in C")
          }
        case _ => invRoots = invRoots :+ t
      }
    }
    exprTypes = invRoots
    val typeErrors0 = reporter.errors.size
    val portable = GumboCTypes.generate(aadlTypes = aadlTypes, symbolTable = symbolTable, maxStringSize = maxStringSize,
      extraTypes = ISZ(), exprTypes = invRoots, exprString = F, reporter = reporter)
    val defined: ISZ[String] = for (t <- portable.types) yield t.name
    invTypes = for (t <- portable.types if ops.ISZOps(arsitSet).contains(t.name)) yield t
    // a types header with errors (a C name generated twice) breaks every file that includes it
    val typesOk = reporter.errors.size == typeErrors0
    val inv: Option[(ST, ST, ST)] = if (invTypes.isEmpty || !typesOk) None() else Some(invariants(portable.stringCapacity))
    var threads = ISZ[ThreadFiles]()
    var skipped = ISZ[ST]()
    // two thread paths can mangle to one prefix (`a_b.t`, `a.b_t`), or to prefixes that differ only
    // in case (`pp.t`, `PP.t`: the include guards are upper case, and on a case-insensitive file
    // system the files coincide): neither gets files
    val accepted: ISZ[AadlThread] =
      if (typesOk) for (t <- symbolTable.getThreads() if wanted(t) && ops.ISZOps(portable.acceptedThreads).contains(t.path)) yield t
      else ISZ()
    val prefixes: ISZ[String] = for (t <- accepted) yield ops.StringOps(threadPrefix(t)).toLower
    for (i <- accepted.indices) {
      val t = accepted(i)
      val others: ISZ[String] = for (j <- accepted.indices if j != i && prefixes(j) == prefixes(i)) yield st"${(accepted(j).path, ".")}".render
      if (others.nonEmpty) {
        reporter.error(t.component.identifier.pos, GumboCGen.toolName,
          s"${st"${(t.path, ".")}".render} and ${st"${(others, ", ")}".render} would both be the C GUMBOX files ${threadPrefix(t)}_gumbox.* (ignoring case): neither gets a C GUMBOX")
        skipped = skipped :+ st"${(t.path, ".")}: none (its C names clash with another thread's)"
      } else {
        val before = reporter.errors.size
        thread(t, portable.stringCapacity, defined) match {
          case Some(f) => threads = threads :+ f
          case _ =>
            skipped = skipped :+ (if (reporter.errors.size > before) st"${(t.path, ".")}: none (generation errors, reported)"
            else st"${(t.path, ".")}: none (no contracts to check)")
        }
      }
    }
    for (t <- symbolTable.getThreads() if wanted(t) && !ops.ISZOps(portable.acceptedThreads).contains(t.path)) {
      skipped = skipped :+ st"${(t.path, ".")}: none (outside the C GUMBOX profile, reported)"
    }
    if (!typesOk) {
      for (t <- symbolTable.getThreads() if wanted(t) && ops.ISZOps(portable.acceptedThreads).contains(t.path)) {
        skipped = skipped :+ st"${(t.path, ".")}: none (the portable types have errors, reported)"
      }
    }
    // devices: arsit's GumboX covers them, the C GUMBOX does not yet
    for (d <- symbolTable.getDevices() if only.isEmpty && ops.ISZOps(symbolTable.annexClauseInfos.get(d.path).getOrElse(ISZ())).exists((i: AnnexClauseInfo) => i.isInstanceOf[GclAnnexClauseInfo])) {
      reporter.warn(d.component.identifier.pos, GumboCGen.toolName,
        s"${d.identifier} is a device: the C GUMBOX does not generate a device's contracts yet")
    }
    // the header defines what the expressions name too (a String or enum literal); the first call
    // reported the diagnostics of every type it knew, so only new ones are reported (a type that
    // only an expression names)
    val r2 = Reporter.create
    val header = GumboCTypes.generate(aadlTypes = aadlTypes, symbolTable = symbolTable, maxStringSize = maxStringSize,
      extraTypes = ISZ(), exprTypes = exprTypes, exprString = usesString, reporter = r2)
    var newErrors: B = F
    for (m <- r2.messages if !ops.ISZOps(reporter.messages).contains(m)) {
      reporter.reports(ISZ(m))
      newErrors = newErrors || m.isError
    }
    if (newErrors) {
      for (f <- threads) {
        skipped = skipped :+ st"${(f.path, ".")}: none (the portable types have errors, reported)"
      }
      threads = ISZ()
    }
    val summary =
      st"""C GUMBOX: ${threads.size} thread(s) with contracts, ${invOk.size} datatype invariant(s)
          |  ${(for (f <- threads) yield st"${(f.path, ".")}: ${f.predicates} predicates, ${f.clauses} clauses (${f.prefix}_gumbox.*)", "\n")}
          |  ${(skipped, "\n")}"""
    reporter.info(None(), GumboCGen.toolName, summary.render)
    // the containers' descriptors and the codec backends' files
    val descModel: Option[GumboCDesc.Model] =
      if (threads.isEmpty) None()
      else Some(GumboCDesc.build(for (f <- threads) yield
        GumboCDesc.ThreadContainers(path = f.path, classifier = f.classifier, prefix = f.prefix, pre = f.pre, post = f.post),
        header.stringCapacity))
    val threadHeaders: ISZ[String] = for (f <- threads) yield s"${f.prefix}_gumbox.h"
    val codecOut: ISZ[GumboCCodecGen.Output] =
      if (descModel.isEmpty) ISZ() else for (c <- codecs) yield GumboCCodecGen.run(c, descModel.get)
    // two backends with one id, or one file generated twice (by two backends, or as a C GUMBOX file)
    var ids = ISZ[String]()
    var names = ISZ[String](GumboCDesc.headerName, GumboCDesc.sourceName, GumboCDesc.schemaName, "hamr_gumbox_types.h",
      "hamr_gumbox.hpp", s"$invariantsName.h", s"$invariantsName.c", s"$invariantsName.hpp")
    for (f <- threads; ext <- ISZ[String]("_gumbox.h", "_gumbox.c", "_gumbox.hpp", "_codec.h")) {
      names = names :+ s"${f.prefix}$ext"
    }
    for (o <- codecOut) {
      if (ops.ISZOps(ids).contains(o.id)) {
        reporter.error(None(), GumboCGen.toolName, s"two codec backends have the id ${o.id}")
      }
      ids = ids :+ o.id
      for (f <- o.files) {
        if (ops.ISZOps(names).contains(f._1)) {
          reporter.error(None(), GumboCGen.toolName, s"the codec backend ${o.id} generates ${f._1}, which another file already is")
        }
        names = names :+ f._1
      }
    }
    return Files(
      descModel = descModel,
      descHeader = descModel.map((m: GumboCDesc.Model) => GumboCDesc.header(m)),
      descSource = descModel.map((m: GumboCDesc.Model) => GumboCDesc.source(m, threadHeaders)),
      codecs = codecOut,
      invariants = invGood,
      summary = summary,
      types = header.header,
      stringCapacity = header.stringCapacity,
      cppHeader = GumboCGen.cppCommon,
      invariantsHeader = inv.map((p: (ST, ST, ST)) => p._1),
      invariantsSource = inv.map((p: (ST, ST, ST)) => p._2),
      invariantsCppHeader = inv.map((p: (ST, ST, ST)) => p._3),
      threads = threads)
  }

  /** the errors of a file's generation: the generator's own, the emitter's and its normalizer's */
  def errorCount(r: Reporter, em: GumboCEmitter): Z = {
    return r.errors.size + em.reporter.errors.size + em.nz.reporter.errors.size
  }

  def allMessages(r: Reporter, em: GumboCEmitter): ISZ[org.sireum.message.Message] = {
    return em.nz.reporter.messages ++ em.reporter.messages ++ r.messages
  }

  /** where a model type is declared */
  @pure def typePos(t: AadlType): Option[org.sireum.message.Position] = {
    t.container match {
      case Some(c) => return c.identifier.pos
      case _ => return None()
    }
  }

  @pure def threadPrefix(t: AadlThread): String = {
    return s"gx_${GumboCTypes.mangle(t.path)}"
  }

  /** Reports each C name that a file would define twice (a clause id `X` beside `X_u`, a port `p`
    * beside `p_u`: the generated suffixes can make arsit's distinct names collide). */
  def checkNames(names: ISZ[String], what: String, posOpt: Option[org.sireum.message.Position], r: Reporter): Unit = {
    var seen = ISZ[String]()
    var reported = ISZ[String]()
    for (n <- names) {
      if (ops.ISZOps(seen).contains(n) && !ops.ISZOps(reported).contains(n)) {
        r.error(posOpt, GumboCGen.toolName, s"$what: the C name $n would be defined twice (rename a clause, port or datatype)")
        reported = reported :+ n
      }
      seen = seen :+ n
    }
  }

  @pure def predNames(p: Pred): ISZ[String] = {
    return ISZ(p.name, s"${p.name}_u") ++ (if (p.leaf.nonEmpty) ISZ[String](s"${p.name}_e", s"${p.name}_clause") else ISZ[String]())
  }

  /** arsit's types with a D_Inv (`GumboXPlugin.handleArsitInitializePlugin`): fixed arrays, types with
    * a GUMBO annex, and every record or array holding one of those, at any depth */
  def arsitInvariantTypes(): ISZ[String] = {
    var set = ISZ[String]()
    for (e <- aadlTypes.typeMap.entries) {
      e._2 match {
        case a: ArrayType if a.kind == ArraySizeKind.Fixed => set = set :+ e._1
        case _ =>
          if (datatypeAnnex(e._2).nonEmpty) {
            set = set :+ e._1
          }
      }
    }
    var changed = T
    while (changed) {
      changed = F
      for (e <- aadlTypes.typeMap.entries if !ops.ISZOps(set).contains(e._1)) {
        val inner: ISZ[AadlType] = e._2 match {
          case r: RecordType => r.fields.values
          case a: ArrayType => ISZ(a.baseType)
          case _ => ISZ()
        }
        if (ops.ISZOps(inner).exists((f: AadlType) => ops.ISZOps(set).contains(f.name))) {
          set = set :+ e._1
          changed = T
        }
      }
    }
    return set
  }

  /** a datatype's GUMBO annex (keyed by its qualified name as one segment) */
  def datatypeAnnex(t: AadlType): Option[GclAnnexClauseInfo] = {
    symbolTable.annexClauseInfos.get(ISZ(t.name)) match {
      case Some(infos) =>
        for (i <- infos) {
          i match {
            case g: GclAnnexClauseInfo => return Some(g)
            case _ =>
          }
        }
        return None()
      case _ => return None()
    }
  }

  @pure def isInv(t: AadlType): B = {
    return ops.ISZOps(invTypes).exists((x: AadlType) => x.name == t.name)
  }

  /** The functions of a predicate: its `_u` form and its public, validating form (with prototypes),
    * and, for a clause, its descriptor. `isStatic`: the `_u` form is local to its file. */
  def emitPred(p: Pred, isStatic: B): (ST, ST, ST, ST) = {
    val decls = declsOf(p.params)
    val uSig = st"${if (isStatic) "static " else ""}hamr_gx_result ${p.name}_u($decls)"
    val uBody: ST = p.leaf match {
      case Some(l) =>
        st"""hamr_gx_ctx cx;
            |bool v = false;
            |hamr_gx_init(&cx);
            |bool ok = ${p.name}_e(&cx, ${(argsOf(p.params) :+ st"&v", ", ")});
            |return hamr_gx_clause_result(&cx, ok, v, &${p.name}_clause);"""
      case _ =>
        val used: ISZ[String] = (for (s <- p.segments; c <- s.calls; a <- c.args) yield a.render) ++ p.guard.toIS
        val unused: ISZ[ST] = for (q <- p.params; n <- q.names if !ops.ISZOps(used).contains(n)) yield st"(void) $n;"
        val guard: Option[ST] = p.guard match {
          case Some(g) =>
            Some(
              st"""if (!$g) {
                  |  return r;
                  |}""")
          case _ => None()
        }
        val segs: ISZ[ST] = for (s <- p.segments) yield
          st"""${if (s.comment == "") st"" else st"/* ${s.comment} */"}
              |${(for (c <- s.calls) yield
            st"""if (!hamr_gx_and(&r, ${c.fn}(${(c.args, ", ")}))) {
                |  return r;
                |}""", "\n")}"""
        st"""hamr_gx_result r = hamr_gx_holds();
            |${(unused, "\n")}
            |$guard
            |${(segs, "\n")}
            |return r;"""
    }
    val checks: ISZ[ST] =
      for (i <- p.params.indices; v <- p.params(i).validity.toIS) yield
        st"""if (!$v) {
            |  return hamr_gx_invalid(${i + 1}u);
            |}"""
    val pubSig = st"hamr_gx_result ${p.name}($decls)"
    return (
      st"$uSig;",
      st"""$uSig {
          |  $uBody
          |}""",
      st"""/* ${p.doc} */
          |$pubSig;""",
      st"""$pubSig {
          |  ${(checks, "\n")}
          |  return ${p.name}_u(${(argsOf(p.params), ", ")});
          |}""")
  }

  /** an invariant part's argument: its lvalue, or its address if it is passed by pointer */
  @strictpure def part(et: AadlType, lv: ST): ST = if (byPtr(aadlCTy(et))) st"&$lv" else lv

  /** a container struct of sorted params' fields */
  @pure def container(name: String, ps: ISZ[Param], what: String): ST = {
    val fields: ISZ[ST] = for (p <- sortParams(ps); f <- p.fields) yield f
    return (
      st"""/* $what */
          |typedef struct $name {
          |  ${if (fields.isEmpty) st"uint8_t none_; /* (no fields: C forbids an empty struct) */" else st"${(fields, "\n")}"}
          |} $name;""")
  }

  /** A C++ parameter's declarations and the C arguments it forwards: an aggregate by reference (its
    * address), an event-data payload as an optional (its presence, then its address or nullptr, or
    * its value or a zero), a pure event's presence as a bool. */
  @pure def cppParam(p: Param): (ISZ[ST], ISZ[ST]) = {
    p.valueType match {
      case Some(t) =>
        val ct = GumboCTypes.cName(t)
        if (p.presence) {
          return (ISZ(st"const std::optional<$ct> &${p.cName}"),
            ISZ(st"${p.cName}.has_value()",
              if (byPtr(p.ty)) st"${p.cName}.has_value() ? &*${p.cName} : nullptr" else st"${p.cName}.value_or($ct{})"))
        } else if (byPtr(p.ty)) {
          return (ISZ(st"const $ct &${p.cName}"), ISZ(st"&${p.cName}"))
        } else {
          return (ISZ(st"$ct ${p.cName}"), ISZ(st"${p.cName}"))
        }
      case _ => return (ISZ(st"bool ${p.cName}_present"), ISZ(st"${p.cName}_present"))
    }
  }

  /** a public predicate in the C++ facade, under its arsit name */
  @pure def cppPred(p: Pred, prefix: String): ST = {
    val short = ops.StringOps(p.name).substring(prefix.size + 1, p.name.size)
    var decls = ISZ[ST]()
    var args = ISZ[ST]()
    for (q <- p.params) {
      val (d, a) = cppParam(q)
      decls = decls ++ d
      args = args ++ a
    }
    return (
      st"""/* ${p.doc} */
          |inline Result $short(${(decls, ", ")}) {
          |  return Result(::${p.name}(${(args, ", ")}));
          |}""")
  }

  @pure def clauseDecl(p: Pred): Option[ST] = {
    return p.leaf.map((l: Leaf) => st"extern const hamr_gx_clause ${p.name}_clause;")
  }

  /** a clause's descriptor, with its file's site tables (`tables`: their four initializers) */
  @pure def clauseDef(p: Pred, tables: ST): Option[ST] = {
    return p.leaf.map((l: Leaf) =>
      st"""const hamr_gx_clause ${p.name}_clause = {"${cString(l.owner)}", "${l.kind}", "${cString(l.id)}", $tables};""")
  }

  /** a position's file name, without its directory (generated code names no machine's paths) */
  @pure def fileName(uriOpt: Option[String]): String = {
    uriOpt match {
      case Some(u) =>
        val cis = conversions.String.toCis(u)
        var i = cis.size
        while (i > 0 && cis(i - 1) != '/' && cis(i - 1) != '\\') {
          i = i - 1
        }
        return conversions.String.fromCis(ops.ISZOps(cis).slice(i, cis.size))
      case _ => return ""
    }
  }

  /** a site table's entries, each id once */
  @pure def siteEntries(sites: ISZ[SiteInfo]): ISZ[ST] = {
    var seen = ISZ[Z]()
    var r = ISZ[ST]()
    for (si <- sites if !ops.ISZOps(seen).contains(si.id)) {
      seen = seen :+ si.id
      val (f, l, c): (String, Z, Z) = si.posOpt match {
        case Some(q) => (fileName(q.uriOpt), q.beginLine, q.beginColumn)
        case _ => ("", 0, 0)
      }
      r = r :+ st"""{${si.id}u, "${si.kind}", "${cString(f)}", ${l}u, ${c}u, "${cString(si.what)}"}"""
    }
    return r
  }

  /** A file's site tables (`<base>_sites`, `<base>_nan_sites`) and the initializers that refer to
    * them in its clauses' descriptors. */
  @pure def siteTables(base: String, em: GumboCEmitter): (ST, ST) = {
    val es = siteEntries(em.sites)
    val ns = siteEntries(em.nanSites)
    @strictpure def table(name: String, xs: ISZ[ST], what: String): ST =
      if (xs.isEmpty) st""
      else
        st"""/* $what */
            |static const hamr_gx_site $name[] = {
            |  ${(xs, ",\n")}
            |};"""
    val esRef: ST = if (es.isEmpty) st"NULL, 0u" else st"${base}_sites, ${es.size}u"
    val nsRef: ST = if (ns.isEmpty) st"NULL, 0u" else st"${base}_nan_sites, ${ns.size}u"
    return (
      st"""${table(s"${base}_sites", es, "the error sites of this file (a result's site)")}
          |${table(s"${base}_nan_sites", ns, "the NaN observation sites of this file (a result's nan_site)")}""",
      st"$esRef, $nsRef")
  }

  /** The datatype invariants: `hamr_gx_D_Inv_<T>` per type of arsit's set, recursive (PLAN.md, 2c0):
    * the type's own clauses in declaration order, then each field of a type with one, then each
    * element in index order (a fixed array's size, arsit's first check, always holds in C). A type
    * whose clauses do not generate, or that holds one that does not, gets none: an error says why. */
  def invariants(capacity: Z): (ST, ST, ST) = {
    // Slang stores a copy of a mutable argument: the emitter's normalizer and reporter are its own,
    // so every normalization goes through `em.nz` (one NaN-site numbering per file) and every
    // diagnostic is collected from `r` (the generator's), `em.reporter` and `em.nz.reporter`
    val r = Reporter.create
    val em = GumboCEmitter(aadlTypes, capacity, GumboCNormalizer(Reporter.create), Reporter.create)
    var leaves = ISZ[Pred]()
    var dinvs = ISZ[(AadlType, ISZ[Pred])]()
    for (t <- invTypes) {
      var own = ISZ[Pred]()
      var ok = T
      datatypeAnnex(t) match {
        case Some(g) =>
          val path = ops.StringOps(ops.StringOps(t.name).replaceAllLiterally("::", "^")).split((c: C) => c == '^')
          val ctx = GumboCNorm.invariantCtx(path, g, aadlTypes, store)
          val vty = aadlCTy(t)
          val value = Param(Kind.StateVar, "value", "value", F, Some(t))
          val env = Env(inPort = "", outPort = "", present = "", preState = "", postState = "",
            value = if (byPtr(vty)) "(*value)" else "value", aggByPtr = F, payloadPresent = F)
          for (i <- g.annex.invariants) {
            val name = s"hamr_gx_${GumboCTypes.mangle(t.classifier)}_${methodName(i.id)}_Invariant"
            val before = errorCount(r, em)
            em.nz.normalize(i.exp, ctx) match {
              case Some(n) =>
                em.function(s"${name}_e", value.decls, n, env, T, None()) match {
                  case Some(f) =>
                    own = own :+ Pred(name, s"invariant ${i.id} of ${t.name}", ISZ(value), Some(Leaf(t.name, "invariant", i.id, f)), None(), ISZ())
                  case _ => ok = F
                }
              case _ => ok = F
            }
            if (!ok && errorCount(r, em) == before) {
              r.error(i.exp.posOpt, GumboCGen.toolName, s"the invariant ${i.id} of ${t.name} could not be generated")
            }
          }
        case _ =>
      }
      if (ok) {
        dinvs = dinvs :+ ((t, own))
        leaves = leaves ++ own
      }
    }
    val fs0 = em.functions(symbolTable, store)
    // a type fails with a clause calling a failed function, and with a field or element type that failed
    var failed = ISZ[String]()
    for (d <- dinvs; p <- d._2 if em.callsFailed(p.leaf.get.body.callees, fs0)) {
      val names: ISZ[String] = for (q <- p.leaf.get.body.callees if ops.ISZOps(fs0.failed).contains(q)) yield st"${(q, "::")}".render
      r.error(typePos(d._1), GumboCGen.toolName,
        s"${d._1.name} has no datatype invariant in C: its invariant ${p.leaf.get.id} calls ${st"${(names, ", ")}".render}, which could not be generated")
      if (!ops.ISZOps(failed).contains(d._1.name)) {
        failed = failed :+ d._1.name
      }
    }
    for (t <- invTypes if !ops.ISZOps(dinvs).exists((d: (AadlType, ISZ[Pred])) => d._1.name == t.name)) {
      failed = failed :+ t.name
    }
    var changed = T
    while (changed) {
      changed = F
      for (d <- dinvs if !ops.ISZOps(failed).contains(d._1.name)) {
        val inner: ISZ[AadlType] = d._1 match {
          case rt: RecordType => rt.fields.values
          case a: ArrayType => ISZ(a.baseType)
          case _ => ISZ()
        }
        for (f <- inner if ops.ISZOps(failed).contains(f.name) && !ops.ISZOps(failed).contains(d._1.name)) {
          reporter.error(typePos(d._1), GumboCGen.toolName, s"${d._1.name} has no datatype invariant in C: the invariant of ${f.name}, which it holds, could not be generated")
          failed = failed :+ d._1.name
          changed = T
        }
      }
    }
    // a C name defined twice: no invariant generates (the file would not compile)
    val errorsBefore = errorCount(r, em)
    checkNames(
      (for (d <- dinvs; p <- d._2; n <- predNames(p)) yield n) ++
        (for (d <- dinvs; n <- ISZ(dInvName(d._1), s"${dInvName(d._1)}_u", dInvGuardName(d._1), s"${dInvGuardName(d._1)}_u")) yield n),
      "the datatype invariants", None(), r)
    if (errorCount(r, em) > errorsBefore) {
      failed = for (t <- invTypes) yield t.name
    }
    reporter.reports(allMessages(r, em))
    val good: ISZ[(AadlType, ISZ[Pred])] = for (d <- dinvs if !ops.ISZOps(failed).contains(d._1.name)) yield d
    invOk = for (d <- good) yield d._1.name
    invGood = good
    val goodLeaves: ISZ[Pred] = for (d <- good; p <- d._2) yield p
    val fs = fs0.reachable(for (p <- goodLeaves; c <- p.leaf.get.body.callees) yield c)
    exprTypes = exprTypes ++ (for (x <- em.exprTypes if !ops.ISZOps(exprTypes).contains(x)) yield x)
    usesString = usesString || em.usesString

    var protos = ISZ[ST]()
    var defs = ISZ[ST]()
    var pubProtos = ISZ[ST]()
    var pubDefs = ISZ[ST]()
    for (p <- goodLeaves) {
      val (up, ud, pp, pd) = emitPred(p, T)
      protos = protos :+ up
      defs = defs :+ ud
      pubProtos = pubProtos :+ pp
      pubDefs = pubDefs :+ pd
    }
    for (d <- good) {
      val t = d._1
      val vty = aadlCTy(t)
      val ptr = byPtr(vty)
      val vdecl: ST = if (ptr) st"const ${GumboCTypes.cName(t)} *value" else st"${GumboCTypes.cName(t)} value"
      val n = dInvName(t)
      val gn = dInvGuardName(t)
      var calls = ISZ[ST]()
      for (p <- d._2) {
        calls = calls :+
          st"""if (!hamr_gx_and(&r, ${p.name}_u(value))) {
              |  return r;
              |}"""
      }
      t match {
        case rt: RecordType =>
          for (f <- rt.fields.entries if isInv(f._2)) {
            calls = calls :+
              st"""if (!hamr_gx_and(&r, ${dInvName(f._2)}_u(${part(f._2, st"value->${GumboCTypes.fieldName(f._1)}")}))) {
                  |  return r;
                  |}"""
          }
        case a: ArrayType if isInv(a.baseType) =>
          calls = calls :+
            st"""for (uint32_t i = 0; i < ${a.dimensions(0)}u; i++) {
                |  if (!hamr_gx_and(&r, ${dInvName(a.baseType)}_u(${part(a.baseType, st"value->elems[i]")}))) {
                |    return r;
                |  }
                |}"""
        case _ =>
      }
      val validity: Option[ST] = GumboCTypes.validExp(t, if (ptr) "(*value)" else "value")
      val check: Option[ST] = validity.map((v: ST) =>
        st"""if (!$v) {
            |  return hamr_gx_invalid(1u);
            |}""")
      val guardCheck: Option[ST] = validity.map((v: ST) =>
        st"""if (present && !$v) {
            |  return hamr_gx_invalid(1u);
            |}""")
      pubProtos = pubProtos :+
        st"""/* D-Inv: the datatype invariant of ${t.name} */
            |hamr_gx_result ${n}_u($vdecl);
            |hamr_gx_result $n($vdecl);
            |/* D-Inv-Guard: the invariant of an optional ${t.name} (holds when absent) */
            |hamr_gx_result ${gn}_u(bool present, $vdecl);
            |hamr_gx_result $gn(bool present, $vdecl);"""
      pubDefs = pubDefs :+
        st"""hamr_gx_result ${n}_u($vdecl) {
            |  hamr_gx_result r = hamr_gx_holds();
            |  ${if (calls.isEmpty) st"(void) value;" else st"${(calls, "\n")}"}
            |  return r;
            |}
            |
            |hamr_gx_result $n($vdecl) {
            |  $check
            |  return ${n}_u(value);
            |}
            |
            |hamr_gx_result ${gn}_u(bool present, $vdecl) {
            |  if (!present) {
            |    return hamr_gx_holds();
            |  }
            |  return ${n}_u(value);
            |}
            |
            |hamr_gx_result $gn(bool present, $vdecl) {
            |  $guardCheck
            |  return ${gn}_u(present, value);
            |}"""
    }
    val header =
      st"""/* The datatype invariants of the model's C GUMBOX. Do not edit: generated by HAMR codegen. */
          |#ifndef HAMR_GUMBOX_INVARIANTS_H
          |#define HAMR_GUMBOX_INVARIANTS_H
          |
          |#include "hamr_gumbox_types.h"
          |
          |#ifdef __cplusplus
          |extern "C" {
          |#endif
          |
          |${(for (p <- goodLeaves; c <- clauseDecl(p).toIS) yield c, "\n")}
          |
          |${(pubProtos, "\n\n")}
          |
          |#ifdef __cplusplus
          |}
          |#endif
          |
          |#endif /* HAMR_GUMBOX_INVARIANTS_H */
          |"""
    val source = file("hamr_gx_invariants", st"""#include "$invariantsName.h"""", goodLeaves, fs, em, protos, defs, pubDefs, ISZ())
    // the C++ facade
    var cpp = ISZ[ST]()
    for (d <- good) {
      val t = d._1
      val ct = GumboCTypes.cName(t)
      val m = GumboCTypes.mangle(t.classifier)
      val ptr = byPtr(aadlCTy(t))
      cpp = cpp :+
        st"""/* D-Inv: the datatype invariant of ${t.name} */
            |inline Result D_Inv_$m(${if (ptr) st"const $ct &value" else st"$ct value"}) {
            |  return Result(::${dInvName(t)}(${if (ptr) "&value" else "value"}));
            |}
            |
            |/* D-Inv-Guard: the invariant of an optional ${t.name} (holds when absent) */
            |inline Result D_Inv_Guard_$m(const std::optional<$ct> &value) {
            |  return Result(::${dInvGuardName(t)}(value.has_value(), ${if (ptr) st"value.has_value() ? &*value : nullptr" else st"value.value_or($ct{})"}));
            |}"""
    }
    val cppClauses: ISZ[ST] = for (p <- goodLeaves) yield
      st"inline constexpr const hamr_gx_clause *${ops.StringOps(p.name).substring(8, p.name.size)}_clause = &::${p.name}_clause;"
    val cppHeader =
      st"""/* The C++ facade of the model's datatype invariants. Do not edit: generated by HAMR codegen. */
          |#ifndef HAMR_GUMBOX_INVARIANTS_HPP
          |#define HAMR_GUMBOX_INVARIANTS_HPP
          |
          |#include <optional>
          |#include "hamr_gumbox.hpp"
          |#include "$invariantsName.h"
          |
          |namespace hamr::gumbox::invariants {
          |
          |${(cppClauses, "\n")}
          |
          |${(cpp, "\n\n")}
          |
          |} // namespace hamr::gumbox::invariants
          |
          |#endif
          |"""
    return (header, source, cppHeader)
  }

  /** A file's source: its clauses' descriptors, NaN helpers, GUMBO functions and clause bodies, then
    * the `_u` forms, the public forms and `extra` (container wrappers). */
  def file(base: String, includes: ST, leaves: ISZ[Pred], fs: Functions, em: GumboCEmitter, protos: ISZ[ST], defs: ISZ[ST],
           pubDefs: ISZ[ST], extra: ISZ[ST]): ST = {
    val nanRoots: ISZ[AadlType] = (for (p <- leaves; t <- p.leaf.get.body.nanTypes) yield t) ++ (for (ts <- fs.nanTypes; t <- ts) yield t)
    val tables = siteTables(base, em)
    return (
      st"""/* Do not edit: generated by HAMR codegen (the C GUMBOX). */
          |$includes
          |
          |${tables._1}
          |
          |${(for (p <- leaves; c <- clauseDef(p, tables._2).toIS) yield c, "\n")}
          |
          |${(em.nanHelpers(nanRoots), "\n\n")}
          |
          |${(fs.protos, "\n")}
          |
          |${(for (p <- leaves) yield p.leaf.get.body.defn, "\n\n")}
          |
          |${(fs.defs, "\n\n")}
          |
          |${(protos, "\n")}
          |
          |${(defs, "\n\n")}
          |
          |${(pubDefs ++ extra, "\n\n")}
          |""")
  }

  /** A thread's predicates and containers, or none if any part fails (reported). */
  def thread(t: AadlThread, capacity: Z, defined: ISZ[String]): Option[ThreadFiles] = {
    // Slang stores a copy of a mutable argument: the emitter's normalizer and reporter are its own,
    // so every normalization goes through `em.nz` (one NaN-site numbering per file) and every
    // diagnostic is collected from `r` (the generator's), `em.reporter` and `em.nz.reporter`
    val r = Reporter.create
    val em = GumboCEmitter(aadlTypes, capacity, GumboCNormalizer(Reporter.create), Reporter.create)
    val prefix = threadPrefix(t)
    val owner = st"${(t.path, ".")}".render
    val gOpt: Option[GclAnnexClauseInfo] = symbolTable.annexClauseInfos.get(t.path) match {
      case Some(infos) =>
        var x: Option[GclAnnexClauseInfo] = None()
        for (i <- infos) {
          i match {
            case g: GclAnnexClauseInfo if x.isEmpty => x = Some(g)
            case _ =>
          }
        }
        x
      case _ => None()
    }

    // the thread's parameters
    var portParams = ISZ[Param]()
    var portTypes = ISZ[(String, Option[AadlType])]()
    for (p <- t.getPorts()) {
      val isIn = p.direction == ir.Direction.In
      val (k, vt): (Kind.Type, Option[AadlType]) = p match {
        case d: AadlDataPort => (if (isIn) Kind.InData else Kind.OutData, Some(d.aadlType))
        case d: AadlEventDataPort => (if (isIn) Kind.InEventData else Kind.OutEventData, Some(d.aadlType))
        case _ => (if (isIn) Kind.InEvent else Kind.OutEvent, None())
      }
      portParams = portParams :+ Param(k, s"api_${p.identifier}", s"api_${GumboCTypes.fieldName(p.identifier)}",
        k != Kind.InData && k != Kind.OutData, vt)
      portTypes = portTypes :+ ((p.identifier, vt))
    }
    var preParams = ISZ[Param]()
    var postParams = ISZ[Param]()
    gOpt match {
      case Some(g) =>
        for (v <- g.annex.state) {
          val vt = aadlTypes.typeMap.get(v.classifier)
          preParams = preParams :+ Param(Kind.StateVarPre, s"In_${v.name}", s"In_${GumboCTypes.fieldName(v.name)}", F, vt)
          postParams = postParams :+ Param(Kind.StateVar, v.name, s"post_${GumboCTypes.fieldName(v.name)}", F, vt)
        }
      case _ =>
    }
    val inPorts: ISZ[Param] = for (p <- portParams if p.kind == Kind.InEvent || p.kind == Kind.InEventData || p.kind == Kind.InData) yield p
    val outPorts: ISZ[Param] = for (p <- portParams if p.kind == Kind.OutEvent || p.kind == Kind.OutEventData || p.kind == Kind.OutData) yield p
    // C names: unique (`x_present` beside an event port `x` would clash)
    var seen = ISZ[String]()
    for (p <- portParams ++ preParams ++ postParams; n <- p.names) {
      if (ops.ISZOps(seen).contains(n)) {
        r.error(t.component.identifier.pos, GumboCGen.toolName, s"${t.identifier}: two of its ports or state variables would both be the C parameter $n")
      }
      seen = seen :+ n
    }
    @pure def portParam(name: String): Param = {
      return ops.ISZOps(portParams).filter((p: Param) => p.arsitName == s"api_$name")(0)
    }
    @pure def integrationParam(name: String): Param = {
      val p = portParam(name)
      return Param(Kind.Integration, name, p.cName, F, p.valueType)
    }

    val env = Env(inPort = "api_", outPort = "api_", present = "_present", preState = "In_", postState = "post_", value = "",
      aggByPtr = T, payloadPresent = F)

    var leaves = ISZ[Pred]()

    /** a clause of the thread: its parameters (those its normalized body reads, sorted), its body's
      * C function, its descriptor */
    // clauses that did not normalize or emit
    var dropped = ISZ[String]()
    def leaf(name: String, kind: String, id: String, doc: String, n: NExp, integration: Option[String]): Option[Pred] = {
      val refs = Refs(ISZ(), ISZ(), ISZ(), F)
      refs.add(n)
      if (integration.nonEmpty && refs.presence) {
        r.error(n.posOpt, GumboCGen.toolName, s"$name: an integration constraint may not read its port's presence (it applies to a value that arrives)")
        dropped = dropped :+ s"$kind $id"
        return None()
      }
      var ps = ISZ[Param]()
      integration match {
        case Some(port) => ps = ps :+ integrationParam(port)
        case _ =>
          for (p <- refs.ports) {
            ps = union(ps, ISZ(portParam(p)))
          }
      }
      for (s <- refs.pre) {
        ps = union(ps, for (p <- preParams if p.arsitName == s"In_$s") yield p)
      }
      for (s <- refs.post) {
        ps = union(ps, for (p <- postParams if p.arsitName == s) yield p)
      }
      val sorted = sortParams(ps)
      val fname = s"${prefix}_$name"
      em.function(s"${fname}_e", for (p <- sorted; d <- p.decls) yield d, n, if (integration.nonEmpty) env(payloadPresent = T) else env, T, None()) match {
        case Some(f) =>
          val p = Pred(fname, doc, sorted, Some(Leaf(owner, kind, id, f)), None(), ISZ())
          leaves = leaves :+ p
          return Some(p)
        case _ =>
          dropped = dropped :+ s"$kind $id"
          return None()
      }
    }

    def norm(e: AST.Exp, clause: Clause.Type): Option[NExp] = {
      gOpt match {
        case Some(g) =>
          val n = em.nz.normalize(e, GumboCNorm.threadCtx(t, g, aadlTypes, store, clause))
          if (n.isEmpty) {
            dropped = dropped :+ s"the clause at ${e.posOpt.map((p: org.sireum.message.Position) => s"line ${p.beginLine}").getOrElse("?")}"
          }
          return n
        case _ => return None()
      }
    }

    @strictpure def agg(name: String, doc: String, params: ISZ[Param], guard: Option[String], segments: ISZ[Segment]): Pred =
      Pred(s"${prefix}_$name", doc, sortParams(params), None(), guard, segments)

    /** the D-Inv guards of sorted params whose (immediate) type has an invariant: arsit's choice */
    var missingInv = ISZ[String]()
    def dInvCalls(params: ISZ[Param]): ISZ[Call] = {
      var calls = ISZ[Call]()
      for (p <- sortParams(params); vt <- p.valueType.toIS if isInv(vt)) {
        if (!ops.ISZOps(invOk).contains(vt.name) && !ops.ISZOps(missingInv).contains(vt.name)) {
          missingInv = missingInv :+ vt.name
          r.error(t.component.identifier.pos, GumboCGen.toolName, s"${t.identifier}: ${p.arsitName}'s type ${vt.name} has no datatype invariant in C")
        }
        calls = calls :+ (if (p.presence) Call(s"${dInvGuardName(vt)}_u", argsOf(ISZ(p))) else Call(s"${dInvName(vt)}_u", argsOf(ISZ(p))))
      }
      return calls
    }

    // integration constraints, by port (in the thread's port order), with their guards
    var iAssmGuards = ISZ[Call]()
    var iGuarCalls = ISZ[Call]()
    var guardPreds = ISZ[Pred]()
    var iGuarParams = ISZ[Param]()
    gOpt match {
      case Some(g) =>
        for (port <- t.getPorts(); spec <- g.gclSymbolTable.integrationMap.get(port).toIS) {
          val isIn = port.direction == ir.Direction.In
          val kindName: String = if (isIn) "I_Assm" else "I_Guar"
          val pp = portParam(port.identifier)
          norm(spec.exp, Clause.Integration) match {
            case Some(n) =>
              leaf(s"${kindName}_${port.identifier}", if (isIn) "integration assume" else "integration guarantee", spec.id,
                s"$kindName: integration constraint ${spec.id} on ${port.identifier}", n, Some(port.identifier)) match {
                case Some(l) =>
                  // arsit's I_Guar_Guard takes an optional value, a data port's too (its aggregates call
                  // a data port's constraint directly); an I_Assm_Guard takes a data port's value
                  // (arsit names a guard's parameter after the port itself, not api_<port>)
                  val gp: Param = if (isIn) pp(arsitName = port.identifier) else pp(arsitName = port.identifier, presence = T)
                  val guard = agg(s"${kindName}_Guard_${port.identifier}", s"$kindName-Guard: ${port.identifier}'s integration constraint, when a value is present",
                    ISZ(gp), if (gp.presence) Some(s"${gp.cName}_present") else None(), ISZ(Segment("", ISZ(Call(s"${l.name}_u", ISZ(st"${pp.cName}"))))))
                  guardPreds = guardPreds :+ guard
                  if (isIn) {
                    iAssmGuards = iAssmGuards :+ guard.call
                  } else {
                    // arsit: an outgoing data port's constraint unguarded, an event port's guarded
                    iGuarCalls = iGuarCalls :+ (if (pp.presence) guard.call else Call(s"${l.name}_u", ISZ(st"${pp.cName}")))
                    iGuarParams = union(iGuarParams, ISZ(pp))
                  }
                case _ =>
              }
            case _ =>
          }
        }
      case _ =>
    }

    var aggs = ISZ[Pred]()

    // initialize
    var iepGuarParams: ISZ[Param] = outPorts ++ postParams
    var iepGuar: Option[Pred] = None()
    gOpt match {
      case Some(g) =>
        g.annex.initializes match {
          case Some(i) if i.guarantees.nonEmpty =>
            var calls = ISZ[Call]()
            for (s <- i.guarantees; n <- norm(s.exp, Clause.Initialize).toIS;
                 l <- leaf(s"initialize_${s.id}", "initialize guarantee", s.id, s"initialize guarantee ${s.id}", n, None()).toIS) {
              calls = calls :+ l.call
              iepGuarParams = union(iepGuarParams, l.params)
            }
            iepGuar = Some(agg("initialize_IEP_Guar", "IEP-Guar: the initialize entrypoint's guarantees", iepGuarParams, None(), ISZ(Segment("", calls))))
          case _ =>
        }
      case _ =>
    }
    val iepPostParams = union(iepGuarParams, iGuarParams)
    var iepPost: Option[Pred] = None()

    var iepSegs = ISZ[Segment]()
    val iepDinv = dInvCalls(iepPostParams)
    if (iepDinv.nonEmpty) {
      iepSegs = iepSegs :+ Segment(s"D-Inv-Guard: datatype invariants of ${t.identifier}'s state variables and outgoing ports", iepDinv)
    }
    if (iGuarCalls.nonEmpty) {
      iepSegs = iepSegs :+ Segment(s"I-Guar-Guard: integration constraints of ${t.identifier}'s outgoing ports", iGuarCalls)
    }
    for (x <- iepGuar.toIS) {
      aggs = aggs :+ x
      iepSegs = iepSegs :+ Segment(s"IEP-Guar: the initialize entrypoint's guarantees of ${t.identifier}", ISZ(x.call))
    }
    if (iepSegs.nonEmpty) {
      val iepP = agg("initialize_IEP_Post", "IEP-Post: the initialize entrypoint's post-condition", iepPostParams, None(), iepSegs)
      aggs = aggs :+ iepP
      iepPost = Some(iepP)
    }

    // compute
    var tAssm: Option[Pred] = None()
    var tGuar: Option[Pred] = None()
    var tCase: Option[Pred] = None()
    // the assumes of the compute cases, alone (case coverage of the ROS 2 property tests; generateFor only, so
    // milestone 1's generated files are unchanged): (case id, leaf); no aggregate calls them
    var caseAssumes = ISZ[(String, Pred)]()
    var handlers = ISZ[Pred]()
    gOpt match {
      case Some(g) =>
        g.annex.compute match {
          case Some(c) =>
            var calls = ISZ[Call]()
            var ps = ISZ[Param]()
            for (s <- c.assumes; n <- norm(s.exp, Clause.Assume).toIS;
                 l <- leaf(s"compute_spec_${s.id}_assume", "compute assume", s.id, s"compute assume ${s.id}", n, None()).toIS) {
              calls = calls :+ l.call
              ps = union(ps, l.params)
            }
            if (c.assumes.nonEmpty) {
              tAssm = Some(agg("compute_CEP_T_Assm", "CEP-T-Assm: the compute entrypoint's top-level assumes", ps, None(), ISZ(Segment("", calls))))
            }
            calls = ISZ()
            ps = ISZ()
            for (s <- c.guarantees; n <- norm(s.exp, Clause.Guarantee).toIS;
                 l <- leaf(s"compute_spec_${s.id}_guarantee", "compute guarantee", s.id, s"compute guarantee ${s.id}", n, None()).toIS) {
              calls = calls :+ l.call
              ps = union(ps, l.params)
            }
            if (c.guarantees.nonEmpty) {
              tGuar = Some(agg("compute_CEP_T_Guar", "CEP-T-Guar: the compute entrypoint's top-level guarantees", ps, None(), ISZ(Segment("", calls))))
            }
            calls = ISZ()
            ps = ISZ()
            for (k <- c.cases) {
              val gn = norm(k.guarantees, Clause.Guarantee)
              val body: Option[NExp] = k.assumes match {
                case Some(a) =>
                  val an = norm(a, Clause.Assume)
                  if (an.nonEmpty && gn.nonEmpty) Some(NOp(Op.CondImply, ISZ(an.get, gn.get), CTy.Bool(), None(), None()))
                  else None()
                case _ => gn
              }
              for (n <- body.toIS; l <- leaf(s"compute_case_${k.id}", "compute case", k.id, s"compute case ${k.id}", n, None()).toIS) {
                calls = calls :+ l.call
                ps = union(ps, l.params)
              }
              (k.assumes, only.nonEmpty) match {
                case (Some(a), T) =>
                  for (an <- norm(a, Clause.Assume).toIS;
                       l <- leaf(s"compute_case_${k.id}_assume", "compute case assume", k.id,
                         s"the assume of compute case ${k.id} (case coverage)", an, None()).toIS) {
                    caseAssumes = caseAssumes :+ ((k.id, l))
                  }
                case _ =>
              }
            }
            if (c.cases.nonEmpty) {
              tCase = Some(agg("compute_CEP_T_Case", "CEP-T-Case: the compute entrypoint's cases", ps, None(), ISZ(Segment("", calls))))
            }
            for (h <- c.handlers) {
              val hp: String = h.port match {
                case id: AST.Exp.Ident => id.id.value
                case x => x.prettyST.render
              }
              if (h.assumes.nonEmpty || h.cases.nonEmpty) {
                val names = (for (s <- h.assumes) yield s"assume ${s.id}") ++ (for (k <- h.cases) yield s"case ${k.id}")
                r.warn(h.port.posOpt, GumboCGen.toolName,
                  s"${t.identifier}: the handler of $hp's ${st"${(names, ", ")}".render} are not checked (as in arsit's GumboX, only a handler's guarantees are)")
              }
              val pp = portParam(hp)
              calls = ISZ()
              ps = ISZ(pp)
              for (s <- h.guarantees; n <- norm(s.exp, Clause.Guarantee).toIS;
                   l <- leaf(s"compute_handle_${hp}_${s.id}_guarantee", "handler guarantee", s.id, s"guarantee ${s.id} of the handler of $hp", n, None()).toIS) {
                calls = calls :+ l.call
                ps = union(ps, l.params)
              }
              handlers = handlers :+ agg(s"compute_CEP_Handler_${hp}_Guar", s"CEP-T-Handle_${hp}_Guar: the guarantees of $hp's handler (which hold when no event arrived)",
                ps, Some(s"${pp.cName}_present"), ISZ(Segment("", calls)))
            }
          case _ =>
        }
      case _ =>
    }

    // CEP-Pre
    var cepPreParams: ISZ[Param] = inPorts ++ preParams
    var cepPre: Option[Pred] = None()

    val preDinv = dInvCalls(cepPreParams)
    var preSegs = ISZ[Segment]()
    if (preDinv.nonEmpty) {
      preSegs = preSegs :+ Segment(s"D-Inv-Guard: datatype invariants of ${t.identifier}'s state variables and incoming ports", preDinv)
    }
    if (iAssmGuards.nonEmpty) {
      preSegs = preSegs :+ Segment(s"I-Assm-Guard: integration constraints of ${t.identifier}'s incoming ports", iAssmGuards)
    }
    for (x <- tAssm.toIS) {
      aggs = aggs :+ x
      cepPreParams = union(cepPreParams, x.params)
      preSegs = preSegs :+ Segment(s"CEP-Assm: the assumes of ${t.identifier}'s compute entrypoint", ISZ(x.call))
    }
    if (preSegs.nonEmpty) {
      val preP = agg("compute_CEP_Pre", "CEP-Pre: the compute entrypoint's pre-condition", cepPreParams, None(), preSegs)
      aggs = aggs :+ preP
      cepPre = Some(preP)
    }

    // CEP-Post
    var cepPostParams: ISZ[Param] = inPorts ++ preParams ++ outPorts ++ postParams
    var cepPost: Option[Pred] = None()

    val postDinv = dInvCalls(cepPostParams)
    var postSegs = ISZ[Segment]()
    if (postDinv.nonEmpty) {
      postSegs = postSegs :+ Segment(s"D-Inv-Guard: datatype invariants of ${t.identifier}'s state variables and outgoing ports", postDinv)
    }
    if (iGuarCalls.nonEmpty) {
      postSegs = postSegs :+ Segment(s"I-Guar-Guard: integration constraints of ${t.identifier}'s outgoing ports", iGuarCalls)
    }
    for (x <- tGuar.toIS) {
      aggs = aggs :+ x
      cepPostParams = union(cepPostParams, x.params)
      postSegs = postSegs :+ Segment(s"CEP-Guar: the guarantees of ${t.identifier}'s compute entrypoint", ISZ(x.call))
    }
    for (x <- tCase.toIS) {
      aggs = aggs :+ x
      cepPostParams = union(cepPostParams, x.params)
      postSegs = postSegs :+ Segment(s"CEP-T-Case: the cases of ${t.identifier}'s compute entrypoint", ISZ(x.call))
    }
    if (handlers.nonEmpty) {
      aggs = aggs ++ handlers
      for (x <- handlers) {
        cepPostParams = union(cepPostParams, x.params)
      }
      postSegs = postSegs :+ Segment(s"CEP-T-Handlers: the handlers of ${t.identifier}'s compute entrypoint", for (x <- handlers) yield x.call)
    }
    if (postSegs.nonEmpty) {
      val postP = agg("compute_CEP_Post", "CEP-Post: the compute entrypoint's post-condition", cepPostParams, None(), postSegs)
      aggs = aggs :+ postP
      cepPost = Some(postP)
    }

    // the GUMBO functions the clauses call: a clause calling one that failed fails the thread
    val fs0 = em.functions(symbolTable, store)
    for (l <- leaves if em.callsFailed(l.leaf.get.body.callees, fs0)) {
      val names: ISZ[String] = for (q <- l.leaf.get.body.callees if ops.ISZOps(fs0.failed).contains(q)) yield st"${(q, "::")}".render
      r.error(t.component.identifier.pos, GumboCGen.toolName,
        s"${t.identifier}: ${l.leaf.get.kind} ${l.leaf.get.id} calls ${st"${(names, ", ")}".render}, which could not be generated")
    }
    if (dropped.nonEmpty && errorCount(r, em) == 0) {
      r.error(t.component.identifier.pos, GumboCGen.toolName, s"${t.identifier}: ${st"${(dropped, ", ")}".render} could not be generated")
    }
    // C names defined twice
    checkNames(
      (for (p <- leaves ++ guardPreds ++ aggs; n <- predNames(p)) yield n) ++
        ISZ[String](s"${prefix}_PreState_Container_PS", s"${prefix}_PostState_Container_PS",
          s"${prefix}_initialize_IEP_Post_Container", s"${prefix}_compute_CEP_Pre_Container", s"${prefix}_compute_CEP_Post_Container") ++
        (for (ca <- caseAssumes) yield s"${prefix}_compute_case_${ca._1}_assume_Container") ++
        GumboCDesc.threadNames(prefix),
      t.identifier, t.component.identifier.pos, r)
    reporter.reports(allMessages(r, em))
    if (errorCount(r, em) > 0) {
      reporter.error(t.component.identifier.pos, GumboCGen.toolName, s"${t.identifier} gets no C GUMBOX: see the errors above")
      return None()
    }
    if (leaves.isEmpty && aggs.isEmpty) {
      return None()
    }
    val fs = fs0.reachable(for (p <- leaves; c <- p.leaf.get.body.callees) yield c)
    exprTypes = exprTypes ++ (for (x <- em.exprTypes if !ops.ISZOps(exprTypes).contains(x)) yield x)
    usesString = usesString || em.usesString

    // containers and their wrappers
    val preName = s"${prefix}_PreState_Container_PS"
    val postName = s"${prefix}_PostState_Container_PS"
    @pure def isPre(p: Param): B = {
      return p.kind == Kind.StateVarPre || p.kind == Kind.InEvent || p.kind == Kind.InEventData || p.kind == Kind.InData
    }
    var wrappers = ISZ[ST]()
    var wrapperProtos = ISZ[ST]()
    for (p <- iepPost.toIS) {
      val sig = st"hamr_gx_result ${prefix}_initialize_IEP_Post_Container(const $postName *post)"
      wrapperProtos = wrapperProtos :+ st"/* IEP-Post via the post-state container */\n$sig;"
      wrappers = wrappers :+
        st"""$sig {
            |  (void) post;
            |  return ${p.name}(${(for (q <- p.params; a <- q.fromContainer("post")) yield a, ", ")});
            |}"""
    }
    for (p <- cepPre.toIS) {
      val sig = st"hamr_gx_result ${prefix}_compute_CEP_Pre_Container(const $preName *pre)"
      wrapperProtos = wrapperProtos :+ st"/* CEP-Pre via the pre-state container */\n$sig;"
      wrappers = wrappers :+
        st"""$sig {
            |  (void) pre;
            |  return ${p.name}(${(for (q <- p.params; a <- q.fromContainer("pre")) yield a, ", ")});
            |}"""
    }
    // a case's assume through the pre-state container (only an assume reading the pre-state alone)
    var caseCoverage = ISZ[String]()
    for (ca <- caseAssumes if ops.ISZOps(ca._2.params).forall((q: Param) => isPre(q))) {
      val sig = st"hamr_gx_result ${prefix}_compute_case_${ca._1}_assume_Container(const $preName *pre)"
      wrapperProtos = wrapperProtos :+ st"/* the assume of compute case ${ca._1} via the pre-state container (case coverage) */\n$sig;"
      wrappers = wrappers :+
        st"""$sig {
            |  (void) pre;
            |  return ${ca._2.name}(${(for (q <- ca._2.params; a <- q.fromContainer("pre")) yield a, ", ")});
            |}"""
      caseCoverage = caseCoverage :+ ca._1
    }
    for (p <- cepPost.toIS) {
      val sig = st"hamr_gx_result ${prefix}_compute_CEP_Post_Container(const $preName *pre, const $postName *post)"
      wrapperProtos = wrapperProtos :+ st"/* CEP-Post via the pre- and post-state containers */\n$sig;"
      wrappers = wrappers :+
        st"""$sig {
            |  (void) pre;
            |  (void) post;
            |  return ${p.name}(${(for (q <- p.params; a <- q.fromContainer(if (isPre(q)) "pre" else "post")) yield a, ", ")});
            |}"""
    }

    val preds: ISZ[Pred] = leaves ++ guardPreds ++ aggs
    var protos = ISZ[ST]()
    var defs = ISZ[ST]()
    var pubProtos = ISZ[ST]()
    var pubDefs = ISZ[ST]()
    for (p <- preds) {
      val (up, ud, pp, pd) = emitPred(p, T)
      protos = protos :+ up
      defs = defs :+ ud
      pubProtos = pubProtos :+ pp
      pubDefs = pubDefs :+ pd
    }
    val guardName = ops.StringOps(s"${prefix}_GUMBOX_H").toUpper
    val header =
      st"""/* The C GUMBOX of thread $owner. Do not edit: generated by HAMR codegen.
          | *
          | * A record, array or String parameter is a pointer, which the caller must make point to a value
          | * when it is present (a data port's, a state variable's, an event's that arrived); an absent
          | * event's payload is never read (its pointer may be NULL, a scalar payload anything). A
          | * predicate validates the values it reads (enum ranges, Strings), not the pointers. */
          |#ifndef $guardName
          |#define $guardName
          |
          |#include "hamr_gumbox_types.h"
          |
          |#ifdef __cplusplus
          |extern "C" {
          |#endif
          |
          |${container(preName, inPorts ++ preParams, s"the values of $owner's incoming ports and the pre-state values of its state variables")}
          |
          |${container(postName, outPorts ++ postParams, s"the values of $owner's outgoing ports and the post-state values of its state variables")}
          |
          |${(for (p <- leaves; c <- clauseDecl(p).toIS) yield c, "\n")}
          |
          |${(pubProtos ++ wrapperProtos, "\n\n")}
          |
          |#ifdef __cplusplus
          |}
          |#endif
          |
          |#endif
          |"""
    val usesInv = ops.ISZOps(preds).exists((p: Pred) => ops.ISZOps(p.segments).exists((s: Segment) =>
      ops.ISZOps(s.calls).exists((c: Call) => ops.StringOps(c.fn).startsWith("hamr_gx_D_Inv_"))))
    val includes: ST =
      if (usesInv)
        st"""#include "${prefix}_gumbox.h"
            |#include "$invariantsName.h""""
      else st"""#include "${prefix}_gumbox.h""""
    // the C++ facade: the public predicates by their arsit names, references for aggregates, optionals
    // for event-data payloads, the containers
    val ns = GumboCTypes.mangle(t.path)
    val cppClauses: ISZ[ST] = for (p <- leaves) yield
      st"inline constexpr const hamr_gx_clause *${ops.StringOps(p.name).substring(prefix.size + 1, p.name.size)}_clause = &::${p.name}_clause;"
    val cppPreds: ISZ[ST] = for (p <- preds) yield cppPred(p, prefix)
    var cppWrappers = ISZ[ST]()
    if (iepPost.nonEmpty) {
      cppWrappers = cppWrappers :+
        st"""inline Result initialize_IEP_Post_Container(const PostState &post) {
            |  return Result(::${prefix}_initialize_IEP_Post_Container(&post));
            |}"""
    }
    if (cepPre.nonEmpty) {
      cppWrappers = cppWrappers :+
        st"""inline Result compute_CEP_Pre_Container(const PreState &pre) {
            |  return Result(::${prefix}_compute_CEP_Pre_Container(&pre));
            |}"""
    }
    if (cepPost.nonEmpty) {
      cppWrappers = cppWrappers :+
        st"""inline Result compute_CEP_Post_Container(const PreState &pre, const PostState &post) {
            |  return Result(::${prefix}_compute_CEP_Post_Container(&pre, &post));
            |}"""
    }
    for (id <- caseCoverage) {
      cppWrappers = cppWrappers :+
        st"""inline Result compute_case_${id}_assume_Container(const PreState &pre) {
            |  return Result(::${prefix}_compute_case_${id}_assume_Container(&pre));
            |}"""
    }
    val cppHeader =
      st"""/* The C++ facade of the C GUMBOX of thread $owner. Do not edit: generated by HAMR codegen.
          | * Records, arrays and Strings are references, event-data payloads optionals (absent: none). */
          |#ifndef ${guardName}PP
          |#define ${guardName}PP
          |
          |#include <optional>
          |#include "hamr_gumbox.hpp"
          |#include "${prefix}_gumbox.h"
          |
          |namespace hamr::gumbox::$ns {
          |
          |using PreState = ::$preName;
          |using PostState = ::$postName;
          |
          |${(cppClauses, "\n")}
          |
          |${(cppPreds ++ cppWrappers, "\n\n")}
          |
          |} // namespace hamr::gumbox::$ns
          |
          |#endif
          |"""
    return Some(ThreadFiles(
      path = t.path,
      classifier = t.component.classifier.get.name,
      prefix = prefix,
      header = header,
      source = file(prefix, includes, leaves, fs, em, protos, defs, pubDefs, wrappers),
      cppHeader = cppHeader,
      codecHeader = GumboCDesc.threadHeader(owner, prefix),
      predicates = preds.size + wrappers.size,
      clauses = leaves.size,
      preds = preds,
      pre = sortParams(inPorts ++ preParams),
      post = sortParams(outPorts ++ postParams),
      hasIepPost = iepPost.nonEmpty,
      hasCepPre = cepPre.nonEmpty,
      hasCepPost = cepPost.nonEmpty,
      caseCoverage = caseCoverage))
  }
}

/** The ports and state variables a normalized expression reads (each once, in order of first read),
  * and whether it reads a port's presence. */
@record class Refs(var ports: ISZ[String], var pre: ISZ[String], var post: ISZ[String], var presence: B) {
  def add(e: NExp): Unit = {
    e match {
      case p: NPort =>
        if (!ops.ISZOps(ports).contains(p.port)) {
          ports = ports :+ p.port
        }
        if (p.read == PortRead.Present) {
          presence = T
        }
      case s: NState =>
        if (s.pre) {
          if (!ops.ISZOps(pre).contains(s.name)) {
            pre = pre :+ s.name
          }
        } else if (!ops.ISZOps(post).contains(s.name)) {
          post = post :+ s.name
        }
      case f: NField => add(f.base)
      case i: NIndexConv => add(i.z)
      case i: NIndex =>
        add(i.array)
        add(i.idx)
      case o: NOp =>
        for (a <- o.args) {
          add(a)
        }
      case c: NConv => add(c.arg)
      case i: NIte =>
        add(i.cond)
        add(i.thenExp)
        add(i.elseExp)
      case q: NQuant =>
        add(q.lo)
        add(q.hi)
        add(q.body)
      case c: NCall =>
        for (a <- c.args) {
          add(a)
        }
      case _ =>
    }
  }
}
