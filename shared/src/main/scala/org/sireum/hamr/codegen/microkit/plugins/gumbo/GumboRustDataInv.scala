// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{Store, StoreValue}
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.gumbo.SlangExpUtil.{Context, TargetLanguage}
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil.TAB
import org.sireum.hamr.codegen.microkit.util.RustUtil
import org.sireum.hamr.ir.GclInvariant
import org.sireum.message.{Position, Reporter}

// The data-invariant predicates of GUMBO data types, as Verus spec functions in a generated
// `data_inv` crate (GumboVerusInvariants-design.md §4.1, §4.2, §7 step 1).
//
// For a type T with clauses c1..cn: one predicate per clause, `<T>_<ci>_spec(value: T)`, and
// `D_Inv_<T>_spec(value: T)`, the conjunction of T's own clauses and of the D-Inv of every field
// (or array element) whose type has one.  A type gets D_Inv iff it, or a type it contains, has a
// clause.  `D_Inv_Guard_<T>_spec(value: Option<T>)` lifts it to event data ports.
//
// `data_inv` depends on `data` only and holds spec functions only.  Exec checkers come with GUMBOX
// (plan step 5), in a separate `data_inv_exec` crate.
//
// Plan step 8 (O10): `data_inv` also holds the spec functions of every GUMBO library, in
// `data_inv::libraries::<Lib>` (`src/libraries/<Lib>.rs`, overwritten), so invariants may call
// them and no library crate sits below `data_inv`.  The developer's realization of each GUMBO
// `spec` method, `<f>__developer_verus`, is a preserved file of its own
// (`src/libraries/<Lib>/<f>.developer_verus.rs`), next to a preserved `helpers.rs` for the
// developer's own spec helpers and `use`s; the library module `include!`s them.  The library
// crates re-export the specs for their Verus builds.  `data_inv` is generated when the model has
// data invariants or GUMBO libraries (G5, narrowed by O10).
//
// Plan step 2: for every type with a D-Inv, `lemma_<T>_witness_inv` proves that `data`'s witness
// default `<T>_WITNESS` (GumboRustWitness) satisfies it.  The lemma first hides the D-Invs of the
// witnesses the value uses (an array's element, a record's fields; not a type the value also
// writes out), then calls their lemmas and, for a candidate witness, the developer's editable
// `lemma_<T>_witness_hint` (in `src/<module>/<T>.witness_hint.rs`, never overwritten), whose
// `ensures` gives the D-Inv of a value of a hidden type that the developer writes out themselves.
object GumboRustDataInv {

  val crateName: String = "data_inv"

  val KEY_DataInv: String = "KEY_GumboRustDataInv"

  // What was generated for a type, for the later steps (witness defaults, contracts, GUMBOX)
  // to build on.  Kept apart from GumboRustContributions.datatypeInvariants, which GUMBOX
  // consumes today.
  @datatype class TypeInv(// the AADL type's name
                          val aadlTypeName: String,
                          // the data_inv (and data) module holding T, i.e. its package
                          val module: String,
                          // T's Rust name in `data`, e.g. Isolette_Data_Model::Temp_i
                          val rustTypeName: String,
                          // T's own clause predicates, in clause order
                          val clausePredicates: ISZ[String],
                          // the GUMBO ids of those clauses, in the same order
                          val clauseIds: ISZ[String],
                          // a record's fields whose types have a D-Inv: (field name, the field type's
                          // key in DataInvStore.types)
                          val dInvFields: ISZ[(String, String)],
                          // an array type (its D-Inv quantifies over the elements)
                          val isArray: B,
                          // whether D_Inv_<T>_spec (and D_Inv_Guard_<T>_spec) exist
                          val hasDInv: B,
                          // data's witness default (qualified, e.g. Isolette_Data_Model::Temp_i_WITNESS),
                          // proved by lemma_<T>_witness_inv; set iff hasDInv
                          val witness: Option[String])

  @datatype class DataInvStore(val types: HashSMap[String, TypeInv]) extends StoreValue

  @strictpure def getDataInv(store: Store): Option[DataInvStore] =
    store.get(KEY_DataInv).asInstanceOf[Option[DataInvStore]]

  @strictpure def dInvName(simpleTypeName: String): String = s"D_Inv_${simpleTypeName}_spec"

  @strictpure def dInvGuardName(simpleTypeName: String): String = s"D_Inv_Guard_${simpleTypeName}_spec"

  @strictpure def clausePredicateName(simpleTypeName: String, clauseId: String): String =
    s"${simpleTypeName}_${clauseId}_spec"

  @strictpure def witnessLemmaName(simpleTypeName: String): String = s"lemma_${simpleTypeName}_witness_inv"

  @strictpure def witnessHintName(simpleTypeName: String): String = s"lemma_${simpleTypeName}_witness_hint"

  // The Makefile of a spec/proof library crate (data_inv, and data when it has witness
  // defaults): `make verus` verifies `what`; `make check` builds with plain cargo (spec and proof
  // functions are erased there)
  @pure def verusCrateMakefile(crate: String, what: String): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |# `make verus` verifies $what; `make check` builds the crate with
          |# plain cargo (spec and proof functions are erased there).
          |
          |ENV_VARS = RUSTC_BOOTSTRAP=1
          |
          |CARGO_FLAGS = -Z build-std=core,alloc,compiler_builtins \
          |              -Z build-std-features=compiler-builtins-mem \
          |              --target aarch64-unknown-none
          |
          |${RustUtil.cargoVerusOptsMakeVar}
          |
          |${RustUtil.smtOptsMakeVar}
          |
          |${RustUtil.verusFreshMakeVar(crate)}
          |
          |.PHONY: verus
          |verus:
          |${TAB}$$(VERUS_FRESH)
          |${TAB}$$(ENV_VARS) cargo-verus verify $$(CARGO_VERUS_OPTS) $$(CARGO_FLAGS) -- $$(SMT_OPTS)
          |
          |.PHONY: check
          |check:
          |${TAB}$$(ENV_VARS) cargo check $$(CARGO_FLAGS)
          |
          |.PHONY: clean
          |clean:
          |${TAB}cargo clean
          |""")
  }

  @pure def gclInfo(t: AadlType, symbolTable: SymbolTable): Option[GclAnnexClauseInfo] = {
    symbolTable.annexClauseInfos.get(ISZ(t.name)) match {
      case Some(ais) =>
        for (ai <- ais) {
          ai match {
            case g: GclAnnexClauseInfo => return Some(g)
            case _ =>
          }
        }
        return None()
      case _ => return None()
    }
  }

  // A name for the predicate's parameter that no identifier in the clause uses, so the field
  // substitutions (`f` -> `<param>.f`) can't capture a quantifier's binder.  Conservative: any
  // occurrence of the candidate in the clause's text rules it out.
  @pure def freshReceiver(clauseText: String): String = {
    var r: String = "value"
    while (ops.StringOps(clauseText).stringIndexOf(r) >= 0) {
      r = s"${r}_"
    }
    return r
  }

  // A GUMBO library's part of data_inv (plan step 8): its spec functions, rendered for data_inv
  // (SlangExpUtil.dataInvLibraryPaths), and for each GUMBO `spec` method its name and the default
  // `<f>__developer_verus`, the content of its preserved file when that doesn't exist yet
  @datatype class LibrarySpecs(val name: String,
                               val posOpt: Option[Position],
                               val specFns: ISZ[ST],
                               val developerFns: ISZ[(String, ST)])

  // the module of library `lib` in data_inv, and the files the developer owns there
  val librariesModule: String = "libraries"

  @strictpure def libraryModulePath(lib: String): String = s"$crateName::$librariesModule::$lib"

  @strictpure def developerVerusFile(method: String): String = s"$method.developer_verus.rs"

  val libraryHelpersFile: String = "helpers.rs"

  // Generates the data_inv crate for the touched types (in dependency order) and the GUMBO
  // libraries, if a type has a D-Inv or the model has a library.  Returns the updated store, the
  // crate's resources, and whether it was generated.
  @pure def generate(touchedTypes: ISZ[String],
                     libraries: ISZ[LibrarySpecs],
                     types: AadlTypes,
                     symbolTable: SymbolTable,
                     tp: CRustTypeProvider,
                     options: HamrCli.CodegenOption,
                     store: Store,
                     reporter: Reporter): (Store, ISZ[Resource], B) = {

    var infos: HashSMap[String, TypeInv] = HashSMap.empty
    // the predicates of each data_inv module, in generation order (dependencies first)
    var moduleItems: HashSMap[String, ISZ[ST]] = HashSMap.empty
    // the editable witness-hint files each module includes, and their resources
    var moduleHints: HashSMap[String, ISZ[String]] = HashSMap.empty
    var hintResources: ISZ[Resource] = ISZ()

    val witnesses: HashSMap[String, GumboRustWitness.Witness] = GumboRustWitness.getWitnesses(store) match {
      case Some(ws) => ws.witnesses
      case _ => HashSMap.empty
    }

    // the generated function names of each module, and what each one is for: the names follow
    // the design (`<T>_<clause>_spec`, `D_Inv_<T>_spec`, `D_Inv_Guard_<T>_spec`), and valid type
    // and clause names can collide (e.g. a type `Guard_T` next to `T`; Codex step 1 review)
    var claimed: HashSMap[String, String] = HashSMap.empty

    @pure def claim(module: String, fnName: String, what: String, posOpt: Option[Position]): Unit = {
      val key = s"$module::$fnName"
      claimed.get(key) match {
        case Some(other) =>
          reporter.error(posOpt, MicrokitCodegen.toolName,
            s"The data-invariant predicate name $fnName is generated both for $other and for $what; rename the type or the clause")
        case _ => claimed = claimed + key ~> what
      }
    }

    @pure def addItems(module: String, items: ISZ[ST]): Unit = {
      val existing: ISZ[ST] = moduleItems.get(module) match {
        case Some(e) => e
        case _ => ISZ()
      }
      moduleItems = moduleItems + module ~> (existing ++ items)
    }

    @strictpure def qualified(info: TypeInv, fnName: String): String = s"crate::${info.module}::$fnName"

    @pure def simpleName(info: TypeInv): String = {
      val segs = ops.StringOps(info.rustTypeName).split((c: C) => c == ':')
      return segs(segs.lastIndex)
    }

    // the predicates of t, after those of the types it contains
    @pure def process(aadlType: AadlType): TypeInv = {
      val t = tp.getRepresentativeType(aadlType)
      infos.get(t.name) match {
        case Some(i) => return i
        case _ =>
      }
      val np = tp.getTypeNameProvider(t)
      val module: String = if (np.qualifiedRustNameS.size >= 2) np.qualifiedRustNameS(0) else ""
      var info = TypeInv(
        aadlTypeName = t.name, module = module, rustTypeName = np.qualifiedRustName,
        clausePredicates = ISZ(), clauseIds = ISZ(), dInvFields = ISZ(), isArray = t.isInstanceOf[ArrayType],
        hasDInv = F, witness = None())

      t match {
        case r: RecordType =>
          // contributions of the fields whose types have a D-Inv
          var fieldConjuncts: ISZ[ST] = ISZ()
          var dInvFields: ISZ[(String, String)] = ISZ()
          for (f <- r.fields.entries) {
            val fi = process(f._2)
            if (fi.hasDInv) {
              fieldConjuncts = fieldConjuncts :+ st"${qualified(fi, dInvName(simpleName(fi)))}(value.${f._1})"
              dInvFields = dInvFields :+ ((f._1, fi.aadlTypeName))
            }
          }
          val clauses = clausePredicates(t, info, r.fields.keys)
          info = info(clausePredicates = for (c <- clauses) yield c._1, clauseIds = for (c <- clauses) yield c._3,
            dInvFields = dInvFields, hasDInv = clauses.nonEmpty || fieldConjuncts.nonEmpty)
          if (info.hasDInv) {
            val ownConjuncts: ISZ[ST] = for (c <- clauses) yield st"${qualified(info, c._1)}(value)"
            claimAggregates(t, info)
            addItems(module, (for (c <- clauses) yield c._2) :+ dInvItems(info, ownConjuncts ++ fieldConjuncts))
            info = witnessLemma(t, info)
          }

        case a: ArrayType =>
          val bi = process(a.baseType)
          var conjuncts: ISZ[ST] = ISZ()
          if (bi.hasDInv) {
            if (a.dimensions.size != 1) {
              reporter.error(t.container.get.identifier.pos, MicrokitCodegen.toolName,
                s"Data invariants of the elements of multi-dimensional array ${t.name} are not supported yet")
            } else {
              // trigger on the element, so callers get its individual clauses (Codex step 1 review)
              conjuncts = conjuncts :+
                st"forall|i: int| 0 <= i < ${a.dimensions(0)} ==> ${qualified(bi, dInvName(simpleName(bi)))}(#[trigger] value[i])"
            }
          }
          val clauses = clausePredicates(t, info, ISZ())
          info = info(clausePredicates = for (c <- clauses) yield c._1, clauseIds = for (c <- clauses) yield c._3,
            hasDInv = clauses.nonEmpty || conjuncts.nonEmpty)
          if (info.hasDInv) {
            val ownConjuncts: ISZ[ST] = for (c <- clauses) yield st"${qualified(info, c._1)}(value)"
            claimAggregates(t, info)
            addItems(module, (for (c <- clauses) yield c._2) :+ dInvItems(info, ownConjuncts ++ conjuncts))
            info = witnessLemma(t, info)
          }

        case _ =>
          // enums and base types have no D-Inv
      }
      infos = infos + t.name ~> info
      return info
    }

    // lemma_<T>_witness_inv, and for a candidate witness the editable hint it calls
    @pure def witnessLemma(t: AadlType, info: TypeInv): TypeInv = {
      witnesses.get(t.name) match {
        case Some(w) =>
          val simple = simpleName(info)
          val pos: Option[Position] = t.container match {
            case Some(c) => c.identifier.pos
            case _ => None()
          }
          claim(info.module, witnessLemmaName(simple), s"the witness lemma of ${t.name}", pos)
          // The lemma needs the lemmas of the witnesses its value uses, not their D-Invs: T's own
          // clauses hold of the witnesses' values, and the nested D-Invs come whole from the lemmas'
          // ensures.  So each nested D-Inv is hidden, once, before the calls: unfolded, its
          // quantifiers can send Z3 into a matching loop (an array's element, plan step 9d, as
          // data_inv_exec's array checkers do) or exhaust it (a record's field: Grid -> Rows ->
          // Reading's dozen quantified clauses crashed Z3, 2026-12-29).  Not when the value also
          // writes out a value of that type (Witness.inlinedWitnesses), whose D-Inv no lemma gives.
          // A candidate's value is the developer's to change: one they write out themselves needs
          // its D-Inv from the hint's ensures, which the lemma's comment and the hint file say
          var hides: ISZ[ST] = ISZ()
          var hidden: ISZ[String] = ISZ()
          var calls: ISZ[ST] = ISZ()
          for (n <- w.nestedWitnesses) {
            infos.get(n) match {
              case Some(ni) =>
                if (ni.hasDInv && !ops.ISZOps(w.inlinedWitnesses).contains(n) && !ops.ISZOps(hidden).contains(n)) {
                  hidden = hidden :+ n
                  hides = hides :+ st"hide(${qualified(ni, dInvName(simpleName(ni)))});"
                }
                calls = calls :+ st"${qualified(ni, witnessLemmaName(simpleName(ni)))}();"
              case _ => halt(s"Infeasible: no data_inv entry for $n, whose witness ${t.name}'s uses")
            }
          }
          calls = hides ++ calls
          if (!w.solved) {
            claim(info.module, witnessHintName(simple), s"the witness hint of ${t.name}", pos)
            calls = calls :+ st"${witnessHintName(simple)}();"
            val hintFile = s"$simple.witness_hint.rs"
            val existing: ISZ[String] = moduleHints.get(info.module) match {
              case Some(hs) => hs
              case _ => ISZ()
            }
            moduleHints = moduleHints + info.module ~> (existing :+ hintFile)
            hintResources = hintResources :+ ResourceUtil.createResourceH(
              path = s"${options.sel4OutputDir.get}/crates/$crateName/src/${info.module}/$hintFile",
              content =
                st"""${CommentTemplate.safeToEditComment_slash}
                    |
                    |// Proof help for lemma_${simple}_witness_inv, which proves that data's candidate
                    |// witness ${w.qualifiedConstName} (in its editable ${simple}.witness.rs) satisfies
                    |// ${dInvName(simple)}.  That lemma calls this one after the lemmas of the witness
                    |// constants the candidate uses: add `ensures` clauses and their proof here if Verus
                    |// needs help.  The lemma hides the D-Invs of those constants' types (its comment
                    |// lists them), which their lemmas give for the constants only: if you write out a
                    |// value of such a type in ${simple}.witness.rs instead, ensure its D-Inv here (it is
                    |// visible here, so an empty body often proves it).  Written once, never overwritten.
                    |
                    |verus! {
                    |
                    |  pub proof fn ${witnessHintName(simple)}()
                    |  {
                    |  }
                    |
                    |}
                    |""",
              overwrite = F, isDatatype = T)
          }
          val body: ST = if (calls.isEmpty) st"" else st"${(calls, "\n")}"
          val header: ST =
            if (w.solved || hidden.isEmpty) st"// the witness default of ${info.aadlTypeName} satisfies its D-Inv"
            else
              st"""// the witness default of ${info.aadlTypeName} satisfies its D-Inv.  It hides the D-Invs of
                  |// ${(hidden, ", ")}, which their lemmas give for their witness constants only: a value of
                  |// those types that the editable ${simple}.witness.rs writes out itself needs its D-Inv from
                  |// ${witnessHintName(simple)}'s ensures"""
          addItems(info.module, ISZ(
            st"""$header
                |pub proof fn ${witnessLemmaName(simple)}()
                |  ensures ${dInvName(simple)}(data::${w.qualifiedConstName}),
                |{
                |  $body
                |}"""))
          return info(witness = Some(w.qualifiedConstName))
        case _ =>
          // only when its derivation failed, which was reported
          if (!reporter.hasError) {
            reporter.error(None(), MicrokitCodegen.toolName,
              s"Internal error: ${t.name} has a data invariant but no witness default")
          }
          return info
      }
    }

    @pure def claimAggregates(t: AadlType, info: TypeInv): Unit = {
      val simple = simpleName(info)
      val pos: Option[Position] = t.container match {
        case Some(c) => c.identifier.pos
        case _ => None()
      }
      claim(info.module, dInvName(simple), s"the D-Inv of ${t.name}", pos)
      claim(info.module, dInvGuardName(simple), s"the D-Inv guard of ${t.name}", pos)
      // data_inv_exec's failure finder D_Inv_Failure_<T> (plan step 7), which would be the checker of
      // a type Failure_<T>
      claim(module = info.module, fnName = s"D_Inv_Failure_${simple}_spec",
        what = s"the D-Inv failure finder of ${t.name} in data_inv_exec", posOpt = pos)
    }

    // one spec fn per GUMBO invariant clause of t: (predicate name, item, clause id)
    @pure def clausePredicates(t: AadlType, info: TypeInv, fieldNames: ISZ[String]): ISZ[(String, ST, String)] = {
      var ret: ISZ[(String, ST, String)] = ISZ()
      val gclOpt = gclInfo(t, symbolTable)
      val compOpt = symbolTable.componentMap.get(ISZ(t.name))
      if (gclOpt.isEmpty || compOpt.isEmpty) {
        return ret
      }
      val gcl = gclOpt.get
      val comp = compOpt.get
      for (inv <- gcl.annex.invariants) {
        val name = clausePredicateName(simpleName(info), inv.id)
        claim(info.module, name, s"invariant ${inv.id} of ${t.name}", inv.exp.fullPosOpt)
        val recv = freshReceiver(inv.exp.prettyST.render)
        var substitutions: Map[String, String] = Map.empty[String, String] + "this" ~> recv
        for (f <- fieldNames) {
          substitutions = substitutions + f ~> s"$recv.$f"
        }
        val rendered = SlangExpUtil.rewriteExpH(
          rexp = inv.exp,
          owner = comp.classifier,
          optComponent = Some(comp),
          context = Context.datatype_invariant,
          substitutions = substitutions,
          inRequires = F,
          inEnsures = F,
          target = TargetLanguage.verus,
          tp = tp,
          aadlTypes = types,
          // a library call is to data_inv's own module for the library (plan step 8a)
          store = SlangExpUtil.withLibraryPaths(SlangExpUtil.dataInvLibraryPaths, store),
          reporter = reporter)
        ret = ret :+ ((name,
          st"""// invariant ${inv.id}
              |${GumboRustUtil.processDescriptor(inv.descriptor, "//   ")}
              |pub open spec fn $name($recv: data::${info.rustTypeName}) -> bool {
              |  $rendered
              |}""", inv.id))
      }
      return ret
    }

    @pure def dInvItems(info: TypeInv, conjuncts: ISZ[ST]): ST = {
      val simple = simpleName(info)
      return (
        st"""// D-Inv of ${info.aadlTypeName}: its own clauses and those of the types it contains
            |pub open spec fn ${dInvName(simple)}(value: data::${info.rustTypeName}) -> bool {
            |  ${(conjuncts, " &&\n")}
            |}
            |
            |// for an event data port: no value, or a value that satisfies D-Inv
            |pub open spec fn ${dInvGuardName(simple)}(value: Option<data::${info.rustTypeName}>) -> bool {
            |  value.is_none() || ${dInvName(simple)}(value.unwrap())
            |}""")
    }

    for (typeName <- touchedTypes) {
      types.typeMap.get(typeName) match {
        case Some(t) => process(t)
        case _ =>
      }
    }

    val localStore = store + KEY_DataInv ~> DataInvStore(infos)

    if (moduleItems.isEmpty && libraries.isEmpty) {
      return (localStore, ISZ(), F)
    }

    // the generated crate's name is reserved: a GUMBO library crate of that name would collide
    for (l <- libraries if l.name == crateName || l.name == GumboRustDataInvExec.crateName) {
      reporter.error(l.posOpt, MicrokitCodegen.toolName,
        s"A GUMBO library named ${l.name} collides with a generated crate of data invariants (${crateName} or ${GumboRustDataInvExec.crateName}); rename the library's package")
    }
    // data_inv::libraries holds the libraries' specs, next to the packages' modules
    if (libraries.nonEmpty && moduleItems.contains(librariesModule)) {
      reporter.error(libraries(0).posOpt, MicrokitCodegen.toolName,
        s"The AADL package $librariesModule has data invariants, and data_inv declares a module $librariesModule of its own for the GUMBO libraries' specs; rename the package")
    }

    val rootDir = s"${options.sel4OutputDir.get}/crates/$crateName"
    var resources: ISZ[Resource] = ISZ()

    resources = resources ++ hintResources

    for (m <- moduleItems.entries) {
      val hints: ISZ[ST] = moduleHints.get(m._1) match {
        case Some(hs) => for (h <- hs) yield st"""include!("${m._1}/$h");"""
        case _ => ISZ()
      }
      val hintIncludes: Option[ST] =
        if (hints.isEmpty) None()
        else Some(
          st"""
              |// the editable proof hints of the candidate witnesses
              |${(hints, "\n")}
              |""")
      val content =
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |use vstd::prelude::*;
            |use data::*;
            |
            |verus! {
            |
            |  ${(m._2, "\n\n")}
            |
            |}
            |$hintIncludes"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/${m._1}.rs", content, T)
    }

    for (l <- libraries) {
      val libDir = s"$rootDir/src/$librariesModule/${l.name}"
      // the developer's files: written once, never overwritten (a project generated before plan
      // step 8 has its developer functions in the library crate's lib.rs; the writer moves them
      // here first, see RelocateResource)
      resources = resources :+ ResourceUtil.createResourceH(
        path = s"$libDir/$libraryHelpersFile",
        content =
          st"""${CommentTemplate.safeToEditComment_slash}
              |
              |// Spec helpers and `use`s of your own for the developer functions of the GUMBO library
              |// ${l.name} (its `*.developer_verus.rs` files, which are part of the module
              |// ${libraryModulePath(l.name)}, as is this file).  Written once, never overwritten.
              |
              |verus! {
              |
              |}
              |""",
        overwrite = F, isDatatype = T)
      for (d <- l.developerFns) {
        resources = resources :+ ResourceUtil.createResourceH(
          path = s"$libDir/${developerVerusFile(d._1)}",
          content =
            st"""${CommentTemplate.safeToEditComment_slash}
                |
                |// The developer's Verus realization of the GUMBO spec function ${l.name}::${d._1}
                |// (part of the module ${libraryModulePath(l.name)}).  Written once, never overwritten.
                |
                |verus! {
                |
                |  ${d._2}
                |
                |}
                |""",
          overwrite = F, isDatatype = T)
      }
      val includes: ISZ[ST] =
        st"""include!("${l.name}/$libraryHelpersFile");""" +:
          (for (d <- l.developerFns) yield st"""include!("${l.name}/${developerVerusFile(d._1)}");""")
      val content =
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |// The spec functions of the GUMBO library ${l.name}.  The library crate ${l.name}
            |// re-exports them for its Verus build, so components call them as ::${l.name}::<f>_spec.
            |
            |use vstd::prelude::*;
            |use data::*;
            |
            |verus! {
            |
            |  ${(l.specFns, "\n\n")}
            |
            |}
            |
            |// the developer's own spec helpers, and the realizations of the GUMBO spec functions
            |${(includes, "\n")}
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/$librariesModule/${l.name}.rs", content, T)
    }
    if (libraries.nonEmpty) {
      val content =
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |// The spec functions of the GUMBO libraries, one module per library
            |
            |${(for (l <- libraries) yield st"pub mod ${l.name};", "\n")}
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/$librariesModule.rs", content, T)
    }

    { // src/lib.rs
      val libMods: ISZ[ST] = (for (m <- moduleItems.keys) yield st"pub mod $m;") ++
        (if (libraries.nonEmpty) ISZ(st"pub mod $librariesModule;") else ISZ[ST]())
      val libsComment: String =
        if (libraries.nonEmpty) st""", and the GUMBO libraries'
                                     |// spec functions (module $librariesModule)""".render
        else ""
      val content =
        st"""#![cfg_attr(not(test), no_std)]
            |
            |${RustUtil.defaultCrateLevelAttributes}
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |// The data-invariant predicates of the GUMBO data types (spec functions only), one module
            |// per AADL package, mirroring the `data` crate$libsComment
            |
            |${(libMods, "\n")}
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/lib.rs", content, T)
    }

    { // README.md: how a data-invariant failure shows up (plan step 7, O7); overwritten, so it reaches
      // existing projects, whose Makefiles codegen doesn't rewrite
      val libsReadme: Option[ST] =
        if (libraries.isEmpty) None()
        else Some(
          st"""
              |The spec functions of the GUMBO libraries are here too, in `libraries::<Lib>`, so that
              |invariants can call them; the library crates re-export them for Verus. Your realizations
              |of the GUMBO `spec` functions are the preserved files
              |`src/libraries/<Lib>/<f>.developer_verus.rs`, with `helpers.rs` for helpers of your own.""")
      val testsReadme: ST =
        st"""## When a GUMBOX test reports one
            |
            |A test whose post-condition fails names the first value that breaks its data invariant, the
            |clause, the field inside the value and the array indices (`data_inv_exec`'s
            |`D_Inv_Failure_<T>`), e.g. `Postcondition failed: state variable currentSetPoint breaks the data
            |invariant TempControl_SysVerif::SetPoint::SetPoint_Data_Invariant`. A generated input or state
            |that breaks its data invariant is rejected with such a reason (without the indices), which
            |proptest counts when it gives up after too many rejections."""
      // design section 4.6, only where some type has a data invariant (a model whose data_inv holds only GUMBO
      // library functions has nothing to check)
      val testsAndReceive: ST =
        if (ops.ISZOps(infos.values).exists((i: TypeInv) => i.hasDInv))
          st"""$testsReadme
              |
              |## When a running component receives one
              |
              |The proofs assume what a Rust component receives satisfies its data invariant; a sender Verus
              |does not verify (a C component, the environment) is trusted to keep it (see the system proofs'
              |`TRUSTED_ASSUMPTIONS.md`). Build with `make DINV_CHECKS=on` to have each Rust component's
              |getters check what they return: a value that breaks its data invariant is counted, the first 3
              |per port are logged with the clause and field (`<thread>: in port <p> received a value that
              |breaks ..`), and it is delivered all the same. Component code can read the count,
              |`get_<p>_num_dinv_failures()`. Switching `DINV_CHECKS` rebuilds the crates."""
        else testsReadme
      val content =
        st"""${CommentTemplate.doNotEditComment_xml}
            |
            |# data_inv: the data invariants of the GUMBO data types
            |
            |For each data type with GUMBO `invariants`, this crate has a spec predicate per clause
            |(`<T>_<clause>_spec`), their conjunction with the invariants of the types it contains
            |(`D_Inv_<T>_spec`), and its guard for event data ports (`D_Inv_Guard_<T>_spec`, no value or a
            |valid one). The component contracts use them, as do the system proofs; `data_inv_exec` has
            |their executable checkers, verified equal to them, for GUMBOX and the runtime monitors.
            |$libsReadme
            |
            |## When Verus reports a data-invariant failure
            |
            |- A setter's `requires`, and the `ensures` of `initialize`, compute and `notify` on state
            |  variables and out data ports, list a type's clauses one per line
            |  (`// D-Inv <type>::<clause>`), so the error names the clause that failed.
            |- Elsewhere (getters, compute's `requires`, nested fields, arrays) the clause is the
            |  combined `D_Inv_<T>_spec`. To see which conjunct failed, ask Verus to expand it, keeping the
            |  crate's other options:
            |
            |  ```
            |  make verus SMT_OPTS='--rlimit 100 --smt-option smt.random_seed=7 --expand-errors --multiple-errors 10'
            |  ```
            |
            |  Add `CARGO_VERUS_OPTS='--fwd-verus-args-to roots'` to pass the options to the component's
            |  crate only. `--expand-errors` expands one failure per function, and for an array it reaches
            |  the quantified element without naming its index.
            |
            |$testsAndReceive
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/README.md", content, T)
    }

    { // Cargo.toml
      val content =
        st"""${CommentTemplate.safeToEditComment_hash}
            |
            |[package]
            |name = "$crateName"
            |version = "0.1.0"
            |edition = "2021"
            |
            |[dependencies]
            |data = { path="../data" }
            |
            |${RustUtil.verusCargoDependencies(store)}
            |
            |${RustUtil.commonCargoTomlEntries}
            |"""
      resources = resources :+ ResourceUtil.createResourceH(path = s"$rootDir/Cargo.toml", content = content, overwrite = F, isDatatype = T)
    }

    { // rust-toolchain.toml
      resources = resources :+ ResourceUtil.createResourceH(path = s"$rootDir/rust-toolchain.toml",
        content = RustUtil.defaultRustToolChainToml(store), overwrite = F, isDatatype = T)
    }

    { // Makefile: the system `verus` target runs `make -C crates/data_inv verus`
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/Makefile",
        verusCrateMakefile(crateName,
          if (libraries.isEmpty) "the data-invariant predicates and the witness lemmas"
          else "the data-invariant predicates, the witness lemmas and the GUMBO libraries' specs"), T)
    }

    return (localStore, resources, T)
  }
}
