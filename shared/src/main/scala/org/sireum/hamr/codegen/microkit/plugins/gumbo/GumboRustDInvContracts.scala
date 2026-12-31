// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, RecordType}
import org.sireum.hamr.codegen.microkit.plugins.StoreUtil
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustDataInv.TypeInv
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.{ComponentApiContributions, CRustApiUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.{Direction, GclStateVar}

// The data-invariant clauses of the component contracts (GumboVerusInvariants-design.md §4.3,
// O4, O7; plan step 3), over the `data_inv` predicates (GumboRustDataInv).
//
// - combined: `data_inv::<Pkg>::D_Inv_<T>_spec(x)`, where a component assumes D-Inv (getters,
//   entry-point `requires`);
// - guarded: `D_Inv_Guard_<T>_spec(x)` for an `Option` (event data ports);
// - split (O7), where a component proves it: one clause per own clause predicate, one combined
//   clause per record field whose type has a D-Inv (the field type's opaque wrapper
//   `D_Inv_Nested_<N>_spec` when it is loop-prone, as T's D-Inv states it: plan step 26), and on
//   `ensures` also the combined summary, which keeps callers' triggers working.  An array is one
//   combined (quantified) clause.
//
// Paths are fully qualified: the app file is user-editable and its `use` lines are outside the
// regenerated markers.
object GumboRustDInvContracts {

  // A thread's D-Inv clauses (plan step 3; O4 as decided there):
  // - in ports: the getter and an input peek ensure D-Inv of the value read (combined; guarded
  //   for an event data port), and compute assumes it of the port's ghost state;
  // - out ports: the setter requires D-Inv of the value put (split);
  // - out data ports, which keep their last value across dispatches: initialize ensures it (it
  //   puts every one, O3), compute assumes it at entry and ensures it at exit.  Out event data
  //   ports get no entry-point clause: every value they carry was put;
  // - state variables: initialize ensures it; compute, notify and the R2U2 verdict handler
  //   assume it at entry and ensure it at exit.
  // Synthetic ports (state-variable observers) are not application ports and get nothing.
  /** An in data or event data port of a type with a data invariant: when the crates are built with
    * DINV_CHECKS=on (rustc `--cfg hamr_dinv_checks`), its bridge getter counts and logs the received values
    * that break the invariant and still delivers them (design §4.6) */
  @datatype class ReceiveCheck(val threadId: String,
                               val portId: String,
                               val isEventData: B,
                               val rustType: String,
                               val failurePath: String)

  @datatype class ThreadDInv(// keyed by the API function's name: get_p, unverified_get_p, peek_p, unverified_peek_p
                             val getterEnsures: Map[String, RAST.Expr],
                             // keyed by put_p
                             val putterRequires: Map[String, ISZ[RAST.Expr]],
                             // combined, on old(self).sv
                             val stateRequires: ISZ[RAST.Expr],
                             // split + summary, on final(self).sv
                             val stateEnsures: ISZ[RAST.Expr],
                             // combined or guarded, on old(api).p
                             val inPortRequires: ISZ[RAST.Expr],
                             // the same on final(api).p: the R2U2 verdict handler keeps it for
                             // the next handler call (no API method changes an in port's ghost)
                             val inPortEnsures: ISZ[RAST.Expr],
                             // combined, on old(api).p
                             val outDataRequires: ISZ[RAST.Expr],
                             // split + summary, on final(api).p
                             val outDataEnsures: ISZ[RAST.Expr],
                             // the in ports whose getters check what they receive (design §4.6)
                             val receiveChecks: ISZ[ReceiveCheck]) {

    @strictpure def initializeEnsures: ISZ[RAST.Expr] = stateEnsures ++ outDataEnsures

    @strictpure def computeRequires: ISZ[RAST.Expr] = stateRequires ++ inPortRequires ++ outDataRequires

    @strictpure def computeEnsures: ISZ[RAST.Expr] = stateEnsures ++ outDataEnsures

    // called after compute, from the unverified monitor glue, once per property
    @strictpure def verdictHandlerEnsures: ISZ[RAST.Expr] = stateEnsures ++ inPortEnsures ++ outDataEnsures

    // whether the component's contracts mention data_inv, so its crate depends on it
    @strictpure def needsDataInv: B =
      getterEnsures.nonEmpty || putterRequires.nonEmpty || stateRequires.nonEmpty || computeRequires.nonEmpty
  }

  @pure def threadDInv(thread: AadlThread, stateVars: ISZ[GclStateVar], types: AadlTypes,
                       tp: CRustTypeProvider, store: Store): ThreadDInv = {
    var getterEnsures: Map[String, RAST.Expr] = Map.empty
    var putterRequires: Map[String, ISZ[RAST.Expr]] = Map.empty
    var stateRequires: ISZ[RAST.Expr] = ISZ()
    var stateEnsures: ISZ[RAST.Expr] = ISZ()
    var inPortRequires: ISZ[RAST.Expr] = ISZ()
    var inPortEnsures: ISZ[RAST.Expr] = ISZ()
    var outDataRequires: ISZ[RAST.Expr] = ISZ()
    var outDataEnsures: ISZ[RAST.Expr] = ISZ()
    var receiveChecks: ISZ[ReceiveCheck] = ISZ()

    for (p <- thread.getPorts() if !StoreUtil.isSynthetic(p.path, store)) {
      val isData: B = p.isInstanceOf[AadlDataPort]
      val isEventData: B = p.isInstanceOf[AadlEventDataPort]
      if (isData || isEventData) {
        dInvOf(MicrokitTypeUtil.getPortType(p), tp, store) match {
          case Some(info) =>
            val id = p.identifier
            if (p.direction == Direction.In) {
              val res: RAST.Expr =
                if (isEventData) guarded(info, "res", "")
                else combined(info, "res", "")
              for (n <- ISZ(s"get_$id", s"unverified_get_$id", s"peek_$id", s"unverified_peek_$id")) {
                getterEnsures = getterEnsures + n ~> res
              }
              inPortRequires = inPortRequires :+ (
                if (isEventData) guarded(info, s"old(api).$id", s"in port $id")
                else combined(info, s"old(api).$id", s"in port $id"))
              inPortEnsures = inPortEnsures :+ (
                if (isEventData) guarded(info, s"final(api).$id", s"in port $id")
                else combined(info, s"final(api).$id", s"in port $id"))
              receiveChecks = receiveChecks :+ ReceiveCheck(
                threadId = MicrokitUtil.getComponentIdPath(thread), portId = id, isEventData = isEventData,
                rustType = tp.getTypeNameProvider(MicrokitTypeUtil.getPortType(p)).qualifiedRustName,
                failurePath = GumboRustDataInvExec.failurePath(info))
            } else {
              putterRequires = putterRequires + s"put_$id" ~> split(info, "value", "", F, store)
              if (isData) {
                outDataRequires = outDataRequires :+ combined(info, s"old(api).$id", s"out port $id")
                outDataEnsures = outDataEnsures ++ split(info, s"final(api).$id", s"out port $id", T, store)
              }
            }
          case _ =>
        }
      }
    }

    for (sv <- stateVars) {
      types.typeMap.get(sv.classifier) match {
        case Some(t) =>
          dInvOf(t, tp, store) match {
            case Some(info) =>
              stateRequires = stateRequires :+ combined(info, s"old(self).${sv.name}", s"state variable ${sv.name}")
              stateEnsures = stateEnsures ++ split(info, s"final(self).${sv.name}", s"state variable ${sv.name}", T, store)
            case _ =>
          }
        case _ =>
      }
    }

    return ThreadDInv(
      getterEnsures = getterEnsures,
      putterRequires = putterRequires,
      stateRequires = stateRequires,
      stateEnsures = stateEnsures,
      inPortRequires = inPortRequires,
      inPortEnsures = inPortEnsures,
      outDataRequires = outDataRequires,
      outDataEnsures = outDataEnsures,
      receiveChecks = receiveChecks)
  }

  // whether a thread has a port (any, including synthetic ones, which the GUMBOX harness and the
  // test generators may take) or a state variable of a type with a D-Inv (plan step 5)
  @pure def usesDInvTypes(thread: AadlThread, stateVars: ISZ[GclStateVar], types: AadlTypes,
                          tp: CRustTypeProvider, store: Store): B = {
    for (p <- thread.getPorts() if p.isInstanceOf[AadlDataPort] || p.isInstanceOf[AadlEventDataPort]) {
      if (dInvOf(MicrokitTypeUtil.getPortType(p), tp, store).nonEmpty) {
        return T
      }
    }
    for (sv <- stateVars) {
      types.typeMap.get(sv.classifier) match {
        case Some(t) if dInvOf(t, tp, store).nonEmpty => return T
        case _ =>
      }
    }
    return F
  }

  val emptyThreadDInv: ThreadDInv = ThreadDInv(
    getterEnsures = Map.empty, putterRequires = Map.empty, stateRequires = ISZ(), stateEnsures = ISZ(),
    inPortRequires = ISZ(), inPortEnsures = ISZ(), outDataRequires = ISZ(), outDataEnsures = ISZ(), receiveChecks = ISZ())

  // The bridge API's getters, input peeks and setters with their D-Inv clauses, after any
  // integration-constraint clause.  Run after the R2U2 peek contributions are in.
  @pure def weaveApi(c: ComponentApiContributions, d: ThreadDInv): ComponentApiContributions = {
    @pure def addEnsures(items: ISZ[RAST.Item]): ISZ[RAST.Item] = {
      var ret: ISZ[RAST.Item] = ISZ()
      for (i <- items) {
        i match {
          case fn: RAST.FnImpl if d.getterEnsures.contains(fn.ident.string) && fn.contract.nonEmpty =>
            ret = ret :+ fn(contract = Some(fn.contract.get(
              ensures = fn.contract.get.ensures :+ d.getterEnsures.get(fn.ident.string).get)))
          case _ => ret = ret :+ i
        }
      }
      return ret
    }
    var putters: ISZ[RAST.Item] = ISZ()
    for (i <- c.appApiDefaultPutters) {
      i match {
        case fn: RAST.FnImpl if d.putterRequires.contains(fn.ident.string) && fn.contract.nonEmpty =>
          putters = putters :+ fn(contract = Some(fn.contract.get(
            requires = fn.contract.get.requires ++ d.putterRequires.get(fn.ident.string).get)))
        case _ => putters = putters :+ i
      }
    }
    // design §4.6: each checked getter notes what it returns (a no-op unless built with DINV_CHECKS=on)
    var unverifiedGetters: ISZ[RAST.Item] = ISZ()
    for (i <- addEnsures(c.unverifiedGetApis)) {
      var item: RAST.Item = i
      for (rc <- d.receiveChecks) {
        i match {
          case fn: RAST.FnImpl if fn.ident.string == s"unverified_get_${rc.portId}" =>
            item = fn(body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""let received = extern_api::unsafe_get_${rc.portId}();
                  |// counted and logged if it breaks its data invariant when built with DINV_CHECKS=on;
                  |// delivered either way (GumboVerusInvariants-design.md §4.6)
                  |extern_api::${noteName(rc)}(&received);
                  |return received;""")))))
          case _ =>
        }
      }
      unverifiedGetters = unverifiedGetters :+ item
    }
    return c(
      unverifiedGetApis = unverifiedGetters ++ (for (rc <- d.receiveChecks) yield unverifiedFailuresFn(rc)),
      appApiDefaultGetters = addEnsures(c.appApiDefaultGetters) ++ (for (rc <- d.receiveChecks) yield failuresAccessor(rc)),
      appApiDefaultPutters = putters,
      unsafeExternCApiWrappers = c.unsafeExternCApiWrappers ++ (for (rc <- d.receiveChecks) yield receiveCheckItems(rc)))
  }

  @strictpure def noteName(rc: ReceiveCheck): String = s"note_dinv_${rc.portId}"

  @strictpure def failuresName(rc: ReceiveCheck): String = s"get_${rc.portId}_num_dinv_failures"

  /** The check of in port rc.portId, in the bridge's plain-Rust extern_c_api module: built with DINV_CHECKS=on
    * (`--cfg hamr_dinv_checks`), a received value that breaks its data invariant is counted, and the first
    * 3 are logged with the clause and field data_inv_exec's failure finder names; otherwise a no-op. */
  @pure def receiveCheckItems(rc: ReceiveCheck): RAST.Item = {
    val counter = s"DINV_FAILURES_${rc.portId}"
    val param: String = if (rc.isEventData) s"&Option<${rc.rustType}>" else s"&${rc.rustType}"
    val failure: ST =
      if (rc.isEventData)
        st"""if let Some(v) = received {
            |  if let Some(f) = ${rc.failurePath}(*v) {
            |    noted_dinv_failure_${rc.portId}(f);
            |  }
            |}"""
      else
        st"""if let Some(f) = ${rc.failurePath}(*received) {
            |  noted_dinv_failure_${rc.portId}(f);
            |}"""
    // an atomic counter (Codex's implementation review: a `static mut` behind safe functions would race when
    // host tests call them from several threads), the helpers visible to the bridge only
    return RAST.ItemST(
      st"""/// Values received on in port ${rc.portId} that broke their data invariant, when built with DINV_CHECKS=on
          |/// (GumboVerusInvariants-design.md §4.6)
          |#[cfg(hamr_dinv_checks)]
          |#[allow(unexpected_cfgs, non_upper_case_globals)]
          |static $counter: core::sync::atomic::AtomicU64 = core::sync::atomic::AtomicU64::new(0);
          |
          |#[cfg(hamr_dinv_checks)]
          |#[allow(unexpected_cfgs)]
          |fn noted_dinv_failure_${rc.portId}(f: data_inv_exec::DInvFailure) {
          |  let n = $counter.fetch_add(1, core::sync::atomic::Ordering::Relaxed) + 1;
          |  if n <= 3 {
          |    log::warn!("${rc.threadId}: in port ${rc.portId} received a value that breaks {}", f);
          |  } else if n == 4 {
          |    log::warn!("${rc.threadId}: in port ${rc.portId}: further values that break their data invariant are counted, not logged");
          |  }
          |}
          |
          |/// Notes a value received on in port ${rc.portId}: built with DINV_CHECKS=on, one that breaks its data
          |/// invariant is counted and, the first 3 times, logged; the value is delivered either way
          |#[cfg(hamr_dinv_checks)]
          |#[allow(unexpected_cfgs)]
          |pub(crate) fn ${noteName(rc)}(received: $param) {
          |  $failure
          |}
          |
          |#[cfg(not(hamr_dinv_checks))]
          |#[allow(unexpected_cfgs)]
          |pub(crate) fn ${noteName(rc)}(_received: $param) {}
          |
          |/// How many values received on in port ${rc.portId} broke their data invariant (0 unless built with DINV_CHECKS=on)
          |#[allow(unexpected_cfgs)]
          |pub(crate) fn dinv_failures_${rc.portId}() -> u64 {
          |  #[cfg(hamr_dinv_checks)]
          |  return $counter.load(core::sync::atomic::Ordering::Relaxed);
          |  #[cfg(not(hamr_dinv_checks))]
          |  return 0;
          |}""")
  }

  // A module-private free function of the bridge API module, like the other low-level ones (O1)
  @pure def unverifiedFailuresFn(rc: ReceiveCheck): RAST.Item = {
    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"verifier::external_body")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(s"unverified_${failuresName(rc)}"),
        fnDecl = RAST.FnDecl(inputs = ISZ(), outputs = RAST.FnRetTyImpl(RAST.TyPath(ISZ(ISZ("u64")), None()))),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = CRustApiUtil.WRAPPED_IN_VERUS_MACRO, contract = None(),
      comments = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"return extern_api::dinv_failures_${rc.portId}();")))))
  }

  @pure def failuresAccessor(rc: ReceiveCheck): RAST.Item = {
    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(failuresName(rc)),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(RAST.ParamFixMe(st"&self")),
          outputs = RAST.FnRetTyImpl(RAST.TyPath(ISZ(ISZ("u64")), None()))),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = CRustApiUtil.WRAPPED_IN_VERUS_MACRO, contract = None(),
      comments = ISZ(RAST.CommentRustDoc(ISZ(
        st"The number of values received on ${rc.portId} that broke their data invariant, counted when the",
        st"crates are built with DINV_CHECKS=on (0 otherwise); such values are delivered all the same"))),
      attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"unverified_${failuresName(rc)}()")))))
  }

  @pure def simpleName(info: TypeInv): String = {
    val segs = ops.StringOps(info.rustTypeName).split((c: C) => c == ':')
    return segs(segs.lastIndex)
  }

  @strictpure def path(info: TypeInv, fnName: String): String =
    s"${GumboRustDataInv.crateName}::${info.module}::$fnName"

  @strictpure def where(what: String): String = if (what.size == 0) "" else s", $what"

  // the data_inv entry of t, if t has a D-Inv
  @pure def dInvOf(t: AadlType, tp: CRustTypeProvider, store: Store): Option[TypeInv] = {
    GumboRustDataInv.getDataInv(store) match {
      case Some(s) =>
        s.types.get(tp.getRepresentativeType(t).name) match {
          case Some(i) if i.hasDInv => return Some(i)
          case _ => return None()
        }
      case _ => return None()
    }
  }

  // The opaque wrappers that t's D-Inv reaches (plan step 26): the loop-prone types of its fields
  // and elements, and theirs, in the order first reached.  Each exists, since t's D-Inv (or a
  // part's) contains it.
  @pure def nestedWrappers(t: AadlType, tp: CRustTypeProvider, store: Store): ISZ[TypeInv] = {
    var ret: ISZ[TypeInv] = ISZ()
    var seen: ISZ[String] = ISZ()
    @pure def parts(at: AadlType): ISZ[AadlType] = {
      tp.getRepresentativeType(at) match {
        case r: RecordType => return r.fields.values
        case a: ArrayType => return ISZ(a.baseType)
        case _ => return ISZ()
      }
    }
    @pure def walk(at: AadlType): Unit = {
      for (p <- parts(at)) {
        dInvOf(p, tp, store) match {
          case Some(pi) if pi.loopProne =>
            if (!ops.ISZOps(seen).contains(pi.aadlTypeName)) {
              seen = seen :+ pi.aadlTypeName
              ret = ret :+ pi
              walk(p)
            }
          case _ =>
        }
      }
    }
    walk(t)
    return ret
  }

  // `reveal(..)` of each of those wrappers, for codegen's own proofs that need what's inside
  // (library functions, system VCs): they then see the D-Invs as before the wrappers (plan step 26)
  @pure def revealNested(ts: ISZ[AadlType], tp: CRustTypeProvider, store: Store): ISZ[ST] = {
    var names: ISZ[String] = ISZ()
    for (t <- ts) {
      for (w <- nestedWrappers(t, tp, store)) {
        val n = path(w, GumboRustDataInv.nestedDInvName(simpleName(w)))
        if (!ops.ISZOps(names).contains(n)) {
          names = names :+ n
        }
      }
    }
    return for (n <- names) yield st"reveal($n);"
  }

  // whether the model has any D-Inv type, i.e. whether data_inv is generated: the new contract
  // scaffolding (manifest and notify markers) appears only then (G5)
  @pure def modelHasDInv(store: Store): B = {
    GumboRustDataInv.getDataInv(store) match {
      case Some(s) =>
        for (i <- s.types.values if i.hasDInv) {
          return T
        }
        return F
      case _ => return F
    }
  }

  @pure def combined(info: TypeInv, x: String, what: String): RAST.Expr = {
    return RAST.ExprST(
      st"""// D-Inv ${info.aadlTypeName}${where(what)}
          |${path(info, GumboRustDataInv.dInvName(simpleName(info)))}($x)""")
  }

  @pure def guarded(info: TypeInv, x: String, what: String): RAST.Expr = {
    return RAST.ExprST(
      st"""// D-Inv ${info.aadlTypeName}${where(what)}
          |${path(info, GumboRustDataInv.dInvGuardName(simpleName(info)))}($x)""")
  }

  // O7's split form of D-Inv(x), with the combined summary when `summary` (on ensures); an
  // array is the combined clause alone
  @pure def split(info: TypeInv, x: String, what: String, summary: B, store: Store): ISZ[RAST.Expr] = {
    if (info.isArray) {
      return ISZ(combined(info, x, what))
    }
    val infos: HashSMap[String, TypeInv] = GumboRustDataInv.getDataInv(store) match {
      case Some(s) => s.types
      case _ => HashSMap.empty
    }
    var ret: ISZ[RAST.Expr] = ISZ()
    for (i <- 0 until info.clausePredicates.size) {
      ret = ret :+ RAST.ExprST(
        st"""// D-Inv ${info.aadlTypeName}::${info.clauseIds(i)}${where(what)}
            |${path(info, info.clausePredicates(i))}($x)""")
    }
    // a field of a loop-prone type is stated as its opaque wrapper, the atom T's D-Inv has, so that
    // D_Inv_<T>_spec (from a checker or a getter) gives these clauses without unfolding (plan step 26)
    for (f <- info.dInvFields) {
      val fi = infos.get(f._2).get
      ret = ret :+ RAST.ExprST(
        st"""// D-Inv ${fi.aadlTypeName} (field ${f._1})${where(what)}
            |${path(fi, GumboRustDataInv.containedDInvName(fi, simpleName(fi)))}($x.${f._1})""")
    }
    // also for a single clause: a caller's trigger may be the D-Inv itself (O7)
    if (summary) {
      ret = ret :+ combined(info, x, what)
    }
    return ret
  }
}
