// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes}
import org.sireum.hamr.codegen.microkit.plugins.StoreUtil
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustDataInv.TypeInv
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.ComponentApiContributions
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.{Direction, GclStateVar}

// The data-invariant clauses of the component contracts (GumboVerusInvariants-design.md §4.3,
// O4, O7; plan step 3), over the `data_inv` predicates (GumboRustDataInv).
//
// - combined: `data_inv::<Pkg>::D_Inv_<T>_spec(x)`, where a component assumes D-Inv (getters,
//   entry-point `requires`);
// - guarded: `D_Inv_Guard_<T>_spec(x)` for an `Option` (event data ports);
// - split (O7), where a component proves it: one clause per own clause predicate, one combined
//   clause per record field whose type has a D-Inv, and on `ensures` also the combined summary,
//   which keeps callers' triggers working.  An array is one combined (quantified) clause.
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
                             val outDataEnsures: ISZ[RAST.Expr]) {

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
      outDataEnsures = outDataEnsures)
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
    inPortRequires = ISZ(), inPortEnsures = ISZ(), outDataRequires = ISZ(), outDataEnsures = ISZ())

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
    return c(
      unverifiedGetApis = addEnsures(c.unverifiedGetApis),
      appApiDefaultGetters = addEnsures(c.appApiDefaultGetters),
      appApiDefaultPutters = putters)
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
    for (f <- info.dInvFields) {
      val fi = infos.get(f._2).get
      ret = ret :+ RAST.ExprST(
        st"""// D-Inv ${fi.aadlTypeName} (field ${f._1})${where(what)}
            |${path(fi, GumboRustDataInv.dInvName(simpleName(fi)))}($x.${f._1})""")
    }
    // also for a single clause: a caller's trigger may be the D-Inv itself (O7)
    if (summary) {
      ret = ret :+ combined(info, x, what)
    }
    return ret
  }
}
