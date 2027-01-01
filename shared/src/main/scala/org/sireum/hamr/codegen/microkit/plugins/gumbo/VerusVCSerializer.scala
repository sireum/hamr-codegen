// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, Store}
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlPort, AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.sysvc.{IntegrationVC, ScheduleNextRel, VC, VCKind, WriteFrameBuilder}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes}
import org.sireum.hamr.codegen.common.util.HamrCli
import SlangExpUtil.TargetLanguage
import org.sireum.hamr.codegen.microkit.plugins.StoreUtil
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.RustUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil.TAB
import org.sireum.hamr.ir
import org.sireum.message.Reporter

// Serializes the proof-language-agnostic system VCs (common/sysvc) to Verus proof
// functions in a dedicated `sys_proof` crate. The generated code structure follows
// VerusProofSketch.md in the hamr-system-reasoning-prototype repo: a flat
// `SystemState` struct, copied component contracts, system assertion spec fns,
// write frames, and one empty-body `proof fn` per VC (its body reveals the opaque nested D-Invs
// its premises reach, if any: plan step 26).
object VerusVCSerializer {

  val toolName: String = "VerusVCSerializer"

  // The proof crate name for a composition: sys_<composition id>_proof -- composition-first
  // so a composition's artifacts (sys_<id>_proof, sys_<id>_monitor) group together under
  // crates/. Used both to emit the crate directory and to reference it from the generated
  // makefiles.
  @strictpure def sysProofCrateName(compositionId: String): String = s"sys_${compositionId}_proof"

  @enum object StateFieldKind {
    "Channel" // an AADL connection's shared substrate storage, owned by the source
              // out port (an unconnected port gets its own channel field)
    "StateVar" // a component GUMBO state variable
  }

  // One field of the flat `SystemState` struct. `ownerPath`/`entryId` identify the
  // canonical model element backing the field: for a Channel, the out port that
  // writes it (or an unconnected port); for a StateVar, the declaring component.
  @datatype class StateField(val fieldName: String,
                             val ownerPath: IdPath,
                             val entryId: String,
                             val kind: StateFieldKind.Type,
                             val aadlType: AadlType,
                             // channels backed by an event or event-data port carry an
                             // optional payload (None when no event is present this
                             // dispatch), so the field's Rust type is Option<aadlType>.
                             // Data-port channels and state variables are always present.
                             val isOptional: B,
                             val aliasOpt: Option[String])

  // `byComponentEntry` is keyed by (thread path, port-or-state-var name) and maps
  // BOTH endpoints of a connection to the same field -- AADL connections are the
  // shared channels of the Isabelle formalization (wf_Model_InHasUniqueOut), so an
  // in port reads the same storage its source out port writes. `byAlias` maps every
  // schedule-declared port/state-var alias to its field.
  @datatype class SystemStateMap(val fields: ISZ[StateField],
                                 val byAlias: Map[String, StateField],
                                 val byComponentEntry: Map[(IdPath, String), StateField])

  @pure def getPortType(p: AadlPort): AadlType = {
    p match {
      case dp: AadlDataPort => return dp.aadlType
      case edp: AadlEventDataPort => return edp.aadlType
      case _ => return MicrokitTypeUtil.eventPortType
    }
  }

  // Event and event-data ports carry an optional payload at the system-state level
  // (None when no event is present); data ports are always present. Mirrors the
  // component-level GGParam.isOptional (GumboXRustUtil).
  @strictpure def isPortOptional(p: AadlPort): B = !p.isInstanceOf[AadlDataPort]

  // Wraps the base Rust type name in Option<...> for optional (event/event-data)
  // channels; plain otherwise.
  @strictpure def rustFieldType(isOptional: B, baseRustName: String): ST =
    if (isOptional) st"Option<$baseRustName>" else st"$baseRustName"

  // Builds the flat system-state field map of one composition:
  //   1. canonicalize: each connected in port shares its source out port's channel
  //   2. enumerate: one field per channel (in thread/port declaration order) plus
  //      one per GUMBO state variable
  //   3. name: composition alias when declared; otherwise the bare port/state-var
  //      name when globally unambiguous; otherwise prefixed with the component's
  //      alias (e.g. MA's `lastCmd` becomes `ma_lastCmd` when MHS's is aliased)
  @pure def buildSystemStateMap(composition: ir.GclComposition,
                                resolvedComponentAliasMap: Map[String, IdPath],
                                symbolTable: SymbolTable,
                                aadlTypes: AadlTypes,
                                reporter: Reporter): SystemStateMap = {
    val threads = symbolTable.getThreads()

    // feature path -> (owning thread path, port), for canonicalization
    var portByFeaturePath: Map[IdPath, (IdPath, AadlPort)] = Map.empty
    for (t <- threads) {
      for (p <- t.getPorts()) {
        portByFeaturePath = portByFeaturePath + p.path ~> ((t.path, p))
      }
    }

    // canonical (thread path, entry id) for a port: a connected in port resolves to
    // its unique source out port (AADL data ports have no fan-in)
    def canonicalOf(threadPath: IdPath, p: AadlPort): (IdPath, String) = {
      if (p.direction == ir.Direction.In) {
        for (ci <- symbolTable.getInConnections(p.path)) {
          ci.src.feature match {
            case Some(srcFeature) =>
              portByFeaturePath.get(srcFeature.name) match {
                case Some((srcThread, srcPort)) => return (srcThread, srcPort.identifier)
                case _ =>
              }
            case _ =>
          }
        }
      }
      return (threadPath, p.identifier)
    }

    // enumerate canonical entries in deterministic (thread, declaration) order
    var canonicalOrder: ISZ[(IdPath, String, StateFieldKind.Type, AadlType, B)] = ISZ()
    var seen: Set[(IdPath, String)] = Set.empty
    for (t <- threads) {
      for (p <- t.getPorts()) {
        val key = canonicalOf(t.path, p)
        // connected in ports are registered when their source thread is visited
        if (key == ((t.path, p.identifier)) && !seen.contains(key)) {
          seen = seen + key
          canonicalOrder = canonicalOrder :+ ((t.path, p.identifier, StateFieldKind.Channel, getPortType(p), isPortOptional(p)))
        }
      }
      WriteFrameBuilder.getGclInfoOpt(t.path, symbolTable) match {
        case Some(info) =>
          for (sv <- info.annex.state) {
            val key = (t.path, sv.name)
            if (seen.contains(key)) {
              reporter.error(sv.posOpt, toolName,
                st"State variable '${sv.name}' of ${(t.path, ".")} clashes with a port of the same name".render)
            } else {
              aadlTypes.typeMap.get(sv.classifier) match {
                case Some(svType) =>
                  seen = seen + key
                  canonicalOrder = canonicalOrder :+ ((t.path, sv.name, StateFieldKind.StateVar, svType, F))
                case _ =>
                  reporter.error(sv.posOpt, toolName,
                    s"Could not resolve the type '${sv.classifier}' of state variable '${sv.name}'")
              }
            }
          }
        case _ =>
      }
    }

    // resolve schedule port/state-var aliases to canonical entries
    var aliasTargets: ISZ[(String, (IdPath, String))] = ISZ()

    def resolveAliasComponent(name: ir.Name, what: String): Option[AadlThread] = {
      val segs = name.name
      if (segs.size < 2) {
        reporter.error(name.pos, toolName, st"Expecting '<component alias>.<name>' for $what '${(segs, ".")}'".render)
        return None()
      }
      resolvedComponentAliasMap.get(segs(0)) match {
        case Some(compPath) =>
          symbolTable.componentMap.get(compPath) match {
            case Some(t: AadlThread) => return Some(t)
            case _ =>
              reporter.error(name.pos, toolName, st"'${segs(0)}' of $what '${(segs, ".")}' does not resolve to a thread".render)
              return None()
          }
        case _ =>
          reporter.error(name.pos, toolName, st"Could not resolve component alias '${segs(0)}' of $what '${(segs, ".")}'".render)
          return None()
      }
    }

    for (pa <- composition.portAliases) {
      resolveAliasComponent(pa.portPath, s"port alias '${pa.name}'") match {
        case Some(t) =>
          val portId = pa.portPath.name(pa.portPath.name.lastIndex)
          t.getPorts().filter(p => p.identifier == portId) match {
            case ISZ(port) => aliasTargets = aliasTargets :+ ((pa.name, canonicalOf(t.path, port)))
            case _ =>
              reporter.error(pa.posOpt, toolName,
                st"Could not resolve port '$portId' of port alias '${pa.name}' on ${(t.path, ".")}".render)
          }
        case _ =>
      }
    }
    for (sva <- composition.stateVarAliases) {
      resolveAliasComponent(sva.stateVarPath, s"state var alias '${sva.name}'") match {
        case Some(t) =>
          val svName = sva.stateVarPath.name(sva.stateVarPath.name.lastIndex)
          if (seen.contains((t.path, svName))) {
            aliasTargets = aliasTargets :+ ((sva.name, (t.path, svName)))
          } else {
            reporter.error(sva.posOpt, toolName,
              st"Could not resolve state variable '$svName' of state var alias '${sva.name}' on ${(t.path, ".")}".render)
          }
        case _ =>
      }
    }

    // the first alias declared for a canonical entry names its field; all aliases
    // resolve to the field via byAlias. Schedule alias uniqueness is enforced by a
    // GclResolver linting rule, so the duplicate check below is purely defensive.
    var aliasNameOf: Map[(IdPath, String), String] = Map.empty
    var used: Set[String] = Set.empty
    for (at <- aliasTargets) {
      if (!aliasNameOf.contains(at._2)) {
        if (used.contains(at._1)) {
          reporter.error(None(), toolName, s"Duplicate schedule alias name '${at._1}' (should have been rejected by GclResolver linting)")
        } else {
          aliasNameOf = aliasNameOf + at._2 ~> at._1
          used = used + at._1
        }
      }
    }

    // occurrences of each bare entry id among unaliased entries (a unique bare id
    // can be used as-is; an ambiguous one gets a component prefix)
    var bareCount: Map[String, Z] = Map.empty
    for (e <- canonicalOrder) {
      if (!aliasNameOf.contains((e._1, e._2))) {
        bareCount = bareCount + e._2 ~> (bareCount.getOrElse(e._2, z"0") + 1)
      }
    }

    // component path -> schedule component alias, for prefixing
    val compAliasRev = componentAliasRev(resolvedComponentAliasMap)

    var fields: ISZ[StateField] = ISZ()
    var fieldByKey: Map[(IdPath, String), StateField] = Map.empty
    for (e <- canonicalOrder) {
      val key = (e._1, e._2)
      val aliasOpt = aliasNameOf.get(key)
      val fieldName: String = aliasOpt match {
        case Some(a) => a
        case _ =>
          if (bareCount.get(e._2) == Some(z"1") && !used.contains(e._2)) {
            e._2
          } else {
            val prefix = compAliasRev.getOrElse(e._1, e._1(e._1.lastIndex))
            var cand = s"${prefix}_${e._2}"
            var i = 2
            while (used.contains(cand)) {
              cand = s"${prefix}_${e._2}_$i"
              i = i + 1
            }
            cand
          }
      }
      used = used + fieldName
      val field = StateField(
        fieldName = fieldName,
        ownerPath = e._1,
        entryId = e._2,
        kind = e._3,
        aadlType = e._4,
        isOptional = e._5,
        aliasOpt = aliasOpt)
      fields = fields :+ field
      fieldByKey = fieldByKey + key ~> field
    }

    // every (thread, port/state var) resolves to its (possibly shared) field
    var byComponentEntry: Map[(IdPath, String), StateField] = Map.empty
    for (t <- threads) {
      for (p <- t.getPorts()) {
        fieldByKey.get(canonicalOf(t.path, p)) match {
          case Some(field) => byComponentEntry = byComponentEntry + (t.path, p.identifier) ~> field
          case _ =>
        }
      }
      WriteFrameBuilder.getGclInfoOpt(t.path, symbolTable) match {
        case Some(info) =>
          for (sv <- info.annex.state) {
            fieldByKey.get((t.path, sv.name)) match {
              case Some(field) => byComponentEntry = byComponentEntry + (t.path, sv.name) ~> field
              case _ =>
            }
          }
        case _ =>
      }
    }

    var byAlias: Map[String, StateField] = Map.empty
    for (at <- aliasTargets) {
      fieldByKey.get(at._2) match {
        case Some(field) => byAlias = byAlias + at._1 ~> field
        case _ =>
      }
    }

    return SystemStateMap(fields = fields, byAlias = byAlias, byComponentEntry = byComponentEntry)
  }

  // Renders crates/sys_proof/src/system_state.rs -- the flat struct holding every
  // channel and state variable in the system (VerusProofSketch.md "System State
  // Struct").
  @pure def genSystemStateRs(m: SystemStateMap, tp: CRustTypeProvider): ST = {
    var sections: ISZ[ST] = ISZ()
    var currentOwner: IdPath = ISZ()
    for (f <- m.fields) {
      if (f.ownerPath != currentOwner) {
        if (currentOwner.nonEmpty) {
          sections = sections :+ st""
        }
        currentOwner = f.ownerPath
        sections = sections :+ st"// -- ${(f.ownerPath, ".")} --"
      }
      val kindComment: String = f.kind match {
        case StateFieldKind.Channel => "channel"
        case StateFieldKind.StateVar => "state variable"
      }
      val fieldRustType = rustFieldType(f.isOptional, tp.getTypeNameProvider(f.aadlType).qualifiedRustName)
      sections = sections :+
        st"pub ${f.fieldName}: $fieldRustType, // $kindComment"
    }

    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Flat system state for the system-level verification conditions.
          |//! One field per AADL connection channel (owned by its source out port),
          |//! unconnected port, and GUMBO state variable across all components.
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |verus! {
          |
          |pub struct SystemState {
          |  ${(sections, "\n")}
          |}
          |
          |} // verus!
          |""")
  }

  @enum object ContractFnKind {
    "InitializeGuarantee"
    "ComputeAssume"
    "ComputeGuarantee"
    "ComputeCase"
    "IntegrationAssume"
    "IntegrationGuarantee"
  }

  // A copied component contract clause rendered as a Verus `open spec fn`
  // (VerusProofSketch.md "Copied Component Contracts"). Naming and parameter
  // collection reuse the GumboX machinery that produces the component-side
  // contract functions, so the copies match the component-side contracts by
  // construction (TCB item T3). `params` records, for each parameter, whether it
  // is an in port, out port, pre-state (`In_`) or post-state state variable --
  // the VC proof fns use this to pass `pre.<field>` / `post.<field>` arguments.
  @datatype class ContractFn(val fnName: String,
                             val kind: ContractFnKind.Type,
                             val clauseId: String,
                             val params: ISZ[GumboXRustUtil.GGParam],
                             val fnST: ST)

  // All copied contract fns of one component, emitted as `pub mod <moduleName>`
  // so clause ids only need to be unique per component (as on the component side).
  // `methodFns` holds the component's GUMBO subclause functions referenced by the
  // contract clauses: body methods are copied as spec fns; spec methods (developer-
  // defined UIFs) are declared uninterpreted -- the system proof must hold for all
  // interpretations, which includes the developer's actual definition.
  @datatype class ComponentContracts(val componentPath: IdPath,
                                     val moduleName: String,
                                     val methodFns: ISZ[ST],
                                     val fns: ISZ[ContractFn])

  // A schema component whose GUMBO contract the system proof trusts WITHOUT a Verus
  // discharge, because the component is not implemented in Rust. `guaranteeClauses`
  // are the module-qualified guarantee spec fns the VCs use as premises (what the
  // proof actually relies on the component to establish).
  @datatype class TrustedComponent(val componentPath: IdPath,
                                   val alias: String,
                                   val moduleName: String,
                                   val guaranteeClauses: ISZ[String])

  // Schema components (those with a write frame) that have a GUMBO contract with at
  // least one guarantee but are NOT implemented in Rust: Verus cannot discharge their
  // contracts, so the system proof trusts them. Empty when every contracted, guarantee-
  // bearing schema component is Rust.
  @pure def findTrustedComponents(contracts: ISZ[ComponentContracts],
                                  frames: ISZ[WriteFrameFn],
                                  symbolTable: SymbolTable): ISZ[TrustedComponent] = {
    var threadByPath: Map[IdPath, AadlThread] = Map.empty
    for (t <- symbolTable.getThreads()) {
      threadByPath = threadByPath + t.path ~> t
    }
    var aliasByPath: Map[IdPath, String] = Map.empty
    for (fr <- frames) {
      aliasByPath = aliasByPath + fr.componentPath ~> fr.componentAlias
    }
    var result: ISZ[TrustedComponent] = ISZ()
    for (cc <- contracts) {
      // only components that actually fire in the schema (have a write frame) matter
      aliasByPath.get(cc.componentPath) match {
        case Some(alias) =>
          threadByPath.get(cc.componentPath) match {
            case Some(t) if !org.sireum.hamr.codegen.microkit.util.MicrokitUtil.isRusty(t) =>
              var clauses: ISZ[String] = ISZ()
              for (f <- cc.fns) {
                if (f.kind == ContractFnKind.InitializeGuarantee || f.kind == ContractFnKind.ComputeGuarantee ||
                  f.kind == ContractFnKind.ComputeCase || f.kind == ContractFnKind.IntegrationGuarantee) {
                  clauses = clauses :+ s"${cc.moduleName}::${f.fnName}"
                }
              }
              // a non-Rust component with no guarantees contributes no trusted premise
              if (clauses.nonEmpty) {
                result = result :+ TrustedComponent(cc.componentPath, alias, cc.moduleName, clauses)
              }
            case _ =>
          }
        case _ =>
      }
    }
    return result
  }

  // Renders src/trusted_assumptions.rs: one greppable marker per non-Rust schema
  // component recording that the system proof relies on its GUMBO contract without a
  // Verus discharge, and one per writer of data invariants Verus does not verify
  // (`dInvTrusted`, plan step 6). Audit the trust base by grepping `assumed_` in the proof crate.
  // The header describes only the kinds of trust present.
  @pure def genTrustedAssumptionsRs(compositionId: String, trusted: ISZ[TrustedComponent], dInvTrusted: ISZ[DInvTrust]): ST = {
    var items: ISZ[ST] = ISZ()
    for (tc <- trusted) {
      val clauseLines: ISZ[ST] = for (c <- tc.guaranteeClauses) yield st"  *   - $c"
      items = items :+
        st"""/** TRUSTED -- component `${tc.alias}` (${(tc.componentPath, "::")}) is not implemented in
            |  * Rust, so Verus does not discharge its GUMBO contract. Every system VC that uses
            |  * ${tc.alias}'s guarantees as a premise relies on ${tc.alias} having been verified by
            |  * other means (e.g., testing). Trusted guarantee clauses (defined in contracts.rs):
            |${(clauseLines, "\n")}
            |  */
            |pub proof fn assumed_${tc.moduleName}_contract_holds() {}"""
    }
    for (dt <- dInvTrusted) {
      items = items :+ dInvTrustMarker(dt)
    }
    val contractsNote: Option[ST] =
      if (trusted.isEmpty) None()
      else Some(
        st"""//!
            |//! The system VCs use each schema component's GUMBO guarantees as premises. For a
            |//! Rust component that premise is discharged by the component's own Verus crate; for
            |//! the components below -- which are NOT implemented in Rust -- it is discharged
            |//! nowhere by Verus, so the system proof is only as strong as their contracts being
            |//! established by other means (e.g., testing). Each `assumed_*_contract_holds` marker
            |//! records one such trusted component; grep `assumed_` to enumerate the trust base.""")
    val dInvNote: Option[ST] =
      if (dInvTrusted.isEmpty) None()
      else if (trusted.nonEmpty) Some(
        st"""//!
            |//! The system VCs also use the data invariants (GUMBO `invariants` of the data types) of
            |//! channels and state variables as premises. Those a Verus-verified Rust component writes
            |//! are discharged by its crate; the `assumed_*_dinv_holds` markers record the others.""")
      else Some(
        st"""//!
            |//! The system VCs use the data invariants (GUMBO `invariants` of the data types) of
            |//! channels and state variables as premises. Those a Verus-verified Rust component writes
            |//! are discharged by its crate; the markers below record the others. Grep `assumed_` to
            |//! enumerate the trust base.""")
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! TRUSTED ASSUMPTIONS for the system proof of composition `$compositionId`.
          |${(contractsNote.toIS ++ dInvNote.toIS, "\n")}
          |
          |#![allow(non_snake_case)]
          |
          |use vstd::prelude::*;
          |
          |verus! {
          |
          |${(items, "\n\n")}
          |
          |} // verus!
          |""")
  }

  @pure def dInvWriterTitle(dt: DInvTrust): ST = {
    dt.writerOpt match {
      case Some(path) => return st"`${dt.alias}` (${(path, ".")})"
      case _ => return st"the environment"
    }
  }

  @pure def dInvWriterSentence(dt: DInvTrust): ST = {
    dt.writerOpt match {
      case Some(_) =>
        return st"`${dt.alias}` ${dt.reason}, so Verus does not check that it keeps the data invariants the system VCs assume of the values it writes:"
      case _ =>
        return st"The environment's inputs (in ports no component writes), whose data invariants the system VCs assume:"
    }
  }

  // a field's Rust input getters with receive diagnostics (design section 4.6), if any
  @pure def receiveDiagnosticsNote(readers: ISZ[String]): ST = {
    if (readers.isEmpty) {
      return st""
    }
    return st" (receive diagnostics with `DINV_CHECKS=on`: ${(for (r <- readers) yield st"`$r`", ", ")})"
  }

  // Renders TRUSTED_ASSUMPTIONS.md: the human-readable companion to trusted_assumptions.rs.
  @pure def genTrustedAssumptionsMd(compositionId: String, trusted: ISZ[TrustedComponent], dInvTrusted: ISZ[DInvTrust]): ST = {
    val dInvRows: ISZ[ST] =
      for (dt <- dInvTrusted) yield
        st"""### Data invariants: ${dInvWriterTitle(dt)}
            |
            |${dInvWriterSentence(dt)}
            |
            |${(for (i <- 0 until dt.fields.size) yield st"- `${dt.fields(i).field.fieldName}`: D-Inv of `${dt.fields(i).info.aadlTypeName}`${receiveDiagnosticsNote(dt.receiveDiagnostics(i))}", "\n")}"""
    // Codex's wording (plan review of design section 4.6): the assumption stays trusted
    // the section's introduction, and (Codex's wording, plan review of design section 4.6) what the receive
    // diagnostics are where any field has them: the assumption stays trusted
    val introBase: ST =
        st"""The system VCs ${if (trusted.nonEmpty) "also " else ""}use the data invariants of channels and state variables as premises.
            |A Verus-verified Rust component's crate discharges those of the values it writes; the
            |writers below are not verified, so these are trusted. The environment's inputs stay
            |unchanged across the schedule (every write frame keeps them), so the proof is about a
            |constant environment whose values satisfy their data invariants."""
    val intro: ST =
      if (ops.ISZOps(dInvTrusted).exists(dt => ops.ISZOps(dt.receiveDiagnostics).exists(r => r.nonEmpty)))
        st"""$introBase
            |
            |**Trusted; optional receive diagnostics available** where a field lists its Rust input getters.
            |When built with `DINV_CHECKS=on`, calls to the listed Rust input getters count data-invariant
            |failures and emit rate-limited diagnostics. Invalid values are still delivered. This does not
            |discharge the proof assumption. This ledger records generated support, not whether diagnostics
            |were enabled or executed."""
      else introBase
    val dInvSection: Option[ST] =
      if (dInvRows.isEmpty) None()
      else Some(
        st"""## Data invariants
            |
            |$intro
            |
            |${(dInvRows, "\n\n")}""")
    val rows: ISZ[ST] =
      for (tc <- trusted) yield
        st"""### `${tc.alias}` (${(tc.componentPath, ".")})
            |
            |Not implemented in Rust; its GUMBO contract is **not** discharged by Verus. The
            |system proof trusts the following guarantee clauses (verify by other means, e.g. testing):
            |
            |${(for (c <- tc.guaranteeClauses) yield st"- `$c`", "\n")}"""
    val contractsPart: ISZ[ST] =
      if (trusted.isEmpty)
        ISZ(st"""This crate's system VCs trust no component's GUMBO contract, only the data invariants
                |below. See `src/trusted_assumptions.rs` (grep `assumed_`) and `trusted_assumptions.json`.""")
      else
        ISZ(
          st"""This crate's system VCs assume each schema component satisfies its GUMBO contract.
              |For Rust components this is discharged by the component's own Verus crate. The
              |components below are **not** implemented in Rust, so their contracts are trusted --
              |the system proof is only as strong as these being established by other means
              |(e.g., testing). See `src/trusted_assumptions.rs` (grep `assumed_`) and
              |`trusted_assumptions.json`.""",
          st"${(rows, "\n\n")}")
    return (
      st"""${CommentTemplate.doNotEditComment_xml}
          |
          |# Trusted assumptions -- system proof of composition `$compositionId`
          |
          |${(contractsPart ++ dInvSection.toIS, "\n\n")}
          |""")
  }

  // Renders trusted_assumptions.json: the machine-readable trust ledger (diffable in PRs).
  @pure def genTrustedAssumptionsJson(compositionId: String, trusted: ISZ[TrustedComponent], dInvTrusted: ISZ[DInvTrust]): ST = {
    val dInvEntries: ISZ[ST] =
      for (dt <- dInvTrusted) yield
        st"""{
            |  "writer": "${if (dt.writerOpt.nonEmpty) st"${(dt.writerOpt.get, ".")}" else st"environment"}",
            |  "alias": "${dt.alias}",
            |  "reason": "${dt.reason}",
            |  "fields": [${(for (i <- 0 until dt.fields.size) yield st"{\"field\": \"${dt.fields(i).field.fieldName}\", \"type\": \"${dt.fields(i).info.aadlTypeName}\", \"receiveDiagnostics\": [${(for (r <- dt.receiveDiagnostics(i)) yield st"\"$r\"", ", ")}]}", ", ")}]
            |}"""
    // the end of trustedComponents, then the data invariants' list, if any
    val listsEnd: ST =
      if (dInvEntries.isEmpty) st"  ]"
      else
        st"""  ],
            |  "trustedDataInvariants": [
            |    ${(dInvEntries, ",\n")}
            |  ]"""
    val entries: ISZ[ST] =
      for (tc <- trusted) yield
        st"""{
            |  "component": "${(tc.componentPath, ".")}",
            |  "alias": "${tc.alias}",
            |  "module": "${tc.moduleName}",
            |  "trustedGuaranteeClauses": [${(for (c <- tc.guaranteeClauses) yield st"\"$c\"", ", ")}]
            |}"""
    return (
      st"""{
          |  "_comment": "${CommentTemplate.doNotEditComment}",
          |  "composition": "$compositionId",
          |  "note": "Components whose GUMBO contract the system proof trusts without a Verus discharge (not implemented in Rust); verify by other means.",
          |  "trustedComponents": [
          |    ${(entries, ",\n")}
          |$listsEnd
          |}""")
  }

  // ---- data invariants in the system VCs (GumboVerusInvariants-design.md §4.5; plan step 6) ----
  //
  // D-Inv enters the VCs exactly where the integration constraints do, never as an invariant of
  // its own: a component's D-Inv guarantees are what its contract establishes only when its
  // preconditions held, so they may be used only where the property covers the component
  // (Codex's step-6 plan review, P1).
  // - Init-State: the D-Inv of every channel and state variable (initialize has no preconditions;
  //   an environment input's is trusted);
  // - Next-Assert of a covered component c: c's D-Inv assumes at `pre` (the compute `requires` of
  //   step 3: its in ports, state variables and out data ports) and its D-Inv guarantees at
  //   `post` (initialize / compute `ensures` for state variables and out data ports; an out
  //   event data port carries only values its setter checked, or nothing);
  // - an integration VC: the D-Inv of the value the connection carries.
  // Like the integration assumes, the D-Inv assumes rest on every component meeting its
  // contract, each producer's D-Inv guarantee justifying its consumers' assumes on the same type.
  // Both hold only if the compute assumes held at each dispatch, which a property proves only for
  // the components it covers: its proof is relative to the uncovered components' compute assumes
  // (design §4.5; Codex's step-6 implementation review, P1; not new with the D-Inv).
  // A writer Verus does not verify is a trust assumption (DInvTrust).

  // A SystemState field whose type has a data invariant.
  @datatype class DInvField(val field: StateField,
                            val info: GumboRustDataInv.TypeInv,
                            // reveal(..) of the opaque wrappers this field's D-Inv reaches (plan step 26),
                            // for a VC that has it as a premise
                            val reveals: ISZ[ST])

  // One thread's data invariants over the SystemState fields it reads and writes.
  @datatype class ComponentDInv(val componentPath: IdPath,
                                // at a dispatch's pre-state: in ports, state variables, out data ports
                                val assumes: ISZ[DInvField],
                                // at a dispatch's (or initialize's) post-state: out data and event data
                                // ports, state variables
                                val guarantees: ISZ[DInvField])

  // The D-Inv fields one writer establishes without a Verus discharge: a component that is not
  // implemented in Rust, or whose generation profile turns Verus off (writerOpt = Some), or the
  // environment, i.e. in ports no component writes (writerOpt = None).
  @datatype class DInvTrust(val writerOpt: Option[IdPath],
                            val alias: String,
                            val reason: String,
                            val fields: ISZ[DInvField],
                            // aligned with fields: the Rust input getters (<component>.<port>) that count and
                            // log a value breaking the field's data invariant when built with DINV_CHECKS=on
                            // (design section 4.6); empty for a field only C reads, and for a state variable
                            val receiveDiagnostics: ISZ[ISZ[String]])

  @datatype class SystemDInv(// every D-Inv field, in SystemState order
                             val fields: ISZ[DInvField],
                             // keyed like SystemStateMap.byComponentEntry
                             val byComponentEntry: Map[(IdPath, String), DInvField],
                             val components: Map[IdPath, ComponentDInv],
                             val trusted: ISZ[DInvTrust])

  val emptySystemDInv: SystemDInv = SystemDInv(fields = ISZ(), byComponentEntry = Map.empty, components = Map.empty, trusted = ISZ())

  // `data_inv::<Pkg>::D_Inv_<T>_spec(<arg>)`, or the guard for an optional (event data) field
  @pure def dInvApply(df: DInvField, arg: String): ST = {
    val simple = GumboRustDInvContracts.simpleName(df.info)
    val fnName: String =
      if (df.field.isOptional) GumboRustDataInv.dInvGuardName(simple)
      else GumboRustDataInv.dInvName(simple)
    return st"${GumboRustDInvContracts.path(df.info, fnName)}($arg)"
  }

  // the reveals a VC with these D-Inv premises needs, each once
  @pure def revealsOf(dfs: ISZ[DInvField]): ISZ[ST] = {
    var seen: ISZ[String] = ISZ()
    var ret: ISZ[ST] = ISZ()
    for (df <- dfs) {
      for (r <- df.reveals) {
        val k = r.render
        if (!ops.ISZOps(seen).contains(k)) {
          seen = seen :+ k
          ret = ret :+ r
        }
      }
    }
    return ret
  }

  // dInvApply on the field of SystemState `stName`
  @strictpure def dInvCall(df: DInvField, stName: String): ST = dInvApply(df, s"$stName.${df.field.fieldName}")

  @strictpure def dInvFieldNames(dfs: ISZ[DInvField]): ST =
    st"${(for (df <- dfs) yield st"${df.field.fieldName} (${df.info.aadlTypeName})", ", ")}"

  // Collects the system's D-Inv fields, each thread's assumes and guarantees over them, and the
  // writers Verus does not verify.  Empty when no field's type has a D-Inv (G5).
  @pure def buildSystemDInv(ssm: SystemStateMap,
                            frames: ISZ[WriteFrameFn],
                            symbolTable: SymbolTable,
                            tp: CRustTypeProvider,
                            store: Store): SystemDInv = {
    var fields: ISZ[DInvField] = ISZ()
    var byField: Map[String, DInvField] = Map.empty
    for (f <- ssm.fields) {
      GumboRustDInvContracts.dInvOf(f.aadlType, tp, store) match {
        case Some(info) =>
          val df = DInvField(field = f, info = info, reveals = GumboRustDInvContracts.revealNested(ISZ(f.aadlType), tp, store))
          fields = fields :+ df
          byField = byField + f.fieldName ~> df
        case _ =>
      }
    }
    if (fields.isEmpty) {
      return emptySystemDInv
    }

    var byComponentEntry: Map[(IdPath, String), DInvField] = Map.empty
    for (e <- ssm.byComponentEntry.entries) {
      byField.get(e._2.fieldName) match {
        case Some(df) => byComponentEntry = byComponentEntry + e._1 ~> df
        case _ =>
      }
    }

    var components: Map[IdPath, ComponentDInv] = Map.empty
    for (t <- symbolTable.getThreads()) {
      var assumes: ISZ[DInvField] = ISZ()
      var guarantees: ISZ[DInvField] = ISZ()
      for (p <- t.getPorts() if p.isInstanceOf[AadlDataPort] || p.isInstanceOf[AadlEventDataPort]) {
        byComponentEntry.get((t.path, p.identifier)) match {
          case Some(df) =>
            if (p.direction == ir.Direction.In) {
              assumes = assumes :+ df
            } else {
              guarantees = guarantees :+ df
              if (p.isInstanceOf[AadlDataPort]) {
                assumes = assumes :+ df
              }
            }
          case _ =>
        }
      }
      WriteFrameBuilder.getGclInfoOpt(t.path, symbolTable) match {
        case Some(info) =>
          for (sv <- info.annex.state) {
            byComponentEntry.get((t.path, sv.name)) match {
              case Some(df) =>
                assumes = assumes :+ df
                guarantees = guarantees :+ df
              case _ =>
            }
          }
        case _ =>
      }
      if (assumes.nonEmpty || guarantees.nonEmpty) {
        components = components + t.path ~> ComponentDInv(componentPath = t.path, assumes = assumes, guarantees = guarantees)
      }
    }

    // the writer of each field: a state variable's component, an out port's component, or, for an
    // in port no component writes, the environment
    var aliasByPath: Map[IdPath, String] = Map.empty
    for (fr <- frames) {
      aliasByPath = aliasByPath + fr.componentPath ~> fr.componentAlias
    }
    @pure def writerOf(f: StateField): Option[IdPath] = {
      if (f.kind == StateFieldKind.StateVar) {
        return Some(f.ownerPath)
      }
      symbolTable.componentMap.get(f.ownerPath) match {
        case Some(t: AadlThread) =>
          for (p <- t.getPorts() if p.identifier == f.entryId && p.direction != ir.Direction.In) {
            return Some(t.path)
          }
          return None()
        case _ => return None()
      }
    }
    var writers: ISZ[Option[IdPath]] = ISZ()
    var fieldsOf: Map[Option[IdPath], ISZ[DInvField]] = Map.empty
    for (df <- fields) {
      val writerOpt = writerOf(df.field)
      if (!fieldsOf.contains(writerOpt)) {
        writers = writers :+ writerOpt
      }
      fieldsOf = fieldsOf + writerOpt ~> (fieldsOf.getOrElse(writerOpt, ISZ()) :+ df)
    }
    // the in ports of Verus-verified Rust components that read a field: their getters count and log a
    // value that breaks its data invariant when built with DINV_CHECKS=on (design section 4.6)
    @pure def diagnosedAt(df: DInvField): ISZ[String] = {
      var ret: ISZ[String] = ISZ()
      if (df.field.kind == StateFieldKind.StateVar) {
        return ret
      }
      for (e <- byComponentEntry.entries if e._2 == df) {
        symbolTable.componentMap.get(e._1._1) match {
          case Some(t: AadlThread) if org.sireum.hamr.codegen.microkit.util.MicrokitUtil.isRusty(t) &&
            StoreUtil.getComponentGenProfile(t.path, store).verusVerified =>
            for (p <- t.getPorts() if p.identifier == e._1._2 && p.direction == ir.Direction.In) {
              ret = ret :+ s"${org.sireum.hamr.codegen.microkit.util.MicrokitUtil.getComponentIdPath(t)}.${p.identifier}"
            }
          case _ =>
        }
      }
      return ret
    }
    var trusted: ISZ[DInvTrust] = ISZ()
    var environmentOpt: Option[DInvTrust] = None()
    for (w <- writers) {
      w match {
        case Some(path) =>
          val reasonOpt: Option[String] = symbolTable.componentMap.get(path) match {
            case Some(t: AadlThread) =>
              if (!org.sireum.hamr.codegen.microkit.util.MicrokitUtil.isRusty(t)) Some("is not implemented in Rust")
              else if (!StoreUtil.getComponentGenProfile(path, store).verusVerified) Some("is implemented in Rust, but its code is not verified by Verus")
              else None()
            case _ => Some("is not a thread")
          }
          reasonOpt match {
            case Some(reason) =>
              trusted = trusted :+ DInvTrust(
                writerOpt = w,
                alias = aliasByPath.getOrElse(path, path(path.lastIndex)),
                reason = reason,
                fields = fieldsOf.get(w).get,
                receiveDiagnostics = for (df <- fieldsOf.get(w).get) yield diagnosedAt(df))
            case _ =>
          }
        case _ =>
          environmentOpt = Some(DInvTrust(
            writerOpt = None(),
            alias = "environment",
            reason = "is an environment input (an in port no component writes)",
            fields = fieldsOf.get(w).get,
            receiveDiagnostics = for (df <- fieldsOf.get(w).get) yield diagnosedAt(df)))
      }
    }

    return SystemDInv(
      fields = fields,
      byComponentEntry = byComponentEntry,
      components = components,
      trusted = trusted ++ environmentOpt.toIS)
  }

  // The environment's marker: every component marker ends in `_holds` (`assumed_<alias>_dinv_holds`,
  // `assumed_<module>_contract_holds`), so no component alias, `environment` included, collides with
  // it (Codex step-6 implementation review, P2).
  val dInvEnvironmentMarker: String = "assumed_dinv_of_environment_inputs"

  // The marker for one trusted D-Inv writer in trusted_assumptions.rs.
  @pure def dInvTrustMarker(dt: DInvTrust): ST = {
    val fieldLines: ISZ[ST] = for (df <- dt.fields) yield st"  *   - ${df.field.fieldName}: D-Inv of ${df.info.aadlTypeName}"
    dt.writerOpt match {
      case Some(path) =>
        return (
          st"""/** TRUSTED -- data invariants written by component `${dt.alias}` (${(path, "::")}), which
              |  * ${dt.reason}, so Verus does not check that it keeps them. The system VCs assume
              |  * them of the values ${dt.alias} writes:
              |${(fieldLines, "\n")}
              |  */
              |pub proof fn assumed_${dt.alias}_dinv_holds() {}""")
      case _ =>
        return (
          st"""/** TRUSTED -- data invariants of the environment's inputs (in ports no component writes).
              |  * The system VCs assume them; every write frame keeps these inputs unchanged, so the
              |  * proof is about a constant environment whose values satisfy them:
              |${(fieldLines, "\n")}
              |  */
              |pub proof fn ${dInvEnvironmentMarker}() {}""")
    }
  }

  // Renders a component GUMBO spec method (developer-defined UIF) as an
  // uninterpreted spec fn for the proof crate.
  @pure def renderUninterpSpecMethod(m: ir.GclSpecMethod,
                                     aadlTypes: AadlTypes,
                                     crustTypeProvider: CRustTypeProvider): ST = {
    def typeNameOf(t: org.sireum.lang.ast.Type.Named): String = {
      val ids: ISZ[String] = for (id <- t.name.ids) yield id.value
      val aadlType = crustTypeProvider.getRepresentativeType(aadlTypes.getTypeByPath(ids))
      return crustTypeProvider.getTypeNameProvider(aadlType).qualifiedRustName
    }
    val params: ISZ[ST] =
      for (p <- m.sig.params) yield st"${p.id.value}: ${typeNameOf(p.tipe.asInstanceOf[org.sireum.lang.ast.Type.Named])}"
    return (
      st"""/** GUMBO spec method ${m.sig.id.value}: its semantics are defined by a
          |  * developer-supplied function in the component crate; the system proof
          |  * treats it as uninterpreted (sound for any interpretation, including
          |  * the developer's actual definition).
          |  */
          |pub uninterp spec fn ${m.sig.id.value}(${(params, ", ")}) -> ${typeNameOf(m.sig.returnType.asInstanceOf[org.sireum.lang.ast.Type.Named])};""")
  }

  @strictpure def paramDecl(p: GumboXRustUtil.GGParam): ST =
    if (p.isOptional) st"${p.name}: Option<${p.langType}>" else st"${p.name}: ${p.langType}"

  @pure def renderSpecFn(doc: ST, fnName: String, params: ISZ[GumboXRustUtil.GGParam], body: ST): ST = {
    val sig: ST =
      if (params.isEmpty) st"pub open spec fn $fnName() -> bool"
      else
        st"""pub open spec fn $fnName(
            |  ${(for (p <- params) yield paramDecl(p), ",\n")}) -> bool"""
    return (
      st"""$doc
          |$sig
          |{
          |  $body
          |}""")
  }

  // Rewrites one GUMBO clause expression for the proof crate: GumboX param
  // collection (ports/state vars become typed parameters) + Verus rendering.
  // `isCaseAssume` marks a compute case's assume: its call site binds (pre, post), so a
  // state variable named there without In(..) must become the pre-state parameter, as it
  // is in the component's own Verus contract (`old(self).x`).
  @pure def renderContractClause(exp: org.sireum.lang.ast.Exp,
                                 thread: AadlThread,
                                 stateVars: ISZ[ir.GclStateVar],
                                 context: SlangExpUtil.Context.Type,
                                 aadlTypes: AadlTypes,
                                 crustTypeProvider: CRustTypeProvider,
                                 store: Store,
                                 reporter: Reporter,
                                 isCaseAssume: B): (ISZ[GumboXRustUtil.GGParam], ST) = {
    val gg = GumboXRustUtil.rewriteToExpX(exp = exp, thread = thread, types = aadlTypes, stateVars = stateVars,
      slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store), crustTypeProvider = crustTypeProvider,
      bareStateVarsArePreState = isCaseAssume)
    // identity substitutions so port/state-var references render as the spec fn's
    // parameter names rather than the component-method style `self.x`/`old(self).x`.
    // The rendered expression is "timeless": the pre/post distinction is encoded in
    // the parameter identity (`api_` in-ports and `In_` state vars carry pre-state
    // values; out-ports and bare state vars carry post-state values), so
    // `inRequires` is always F -- the VC proof fns select `pre.<field>` /
    // `post.<field>` arguments per parameter kind at the call site.
    var substitutions: Map[String, String] = Map.empty
    for (p <- gg.params.elements) {
      substitutions = substitutions + p.name ~> p.name
    }
    val rexp = SlangExpUtil.rewriteExpH(
      rexp = gg.exp,
      owner = thread.classifier,
      optComponent = Some(thread),
      context = context,
      substitutions = substitutions,
      inRequires = F,
      inEnsures = F,
      target = TargetLanguage.verus,
      tp = crustTypeProvider,
      aadlTypes = aadlTypes,
      store = store,
      reporter = reporter)
    return (GumboXRustUtil.sortParams(gg.params.elements), rexp)
  }

  // Builds the copied contract spec fns for every thread with a GUMBO subclause:
  // initialize guarantees, compute assumes/guarantees, compute cases (a case
  // with an assume renders as the implication `assume ==> guarantee`, matching the
  // component's verified contract), and integration clauses (port invariants the
  // component-level verification discharges at every entrypoint exit / relies on
  // at every dispatch -- I-Guar/I-Assm): guarantees join the component's
  // postcondition and the initial state, assumes join its precondition.
  @pure def buildComponentContracts(symbolTable: SymbolTable,
                                    aadlTypes: AadlTypes,
                                    resolvedComponentAliasMap: Map[String, IdPath],
                                    crustTypeProvider: CRustTypeProvider,
                                    options: HamrCli.CodegenOption,
                                    store: Store,
                                    reporter: Reporter): ISZ[ComponentContracts] = {
    val compNames = componentNames(resolvedComponentAliasMap, symbolTable)

    var result: ISZ[ComponentContracts] = ISZ()
    for (t <- symbolTable.getThreads()) {
      WriteFrameBuilder.getGclInfoOpt(t.path, symbolTable) match {
        case Some(info) =>
          val stateVars = info.annex.state
          var fns: ISZ[ContractFn] = ISZ()

          // the component's GUMBO subclause functions, referenced by its clauses
          var methodFns: ISZ[ST] = ISZ()
          for (m <- info.annex.methods) {
            m match {
              case g: ir.GclBodyMethod =>
                methodFns = methodFns :+ GumboRustUtil.processGumboBodyMethod(
                  m = g,
                  owner = t.classifier,
                  optComponent = Some(t),
                  isLibraryMethod = F,
                  target = TargetLanguage.verus,
                  options = options,
                  aadlTypes = aadlTypes,
                  tp = crustTypeProvider,
                  gclSymbolTable = info.gclSymbolTable,
                  store = store,
                  reporter = reporter).prettyST
              case g: ir.GclSpecMethod =>
                methodFns = methodFns :+ renderUninterpSpecMethod(g, aadlTypes, crustTypeProvider)
            }
          }

          info.annex.initializes match {
            case Some(init) =>
              for (g <- init.guarantees) {
                val (params, body) = renderContractClause(exp = g.exp, thread = t, stateVars = stateVars, context = SlangExpUtil.Context.initialize_clause, aadlTypes = aadlTypes, crustTypeProvider = crustTypeProvider, store = store, reporter = reporter, isCaseAssume = F)
                val fnName = GumboXRustUtil.getInitializeGuaranteeMethodName(g.id)
                fns = fns :+ ContractFn(
                  fnName = fnName,
                  kind = ContractFnKind.InitializeGuarantee,
                  clauseId = g.id,
                  params = params,
                  fnST = renderSpecFn(
                    doc = st"""/** initialize guarantee ${g.id}
                              |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                              |  */""",
                    fnName = fnName, params = params, body = body))
              }
            case _ =>
          }

          info.annex.compute match {
            case Some(compute) =>
              for (g <- compute.assumes) {
                val (params, body) = renderContractClause(exp = g.exp, thread = t, stateVars = stateVars, context = SlangExpUtil.Context.compute_clause, aadlTypes = aadlTypes, crustTypeProvider = crustTypeProvider, store = store, reporter = reporter, isCaseAssume = F)
                val fnName = s"compute_spec_${g.id}_assume"
                fns = fns :+ ContractFn(
                  fnName = fnName,
                  kind = ContractFnKind.ComputeAssume,
                  clauseId = g.id,
                  params = params,
                  fnST = renderSpecFn(
                    doc = st"""/** compute assume ${g.id}
                              |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                              |  */""",
                    fnName = fnName, params = params, body = body))
              }
              for (g <- compute.guarantees) {
                val (params, body) = renderContractClause(exp = g.exp, thread = t, stateVars = stateVars, context = SlangExpUtil.Context.compute_clause, aadlTypes = aadlTypes, crustTypeProvider = crustTypeProvider, store = store, reporter = reporter, isCaseAssume = F)
                val fnName = s"compute_spec_${g.id}_guarantee"
                fns = fns :+ ContractFn(
                  fnName = fnName,
                  kind = ContractFnKind.ComputeGuarantee,
                  clauseId = g.id,
                  params = params,
                  fnST = renderSpecFn(
                    doc = st"""/** compute guarantee ${g.id}
                              |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                              |  */""",
                    fnName = fnName, params = params, body = body))
              }
              for (c <- compute.cases) {
                val (guarParams, guarBody) = renderContractClause(exp = c.guarantees, thread = t, stateVars = stateVars, context = SlangExpUtil.Context.compute_clause, aadlTypes = aadlTypes, crustTypeProvider = crustTypeProvider, store = store, reporter = reporter, isCaseAssume = F)
                val fnName = s"compute_case_${c.id}"
                val (params, body): (ISZ[GumboXRustUtil.GGParam], ST) = c.assumes match {
                  case Some(assm) =>
                    val (assmParams, assmBody) = renderContractClause(exp = assm, thread = t, stateVars = stateVars, context = SlangExpUtil.Context.compute_clause, aadlTypes = aadlTypes, crustTypeProvider = crustTypeProvider, store = store, reporter = reporter, isCaseAssume = T)
                    val combined = GumboXRustUtil.sortParams(
                      (Set.empty[GumboXRustUtil.GGParam] ++ assmParams ++ guarParams).elements)
                    (combined, st"""($assmBody)
                                   |==> ($guarBody)""")
                  case _ => (guarParams, guarBody)
                }
                fns = fns :+ ContractFn(
                  fnName = fnName,
                  kind = ContractFnKind.ComputeCase,
                  clauseId = c.id,
                  params = params,
                  fnST = renderSpecFn(
                    doc = st"""/** compute case ${c.id}
                              |  ${GumboRustUtil.processDescriptor(c.descriptor, "*   ")}
                              |  */""",
                    fnName = fnName, params = params, body = body))
              }
            case _ =>
          }

          // integration clauses: each refers to exactly one port (resolver-enforced;
          // in port => assume, out port => guarantee), so the port itself is the spec
          // fn's single parameter and the clause comes resolved from integrationMap.
          // Rendering uses the compute_clause context rather than
          // integration_constraint: the component-side integration fns live in the
          // bridge/api crate so subclause function calls there are
          // crate::component-qualified, whereas the proof crate copies subclause
          // functions into the component's module, so component-local rendering is
          // wanted. The bare port reference renders as the parameter name via the
          // substitution map (it is not an `api.<port>` access, so the GumboX param
          // collection of renderContractClause does not apply).
          for (port <- t.getPorts()) {
            info.gclSymbolTable.integrationMap.get(port) match {
              case Some(spec) =>
                val param = GumboXRustUtil.portToParam(port, crustTypeProvider)
                // event / event-data ports carry an optional payload: bare references
                // in the clause denote the payload, so they unwrap the Option, and the
                // whole constraint is vacuously true when no event is present (the
                // GUMBOX I-Assm/I-Guar guard, mirrored here for the copied spec fn).
                val isOpt = isPortOptional(port)
                val portRef: String = if (isOpt) st"${param.name}.unwrap()".render else param.name
                val substitutions: Map[String, String] = Map.empty[String, String] + port.identifier ~> portRef
                val rawBody = SlangExpUtil.rewriteExpH(
                  rexp = spec.exp,
                  owner = t.classifier,
                  optComponent = Some(t),
                  context = SlangExpUtil.Context.compute_clause,
                  substitutions = substitutions,
                  inRequires = F,
                  inEnsures = F,
                  target = TargetLanguage.verus,
                  tp = crustTypeProvider,
                  aadlTypes = aadlTypes,
                  store = store,
                  reporter = reporter)
                val body: ST = if (isOpt) st"(${param.name}.is_some()) ==> ($rawBody)" else rawBody
                val params = ISZ[GumboXRustUtil.GGParam](param)
                spec match {
                  case a: ir.GclAssume =>
                    val fnName = s"integration_spec_${a.id}_assume"
                    fns = fns :+ ContractFn(
                      fnName = fnName,
                      kind = ContractFnKind.IntegrationAssume,
                      clauseId = a.id,
                      params = params,
                      fnST = renderSpecFn(
                        doc = st"""/** integration assume ${a.id} (I-Assm, incoming port ${port.identifier})
                                  |  ${GumboRustUtil.processDescriptor(a.descriptor, "*   ")}
                                  |  */""",
                        fnName = fnName, params = params, body = body))
                  case g: ir.GclGuarantee =>
                    val fnName = s"integration_spec_${g.id}_guarantee"
                    fns = fns :+ ContractFn(
                      fnName = fnName,
                      kind = ContractFnKind.IntegrationGuarantee,
                      clauseId = g.id,
                      params = params,
                      fnST = renderSpecFn(
                        doc = st"""/** integration guarantee ${g.id} (I-Guar, outgoing port ${port.identifier})
                                  |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                                  |  */""",
                        fnName = fnName, params = params, body = body))
                  case _ =>
                }
              case _ =>
            }
          }

          if (fns.nonEmpty) {
            result = result :+ ComponentContracts(
              componentPath = t.path,
              moduleName = compNames.getOrElse(t.path, t.identifier),
              methodFns = methodFns,
              fns = fns)
          }
        case _ =>
      }
    }
    return result
  }

  // Renders crates/sys_proof/src/contracts.rs -- per-component modules holding the
  // copied contract spec fns (VerusProofSketch.md "Copied Component Contracts").
  @pure def genContractsRs(contracts: ISZ[ComponentContracts]): ST = {
    var modules: ISZ[ST] = ISZ()
    for (cc <- contracts) {
      val methodsOpt: Option[ST] =
        if (cc.methodFns.isEmpty) None()
        else Some(
          st"""// ---- GUMBO subclause functions ----
              |
              |${(cc.methodFns, "\n\n")}
              |""")
      modules = modules :+
        st"""// -- ${(cc.componentPath, ".")} --
            |pub mod ${cc.moduleName} {
            |  use super::*;
            |
            |  $methodsOpt
            |  ${(for (f <- cc.fns) yield f.fnST, "\n\n")}
            |}"""
    }

    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Copies of the component GUMBO contracts for system-level verification.
          |//! The originals live in the component crates, which this crate cannot
          |//! depend on (they are staticlibs); both are generated from the same
          |//! GUMBO source, so they are identical by construction (TCB item T3).
          |
          |#![allow(non_snake_case)]
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |verus! {
          |
          |${(modules, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // One bound place assertion of one property, rendered as a spec fn over
  // `SystemState` (VerusProofSketch.md "System Assertions"). `placeName` keys the
  // fn for the VC proof fns (an unbound place has no fn; its premises/conclusions
  // render as literal `true`, design D5).
  @datatype class AssertionFn(val placeName: String,
                              val pointName: String,
                              val fnName: String,
                              val fnST: ST)

  // Builds the system-level GUMBO fns (e.g. sysProp_*) from the root system's
  // subclause, rendered as Verus spec fns by the same machinery the component
  // crates use. Property-independent: shared by all of a composition's properties.
  @pure def buildSysFns(symbolTable: SymbolTable,
                        aadlTypes: AadlTypes,
                        options: HamrCli.CodegenOption,
                        crustTypeProvider: CRustTypeProvider,
                        store: Store,
                        reporter: Reporter): ISZ[ST] = {
    val rootSystem = symbolTable.rootSystem

    var sysFns: ISZ[ST] = ISZ()
    GumboRustUtil.getGumboSubclauseOpt(rootSystem.path, symbolTable) match {
      case Some(subclauseInfo) =>
        for (m <- subclauseInfo.annex.methods) {
          m match {
            case g: ir.GclBodyMethod =>
              sysFns = sysFns :+ GumboRustUtil.processGumboBodyMethod(
                m = g,
                owner = rootSystem.classifier,
                optComponent = None(),
                isLibraryMethod = F,
                target = TargetLanguage.verus,
                options = options,
                aadlTypes = aadlTypes,
                tp = crustTypeProvider,
                gclSymbolTable = subclauseInfo.gclSymbolTable,
                store = store,
                reporter = reporter).prettyST
            case _ =>
              reporter.warn(None(), toolName,
                "Spec methods in system-level GUMBO subclauses are not yet supported")
          }
        }
      case _ =>
    }
    return sysFns
  }

  // Builds one property's place-assertion spec fns from its resolved decoration
  // (place -> binding, from ScheduleNextRel.decorate). The binding expressions
  // reference port/state-var aliases, substituted with `st.<field>` via the
  // SystemStateMap. Fn names are property-qualified
  // (`sys_assert_<property>_<place>`) so each property's assertions live in
  // their own module without collisions.
  @pure def buildPropertyAssertions(propertyId: String,
                                    decoration: Map[ScheduleNextRel.PlaceId, ir.GclPropertyBinding],
                                    ssm: SystemStateMap,
                                    symbolTable: SymbolTable,
                                    aadlTypes: AadlTypes,
                                    crustTypeProvider: CRustTypeProvider,
                                    store: Store,
                                    reporter: Reporter): ISZ[AssertionFn] = {
    val rootSystem = symbolTable.rootSystem

    // composition alias -> st.<field>
    var substitutions: Map[String, String] = Map.empty
    for (e <- ssm.byAlias.entries) {
      substitutions = substitutions + e._1 ~> s"st.${e._2.fieldName}"
    }

    var assertionFns: ISZ[AssertionFn] = ISZ()
    for (e <- decoration.entries) {
      val placeId = e._1
      val b = e._2
      val body = SlangExpUtil.rewriteExpH(
        rexp = b.exp,
        owner = rootSystem.classifier,
        optComponent = Some(rootSystem),
        context = SlangExpUtil.Context.compute_clause,
        substitutions = substitutions,
        inRequires = F,
        inEnsures = F,
        target = TargetLanguage.verus,
        tp = crustTypeProvider,
        aadlTypes = aadlTypes,
        store = store,
        reporter = reporter)
      val pointName = b.point.prettyST.render
      val fnName = s"sys_assert_${propertyId}_${placeId.name}"
      assertionFns = assertionFns :+ AssertionFn(
        placeName = placeId.name,
        pointName = pointName,
        fnName = fnName,
        fnST =
          st"""/** property $propertyId, bound '$pointName' (place ${placeId.name})
              |  ${GumboRustUtil.processDescriptor(b.descriptor, "*   ")}
              |  */
              |pub open spec fn $fnName(st: SystemState) -> bool
              |{
              |  $body
              |}""")
    }
    return assertionFns
  }

  // One component's write frames (VerusProofSketch.md "Write Frames"). The global
  // frame asserts `pre.f == post.f` for every SystemState field NOT in the
  // component's write set (out ports + state variables, resolved through the field
  // map so a written out port frames nothing but its own channel). The local frame
  // is `true` -- the component may modify anything in its own scope -- matching the
  // Isabelle instantiation `lFrame := (λ_ _. True)`, which trivially satisfies
  // `wf_WriteFrame_LocalExec`.
  @datatype class WriteFrameFn(val componentPath: IdPath,
                               val componentAlias: String,
                               val globalFnName: String,
                               val localFnName: String,
                               val writeFields: ISZ[String],
                               val framedFields: ISZ[String],
                               val fnST: ST)

  @pure def componentAliasRev(resolvedComponentAliasMap: Map[String, IdPath]): Map[IdPath, String] = {
    var compAliasRev: Map[IdPath, String] = Map.empty
    for (e <- resolvedComponentAliasMap.entries) {
      if (!compAliasRev.contains(e._2)) {
        compAliasRev = compAliasRev + e._2 ~> e._1
      }
    }
    return compAliasRev
  }

  /** A thread, for allocateComponentNames: its path, identifier, component id path (`sub_sprodp_prod`) and the
    * entries (out ports, state variables) it writes, each of which gets an action function */
  @datatype class NamedThread(val path: IdPath,
                              val identifier: String,
                              val idPath: String,
                              val writes: ISZ[String])

  /** The names generated from a thread's name n: n itself (its contract module), its fire predicate, write frames,
    * actions (`n_action_<entry>`, see buildActions) and trusted records */
  @pure def derivedNames(n: String, writes: ISZ[String]): ISZ[String] = {
    return ISZ[String](n, s"${n}_fire", s"${n}_global_write_frame", s"${n}_local_write_frame",
      s"assumed_${n}_contract_holds", s"assumed_${n}_dinv_holds") ++ (for (w <- writes) yield s"${n}_action_$w")
  }

  @strictpure def allFree(names: ISZ[String], taken: Set[String]): B =
    ops.ISZOps(names).forall((n: String) => !taken.contains(n))

  /** Each thread's name in the system proof: its alias (from aliases); else its identifier, unless another thread
    * without an alias has that identifier or a name generated from it (derivedNames) is already taken, in which
    * case its component id path, with a numeric suffix until none of the names generated from it is taken. The
    * names generated from the aliases are taken first, so a thread without an alias shares no generated name with
    * another thread; the aliases, a composition's own names, are kept even should theirs overlap (plan step 31). */
  @pure def allocateComponentNames(aliases: Map[IdPath, String], threads: ISZ[NamedThread]): Map[IdPath, String] = {
    var names: Map[IdPath, String] = aliases
    var taken: Set[String] = Set.empty[String] ++ aliases.values
    for (t <- threads) {
      aliases.get(t.path) match {
        case Some(n) => taken = taken ++ derivedNames(n, t.writes)
        case _ =>
      }
    }
    var idCount: Map[String, Z] = Map.empty
    for (t <- threads if !aliases.contains(t.path)) {
      idCount = idCount + t.identifier ~> (idCount.getOrElse(t.identifier, z"0") + 1)
    }
    for (t <- threads if !aliases.contains(t.path)) {
      val name: String =
        if (idCount.get(t.identifier) == Some(z"1") && allFree(derivedNames(t.identifier, t.writes), taken)) {
          t.identifier
        } else {
          var cand = t.idPath
          var i = 2
          while (!allFree(derivedNames(cand, t.writes), taken)) {
            cand = s"${t.idPath}_$i"
            i = i + 1
          }
          cand
        }
      taken = taken ++ derivedNames(name, t.writes)
      names = names + t.path ~> name
    }
    return names
  }

  /** Each thread's name in the system proof, for its contract module, write frames, actions, fire predicate,
    * trusted records and integration VCs (allocateComponentNames): the root system's component alias of it, else
    * its identifier or, when that would share a generated name with another thread, its component id path. The
    * resolver stores the root system's component aliases only, so a subsystem's thread has no alias here, and its
    * identifier may be the name of one of the root's aliases (plan step 31). */
  @pure def componentNames(resolvedComponentAliasMap: Map[String, IdPath], symbolTable: SymbolTable): Map[IdPath, String] = {
    val threads: ISZ[NamedThread] =
      for (t <- symbolTable.getThreads()) yield NamedThread(
        path = t.path,
        identifier = t.identifier,
        idPath = org.sireum.hamr.codegen.microkit.util.MicrokitUtil.getComponentIdPath(t),
        writes = writtenEntries(t, symbolTable))
    return allocateComponentNames(componentAliasRev(resolvedComponentAliasMap), threads)
  }

  /** the entries a thread writes, as buildActions names its actions: its out ports, then its state variables */
  @pure def writtenEntries(t: AadlThread, symbolTable: SymbolTable): ISZ[String] = {
    val ws = WriteFrameBuilder.computeWriteSet(t, symbolTable)
    return (for (p <- ws.outPorts) yield p.identifier) ++ (for (sv <- ws.stateVars) yield sv.name)
  }

  @pure def buildWriteFrames(ssm: SystemStateMap,
                             resolvedComponentAliasMap: Map[String, IdPath],
                             symbolTable: SymbolTable): ISZ[WriteFrameFn] = {
    val compNames = componentNames(resolvedComponentAliasMap, symbolTable)

    var result: ISZ[WriteFrameFn] = ISZ()
    for (t <- symbolTable.getThreads()) {
      val ws = WriteFrameBuilder.computeWriteSet(t, symbolTable)
      var writeFieldNames: Set[String] = Set.empty
      var writeFields: ISZ[String] = ISZ()
      for (p <- ws.outPorts) {
        ssm.byComponentEntry.get((t.path, p.identifier)) match {
          case Some(f) =>
            writeFieldNames = writeFieldNames + f.fieldName
            writeFields = writeFields :+ f.fieldName
          case _ =>
        }
      }
      for (sv <- ws.stateVars) {
        ssm.byComponentEntry.get((t.path, sv.name)) match {
          case Some(f) =>
            writeFieldNames = writeFieldNames + f.fieldName
            writeFields = writeFields :+ f.fieldName
          case _ =>
        }
      }

      val framed = ssm.fields.filter(f => !writeFieldNames.contains(f.fieldName))
      val alias = compNames.getOrElse(t.path, t.identifier)
      val globalFnName = s"${alias}_global_write_frame"
      val localFnName = s"${alias}_local_write_frame"

      val clauses: ISZ[ST] = for (f <- framed) yield st"pre.${f.fieldName} == post.${f.fieldName}"
      val globalBody: ST = if (clauses.isEmpty) st"true" else st"${(clauses, "\n&& ")}"

      val fnST: ST =
        st"""/** ${ops.StringOps(alias).toUpper} writes: ${if (writeFields.isEmpty) "nothing" else st"${(writeFields, ", ")}".render}.
            |  * Everything else must be unchanged.
            |  */
            |pub open spec fn $globalFnName(pre: SystemState, post: SystemState) -> bool
            |{
            |  $globalBody
            |}
            |
            |/** ${ops.StringOps(alias).toUpper} local write frame: the component may modify anything in its
            |  * own scope (Isabelle `lFrame := (λ_ _. True)`).
            |  */
            |pub open spec fn $localFnName(pre: SystemState, post: SystemState) -> bool
            |{
            |  true
            |}"""

      result = result :+ WriteFrameFn(
        componentPath = t.path,
        componentAlias = alias,
        globalFnName = globalFnName,
        localFnName = localFnName,
        writeFields = writeFields,
        framedFields = for (f <- framed) yield f.fieldName,
        fnST = fnST)
    }
    return result
  }

  // Renders crates/sys_proof/src/write_frames.rs.
  @pure def genWriteFramesRs(frames: ISZ[WriteFrameFn]): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Write frames -- per component, the global frame constrains every
          |//! SystemState field outside the component's write set to be unchanged
          |//! across its firing; the local frame is `true`.
          |
          |#![allow(non_snake_case)]
          |
          |use vstd::prelude::*;
          |
          |use crate::system_state::SystemState;
          |
          |verus! {
          |
          |${(for (f <- frames) yield f.fnST, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Renders src/assertions.rs: the system-level GUMBO functions (sysProp_*)
  // shared by every property's assertion fns.
  @pure def genSysFnsRs(sysFns: ISZ[ST]): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! System-level GUMBO functions (e.g. sysProp_*) called by the
          |//! properties' place-assertion spec functions.
          |
          |#![allow(non_snake_case)]
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |use crate::system_state::SystemState;
          |
          |verus! {
          |
          |${(sysFns, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Renders src/assertions_<property>.rs: one property's bound place assertions.
  @pure def genPropertyAssertionsRs(propertyId: String, assertionFns: ISZ[AssertionFn]): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Place-assertion spec functions of property `$propertyId` -- one per
          |//! point its decoration binds (unbound points carry `true`, design D5).
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_imports)]
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |use crate::assertions::*;
          |use crate::system_state::SystemState;
          |
          |verus! {
          |
          |${(for (a <- assertionFns) yield a.fnST, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // The three sequential VC files (VerusProofSketch.md "Proof Functions by VC Kind").
  @datatype class SequentialVCFns(val vcInitRs: ST,
                                  val vcSequentialRs: ST,
                                  val vcPostPreRs: ST)

  // Renders the assertion calls for a set of places on the given state variable; a
  // place without an assertion contributes a literal `true` (trivial VCs are
  // emitted for uniformity and auditability, design D5).
  @pure def assertCalls(placeIds: ISZ[ScheduleNextRel.PlaceId],
                        assertByPlace: Map[String, AssertionFn],
                        stName: String): ISZ[ST] = {
    var calls: ISZ[ST] = ISZ()
    for (pid <- placeIds) {
      assertByPlace.get(pid.name) match {
        case Some(a) => calls = calls :+ st"${a.fnName}($stName)"
        case _ => calls = calls :+ st"true /* ${pid.name} has no assertion */"
      }
    }
    return calls
  }

  // Renders a call of a copied contract spec fn, selecting the pre- or post-state
  // argument per parameter kind: `api_` in-ports and `In_` state vars carry
  // pre-state values; out-ports and bare state vars carry post-state values.
  @pure def contractCall(moduleName: String,
                         f: ContractFn,
                         componentPath: IdPath,
                         ssm: SystemStateMap,
                         preName: String,
                         postName: String,
                         reporter: Reporter): ST = {
    var args: ISZ[ST] = ISZ()
    for (p <- f.params) {
      // event / event-data ports are optional (Option<T>) params; the corresponding
      // SystemState field is also Option<T> (see StateField.isOptional), so the field
      // is passed through as-is. Integration-constraint fn bodies are guard-wrapped
      // (None => true) at their definition; compute/initialize clauses guard via the
      // user's HasEvent(...) predicates.
      val stateName: String =
        if (p.isInPort || p.kind == GumboXRustUtil.SymbolKind.StateVarPre) preName
        else postName
      ssm.byComponentEntry.get((componentPath, p.originName)) match {
        case Some(field) => args = args :+ st"$stateName.${field.fieldName}"
        case _ =>
          reporter.error(None(), toolName,
            st"Could not resolve '${p.originName}' of ${(componentPath, ".")} to a SystemState field".render)
      }
    }
    return st"$moduleName::${f.fnName}(${(args, ", ")})"
  }

  @pure def renderProofFn(doc: ST,
                          fnName: String,
                          paramsDecl: String,
                          requiresClauses: ISZ[ST],
                          ensuresClauses: ISZ[ST],
                          // reveal(..) of the opaque wrappers the premises' D-Invs reach (plan step 26):
                          // a VC that needs a nested clause sees it as before the wrappers
                          reveals: ISZ[ST]): ST = {
    val ens: ISZ[ST] = if (ensuresClauses.isEmpty) ISZ(st"true /* no assertions at out-places */") else ensuresClauses
    val proofBody: ST =
      if (reveals.isEmpty) st"{}"
      else
        st"""{
            |  ${(reveals, "\n")}
            |}"""
    val body: ST =
      if (requiresClauses.isEmpty)
        st"""pub proof fn $fnName($paramsDecl)
            |  ensures
            |    ${(ens, ",\n")},
            |$proofBody"""
      else
        st"""pub proof fn $fnName($paramsDecl)
            |  requires
            |    ${(requiresClauses, ",\n")},
            |  ensures
            |    ${(ens, ",\n")},
            |$proofBody"""
    return st"""$doc
               |$body"""
  }

  @strictpure def placeNames(placeIds: ISZ[ScheduleNextRel.PlaceId]): ST =
    st"${(for (p <- placeIds) yield p.name, ", ")}"

  // Serializes one property's sequential VCs (Init-State, Pre-Assert, Next-Assert
  // task/skip, Post-Pre) to empty-body proof fns (but for the reveals of opaque nested D-Invs,
  // plan step 26); Verus checks
  // `requires ==> ensures` via SMT. Premises/conclusions are reconstructed from
  // the same model elements the generator used (same iteration order), keyed by
  // `VC.source`; independence VCs (NonBlocking/Preservation/Commutativity) are
  // serialized separately. Proof fns are named by the firing occurrence's id
  // (its occurrence label, or its alias when it fires once) -- unique by the
  // resolver's multi-firing label lint, so no disambiguation suffix is needed.
  // `dInv` adds the data invariants (plan step 6; see SystemDInv): every D-Inv field to
  // Init-State, and a covered component's D-Inv assumes (pre) and guarantees (post) to its
  // Next-Assert, next to its integration clauses.
  @pure def genSequentialVCs(propertyId: String,
                             vcs: ISZ[VC],
                             nextRel: ScheduleNextRel.NextRelResult,
                             ssm: SystemStateMap,
                             contracts: ISZ[ComponentContracts],
                             frames: ISZ[WriteFrameFn],
                             assertionFns: ISZ[AssertionFn],
                             resolvedComponentAliasMap: Map[String, IdPath],
                             dInv: SystemDInv,
                             reporter: Reporter): SequentialVCFns = {
    var assertByPlace: Map[String, AssertionFn] = Map.empty
    for (a <- assertionFns) {
      assertByPlace = assertByPlace + a.placeName ~> a
    }
    var contractsByPath: Map[IdPath, ComponentContracts] = Map.empty
    for (cc <- contracts) {
      contractsByPath = contractsByPath + cc.componentPath ~> cc
    }
    var framesByPath: Map[IdPath, WriteFrameFn] = Map.empty
    for (fr <- frames) {
      framesByPath = framesByPath + fr.componentPath ~> fr
    }

    def occurrenceOf(t: ScheduleNextRel.Transition, transIdx: Z): String = {
      if (t.inPlaces.nonEmpty) {
        nextRel.activationMap.get(t.inPlaces(0)) match {
          case Some(compRef) => return ScheduleNextRel.occurrenceId(compRef)
          case _ =>
        }
      }
      return s"t$transIdx"
    }

    // Contract projection (mirrors VCGenerator.coversTransition): the property
    // uses a component's contract iff it binds one of the component's
    // out-places; otherwise (taskPre, taskPost) := (true, true) -- the
    // Pre-Assert is trivial and the Next-Assert is frame-only.
    def coversTransition(t: ScheduleNextRel.Transition): B = {
      for (p <- t.outPlaces) {
        if (assertByPlace.contains(p.name)) {
          return T
        }
      }
      return F
    }

    def componentPathOf(vc: VC): IdPath = {
      return vcComponentPath(vc, resolvedComponentAliasMap)
    }

    var initFns: ISZ[ST] = ISZ()
    var seqFns: ISZ[ST] = ISZ()
    var postPreFns: ISZ[ST] = ISZ()
    // whether a VC of the file reveals opaque nested D-Invs, for its header (plan step 26)
    var initRevealed: B = F
    var seqRevealed: B = F

    for (i <- z"0" until vcs.size) {
      val vc = vcs(i)
      vc.kind match {

        case VCKind.InitState =>
          var req: ISZ[ST] = ISZ()
          for (cc <- contracts) {
            for (f <- cc.fns) {
              if (f.kind == ContractFnKind.InitializeGuarantee || f.kind == ContractFnKind.IntegrationGuarantee) {
                req = req :+ contractCall(cc.moduleName, f, cc.componentPath, ssm, "st", "st", reporter)
              }
            }
          }
          // initialize has no preconditions: every channel's and state variable's D-Inv holds
          // after it (an environment input's is trusted; see trusted_assumptions.rs)
          for (df <- dInv.fields) {
            req = req :+ dInvCall(df, "st")
          }
          val ens = assertCalls(ISZ(nextRel.startPlace), assertByPlace, "st")
          val initDInvNote: String = if (dInv.fields.nonEmpty) " + data invariants" else ""
          val initReveals = revealsOf(dInv.fields)
          initRevealed = initRevealed || initReveals.nonEmpty
          initFns = initFns :+ renderProofFn(
            doc = st"/** VC[$i]: Init-State -- all initialize + integration guarantees$initDInvNote |- ${nextRel.startPlace.name} */",
            fnName = "vc_init_state",
            paramsDecl = "st: SystemState",
            requiresClauses = req,
            ensuresClauses = ens,
            reveals = initReveals)

        case VCKind.PreAssert =>
          val transIdx = vc.source.transitionIdx.get
          val t = nextRel.transitions(transIdx)
          val compPath = componentPathOf(vc)
          val alias: String = framesByPath.get(compPath) match {
            case Some(fr) => fr.componentAlias
            case _ => "unknown"
          }
          val preCovered = coversTransition(t)
          var ens: ISZ[ST] = ISZ()
          var hasIntegrationAssume: B = F
          if (preCovered) {
            contractsByPath.get(compPath) match {
              case Some(cc) =>
                for (f <- cc.fns) {
                  // Integration assumes are NOT re-proven here: they are assumed at the
                  // consumer's Next-Assert premises and discharged once per connection
                  // by the IntegrationVC (vc_integration.rs). Only compute assumes
                  // remain as Pre-Assert obligations.
                  if (f.kind == ContractFnKind.ComputeAssume) {
                    ens = ens :+ contractCall(cc.moduleName, f, compPath, ssm, "st", "st", reporter)
                  }
                  if (f.kind == ContractFnKind.IntegrationAssume) {
                    hasIntegrationAssume = T
                  }
                }
              case _ =>
            }
          }
          val aliasU = ops.StringOps(alias).toUpper
          // When the component has integration assumes, the sequent's obligations are the
          // compute assumes ONLY; call out that the integration assumes are intentionally
          // absent (discharged per-connection in vc_integration.rs) so an auditor does not
          // read the omission as a gap.
          val preDoc: ST =
            if (!preCovered)
              st"/** VC[$i]: Pre-Assert -- trivial: this property does not use $aliasU's contract (no bound out-place; contract projection) */"
            else if (hasIntegrationAssume)
              st"""/** VC[$i]: Pre-Assert -- ${placeNames(t.inPlaces)} |- $aliasU compute assumes.
                  |  * $aliasU's integration assumes are not obligations here; they are discharged
                  |  * per-connection in vc_integration.rs (upstream guarantee => assume). */"""
            else
              st"/** VC[$i]: Pre-Assert -- ${placeNames(t.inPlaces)} |- $aliasU compute assumes */"
          seqFns = seqFns :+ renderProofFn(
            doc = preDoc,
            fnName = s"vc_pre_assert_${occurrenceOf(t, transIdx)}",
            paramsDecl = "st: SystemState",
            requiresClauses = assertCalls(t.inPlaces, assertByPlace, "st"),
            ensuresClauses = ens,
            reveals = ISZ())

        case VCKind.NextAssertTask =>
          val transIdx = vc.source.transitionIdx.get
          val t = nextRel.transitions(transIdx)
          val compPath = componentPathOf(vc)
          val alias: String = framesByPath.get(compPath) match {
            case Some(fr) => fr.componentAlias
            case _ => "unknown"
          }
          var req = assertCalls(t.inPlaces, assertByPlace, "pre")
          framesByPath.get(compPath) match {
            case Some(fr) =>
              req = req :+ st"${fr.localFnName}(pre, post)"
              req = req :+ st"${fr.globalFnName}(pre, post)"
            case _ =>
              reporter.error(None(), toolName,
                st"No write frame for component ${(compPath, ".")}".render)
          }
          var hasIntegrationGuarantee: B = F
          var hasIntegrationAssume: B = F
          var hasDInv: B = F
          var taskDInv: ISZ[DInvField] = ISZ()
          if (coversTransition(t)) {
            contractsByPath.get(compPath) match {
              case Some(cc) =>
                for (f <- cc.fns) {
                  // Integration assumes are ASSUMED here (Next-Assert premises): the
                  // component may rely on its in-port constraints when it dispatches;
                  // producer/consumer compatibility is discharged once per connection
                  // by the IntegrationVC. Integration assume params are in-ports, so
                  // contractCall selects their pre-state value.
                  if (f.kind == ContractFnKind.ComputeGuarantee || f.kind == ContractFnKind.ComputeCase ||
                    f.kind == ContractFnKind.IntegrationGuarantee || f.kind == ContractFnKind.IntegrationAssume) {
                    req = req :+ contractCall(cc.moduleName, f, compPath, ssm, "pre", "post", reporter)
                    if (f.kind == ContractFnKind.IntegrationGuarantee) {
                      hasIntegrationGuarantee = T
                    }
                    if (f.kind == ContractFnKind.IntegrationAssume) {
                      hasIntegrationAssume = T
                    }
                  }
                }
              case _ =>
            }
            // the data invariants, like the integration clauses: assumed at entry, established
            // at exit (only where the property covers the component: the guarantees hold only
            // when its preconditions did)
            dInv.components.get(compPath) match {
              case Some(cd) =>
                for (df <- cd.assumes) {
                  req = req :+ dInvCall(df, "pre")
                }
                for (df <- cd.guarantees) {
                  req = req :+ dInvCall(df, "post")
                }
                hasDInv = cd.assumes.nonEmpty || cd.guarantees.nonEmpty
                taskDInv = cd.assumes ++ cd.guarantees
                seqRevealed = seqRevealed || revealsOf(taskDInv).nonEmpty
              case _ =>
            }
          }
          val aliasU = ops.StringOps(alias).toUpper
          // Integration clauses also enter the premises. List each present kind in the
          // sequent, and note where its validity is discharged: guarantees by the firing
          // component's own contract proof, assumes per-connection by vc_integration.rs.
          val gNote: Option[ST] = if (hasIntegrationGuarantee) Some(st" + $aliasU's integration guarantees") else None()
          val aNote: Option[ST] = if (hasIntegrationAssume) Some(st" + $aliasU's integration assumes") else None()
          val dNote: Option[ST] = if (hasDInv) Some(st" + $aliasU's data invariants") else None()
          val dischargeOpt: Option[ST] =
            if (hasIntegrationGuarantee && hasIntegrationAssume)
              Some(st"The integration guarantees hold by $aliasU's own contract proof (its component crate); the integration assumes are discharged per-connection in vc_integration.rs (upstream guarantee => assume).")
            else if (hasIntegrationGuarantee)
              Some(st"The integration guarantees hold by $aliasU's own contract proof (its component crate).")
            else if (hasIntegrationAssume)
              Some(st"The integration assumes are discharged per-connection in vc_integration.rs (upstream guarantee => assume).")
            else None()
          val dInvDischargeOpt: Option[ST] =
            if (hasDInv) Some(st"The data invariants at post hold by $aliasU's contract (or are trusted, see trusted_assumptions.rs); those at pre are assumed, as the integration assumes are, each upstream writer establishing them.")
            else None()
          val sequent = st"VC[$i]: Next-Assert (task) -- ${placeNames(t.inPlaces)} + frames + $aliasU postcondition$gNote$aNote$dNote |- ${placeNames(t.outPlaces)}"
          val nextAssertDoc: ST = (dischargeOpt, dInvDischargeOpt) match {
            case (Some(d), Some(dd)) =>
              st"""/** $sequent.
                  |  * $d
                  |  * $dd */"""
            case (Some(d), _) =>
              st"""/** $sequent.
                  |  * $d */"""
            case (_, Some(dd)) =>
              st"""/** $sequent.
                  |  * $dd */"""
            case _ => st"/** $sequent */"
          }
          seqFns = seqFns :+ renderProofFn(
            doc = nextAssertDoc,
            fnName = s"vc_next_assert_task_${occurrenceOf(t, transIdx)}",
            paramsDecl = "pre: SystemState, post: SystemState",
            requiresClauses = req,
            ensuresClauses = assertCalls(t.outPlaces, assertByPlace, "post"),
            reveals = revealsOf(taskDInv))

        case VCKind.NextAssertSkip =>
          val transIdx = vc.source.transitionIdx.get
          val t = nextRel.transitions(transIdx)
          seqFns = seqFns :+ renderProofFn(
            doc = st"/** VC[$i]: Next-Assert (control point) -- ${placeNames(t.inPlaces)} |- ${placeNames(t.outPlaces)} (state unchanged) */",
            fnName = s"vc_next_assert_skip_t$transIdx",
            paramsDecl = "st: SystemState",
            requiresClauses = assertCalls(t.inPlaces, assertByPlace, "st"),
            ensuresClauses = assertCalls(t.outPlaces, assertByPlace, "st"),
            reveals = ISZ())

        case VCKind.PostPre =>
          postPreFns = postPreFns :+ renderProofFn(
            doc = st"/** VC[$i]: Post-Pre -- ${nextRel.endPlace.name} |- ${nextRel.startPlace.name} (hyperperiod loop invariant) */",
            fnName = "vc_post_pre",
            paramsDecl = "st: SystemState",
            requiresClauses = assertCalls(ISZ(nextRel.endPlace), assertByPlace, "st"),
            ensuresClauses = assertCalls(ISZ(nextRel.startPlace), assertByPlace, "st"),
            reveals = ISZ())

        case _ => // NonBlocking / Preservation / Commutativity are serialized separately
      }
    }

    return SequentialVCFns(
      vcInitRs = vcFile(desc = s"Property $propertyId -- Init-State VC: the initial state (all initialize + integration guarantees) satisfies the START assertion.", propertyId = propertyId, fns = initFns, revealed = initRevealed),
      vcSequentialRs = vcFile(desc = s"Property $propertyId -- Pre-Assert and Next-Assert VCs for every schema transition.", propertyId = propertyId, fns = seqFns, revealed = seqRevealed),
      vcPostPreRs = vcFile(desc = s"Property $propertyId -- Post-Pre VC: the END assertion implies the START assertion across hyperperiod boundaries.", propertyId = propertyId, fns = postPreFns, revealed = F))
  }

  // Renders src/vc_integration.rs: one empty-body proof fn per IntegrationVC (but for the reveals
  // of opaque nested D-Invs, plan step 26).
  // A connection carries a single value, so the proof fn takes one `wire`
  // parameter (the connection's data type) and states
  //   [sender's I-Guar(wire) ==>] receiver's I-Assm(wire)
  // by passing `wire` to both copied integration spec fns (each of which takes
  // its port as the sole parameter); the source out-port and destination in-port
  // share the connection's data type, so a single `wire` types both calls. When
  // the sender declares no integration guarantee the requires clause is omitted
  // (premise `true`). Property- and schedule-independent -- emitted once per
  // composition crate, like the Commutativity VCs.
  // When the carried type has a data invariant, its D-Inv (the guard, for an event data
  // port) is a premise too (plan step 6): the producer establishes it of every value it
  // sends, so a receiver assume the D-Inv implies discharges without a sender guarantee.
  @pure def genIntegrationVCs(ivcs: ISZ[IntegrationVC],
                              resolvedComponentAliasMap: Map[String, IdPath],
                              symbolTable: SymbolTable,
                              crustTypeProvider: CRustTypeProvider,
                              dInv: SystemDInv): ST = {
    val compNames = componentNames(resolvedComponentAliasMap, symbolTable)
    def moduleOf(path: IdPath): String = {
      return compNames.getOrElse(path, symbolTable.getThreadById(path).identifier)
    }
    var usedNames: Set[String] = Set.empty
    // whether a VC reveals opaque nested D-Invs, for the file's header (plan step 26)
    var integrationRevealed: B = F
    def uniqueName(base: String): String = {
      var cand = base
      var n: Z = 1
      while (usedNames.contains(cand)) {
        cand = s"${base}_$n"
        n = n + 1
      }
      usedNames = usedNames + cand
      return cand
    }
    var fns: ISZ[ST] = ISZ()
    for (i <- z"0" until ivcs.size) {
      val ivc = ivcs(i)
      val srcMod = moduleOf(ivc.srcCompPath)
      val dstMod = moduleOf(ivc.dstCompPath)
      // the connection's carried value; event/event-data ports carry an optional
      // payload, so the wire (and both copied integration spec fns) are Option<T>.
      val wireType = rustFieldType(isPortOptional(ivc.dstPort), GumboXRustUtil.portToParam(ivc.dstPort, crustTypeProvider).langType.render)
      val dInvOpt: Option[DInvField] = dInv.byComponentEntry.get((ivc.dstCompPath, ivc.dstPort.identifier))
      val dInvRequires: ISZ[ST] = dInvOpt match {
        case Some(df) => ISZ(dInvApply(df, "wire"))
        case _ => ISZ()
      }
      integrationRevealed = integrationRevealed || revealsOf(dInvOpt.toIS).nonEmpty
      val requiresClauses: ISZ[ST] = ivc.srcGuaranteeId match {
        case Some(gid) => dInvRequires :+ st"$srcMod::integration_spec_${gid}_guarantee(wire)"
        case _ => dInvRequires
      }
      val premiseDoc: ST = (ivc.srcGuaranteeId, dInvOpt) match {
        case (Some(gid), Some(df)) => st"the D-Inv of ${df.info.aadlTypeName} and $srcMod.${ivc.srcPort.identifier}'s I-Guar `$gid`"
        case (Some(gid), _) => st"$srcMod.${ivc.srcPort.identifier}'s I-Guar `$gid`"
        case (_, Some(df)) => st"the D-Inv of ${df.info.aadlTypeName} (sender declares no integration guarantee)"
        case _ => st"`true` (sender declares no integration guarantee)"
      }
      fns = fns :+ renderProofFn(
        doc =
          st"""/** VC[$i]: Integration -- connection ${ivc.connName}: $premiseDoc
              |  * implies $dstMod.${ivc.dstPort.identifier}'s I-Assm `${ivc.dstAssumeId}`, over
              |  * the value the connection carries. Discharges when the sender's
              |  * guarantee is at least as strong as the receiver's assume. */""",
        fnName = uniqueName(s"vc_integration_${srcMod}_${ivc.srcPort.identifier}_to_${dstMod}_${ivc.dstPort.identifier}"),
        paramsDecl = st"wire: $wireType".render,
        requiresClauses = requiresClauses,
        ensuresClauses = ISZ(st"$dstMod::integration_spec_${ivc.dstAssumeId}_assume(wire)"),
        reveals = revealsOf(dInvOpt.toIS))
    }
    val docHeader =
      st"""//! Integration-constraint VCs, one per connected port pair whose
          |//! destination in-port has an integration assume. Each states that the
          |//! sender's integration guarantee on the source out-port (or `true`, when
          |//! the sender declares none) implies the receiver's integration assume on
          |//! the destination in-port, over the value the connection carries. Static
          |//! (schedule- and property-independent) -- shared by the whole composition."""
    // No integration constraints in the model -> no obligations. Emit an explicit
    // note instead of an empty `verus!` block so the (otherwise puzzling) empty
    // module reads as intentional.
    if (fns.isEmpty) {
      return (
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |$docHeader
            |//!
            |//! This model declares no integration constraints, so there are no
            |//! integration VCs to discharge.
            |""")
    }
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |$docHeader
          |${bodyNote(integrationRevealed)}
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_variables)]
          |#![allow(unused_imports)]
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |use crate::contracts::*;
          |
          |verus! {
          |
          |${(fns, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // The generated VC files' note on the proof fns' bodies: empty, or (plan step 26) only the
  // reveals of the opaque nested D-Invs their premises reach
  @pure def bodyNote(revealed: B): ST = {
    if (revealed) {
      return (
        st"""//! Each proof fn's body is empty or only reveals the opaque nested D-Invs (data_inv's
            |//! D_Inv_Nested_*) its premises reach: Verus discharges `requires ==> ensures` via SMT; add
            |//! proof hints in the body if a VC does not discharge.""")
    }
    return (
      st"""//! Each proof fn has an empty body: Verus discharges `requires ==> ensures`
          |//! via SMT; add proof hints in the body if a VC does not discharge.""")
  }

  @pure def vcFile(desc: String, propertyId: String, fns: ISZ[ST], revealed: B): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! $desc
          |${bodyNote(revealed)}
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_variables)]
          |#![allow(unused_imports)]
          |
          |use vstd::prelude::*;
          |
          |use crate::assertions::*;
          |use crate::${propertyId}::assertions::*;
          |use crate::contracts::*;
          |use crate::system_state::SystemState;
          |use crate::write_frames::*;
          |
          |verus! {
          |
          |${(fns, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Resolves a VC's firing component to its thread path via the schedule alias map.
  @pure def vcComponentPath(vc: VC, resolvedComponentAliasMap: Map[String, IdPath]): IdPath = {
    vc.source.componentOpt match {
      case Some(name) =>
        if (name.name.isEmpty) {
          return name.name
        }
        return resolvedComponentAliasMap.getOrElse(name.name(name.name.lastIndex), name.name)
      case _ => return ISZ()
    }
  }

  // One component's uninterpreted action abstraction (VerusProofSketch.md
  // "Commutativity VC"): one uninterpreted spec fn per written field, taking the
  // component's read scope (its state variables, in ports, and own out ports'
  // pass-through values, all pre-state), plus a `<alias>_fire(pre, post)` predicate
  // stating that every written field is determined by the read scope and everything
  // else is framed. Used ONLY by Commutativity VCs: `execIndependent` is a state
  // equality, which relational contracts and frames can never establish -- but for
  // any interpretation of the action fns, two interleavings agree by congruence
  // when the pair's write sets are disjoint from each other's write sets and read
  // scopes (Bernstein's conditions). Soundness rests on the real actions being one
  // such interpretation (wf_System_ChState_In/Out plus the task-state analogue --
  // see FormalizationIssues.md SS1 in the hamr-system-reasoning-prototype repo).
  @datatype class ActionFns(val componentPath: IdPath,
                            val componentAlias: String,
                            val fireFnName: String,
                            val fnST: ST)

  @pure def buildActions(ssm: SystemStateMap,
                         frames: ISZ[WriteFrameFn],
                         symbolTable: SymbolTable,
                         crustTypeProvider: CRustTypeProvider,
                         reporter: Reporter): ISZ[ActionFns] = {
    var framesByPath: Map[IdPath, WriteFrameFn] = Map.empty
    for (fr <- frames) {
      framesByPath = framesByPath + fr.componentPath ~> fr
    }

    var result: ISZ[ActionFns] = ISZ()
    for (t <- symbolTable.getThreads()) {
      val frameOpt = framesByPath.get(t.path)
      if (frameOpt.nonEmpty) {
        val frame = frameOpt.get
        val alias = frame.componentAlias
        val ws = WriteFrameBuilder.computeWriteSet(t, symbolTable)

        // read scope, deterministic order: state vars, in ports, own out ports
        var readScope: ISZ[(String, StateField)] = ISZ()
        for (sv <- ws.stateVars) {
          ssm.byComponentEntry.get((t.path, sv.name)) match {
            case Some(f) => readScope = readScope :+ ((sv.name, f))
            case _ =>
          }
        }
        for (p <- t.getPorts()) {
          if (p.direction == ir.Direction.In) {
            ssm.byComponentEntry.get((t.path, p.identifier)) match {
              case Some(f) => readScope = readScope :+ ((p.identifier, f))
              case _ =>
            }
          }
        }
        for (p <- ws.outPorts) {
          ssm.byComponentEntry.get((t.path, p.identifier)) match {
            case Some(f) => readScope = readScope :+ ((p.identifier, f))
            case _ =>
          }
        }

        var writes: ISZ[(String, StateField)] = ISZ()
        for (p <- ws.outPorts) {
          ssm.byComponentEntry.get((t.path, p.identifier)) match {
            case Some(f) => writes = writes :+ ((p.identifier, f))
            case _ =>
          }
        }
        for (sv <- ws.stateVars) {
          ssm.byComponentEntry.get((t.path, sv.name)) match {
            case Some(f) => writes = writes :+ ((sv.name, f))
            case _ =>
          }
        }

        var uninterpFns: ISZ[ST] = ISZ()
        var fireClauses: ISZ[ST] = ISZ()
        for (w <- writes) {
          val actionFnName = s"${alias}_action_${w._1}"
          val paramDecls: ISZ[ST] =
            for (r <- readScope) yield st"${r._1}: ${rustFieldType(r._2.isOptional, crustTypeProvider.getTypeNameProvider(r._2.aadlType).qualifiedRustName)}"
          val wRet = rustFieldType(w._2.isOptional, crustTypeProvider.getTypeNameProvider(w._2.aadlType).qualifiedRustName)
          uninterpFns = uninterpFns :+
            st"pub uninterp spec fn $actionFnName(${(paramDecls, ", ")}) -> $wRet;"
          fireClauses = fireClauses :+
            st"post.${w._2.fieldName} == $actionFnName(${(for (r <- readScope) yield st"pre.${r._2.fieldName}", ", ")})"
        }
        fireClauses = fireClauses :+ st"${frame.globalFnName}(pre, post)"

        val fireFnName = s"${alias}_fire"
        val fnST: ST =
          st"""// -- ${(t.path, ".")} --
              |
              |${(uninterpFns, "\n")}
              |
              |/** "${ops.StringOps(alias).toUpper} fires": every written field is determined by the read scope;
              |  * everything else is framed.
              |  */
              |pub open spec fn $fireFnName(pre: SystemState, post: SystemState) -> bool
              |{
              |  ${(fireClauses, "\n&& ")}
              |}"""

        result = result :+ ActionFns(
          componentPath = t.path,
          componentAlias = alias,
          fireFnName = fireFnName,
          fnST = fnST)
      }
    }
    return result
  }

  // Renders crates/sys_proof/src/actions.rs.
  @pure def genActionsRs(actions: ISZ[ActionFns]): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Uninterpreted component action abstractions, used ONLY by the
          |//! Commutativity VCs. Verus proves those VCs for ALL interpretations of
          |//! the action fns; the real component behaviors are one interpretation
          |//! (components only write their declared out ports/state, and outputs
          |//! depend only on the read scope), so a discharged Commutativity VC
          |//! establishes the Isabelle `execIndependent` obligation.
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_variables)]
          |
          |use data::*;
          |use vstd::prelude::*;
          |
          |use crate::system_state::SystemState;
          |use crate::write_frames::*;
          |
          |verus! {
          |
          |${(for (a <- actions) yield a.fnST, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Serializes one property's non-disabling VCs -- pre-assertions preservation and
  // post-assertions preservation -- which together with Commutativity form the
  // independence proof. Both over-approximate the firing component's actual action
  // by its global write frame (sound: the real action satisfies the frame).
  // Commutativity is property-independent and serialized once per composition by
  // `genCommutativityVCs`.
  @pure def genPropertyIndependenceVCs(propertyId: String,
                                       vcs: ISZ[VC],
                                       nextRel: ScheduleNextRel.NextRelResult,
                                       frames: ISZ[WriteFrameFn],
                                       assertionFns: ISZ[AssertionFn],
                                       resolvedComponentAliasMap: Map[String, IdPath],
                                       reporter: Reporter): ST = {
    var assertByPlace: Map[String, AssertionFn] = Map.empty
    for (a <- assertionFns) {
      assertByPlace = assertByPlace + a.placeName ~> a
    }
    var framesByPath: Map[IdPath, WriteFrameFn] = Map.empty
    for (fr <- frames) {
      framesByPath = framesByPath + fr.componentPath ~> fr
    }

    def transitionPathOpt(t: ScheduleNextRel.Transition): Option[IdPath] = {
      if (t.inPlaces.isEmpty) {
        return None()
      }
      nextRel.activationMap.get(t.inPlaces(0)) match {
        case Some(compRef) =>
          if (compRef.component.name.isEmpty) {
            return Some(compRef.component.name)
          }
          return Some(resolvedComponentAliasMap.getOrElse(
            compRef.component.name(compRef.component.name.lastIndex), compRef.component.name))
        case _ => return None()
      }
    }

    def aliasOf(path: IdPath): String = {
      framesByPath.get(path) match {
        case Some(fr) => return fr.componentAlias
        case _ => return "unknown"
      }
    }

    def transLabel(t: ScheduleNextRel.Transition, idx: Z): String = {
      transitionPathOpt(t) match {
        case Some(p) => return aliasOf(p)
        case _ => return s"t$idx"
      }
    }

    var usedNames: Set[String] = Set.empty
    def uniqueName(base: String, vcIdx: Z): String = {
      var cand = base
      if (usedNames.contains(cand)) {
        cand = s"${base}_vc$vcIdx"
      }
      usedNames = usedNames + cand
      return cand
    }

    // identifies the firing member of a directed NonBlocking/Preservation VC; when
    // both members belong to the same component, the generator's emission order
    // (t1-fires first) breaks the tie
    var dirCount: Map[(Z, Z, VCKind.Type), Z] = Map.empty
    def firingIsFirst(vc: VC, pair: (Z, Z), p1Opt: Option[IdPath], p2Opt: Option[IdPath]): B = {
      val firingPath = vcComponentPath(vc, resolvedComponentAliasMap)
      if (p1Opt == Some(firingPath) && p2Opt == Some(firingPath)) {
        val k = (pair._1, pair._2, vc.kind)
        val n = dirCount.getOrElse(k, z"0")
        dirCount = dirCount + k ~> (n + 1)
        return n == z"0"
      }
      return p1Opt == Some(firingPath)
    }

    var fns: ISZ[ST] = ISZ()
    for (i <- z"0" until vcs.size) {
      val vc = vcs(i)
      vc.kind match {

        case VCKind.NonBlocking =>
          val pair = vc.source.mhipPairOpt.get
          val t1 = nextRel.transitions(pair._1)
          val t2 = nextRel.transitions(pair._2)
          val p1Opt = transitionPathOpt(t1)
          val p2Opt = transitionPathOpt(t2)
          val isFirst = firingIsFirst(vc, pair, p1Opt, p2Opt)
          val firingPath: IdPath = if (isFirst) p1Opt.get else p2Opt.get
          val other: ScheduleNextRel.Transition = if (isFirst) t2 else t1
          val otherIdx: Z = if (isFirst) pair._2 else pair._1
          val firingAlias = aliasOf(firingPath)
          val otherLabel = transLabel(other, otherIdx)
          var req = assertCalls(t1.inPlaces, assertByPlace, "pre") ++ assertCalls(t2.inPlaces, assertByPlace, "pre")
          req = req :+ st"${framesByPath.get(firingPath).get.globalFnName}(pre, post)"
          fns = fns :+ renderProofFn(
            doc = st"/** VC[$i]: Pre-Assertions Preservation -- ${ops.StringOps(firingAlias).toUpper} firing does not disable ${ops.StringOps(otherLabel).toUpper} (preserves its pre-assertions; MHIP pair t${pair._1}/t${pair._2}) */",
            fnName = uniqueName(s"vc_pre_assertions_preservation_${firingAlias}_$otherLabel", i),
            paramsDecl = "pre: SystemState, post: SystemState",
            requiresClauses = req,
            ensuresClauses = assertCalls(other.inPlaces, assertByPlace, "post"),
            reveals = ISZ())

        case VCKind.Preservation =>
          val pair = vc.source.mhipPairOpt.get
          val t1 = nextRel.transitions(pair._1)
          val t2 = nextRel.transitions(pair._2)
          val p1Opt = transitionPathOpt(t1)
          val p2Opt = transitionPathOpt(t2)
          val isFirst = firingIsFirst(vc, pair, p1Opt, p2Opt)
          val firingPath: IdPath = if (isFirst) p1Opt.get else p2Opt.get
          val firing: ScheduleNextRel.Transition = if (isFirst) t1 else t2
          val other: ScheduleNextRel.Transition = if (isFirst) t2 else t1
          val otherIdx: Z = if (isFirst) pair._2 else pair._1
          val firingAlias = aliasOf(firingPath)
          val otherLabel = transLabel(other, otherIdx)
          var req = assertCalls(firing.inPlaces, assertByPlace, "pre") ++ assertCalls(other.outPlaces, assertByPlace, "pre")
          req = req :+ st"${framesByPath.get(firingPath).get.globalFnName}(pre, post)"
          fns = fns :+ renderProofFn(
            doc = st"/** VC[$i]: Post-Assertions Preservation -- ${ops.StringOps(firingAlias).toUpper} firing preserves ${ops.StringOps(otherLabel).toUpper}'s post-assertions (MHIP pair t${pair._1}/t${pair._2}) */",
            fnName = uniqueName(s"vc_post_assertions_preservation_${firingAlias}_$otherLabel", i),
            paramsDecl = "pre: SystemState, post: SystemState",
            requiresClauses = req,
            ensuresClauses = assertCalls(other.outPlaces, assertByPlace, "post"),
            reveals = ISZ())

        case _ => // sequential VCs are serialized by genSequentialVCs; Commutativity by genCommutativityVCs
      }
    }

    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Property $propertyId -- non-disabling VCs, part of the independence proof,
          |//! for every MHIP transition pair (per direction whose firing member is a
          |//! component): pre-assertions preservation (the firing does not disable another
          |//! transition -- its pre-assertions still hold) and post-assertions preservation
          |//! (the firing preserves another transition's established post-assertions).
          |//! Together with the property-independent Commutativity VCs, these establish
          |//! that concurrently-enabled transitions do not interfere.
          |//! Each proof fn has an empty body: Verus discharges `requires ==> ensures`
          |//! via SMT; add proof hints in the body if a VC does not discharge.
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_variables)]
          |#![allow(unused_imports)]
          |
          |use vstd::prelude::*;
          |
          |use crate::assertions::*;
          |use crate::${propertyId}::assertions::*;
          |use crate::system_state::SystemState;
          |use crate::write_frames::*;
          |
          |verus! {
          |
          |${(fns, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Serializes the Commutativity VCs (execIndependent), once per composition --
  // they mention no assertions, so they are shared by all properties.
  // Commutativity quantifies both interleavings via the `_fire` predicates and
  // concludes state equality.
  @pure def genCommutativityVCs(vcs: ISZ[VC],
                                nextRel: ScheduleNextRel.NextRelResult,
                                actions: ISZ[ActionFns],
                                resolvedComponentAliasMap: Map[String, IdPath],
                                reporter: Reporter): ST = {
    var actionsByPath: Map[IdPath, ActionFns] = Map.empty
    for (a <- actions) {
      actionsByPath = actionsByPath + a.componentPath ~> a
    }

    def transitionPathOpt(t: ScheduleNextRel.Transition): Option[IdPath] = {
      if (t.inPlaces.isEmpty) {
        return None()
      }
      nextRel.activationMap.get(t.inPlaces(0)) match {
        case Some(compRef) =>
          if (compRef.component.name.isEmpty) {
            return Some(compRef.component.name)
          }
          return Some(resolvedComponentAliasMap.getOrElse(
            compRef.component.name(compRef.component.name.lastIndex), compRef.component.name))
        case _ => return None()
      }
    }

    var usedNames: Set[String] = Set.empty
    def uniqueName(base: String, vcIdx: Z): String = {
      var cand = base
      if (usedNames.contains(cand)) {
        cand = s"${base}_vc$vcIdx"
      }
      usedNames = usedNames + cand
      return cand
    }

    var fns: ISZ[ST] = ISZ()
    for (i <- z"0" until vcs.size) {
      val vc = vcs(i)
      vc.kind match {
        case VCKind.Commutativity =>
          val pair = vc.source.mhipPairOpt.get
          val t1 = nextRel.transitions(pair._1)
          val t2 = nextRel.transitions(pair._2)
          (transitionPathOpt(t1), transitionPathOpt(t2)) match {
            case (Some(path1), Some(path2)) =>
              (actionsByPath.get(path1), actionsByPath.get(path2)) match {
                case (Some(a1), Some(a2)) =>
                  var req: ISZ[ST] = ISZ()
                  req = req :+ st"${a1.fireFnName}(st, mid_a)"
                  req = req :+ st"${a2.fireFnName}(mid_a, post_a)"
                  req = req :+ st"${a2.fireFnName}(st, mid_b)"
                  req = req :+ st"${a1.fireFnName}(mid_b, post_b)"
                  fns = fns :+ renderProofFn(
                    doc =
                      st"""/** VC[$i]: Commutativity (execIndependent) -- firing ${ops.StringOps(a1.componentAlias).toUpper} then ${ops.StringOps(a2.componentAlias).toUpper}
                          |  * yields the same state as ${ops.StringOps(a2.componentAlias).toUpper} then ${ops.StringOps(a1.componentAlias).toUpper} (MHIP pair t${pair._1}/t${pair._2}).
                          |  * Discharges by congruence when the write sets are disjoint from each
                          |  * other's write sets and read scopes. */""",
                    fnName = uniqueName(s"vc_commutativity_${a1.componentAlias}_${a2.componentAlias}", i),
                    paramsDecl = "st: SystemState, mid_a: SystemState, post_a: SystemState, mid_b: SystemState, post_b: SystemState",
                    requiresClauses = req,
                    ensuresClauses = ISZ(st"post_a == post_b"),
                    reveals = ISZ())
                case _ =>
                  reporter.error(None(), toolName,
                    s"Missing action abstraction for Commutativity VC[$i]")
              }
            case _ =>
              reporter.error(None(), toolName,
                s"Commutativity VC[$i] members must both be component transitions")
          }
        case _ =>
      }
    }

    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |//! Commutativity VCs (execIndependent), one per component-component MHIP
          |//! pair -- part of the independence proof: together with each property's
          |//! non-disabling VCs (pre-/post-assertions preservation), they establish that
          |//! concurrently-enabled transitions do not interfere. These are assertion-free
          |//! state equalities over the action abstractions, so unlike the non-disabling
          |//! VCs they are property-independent and shared by all of the composition's
          |//! properties.
          |//! Each proof fn has an empty body: Verus discharges `requires ==> ensures`
          |//! via SMT; add proof hints in the body if a VC does not discharge.
          |
          |#![allow(non_snake_case)]
          |#![allow(unused_variables)]
          |
          |use vstd::prelude::*;
          |
          |use crate::actions::*;
          |use crate::system_state::SystemState;
          |
          |verus! {
          |
          |${(fns, "\n\n")}
          |
          |} // verus!
          |""")
  }

  // Renders crates/sys_proof_<composition>/src/lib.rs. The proof crate is
  // verification-only -- every fn is a spec or proof fn -- but it follows the
  // workspace's no_std conventions so it builds alongside the other crates.
  // Renders src/<property>/mod.rs -- declares the property folder's submodules
  // (its bound assertions plus the four VC modules). The content is identical for
  // every property; the folder name carries the property identity.
  @pure def genPropertyModRs(): ST = {
    return (
      st"""${CommentTemplate.doNotEditComment_slash}
          |
          |pub mod assertions;
          |pub mod vc_non_disabling;
          |pub mod vc_init;
          |pub mod vc_post_pre;
          |pub mod vc_sequential;
          |""")
  }

  // Shared modules first, then per-property modules in declaration order.
  // `emitTrusted` adds the trusted_assumptions module (present only when some schema
  // component has a trusted, non-Rust GUMBO contract).
  @pure def genLibRs(compositionId: String, propertyModIds: ISZ[String], emitTrusted: B): ST = {
    // each property's assertions + VC modules live in its own folder src/<p>/,
    // declared as a single module here (see genPropertyModRs for the folder's mod.rs)
    var propertyMods: ISZ[ST] = ISZ()
    for (p <- propertyModIds) {
      propertyMods = propertyMods :+ st"""pub mod $p;"""
    }
    var sharedMods: ISZ[ST] = ISZ(
      st"pub mod actions;", st"pub mod assertions;", st"pub mod contracts;",
      st"pub mod system_state;", st"pub mod vc_commutativity;", st"pub mod vc_integration;",
      st"pub mod write_frames;")
    if (emitTrusted) {
      sharedMods = sharedMods :+ st"pub mod trusted_assumptions;"
    }
    return (
      st"""#![cfg_attr(not(test), no_std)]
          |
          |${RustUtil.defaultCrateLevelAttributes}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |//! System-level verification conditions of composition `$compositionId`,
          |//! discharged by Verus -- shared modules (state, contracts, frames,
          |//! actions, commutativity, integration) plus one module group per
          |//! property. See the proof-fn doc comments for the VC indices tying each
          |//! obligation back to the generator output.
          |
          |${(sharedMods, "\n")}
          |
          |${(propertyMods, "\n")}
          |""")
  }

  // Renders crates/sys_proof_<composition>/Cargo.toml. The proof crate depends on
  // `data` (shared AADL types) and `depCrateNames`: data_inv, when the model has data
  // invariants (the premises' predicates) or GUMBO libraries (their spec fns, which the
  // contracts/assertions call, live there since plan step 8) -- but NOT
  // on any component staticlib crate, which is what enforces the modular
  // abstraction boundary (the system proof sees contract copies, never
  // implementations).
  @pure def genSysProofCargoToml(crateName: String, depCrateNames: ISZ[String], store: Store): ST = {
    val libDeps: ISZ[ST] = for (k <- depCrateNames) yield st"""$k = { path = "../$k" }"""
    return (
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |[package]
          |name = "$crateName"
          |version = "0.1.0"
          |edition = "2021"
          |
          |[dependencies]
          |data = { path = "../data" }
          |${(libDeps, "\n")}
          |
          |${RustUtil.verusCargoDependencies(store)}
          |
          |${RustUtil.commonCargoTomlEntries}
          |""")
  }

  // The per-property vc_* submodules (declared by genPropertyModRs) that hold at least
  // one proof fn, in VC order. genSequentialVCs and genPropertyIndependenceVCs render
  // each VC as exactly one proof fn, in the module for its kind, so a module is empty
  // exactly when the property has no VC of its kinds. Verus reports a module with no
  // items as missing ("could not find module ... specified by --verify-module"), so
  // only these modules may be named in a per-property target.
  @pure def vcModulesWithVCs(vcs: ISZ[VC]): ISZ[String] = {
    var hasInit: B = F
    var hasSequential: B = F
    var hasPostPre: B = F
    var hasNonDisabling: B = F
    for (vc <- vcs) {
      vc.kind match {
        case VCKind.InitState => hasInit = T
        case VCKind.PreAssert => hasSequential = T
        case VCKind.NextAssertTask => hasSequential = T
        case VCKind.NextAssertSkip => hasSequential = T
        case VCKind.PostPre => hasPostPre = T
        case VCKind.NonBlocking => hasNonDisabling = T
        case VCKind.Preservation => hasNonDisabling = T
        case VCKind.Commutativity => // crate-level vc_commutativity, not per property
      }
    }
    var ret: ISZ[String] = ISZ()
    if (hasInit) {
      ret = ret :+ "vc_init"
    }
    if (hasSequential) {
      ret = ret :+ "vc_sequential"
    }
    if (hasPostPre) {
      ret = ret :+ "vc_post_pre"
    }
    if (hasNonDisabling) {
      ret = ret :+ "vc_non_disabling"
    }
    return ret
  }

  // Renders crates/sys_proof_<composition>/Makefile. `all` verifies the whole crate
  // (every property plus the shared, property-independent Commutativity VCs) in one
  // `cargo-verus verify`. In addition, one phony target per property (named by its
  // lowercased module id) verifies just that property's generated VCs. A property's
  // proof obligations live entirely in its vc_* submodules (its `assertions` submodule
  // holds only spec fns -- no proof obligations -- so it is not listed).
  // `properties` pairs each property's module id with its non-empty vc_* modules
  // (vcModulesWithVCs); a property with none gets a target that says so.
  //
  // A per-property target uses `cargo-verus focus`, which cargo-verus requires for
  // partial verification (`verify` rejects `--verify-module`). `focus` passes the
  // `--verify-module` flags to this crate only, compiling the dependency crates (vstd,
  // data, data_inv) without verifying them, so no dependency warm-up is
  // needed. It builds under `target/verus-partial`, apart from `verify`'s builds.
  //
  // Each verifying target first removes only this crate's (`crateName`'s) dev-profile
  // artifacts from the build directory it uses: VERUS_FRESH (RustUtil.verusFreshMakeVar)
  // for `all`, VERUS_FRESH_FOCUS for the property targets. Otherwise a repeated run
  // finishes from cargo's cache without verifying or printing a results line.
  //
  // ENV_VARS/CARGO_FLAGS mirror the component crates' Makefile (the proof crate is
  // also no_std and built for aarch64 with build-std).
  //
  // witnessCrates: when the model's data types have witness defaults, the crates that prove them
  // (data, data_inv; GumboVerusInvariants-design.md §4.2a).  `cargo-verus` verifies neither as a
  // dependency, so `all` and every property target first run their `make verus` (target
  // `verify-witnesses`): a partial run checks the witnesses too.  The hyphen keeps the name apart
  // from every property target, whose names are lowercased identifiers (Codex step 2 reviews).
  //
  // dInvTrusted: the writers of data invariants Verus does not verify (plan step 6), announced by
  // the same trust notice.  `all` and every property target with VCs depend on the notice, so a
  // property verified alone announces what it trusts too (Codex step-6 implementation review, P3).
  @pure def genSysProofMakefile(crateName: String, properties: ISZ[(String, ISZ[String])], trusted: ISZ[TrustedComponent],
                                dInvTrusted: ISZ[DInvTrust], witnessCrates: ISZ[String]): ST = {
    val witnessDep: String = if (witnessCrates.nonEmpty) " verify-witnesses" else ""
    // re-surface the trusted contracts and data invariants on `make`/`make all` and on every
    // property target that verifies something, so the assumption is not overlooked
    val hasTrusted: B = trusted.nonEmpty || dInvTrusted.nonEmpty
    val allDeps: String = s"${if (hasTrusted) " trust-notice" else ""}$witnessDep"
    val propTargets: ISZ[ST] =
      for (p <- properties) yield
        if (p._2.isEmpty)
          st"""# property '${p._1}' has no VCs of its own
              |.PHONY: ${p._1}
              |${p._1}:
              |${TAB}@echo 'property ${p._1} has no VCs of its own; `make all` verifies the whole crate'"""
        else
          st"""# verify only property '${p._1}'
              |.PHONY: ${p._1}
              |${p._1}:$allDeps
              |${TAB}$$(VERUS_FRESH_FOCUS)
              |${TAB}$$(ENV_VARS) cargo-verus focus $$(CARGO_VERUS_OPTS) $$(CARGO_FLAGS) -- $$(SMT_OPTS) ${(for (m <- p._2) yield st"--verify-module ${p._1}::$m", " ")}"""

    // the notice's lines (single quotes: no shell/Make expansion needed)
    val trustNoticeLines: ISZ[ST] =
      for (tc <- trusted) yield
        st"${TAB}@echo '  - ${tc.alias} (${(tc.componentPath, ".")}): not Rust; GUMBO contract assumed, not verified by Verus'"
    val dInvNoticeLines: ISZ[ST] =
      for (dt <- dInvTrusted) yield
        if (dt.writerOpt.nonEmpty)
          st"${TAB}@echo '  - data invariants of ${dInvFieldNames(dt.fields)}: written by ${dt.alias}, which ${dt.reason}; assumed'"
        else
          st"${TAB}@echo '  - data invariants of ${dInvFieldNames(dt.fields)}: environment inputs (in ports no component writes); assumed'"
    val contractsNotice: Option[ST] =
      if (trusted.isEmpty) None()
      else Some(
        st"""${TAB}@echo 'WARNING: this system proof TRUSTS ${trusted.size} non-Rust component contract(s) --'
            |${TAB}@echo 'valid only if these are verified by other means (e.g. testing):'
            |${(trustNoticeLines, "\n")}""")
    val dInvNotice: Option[ST] =
      if (dInvTrusted.isEmpty) None()
      else Some(
        st"""${TAB}@echo 'WARNING: this system proof TRUSTS data invariants no Verus-verified component establishes:'
            |${(dInvNoticeLines, "\n")}""")
    val trustNoticeDoc: ST =
      if (dInvTrusted.isEmpty)
        st"""# Announce the non-Rust component contracts this proof trusts (see
            |# TRUSTED_ASSUMPTIONS.md / src/trusted_assumptions.rs). `all` and the property
            |# targets depend on this."""
      else
        st"""# Announce the non-Rust component contracts and the data invariants this proof trusts
            |# (see TRUSTED_ASSUMPTIONS.md / src/trusted_assumptions.rs). `all` and the property
            |# targets depend on this."""
    val trustNoticeTarget: Option[ST] =
      if (hasTrusted)
        Some(
          st"""$trustNoticeDoc
              |.PHONY: trust-notice
              |trust-notice:
              |${(contractsNotice.toIS ++ dInvNotice.toIS, "\n")}""")
      else None()

    // fold the notice target in with the property targets so its absence adds no
    // whitespace (keeps all-Rust proof crates' Makefiles byte-identical)
    val withNotice: ISZ[ST] = trustNoticeTarget match {
      case Some(tn) => propTargets :+ tn
      case _ => propTargets
    }
    val allTargets: ISZ[ST] =
      if (witnessCrates.isEmpty) withNotice
      else withNotice :+
        st"""# the witness defaults of the data types, proved in crates the targets above only compile
            |.PHONY: verify-witnesses
            |verify-witnesses:
            |${(for (c <- witnessCrates) yield st"${TAB}$$(MAKE) -C ../$c verus", "\n")}"""

    return (
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |# `make all` (or `make`) verifies the whole crate -- every property plus the
          |# shared, property-independent Commutativity VCs -- in one `cargo-verus
          |# verify`. `make <property>` runs `cargo-verus focus` on just that
          |# property's generated VCs (those of its vc_init / vc_sequential /
          |# vc_post_pre / vc_non_disabling modules that have any).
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
          |${RustUtil.verusFreshMakeVar(crateName)}
          |
          |# The same for the per-property targets: `cargo-verus focus` builds under
          |# target/verus-partial, apart from `cargo-verus verify`.
          |VERUS_FRESH_FOCUS = $$(ENV_VARS) cargo clean --quiet -p $crateName --profile dev --target-dir target/verus-partial $$(CARGO_FLAGS)
          |
          |# verify the entire crate (every property plus the shared Commutativity VCs)
          |.PHONY: all
          |all:$allDeps
          |${TAB}$$(VERUS_FRESH)
          |${TAB}$$(ENV_VARS) cargo-verus verify $$(CARGO_VERUS_OPTS) $$(CARGO_FLAGS) -- $$(SMT_OPTS)
          |
          |${(allTargets, "\n\n")}
          |
          |.PHONY: clean
          |clean:
          |${TAB}cargo clean
          |""")
  }
}
