// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.gumboc.{GumboCGen, GumboCTypes}
import org.sireum.hamr.codegen.common.symbols.{AadlPort, AadlThread}
import org.sireum.hamr.codegen.common.types.AadlType

/** The C GUMBOX test harness of the ROS 2 C++ nodes (milestone 3, piece 3e, of
  * doc/CppPythonTestingAndMonitoring-design.md; the lifecycle of one trial is the plan's, section "The lifecycle of
  * one trial"): the package-wide `include/<pkg>/gumbox/hamr_gumbox_harness.hpp` (a trial's outcome: result kind,
  * phase, clause, failures, adapter error, identity) and per node `include/<pkg>/test/<node>_gumbox_harness.hpp`
  * (regenerated), whose `Harness` runs one trial on a fresh node under its own `hamr::TestContext`:
  *
  * - `testInitialize()`: the construction (initialize and the release of its outputs), then IEP-Post on the released
  *   outputs and the state;
  * - `testComputePS(trigger, pre)`: CEP-Pre on the candidate, the construction, the candidate state installed through
  *   the test API's `put_<sv>`, the inputs put in port order, the trigger's entry point run (`dispatch_<trigger>`;
  *   periodic: `call_timeTriggered`), the post-state read back (state through `get_<sv>`, event outputs from this
  *   call's captures, data outputs from the harness's last-value store, seeded by the initialization's release), then
  *   CEP-Post on (pre, post);
  * - `testComputeP(trigger, inputs)`: the same on the initialized state (P form): the executed vector is the PS
  *   container with the pre-state the trial observed (Ros2GumboxC's P-form note);
  * - `testComputeJson(trigger, json)`: PS from the container's sergen JSON (milestone 1's codec).
  *
  * A sporadic node's vector must have its trigger's event present and every other trigger's absent (a non-trigger
  * event port's event may be present: it is frozen with the trigger). A predicate the thread does not have (no
  * contracts of that kind) holds.
  *
  * Under the crash supervisor (piece 3g, `hamr_gumbox_supervisor.hpp`) each trial is recorded before it runs (its
  * `Context`, set by runProperty: the property, the case, whether a shrink candidate; the form, the trigger and the
  * vector's replay record), its phase as it goes (construction, pre, call, post, teardown: marked before the node and
  * its context are destroyed) and its completion; nothing is recorded or encoded when no supervisor listens. */
object Ros2GumboxHarness {

  val commonHeaderName: String = "hamr_gumbox_harness.hpp"

  @strictpure def nodeHeaderName(nodeName: String): String = s"${nodeName}_gumbox_harness.hpp"

  /** A port of the containers: its name, kind and C field, and its value's ROS C++ type (none: an event port). */
  @datatype class Port(val name: String, val kind: GumboCGen.Kind.Type, val field: String, val rosType: Option[String])

  /** A state variable: its name, its pre-state and post-state C fields and its ROS C++ type. */
  @datatype class StateVar(val name: String, val preField: String, val postField: String, val rosType: String)

  /** The package-wide header: a trial's outcome. */
  @pure def commonHeader: ST = {
    return st"""// The C GUMBOX test harness's outcome of one trial (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md):
               |// the result kind, the phase, the clause (owner, kind, id) or the component failures or the adapter error, and
               |// the identity a failure keeps while shrinking (3f).  The node harnesses are <pkg>/test/<node>_gumbox_harness.hpp.
               |#ifndef HAMR_GUMBOX_HARNESS_HPP
               |#define HAMR_GUMBOX_HARNESS_HPP
               |
               |#include <string>
               |#include <vector>
               |
               |#include "hamr_gumbox.hpp"
               |#include "hamr_gumbox_ros_adapters.hpp"
               |
               |namespace hamr {
               |namespace gumbox {
               |namespace harness {
               |
               |/// GumboXResult's four and the harness's own three
               |enum class Kind {
               |  Pre_Condition_Unsat,   // the vector does not satisfy CEP-Pre: discarded
               |  Post_Condition_Pass,
               |  Post_Condition_Fail,   // a clause of IEP-Post or CEP-Post is false
               |  Evaluation_Error,      // a predicate could not be evaluated (pre or post phase)
               |  Component_Failure,     // the component failed: construction, a recorded failure, an exception, not dispatched
               |  Adapter_Error,         // a value could not cross between the C GUMBOX and ROS (port, value path, reason)
               |  Harness_Error          // the harness itself: an invalid vector, an unexpected exception
               |};
               |
               |enum class Phase { None, Construction, Initialize, Pre, Call, Post };
               |
               |inline const char *to_string(Kind k) {
               |  switch (k) {
               |    case Kind::Pre_Condition_Unsat: return "Pre_Condition_Unsat";
               |    case Kind::Post_Condition_Pass: return "Post_Condition_Pass";
               |    case Kind::Post_Condition_Fail: return "Post_Condition_Fail";
               |    case Kind::Evaluation_Error: return "Evaluation_Error";
               |    case Kind::Component_Failure: return "Component_Failure";
               |    case Kind::Adapter_Error: return "Adapter_Error";
               |    case Kind::Harness_Error: return "Harness_Error";
               |  }
               |  return "?";
               |}
               |
               |inline const char *to_string(Phase p) {
               |  switch (p) {
               |    case Phase::None: return "none";
               |    case Phase::Construction: return "construction";
               |    case Phase::Initialize: return "initialize";
               |    case Phase::Pre: return "pre";
               |    case Phase::Call: return "call";
               |    case Phase::Post: return "post";
               |  }
               |  return "?";
               |}
               |
               |/// One trial's outcome
               |struct Outcome {
               |  Kind kind = Kind::Harness_Error;
               |  Phase phase = Phase::None;
               |  std::string form;           // "initialize", "P" or "PS"
               |  std::string trigger;        // the entry point the trial ran ("" for initialize)
               |  // a predicate's result (Pre_Condition_Unsat, Post_Condition_Fail, Evaluation_Error)
               |  std::string clauseOwner, clauseKind, clauseId;
               |  Error error = Error::Ok;
               |  // Component_Failure: the failure kind (its identity) and every recorded failure
               |  std::string failureKind;
               |  std::vector<std::string> failures;
               |  // Adapter_Error: the container field, the value path below it and the reason
               |  std::string field, path, reason;
               |  std::string detail;         // in words
               |
               |  bool passed() const { return kind == Kind::Post_Condition_Pass; }
               |  bool discarded() const { return kind == Kind::Pre_Condition_Unsat; }
               |  bool failed() const { return !passed() && !discarded(); }
               |
               |  /// what a failure must keep to be the same failure: the kind, the phase, the entry point, and the clause (owner,
               |  /// kind and id: handlers may reuse an id), or the failure kind, or the adapted field and path
               |  std::string identity() const {
               |    std::string s = std::string(to_string(kind)) + "|" + to_string(phase) + "|" + trigger;
               |    switch (kind) {
               |      case Kind::Pre_Condition_Unsat:
               |      case Kind::Post_Condition_Fail:
               |        return s + "|" + clauseOwner + "|" + clauseKind + "|" + clauseId;
               |      case Kind::Evaluation_Error:
               |        return s + "|" + clauseOwner + "|" + clauseKind + "|" + clauseId + "|" + hamr::gumbox::to_string(error);
               |      case Kind::Component_Failure:
               |        return s + "|" + failureKind;
               |      case Kind::Adapter_Error:
               |        return s + "|" + field + path;
               |      case Kind::Harness_Error:
               |        return s + "|" + reason;
               |      case Kind::Post_Condition_Pass:
               |        return s;
               |    }
               |    return s;
               |  }
               |
               |  std::string describe() const {
               |    std::string s = std::string(to_string(kind)) + " (" + form + (trigger.empty() ? "" : " " + trigger) + ", " +
               |                    to_string(phase) + ")";
               |    return detail.empty() ? s : s + ": " + detail;
               |  }
               |
               |  static Outcome make(Kind k, Phase p) {
               |    Outcome o;
               |    o.kind = k;
               |    o.phase = p;
               |    return o;
               |  }
               |
               |  /// a predicate's result: false is falseKind (Pre_Condition_Unsat or Post_Condition_Fail), an error Evaluation_Error
               |  static Outcome ofResult(const Result &r, Phase p, Kind falseKind) {
               |    Outcome o = make(r.ok() ? (r.holds() ? Kind::Post_Condition_Pass : falseKind) : Kind::Evaluation_Error, p);
               |    o.clauseOwner = hamr::gumbox::clauseOwner(r.clause());
               |    o.clauseKind = hamr::gumbox::clauseKind(r.clause());
               |    o.clauseId = hamr::gumbox::clauseId(r.clause());
               |    o.error = r.error();
               |    o.detail = hamr::gumbox::describe(r);
               |    return o;
               |  }
               |
               |  static Outcome componentFailure(Phase p, const std::string &failureKind, const std::vector<std::string> &failures) {
               |    Outcome o = make(Kind::Component_Failure, p);
               |    o.failureKind = failureKind;
               |    o.failures = failures;
               |    for (const std::string &f : failures) {
               |      o.detail += (o.detail.empty() ? "" : "; ") + f;
               |    }
               |    return o;
               |  }
               |
               |  /// the recorded failures of a call or construction: the first one's text is the identity (the test API's failure
               |  /// texts name the operation and the port, not values), an exception's is "threw"
               |  static Outcome recorded(Phase p, const std::vector<std::string> &failures) {
               |    const std::string &first = failures.front();
               |    const bool threw = first.rfind("entry point threw", 0) == 0;
               |    return componentFailure(p, threw ? "threw" : first, failures);
               |  }
               |
               |  static Outcome adapterError(Phase p, const std::string &field, const hamr::gumbox::ros::AdapterError &e) {
               |    Outcome o = make(Kind::Adapter_Error, p);
               |    o.field = field;
               |    o.path = e.path;
               |    o.reason = e.reason;
               |    o.detail = field + e.path + ": " + e.reason;
               |    return o;
               |  }
               |
               |  static Outcome harnessError(Phase p, const std::string &reason) {
               |    Outcome o = make(Kind::Harness_Error, p);
               |    o.reason = reason;
               |    o.detail = reason;
               |    return o;
               |  }
               |};
               |
               |}  // namespace harness
               |}  // namespace gumbox
               |}  // namespace hamr
               |
               |#endif  // HAMR_GUMBOX_HARNESS_HPP
               |"""
  }

  /** The node's ports and state variables in the containers (None, with why, when the test API cannot drive one). */
  def describeNode(thread: AadlThread, tf: GumboCGen.ThreadFiles, datatypeMap: Map[AadlType, Ros2Datatype],
                   interfacesPkg: String): Either[(ISZ[Port], ISZ[Port], ISZ[StateVar]), String] = {
    val apiPorts: ISZ[String] = for (p <- Generator.generatedPorts(thread)) yield p.identifier
    def rosOf(t: AadlType): Option[String] = {
      Ros2GumboxAdapters.lookup(datatypeMap, t) match {
        case Some(d) => return Some(d.cppType(interfacesPkg))
        case _ => return None()
      }
    }
    var ins = ISZ[Port]()
    var outs = ISZ[Port]()
    var svs = ISZ[StateVar]()
    // the ports in the thread's declaration order (the arrival order an ART dispatch sees)
    for (p <- thread.getPorts()) {
      val arsit = s"api_${p.identifier}"
      for (q <- tf.pre ++ tf.post if q.arsitName == arsit) {
        if (!ops.ISZOps(apiPorts).contains(p.identifier)) {
          return Either.Right(s"its port ${p.identifier} is not in the node's test API")
        }
        val rt: Option[String] = q.valueType match {
          case Some(vt) =>
            rosOf(vt) match {
              case Some(r) => Some(r)
              case _ => return Either.Right(s"its port ${p.identifier}'s type ${vt.name} has no ROS message")
            }
          case _ => None()
        }
        val port = Port(name = p.identifier, kind = q.kind, field = q.cName, rosType = rt)
        if (q.kind == GumboCGen.Kind.InData || q.kind == GumboCGen.Kind.InEventData || q.kind == GumboCGen.Kind.InEvent) {
          ins = ins :+ port
        } else {
          outs = outs :+ port
        }
      }
    }
    for (q <- tf.post if q.kind == GumboCGen.Kind.StateVar) {
      val preField: String = s"In_${GumboCTypes.fieldName(q.arsitName)}"
      val vt = q.valueType.get
      rosOf(vt) match {
        case Some(r) => svs = svs :+ StateVar(name = q.arsitName, preField = preField, postField = q.cName, rosType = r)
        case _ => return Either.Right(s"its state variable ${q.arsitName}'s type ${vt.name} has no ROS message")
      }
    }
    return Either.Left((ins, outs, svs))
  }

  /** an input's put: an event's when present, an event-data payload's when present, a data port's always */
  @pure def putInput(p: Port): ST = {
    if (p.kind == GumboCGen.Kind.InEvent) {
      return st"""if (pre.${p.field}_present) {
                 |  a.put_${p.name}();
                 |}"""
    }
    val body =
      st"""${p.rosType.get} m{};
          |ra::AdapterError e;
          |if (!ra::to_ros(pre.${p.field}, &m, &e)) {
          |  o = Outcome::adapterError(Phase::Pre, "api_${p.name}", e);
          |  return false;
          |}
          |a.put_${p.name}(m);"""
    if (p.kind == GumboCGen.Kind.InData) {
      return st"""{
                 |  $body
                 |}"""
    }
    return st"""if (pre.${p.field}_present) {
               |  $body
               |}"""
  }

  /** an output's or state variable's read into the post-state */
  @pure def readOutput(p: Port): ST = {
    if (p.kind == GumboCGen.Kind.OutEvent) {
      return st"post.${p.field}_present = !a.captured_${p.name}().empty();"
    }
    if (p.kind == GumboCGen.Kind.OutEventData) {
      return st"""{
                 |  const auto c = a.captured_${p.name}();
                 |  post.${p.field}_present = !c.empty();
                 |  ra::AdapterError e;
                 |  if (!c.empty() && !ra::from_ros(c.back(), &post.${p.field}, &e)) {
                 |    o = Outcome::adapterError(phase, "api_${p.name}", e);
                 |    return false;
                 |  }
                 |}"""
    }
    return st"""{
               |  const auto c = a.captured_${p.name}();
               |  if (!c.empty()) {
               |    last_${p.name}_ = c.back();
               |  }
               |  if (!last_${p.name}_) {
               |    o = Outcome::componentFailure(phase, "the data output ${p.name} was never written",
               |                                  {"the data output ${p.name} was never written (it has no value for the post-state)"});
               |    return false;
               |  }
               |  ra::AdapterError e;
               |  if (!ra::from_ros(*last_${p.name}_, &post.${p.field}, &e)) {
               |    o = Outcome::adapterError(phase, "api_${p.name}", e);
               |    return false;
               |  }
               |}"""
  }

  /** The node's harness header (model and contract: its replay identity, Ros2GumboxReplay). */
  @pure def nodeHeader(pkgName: String, node: Ros2GumboxC.Node, sporadic: B, triggers: ISZ[AadlPort],
                       tf: GumboCGen.ThreadFiles, ins: ISZ[Port], outs: ISZ[Port], svs: ISZ[StateVar],
                       model: String, contract: String): ST = {
    val n = node.nodeName
    val access = s"${n}_test_access"
    val ns = GumboCTypes.mangle(node.path)
    val prefix = node.prefix
    val trigNames: ISZ[String] = if (sporadic) for (p <- triggers) yield p.identifier else ISZ("timeTriggered")
    val enumerators: ISZ[ST] = for (t <- trigNames) yield st"$t"
    val toStrings: ISZ[ST] = for (t <- trigNames) yield st"""case Trigger::$t: return "$t";"""
    val calls: ISZ[ST] =
      if (sporadic) for (t <- trigNames) yield st"case Trigger::$t: return a.dispatch_$t();"
      else ISZ(st"case Trigger::timeTriggered: return a.call_timeTriggered();")
    // a sporadic vector: its trigger's event present, the other triggers' absent
    val triggerChecks: ISZ[ST] =
      if (!sporadic) ISZ()
      else for (t <- trigNames) yield
        st"""if (trigger == Trigger::$t && !pre.api_${GumboCTypes.fieldName(t)}_present) {
            |  return "the vector's trigger is $t, but its event is absent";
            |}
            |if (trigger != Trigger::$t && pre.api_${GumboCTypes.fieldName(t)}_present) {
            |  return "the vector's trigger is " + std::string(to_string(trigger)) + ", but the event of $t, another dispatch trigger, is present";
            |}"""
    val installs: ISZ[ST] = for (v <- svs) yield
      st"""{
          |  ${v.rosType} m{};
          |  ra::AdapterError e;
          |  if (!ra::to_ros(pre.${v.preField}, &m, &e)) {
          |    o = Outcome::adapterError(Phase::Pre, "In_${v.name}", e);
          |    return false;
          |  }
          |  a.put_${v.name}(m);
          |}"""
    val observeState: ISZ[ST] = for (v <- svs) yield
      st"""{
          |  ra::AdapterError e;
          |  if (!ra::from_ros(a.get_${v.name}(), &pre.${v.preField}, &e)) {
          |    o = Outcome::adapterError(Phase::Pre, "In_${v.name}", e);
          |    return false;
          |  }
          |}"""
    val puts: ISZ[ST] = for (p <- ins) yield putInput(p)
    val dataOuts: ISZ[Port] = for (p <- outs if p.kind == GumboCGen.Kind.OutData) yield p
    val lastDecls: ISZ[ST] = for (p <- dataOuts) yield st"std::optional<${p.rosType.get}> last_${p.name}_;"
    val lastResets: ISZ[ST] = for (p <- dataOuts) yield st"last_${p.name}_.reset();"
    val lastSeeds: ISZ[ST] = for (p <- dataOuts) yield
      st"""{
          |  const auto c = a.captured_${p.name}();
          |  if (!c.empty()) {
          |    last_${p.name}_ = c.back();
          |  }
          |}"""
    val reads: ISZ[ST] = (for (v <- svs) yield
      st"""{
          |  ra::AdapterError e;
          |  if (!ra::from_ros(a.get_${v.name}(), &post.${v.postField}, &e)) {
          |    o = Outcome::adapterError(phase, "${v.name}", e);
          |    return false;
          |  }
          |}""") ++ (for (p <- outs) yield readOutput(p))
    val iepPost: ST =
      if (tf.hasIepPost) st"return Outcome::ofResult(gx::initialize_IEP_Post_Container(post), Phase::Initialize, Kind::Post_Condition_Fail);"
      else st"return Outcome::make(Kind::Post_Condition_Pass, Phase::Initialize);  // no initialize contracts"
    val cepPre: ST =
      if (tf.hasCepPre)
        st"""const Outcome o = Outcome::ofResult(gx::compute_CEP_Pre_Container(pre), Phase::Pre, Kind::Pre_Condition_Unsat);
            |return o.passed() ? std::optional<Outcome>() : std::optional<Outcome>(o);"""
      else st"""(void) pre;
               |return std::optional<Outcome>();  // no compute assumes"""
    val cepPost: ST =
      if (tf.hasCepPost) st"return Outcome::ofResult(gx::compute_CEP_Post_Container(pre, post), Phase::Post, Kind::Post_Condition_Fail);"
      else st"""(void) pre;
               |(void) post;
               |return Outcome::make(Kind::Post_Condition_Pass, Phase::Post);  // no compute guarantees"""
    val P = st"${prefix}_PreState"
    return st"""// The C GUMBOX test harness of node $n (thread ${(node.path, ".")}): milestone 3 of
               |// doc/CppPythonTestingAndMonitoring-design.md.  One trial at a time, each on a fresh node under its own
               |// hamr::TestContext: testInitialize (IEP-Post), testComputePS / testComputeP / testComputeJson (CEP-Pre, the
               |// entry point, CEP-Post).  A data output's value in a post-state is the last one released, from the
               |// initialization's release on (as ART keeps a data port's value); one never released is a component failure.
               |#pragma once
               |
               |#include <cstdint>
               |#include <exception>
               |#include <functional>
               |#include <map>
               |#include <memory>
               |#include <optional>
               |#include <string>
               |#include <utility>
               |#include <vector>
               |
               |#include "$pkgName/gumbox/$commonHeaderName"
               |#include "$pkgName/gumbox/${prefix}_gumbox.hpp"
               |#include "$pkgName/gumbox/${prefix}_codec.h"
               |#include "$pkgName/gumbox/hamr_gumbox_sergen_json.h"
               |#include "$pkgName/gumbox/hamr_replay.h"
               |#include "$pkgName/gumbox/${Ros2GumboxC.supervisorHeader}"
               |#include "$pkgName/test/${n}_test_api.hpp"
               |
               |namespace ${n}_gumbox {
               |
               |namespace gx = hamr::gumbox::$ns;
               |namespace ra = hamr::gumbox::ros;
               |using hamr::gumbox::harness::Kind;
               |using hamr::gumbox::harness::Outcome;
               |using hamr::gumbox::harness::Phase;
               |using PreState = gx::PreState;
               |using PostState = gx::PostState;
               |
               |/// The entry points a compute trial runs: ${if (sporadic) "the dispatch triggers" else "the periodic entry point"}
               |enum class Trigger { ${(enumerators, ", ")} };
               |
               |inline const char *to_string(Trigger t) {
               |  switch (t) {
               |    ${(toStrings, "\n")}
               |  }
               |  return "?";
               |}
               |
               |inline const std::vector<Trigger> &triggers() {
               |  static const std::vector<Trigger> ts{${(for (t <- trigNames) yield st"Trigger::$t", ", ")}};
               |  return ts;
               |}
               |
               |/// The replay metadata (D12) this build binds a record to: a record from another model, thread, contract, semantics
               |/// or schedule is rejected before any component runs; another implementation only warns
               |namespace identity {
               |inline constexpr const char *kRecord = "${Ros2GumboxReplay.recordVersion}";
               |inline constexpr const char *kModel = "$model";
               |inline constexpr const char *kThread = "${(node.path, ".")}";
               |inline constexpr const char *kContract = "$contract";
               |inline constexpr const char *kSemantics = "${Ros2GumboxReplay.semantics}";
               |inline constexpr const char *kSchedule = "none (unit)";
               |#ifdef HAMR_IMPLEMENTATION_$n
               |inline constexpr const char *kImplementation = HAMR_IMPLEMENTATION_$n;
               |#else
               |inline constexpr const char *kImplementation = "unknown";
               |#endif
               |}  // namespace identity
               |
               |/// One trial: its outcome, the vector it ran (P form: with the pre-state it observed), and the post-state it read
               |struct Trial {
               |  Outcome outcome;
               |  PreState pre{};
               |  PostState post{};
               |  bool hasPost = false;
               |  std::string warning;  // a replay against another implementation
               |};
               |
               |/// A replay record's metadata checked against this build's, then its envelope read into *pre and its form into *form
               |/// (false, with why)
               |inline bool readRecord(const std::string &record0, PreState *pre, std::string *form, std::string *implementation,
               |                       std::string *why) {
               |  // a record pasted with CRLF line endings: as LF
               |  std::string record;
               |  for (std::size_t i = 0; i < record0.size(); i++) {
               |    if (!(record0[i] == '\r' && i + 1 < record0.size() && record0[i + 1] == '\n')) {
               |      record += record0[i];
               |    }
               |  }
               |  const std::size_t at = record.find("\nenvelope ");
               |  if (at == std::string::npos) {
               |    *why = "the record has no envelope";
               |    return false;
               |  }
               |  std::map<std::string, std::string> fields;
               |  std::string head = record.substr(0, at);
               |  std::size_t start = 0;
               |  bool first = true;
               |  while (start <= head.size()) {
               |    const std::size_t end = head.find('\n', start);
               |    const std::string line = head.substr(start, end == std::string::npos ? std::string::npos : end - start);
               |    if (first) {
               |      if (line != identity::kRecord) {
               |        *why = "not a " + std::string(identity::kRecord) + " record";
               |        return false;
               |      }
               |      first = false;
               |    } else {
               |      const std::size_t sp = line.find(' ');
               |      fields[line.substr(0, sp)] = sp == std::string::npos ? "" : line.substr(sp + 1);
               |    }
               |    if (end == std::string::npos) {
               |      break;
               |    }
               |    start = end + 1;
               |  }
               |  const std::pair<const char *, const char *> checks[] = {
               |    {"model", identity::kModel}, {"thread", identity::kThread}, {"contract", identity::kContract},
               |    {"semantics", identity::kSemantics}, {"schedule", identity::kSchedule}};
               |  for (const auto &k : checks) {
               |    const auto f = fields.find(k.first);
               |    if (f == fields.end()) {
               |      *why = std::string("the record has no ") + k.first;
               |      return false;
               |    }
               |    if (f->second != k.second) {
               |      *why = std::string("the ") + k.first + " differs: the record's is " + f->second + ", this build's " + k.second +
               |             (std::string(k.first) == "contract" ? " (the contracts or what they depend on changed)" : "");
               |      return false;
               |    }
               |  }
               |  const auto f = fields.find("form");
               |  if (f == fields.end() || (f->second != "P" && f->second != "PS")) {
               |    *why = "the record's form is not P or PS";
               |    return false;
               |  }
               |  *form = f->second;
               |  const auto impl = fields.find("implementation");
               |  *implementation = impl == fields.end() ? "unknown" : impl->second;
               |  const std::string env = record.substr(at + 10);
               |  const hamr_codec c = hamr_sergen_json_codec(&hamr_gumbox_sergen_json_annotations, nullptr);
               |  *pre = PreState{};
               |  const hamr_replay_roots roots{&${prefix}_PreState_desc, pre, nullptr, nullptr};
               |  std::vector<hamr_rawbits_entry> entries(hamr_rawbits_max(&${prefix}_PreState_desc) + 1);
               |  hamr_codec_error err;
               |  uint32_t predicate = 0;
               |  if (hamr_envelope_read(&c, HAMR_PRED_CEP_PRE, &roots, reinterpret_cast<const uint8_t *>(env.data()), env.size(), nullptr, 0,
               |                         entries.data(), entries.size(), &predicate, nullptr, &err) != HAMR_CODEC_OK) {
               |    *why = std::string("its envelope does not fit this build: ") + (err.message != nullptr ? err.message : "") +
               |           (err.path[0] != '\0' ? std::string(" at ") + err.path : std::string());
               |    return false;
               |  }
               |  return true;
               |}
               |
               |struct Options {
               |  /// run before each trial's construction: resets what the component keeps outside the node (globals, files)
               |  std::function<void()> testReset;
               |};
               |
               |/// Who runs the trials, for the crash supervisor's records (${Ros2GumboxC.supervisorHeader}): the property, its
               |/// configuration, the case and whether it is a shrink candidate; runProperty and runInitialize set it, a test's own
               |/// trials go without
               |struct Context {
               |  std::string property;
               |  std::string configuration, profile;
               |  std::uint64_t seed = 0;
               |  bool shrinking = false;
               |  long ordinal = 0;
               |  std::string fingerprint;
               |};
               |
               |/// A replay record of a pre-state (its header, then milestone 1's envelope of the CEP-Pre container with the rawBits
               |/// sidecar, so that every bit replays): "" if it cannot be written
               |inline std::string replayRecord(const PreState &pre, const std::string &form, const std::string &configuration) {
               |  const hamr_codec c = hamr_sergen_json_codec(&hamr_gumbox_sergen_json_annotations, nullptr);
               |  PreState v = pre;
               |  const hamr_replay_roots roots{&${prefix}_PreState_desc, &v, nullptr, nullptr};
               |  std::vector<uint8_t> buf(hamr_envelope_max_size(&c, HAMR_PRED_CEP_PRE, &roots) + 1);
               |  std::vector<hamr_rawbits_entry> entries(hamr_rawbits_max(&${prefix}_PreState_desc) + 1);
               |  hamr_buffer_writer b;
               |  hamr_writer w = hamr_buffer_writer_init(&b, buf.data(), buf.size());
               |  hamr_codec_error err;
               |  if (buf.size() < 2 ||
               |      hamr_envelope_write(&c, HAMR_PRED_CEP_PRE, &roots, entries.data(), entries.size(), &w, &err) != HAMR_CODEC_OK) {
               |    return "";
               |  }
               |  return std::string(identity::kRecord) + "\nmodel " + identity::kModel + "\nthread " + identity::kThread +
               |         "\ncontract " + identity::kContract + "\nsemantics " + identity::kSemantics + "\nform " + form +
               |         "\nschedule " + identity::kSchedule + "\nconfiguration " + configuration + "\nimplementation " +
               |         identity::kImplementation + "\nenvelope " + std::string(reinterpret_cast<const char *>(buf.data()), b.len);
               |}
               |
               |/// The container's sergen JSON (milestone 1's codec): "" if it cannot be encoded
               |inline std::string encodePre(const PreState &v) {
               |  const hamr_codec c = hamr_sergen_json_codec(&hamr_gumbox_sergen_json_annotations, nullptr);
               |  std::vector<uint8_t> buf(hamr_codec_max_size(&c, &${P}_desc) + 1);
               |  hamr_buffer_writer b;
               |  hamr_writer w = hamr_buffer_writer_init(&b, buf.data(), buf.size());
               |  hamr_codec_error err;
               |  if (${P}_encode(&c, &v, &w, &err) != HAMR_CODEC_OK) {
               |    return "";
               |  }
               |  return std::string(reinterpret_cast<const char *>(buf.data()), b.len);
               |}
               |
               |inline std::string encodePost(const PostState &v) {
               |  const hamr_codec c = hamr_sergen_json_codec(&hamr_gumbox_sergen_json_annotations, nullptr);
               |  std::vector<uint8_t> buf(hamr_codec_max_size(&c, &${prefix}_PostState_desc) + 1);
               |  hamr_buffer_writer b;
               |  hamr_writer w = hamr_buffer_writer_init(&b, buf.data(), buf.size());
               |  hamr_codec_error err;
               |  if (${prefix}_PostState_encode(&c, &v, &w, &err) != HAMR_CODEC_OK) {
               |    return "";
               |  }
               |  return std::string(reinterpret_cast<const char *>(buf.data()), b.len);
               |}
               |
               |/// A pre-state container from its sergen JSON; false, with why, if it does not decode
               |inline bool decodePre(const std::string &json, PreState *out, std::string *why) {
               |  const hamr_codec c = hamr_sergen_json_codec(&hamr_gumbox_sergen_json_annotations, nullptr);
               |  hamr_codec_error err;
               |  size_t consumed = 0;
               |  *out = PreState{};
               |  if (${P}_decode(&c, reinterpret_cast<const uint8_t *>(json.data()), json.size(), false, &consumed, out, &err) !=
               |      HAMR_CODEC_OK) {
               |    *why = std::string("the pre-state does not decode at ") + err.path + ": " + (err.message != nullptr ? err.message : "");
               |    return false;
               |  }
               |  return true;
               |}
               |
               |class Harness {
               | public:
               |  explicit Harness(Options options = Options()) : options_(std::move(options)) {}
               |
               |  /// the context of the trials that follow (runProperty's)
               |  void setContext(const Context &c) { context_ = c; }
               |
               |  /// The initialization: the construction, then IEP-Post on the released outputs and the state
               |  Trial testInitialize() {
               |    Trial t;
               |    t.outcome = guarded("initialize", "", nullptr, [&](Outcome &o) {
               |      hamr::TestContext ctx;
               |      std::unique_ptr<$access> a = construct(ctx, o);
               |      Teardown teardown;
               |      if (!a) {
               |        return;
               |      }
               |      resetLastValues();
               |      if (!readPost(*a, t.post, Phase::Initialize, o)) {
               |        return;
               |      }
               |      t.hasPost = true;
               |      o = initializeProperty(t.post);
               |    });
               |    return t;
               |  }
               |
               |  /// PS form: the candidate's state installed, its inputs put, the trigger's entry point run
               |  Trial testComputePS(Trigger trigger, const PreState &pre) {
               |    Trial t;
               |    t.pre = pre;
               |    t.outcome = guarded("PS", to_string(trigger), &t.pre, [&](Outcome &o) {
               |      if (!checkVector(trigger, t.pre, o) || !precondition(t.pre, o)) {
               |        return;
               |      }
               |      hamr::TestContext ctx;
               |      std::unique_ptr<$access> a = construct(ctx, o);
               |      Teardown teardown;
               |      if (!a || !seedLastValues(*a) || !installState(*a, t.pre, o)) {
               |        return;
               |      }
               |      compute(*a, trigger, t, o);
               |    });
               |    return t;
               |  }
               |
               |  /// P form: the inputs of `inputs` on the initialized state (its In_ values are replaced by the state observed)
               |  Trial testComputeP(Trigger trigger, const PreState &inputs) {
               |    Trial t;
               |    t.pre = inputs;
               |    t.outcome = guarded("P", to_string(trigger), &t.pre, [&](Outcome &o) {
               |      if (!checkVector(trigger, t.pre, o)) {
               |        return;
               |      }
               |      hamr::TestContext ctx;
               |      std::unique_ptr<$access> a = construct(ctx, o);
               |      Teardown teardown;
               |      if (!a || !seedLastValues(*a) || !observeState(*a, t.pre, o)) {
               |        return;
               |      }
               |      observed(t.pre);
               |      if (!precondition(t.pre, o)) {
               |        return;
               |      }
               |      compute(*a, trigger, t, o);
               |    });
               |    return t;
               |  }
               |
               |  /// A replay record (replayRecord): its metadata checked against this build's (identity) and its envelope read
               |  /// before any component runs, then the trial in the record's form: PS installs the recorded state; P constructs
               |  /// and initializes the node first, as the recorded trial did, and takes its inputs from the record (so a failure
               |  /// before the state was observed, in the construction or the initialization, replays as that failure).  A
               |  /// rejected record is a Harness_Error; another implementation identity is only a warning (in Trial::warning).
               |  Trial testReplay(Trigger trigger, const std::string &record) {
               |    Trial rejected;
               |    rejected.outcome.form = "PS";
               |    rejected.outcome.trigger = to_string(trigger);
               |    std::string why;
               |    std::string form;
               |    std::string implementation;
               |    PreState pre{};
               |    if (!readRecord(record, &pre, &form, &implementation, &why)) {
               |      rejected.outcome = Outcome::harnessError(Phase::None, "replay rejected: " + why);
               |      rejected.outcome.form = "PS";
               |      rejected.outcome.trigger = to_string(trigger);
               |      return rejected;
               |    }
               |    Trial t = form == "P" ? testComputeP(trigger, pre) : testComputePS(trigger, pre);
               |    if (implementation != identity::kImplementation) {
               |      t.warning = "the record was made against implementation " + implementation + ", this build is " +
               |                  identity::kImplementation + " (the node's user code changed)";
               |    }
               |    return t;
               |  }
               |
               |  /// PS form from the pre-state container's sergen JSON
               |  Trial testComputeJson(Trigger trigger, const std::string &json) {
               |    PreState pre{};
               |    std::string why;
               |    if (!decodePre(json, &pre, &why)) {
               |      Trial t;
               |      t.outcome = Outcome::harnessError(Phase::None, why);
               |      t.outcome.form = "PS";
               |      t.outcome.trigger = to_string(trigger);
               |      return t;
               |    }
               |    return testComputePS(trigger, pre);
               |  }
               |
               | private:
               |  Options options_;
               |  ${(lastDecls, "\n")}
               |
               |  Context context_;
               |
               |  /// a trial (or the initialization: pre is null) between the crash supervisor's begin and completion records
               |  template <class Body>
               |  Outcome guarded(const char *form, const char *trigger, const PreState *pre, Body body) {
               |    beginRecord(form, trigger, pre);
               |    Outcome o = Outcome::harnessError(Phase::None, "the trial ended without an outcome");
               |    try {
               |      body(o);
               |    } catch (const std::exception &e) {
               |      o = Outcome::harnessError(o.phase, std::string("an unexpected exception: ") + e.what());
               |    } catch (...) {
               |      o = Outcome::harnessError(o.phase, "an unexpected non-standard exception");
               |    }
               |    o.form = form;
               |    o.trigger = trigger;
               |    endRecord();
               |    return o;
               |  }
               |
               |  // The crash supervisor's records (${Ros2GumboxC.supervisorHeader}): nothing is encoded when none listens
               |
               |  std::string recordConfiguration() const {
               |    return context_.property.empty() ? std::string()
               |                                     : context_.configuration + " seed=" + std::to_string(context_.seed) +
               |                                           " profile=" + context_.profile;
               |  }
               |
               |  void beginRecord(const char *form, const char *trigger, const PreState *pre) const {
               |    hamr::gumbox::supervisor::Channel &ch = hamr::gumbox::supervisor::Channel::get();
               |    if (!ch.active()) {
               |      return;
               |    }
               |    hamr::gumbox::supervisor::Invocation v;
               |    v.property = !context_.property.empty() ? context_.property
               |                                             : std::string("$n.") + (std::string(trigger).empty() ? "initialize" : trigger);
               |    v.phase = pre != nullptr ? "pre" : "construction";
               |    v.form = form;
               |    v.trigger = trigger;
               |    v.configuration = context_.configuration;
               |    v.profile = context_.profile;
               |    v.seed = context_.property.empty() || pre == nullptr ? std::string() : std::to_string(context_.seed);
               |    v.shrinking = context_.shrinking;
               |    v.ordinal = context_.ordinal > 0 ? std::to_string(context_.ordinal) : std::string();
               |    v.fingerprint = context_.fingerprint;
               |    v.harness = "${n}_gumbox";
               |    v.include = "$pkgName/test/${nodeHeaderName(n)}";
               |    v.record = pre != nullptr ? replayRecord(*pre, form, recordConfiguration()) : std::string();
               |    ch.begin(v);
               |  }
               |
               |  static void endRecord() {
               |    hamr::gumbox::supervisor::Channel &ch = hamr::gumbox::supervisor::Channel::get();
               |    if (ch.active()) {
               |      ch.end();
               |    }
               |  }
               |
               |  static void mark(const char *phase) {
               |    hamr::gumbox::supervisor::Channel &ch = hamr::gumbox::supervisor::Channel::get();
               |    if (ch.active()) {
               |      ch.phase(phase);
               |    }
               |  }
               |
               |  /// a P-form trial's vector: the inputs with the state it observed
               |  void observed(const PreState &pre) const {
               |    hamr::gumbox::supervisor::Channel &ch = hamr::gumbox::supervisor::Channel::get();
               |    if (ch.active()) {
               |      ch.phaseAndVector("pre", replayRecord(pre, "P", recordConfiguration()));
               |    }
               |  }
               |
               |  /// marks the teardown as it goes out of scope: declared after the node, it does so before the node and its
               |  /// context are destroyed
               |  struct Teardown {
               |    ~Teardown() { mark("teardown"); }
               |  };
               |
               |  static bool checkVector(Trigger trigger, const PreState &pre, Outcome &o) {
               |    const std::string why = vectorProblem(trigger, pre);
               |    if (!why.empty()) {
               |      o = Outcome::harnessError(Phase::None, why);
               |      return false;
               |    }
               |    return true;
               |  }
               |
               |  static std::string vectorProblem(Trigger trigger, const PreState &pre) {
               |    (void) trigger;
               |    (void) pre;
               |    ${(triggerChecks, "\n")}
               |    return "";
               |  }
               |
               |  static std::optional<Outcome> preResult(const PreState &pre) {
               |    $cepPre
               |  }
               |
               |  static bool precondition(const PreState &pre, Outcome &o) {
               |    const std::optional<Outcome> r = preResult(pre);
               |    if (r) {
               |      o = *r;
               |      return false;
               |    }
               |    return true;
               |  }
               |
               |  static Outcome initializeProperty(const PostState &post) {
               |    (void) post;
               |    $iepPost
               |  }
               |
               |  static Outcome postResult(const PreState &pre, const PostState &post) {
               |    $cepPost
               |  }
               |
               |  /// the node, or none with the construction's failure in o
               |  std::unique_ptr<$access> construct(hamr::TestContext &ctx, Outcome &o) {
               |    o.phase = Phase::Construction;
               |    mark("construction");
               |    if (options_.testReset) {
               |      options_.testReset();
               |    }
               |    std::unique_ptr<$access> a;
               |    try {
               |      a = std::make_unique<$access>(ctx.get());
               |    } catch (const std::exception &e) {
               |      o = Outcome::componentFailure(Phase::Construction, "threw", {std::string("the construction threw: ") + e.what()});
               |      return nullptr;
               |    } catch (...) {
               |      o = Outcome::componentFailure(Phase::Construction, "threw", {"the construction threw a non-standard exception"});
               |      return nullptr;
               |    }
               |    const std::vector<std::string> fs = a->failures();
               |    if (!fs.empty()) {
               |      o = Outcome::recorded(Phase::Construction, fs);
               |      return nullptr;
               |    }
               |    return a;
               |  }
               |
               |  void resetLastValues() {
               |    ${(lastResets, "\n")}
               |  }
               |
               |  /// the data outputs' last values: the initialization's release
               |  bool seedLastValues($access &a) {
               |    (void) a;
               |    resetLastValues();
               |    ${(lastSeeds, "\n")}
               |    return true;
               |  }
               |
               |  static bool installState($access &a, const PreState &pre, Outcome &o) {
               |    (void) a;
               |    (void) pre;
               |    (void) o;
               |    ${(installs, "\n")}
               |    return true;
               |  }
               |
               |  static bool observeState($access &a, PreState &pre, Outcome &o) {
               |    (void) a;
               |    (void) pre;
               |    (void) o;
               |    ${(observeState, "\n")}
               |    return true;
               |  }
               |
               |  static bool putInputs($access &a, const PreState &pre, Outcome &o) {
               |    (void) a;
               |    (void) pre;
               |    (void) o;
               |    ${(puts, "\n")}
               |    return true;
               |  }
               |
               |  static hamr::TestResult call($access &a, Trigger trigger) {
               |    switch (trigger) {
               |      ${(calls, "\n")}
               |    }
               |    hamr::TestResult r;
               |    r.failures.push_back("no such trigger");
               |    return r;
               |  }
               |
               |  bool readPost($access &a, PostState &post, Phase phase, Outcome &o) {
               |    (void) a;
               |    (void) phase;
               |    (void) o;
               |    post = PostState{};
               |    ${(reads, "\n")}
               |    return true;
               |  }
               |
               |  /// the inputs, the entry point, the post-state, CEP-Post
               |  void compute($access &a, Trigger trigger, Trial &t, Outcome &o) {
               |    o.phase = Phase::Call;
               |    mark("call");
               |    if (!putInputs(a, t.pre, o)) {
               |      return;
               |    }
               |    const hamr::TestResult r = call(a, trigger);
               |    if (!r.failures.empty()) {
               |      o = Outcome::recorded(Phase::Call, r.failures);
               |      return;
               |    }
               |    if (!r.dispatched) {
               |      o = Outcome::componentFailure(Phase::Call, "not dispatched",
               |                                    {std::string("the entry point of ") + to_string(trigger) + " did not run"});
               |      return;
               |    }
               |    mark("post");
               |    if (!readPost(a, t.post, Phase::Post, o)) {
               |      return;
               |    }
               |    t.hasPost = true;
               |    o = postResult(t.pre, t.post);
               |  }
               |};
               |
               |}  // namespace ${n}_gumbox
               |"""
  }
}
