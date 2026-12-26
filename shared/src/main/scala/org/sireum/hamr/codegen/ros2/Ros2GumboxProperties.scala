// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.gumboc.{GumboCGen, GumboCTypes}
import org.sireum.hamr.codegen.common.symbols.{AadlPort, AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, ArrayType, BaseType, EnumType, RecordType}

/** The C GUMBOX property tests of the ROS 2 C++ nodes (milestone 3, piece 3f, of
  * doc/CppPythonTestingAndMonitoring-design.md, section 3 "Property-based testing"):
  *
  * - `include/<pkg>/test/hamr_gumbox_generators.hpp` (package-wide, regenerated): a RapidCheck generator per type of
  *   the containers (`hamr::gumbox::gen::of_<type>`), compositional so that they shrink: integers over their whole range
  *   with their limits and 0 weighted in, floats with the special values (signed zeros, subnormals, infinities, a NaN),
  *   enums over their literals, Characters and Strings that ROS can carry (a Character is a byte; a String is UTF-8 of
  *   at most the capacity in bytes), arrays element by element, records field by field;
  * - `include/<pkg>/test/<node>_gumbox_properties.hpp` (regenerated): `DefaultProfile` (one generator per field of the
  *   pre-state container, and a non-trigger event port's presence), `preState<Profile>(trigger)` (the trigger's event
  *   present, the other triggers' absent), `Configuration` (arsit's numTests, numTestVectorGenRetries,
  *   failOnUnsatPreconditions, verbose, and the seed, the form P or PS, the profile), and `runProperty`: one RapidCheck
  *   property through hamr_rc_compat.hpp whose failure keeps its identity while shrinking (a candidate with another
  *   outcome counts as passing, so the minimal case reported is a case of the original failure);
  * - `test/<node>_gumbox_profiles.hpp` and `test/<node>_gumbox_configs.hpp` (generated once: the user's): a profile
  *   deriving from DefaultProfile, and the configurations to run;
  * - `test/<node>_gumbox_test.cpp` (regenerated): the initialization's property and one test per trigger, each running
  *   every configuration, and the crash supervisor's main (piece 3g: runProperty gives the harness each case's
  *   context for the supervisor's records). */
object Ros2GumboxProperties {

  val generatorsHeaderName: String = "hamr_gumbox_generators.hpp"

  @strictpure def propertiesHeaderName(nodeName: String): String = s"${nodeName}_gumbox_properties.hpp"

  @strictpure def profilesName(nodeName: String): String = s"${nodeName}_gumbox_profiles.hpp"

  @strictpure def configsName(nodeName: String): String = s"${nodeName}_gumbox_configs.hpp"

  /** a type's generator function */
  @pure def genName(t: AadlType): String = {
    return s"of_${GumboCTypes.mangle(t.classifier)}"
  }

  /** Every type of the threads' containers and what records (mirrors included) and arrays reach, deps first. */
  @pure def closure(threads: ISZ[GumboCGen.ThreadFiles]): ISZ[AadlType] = {
    var order = ISZ[AadlType]()
    var seen = Set.empty[String]
    def visit(t: AadlType): Unit = {
      if (seen.contains(t.name)) {
        return
      }
      seen = seen + t.name
      t match {
        case r: RecordType =>
          for (f <- r.fields.values) {
            visit(f)
          }
        case a: ArrayType => visit(a.baseType)
        case _ =>
      }
      order = order :+ t
      return
    }
    for (t <- threads; p <- t.pre ++ t.post) {
      p.valueType match {
        case Some(vt) => visit(vt)
        case _ =>
      }
    }
    return order
  }

  /** the numeric base types a bound narrows */
  @pure def isNumeric(t: AadlType): B = {
    t.name match {
      case "Base_Types::Integer_8" => return T
      case "Base_Types::Integer_16" => return T
      case "Base_Types::Integer_32" => return T
      case "Base_Types::Integer_64" => return T
      case "Base_Types::Unsigned_8" => return T
      case "Base_Types::Unsigned_16" => return T
      case "Base_Types::Unsigned_32" => return T
      case "Base_Types::Unsigned_64" => return T
      case "Base_Types::Float_32" => return T
      case "Base_Types::Float_64" => return T
      case _ => return F
    }
  }

  /** the bounds below a field (".f" and ".f.g" become "" and ".g") */
  @pure def below(ivs: Map[String, Ros2GumboxNarrowing.Interval], field: String): Map[String, Ros2GumboxNarrowing.Interval] = {
    val key = s".$field"
    var r = Map.empty[String, Ros2GumboxNarrowing.Interval]
    for (e <- ivs.entries) {
      if (e._1 == key) {
        r = r + "" ~> e._2
      } else if (ops.StringOps(e._1).startsWith(s"$key.")) {
        r = r + ops.StringOps(e._1).substring(key.size, e._1.size) ~> e._2
      }
    }
    return r
  }

  @pure def merge(a: Map[String, Ros2GumboxNarrowing.Interval], b: Map[String, Ros2GumboxNarrowing.Interval]): Map[String, Ros2GumboxNarrowing.Interval] = {
    var r = a
    for (e <- b.entries) {
      val cur = r.get(e._1).getOrElse(Ros2GumboxNarrowing.noInterval)
      r = r + e._1 ~> Ros2GumboxNarrowing.Interval(los = cur.los ++ e._2.los, his = cur.his ++ e._2.his)
    }
    return r
  }

  /** a numeric value's generator within its bounds */
  @pure def narrowedGen(t: AadlType, iv: Ros2GumboxNarrowing.Interval): ST = {
    val ct = GumboCTypes.cName(t)
    val los: ISZ[ST] = for (b <- iv.los) yield
      if (b.strict) st"hamr::gumbox::gen::after<$ct>(static_cast<$ct>(${b.text}))" else st"static_cast<$ct>(${b.text})"
    val his: ISZ[ST] = for (b <- iv.his) yield
      if (b.strict) st"hamr::gumbox::gen::before<$ct>(static_cast<$ct>(${b.text}))" else st"static_cast<$ct>(${b.text})"
    return st"hamr::gumbox::gen::narrowed<$ct>({${(los, ", ")}}, {${(his, ", ")}})"
  }

  /** a value's generator under bounds relative to it ("" the value, ".f" a field), with its type's invariant bounds:
    * the type's own generator when no bound applies beyond those */
  @pure def genExpr(t: AadlType, rel: Map[String, Ros2GumboxNarrowing.Interval], symbolTable: SymbolTable): ST = {
    if (rel.isEmpty) {
      return st"hamr::gumbox::gen::${genName(t)}()"
    }
    t match {
      case r: RecordType =>
        val all = merge(rel, Ros2GumboxNarrowing.typeIntervals(t, symbolTable))
        val sets: ISZ[ST] = for (f <- r.fields.entries) yield
          st"v.${GumboCTypes.fieldName(f._1)} = *${genExpr(f._2, below(all, f._1), symbolTable)};"
        val ct = GumboCTypes.cName(t)
        return st"""rc::gen::exec([] {
                   |  $ct v;
                   |  std::memset(&v, 0, sizeof v);
                   |  ${(sets, "\n")}
                   |  return v;
                   |})"""
      case _ =>
        rel.get("") match {
          case Some(iv) if isNumeric(t) && !iv.isEmpty => return narrowedGen(t, iv)
          case _ => return st"hamr::gumbox::gen::${genName(t)}()"
        }
    }
  }

  @pure def baseGen(t: AadlType): Option[ST] = {
    val r: Option[ST] = t.name match {
      case "Base_Types::Boolean" => Some(st"rc::gen::arbitrary<bool>()")
      case "Base_Types::Integer_8" => Some(st"integral<int8_t>()")
      case "Base_Types::Integer_16" => Some(st"integral<int16_t>()")
      case "Base_Types::Integer_32" => Some(st"integral<int32_t>()")
      case "Base_Types::Integer_64" => Some(st"integral<int64_t>()")
      case "Base_Types::Unsigned_8" => Some(st"integral<uint8_t>()")
      case "Base_Types::Unsigned_16" => Some(st"integral<uint16_t>()")
      case "Base_Types::Unsigned_32" => Some(st"integral<uint32_t>()")
      case "Base_Types::Unsigned_64" => Some(st"integral<uint64_t>()")
      case "Base_Types::Float_32" => Some(st"floating<float>()")
      case "Base_Types::Float_64" => Some(st"floating<double>()")
      case "Base_Types::Character" => Some(st"rosCharacter()")
      case "Base_Types::String" => Some(st"rosString()")
      case _ => None()
    }
    return r
  }

  /** a type's generator definition (none for a type outside the generators: then its fields' owner has none either) */
  @pure def typeGen(t: AadlType, symbolTable: SymbolTable): Option[ST] = {
    val ct = GumboCTypes.cName(t)
    baseGen(t) match {
      case Some(g) =>
        return Some(
          st"""// ${t.name}
              |inline rc::Gen<$ct> ${genName(t)}() {
              |  return $g;
              |}""")
      case _ =>
    }
    t match {
      case e: EnumType =>
        return Some(
          st"""// ${t.name}: its ${e.values.size} literals
              |inline rc::Gen<$ct> ${genName(t)}() {
              |  return rc::gen::cast<$ct>(hamr::gumbox::gen::uniform(rc::gen::inRange<uint32_t>(0u, ${e.values.size}u)));
              |}""")
      case a: ArrayType =>
        if (a.dimensions.size != 1 || a.dimensions(0) <= 0) {
          return None()
        }
        return Some(
          st"""// ${t.name}: ${a.dimensions(0)} elements
              |inline rc::Gen<$ct> ${genName(t)}() {
              |  return rc::gen::exec([] {
              |    $ct v;
              |    std::memset(&v, 0, sizeof v);
              |    for (std::size_t i = 0; i < ${a.dimensions(0)}u; i++) {
              |      v.elems[i] = *${genName(a.baseType)}();
              |    }
              |    return v;
              |  });
              |}""")
      case r: RecordType =>
        // the fields within the type's invariant bounds (a value outside fails the invariant, so CEP-Pre)
        val inv = Ros2GumboxNarrowing.typeIntervals(t, symbolTable)
        val sets: ISZ[ST] = for (f <- r.fields.entries) yield
          st"v.${GumboCTypes.fieldName(f._1)} = *${genExpr(f._2, below(inv, f._1), symbolTable)};"
        return Some(
          st"""// ${t.name}
              |inline rc::Gen<$ct> ${genName(t)}() {
              |  return rc::gen::exec([] {
              |    $ct v;
              |    std::memset(&v, 0, sizeof v);
              |    ${(sets, "\n")}
              |    return v;
              |  });
              |}""")
      case _ => return None()
    }
  }

  @pure def generatorsHeader(threads: ISZ[GumboCGen.ThreadFiles], symbolTable: SymbolTable): ST = {
    val types = closure(threads)
    val usesString: B = ops.ISZOps(types).exists((t: AadlType) => t.name == GumboCTypes.stringTypeName)
    val defs: ISZ[ST] = for (t <- types; d <- typeGen(t, symbolTable).toIS) yield d
    val stringGens: Option[ST] =
      if (!usesString) None()
      else Some(
        st"""
            |/// a Unicode scalar value: mostly printable ASCII, every UTF-8 length weighted in, never a surrogate
            |inline rc::Gen<uint32_t> codePoint() {
            |  return rc::gen::weightedOneOf<uint32_t>({
            |    {16, uniform(rc::gen::inRange<uint32_t>(0x20u, 0x7Fu))},
            |    {2, uniform(rc::gen::inRange<uint32_t>(0x00u, 0x80u))},
            |    {2, uniform(rc::gen::inRange<uint32_t>(0x80u, 0x800u))},
            |    {1, rc::gen::map(uniform(rc::gen::inRange<uint32_t>(0x800u, 0x10000u - 0x800u)),
            |                     [](uint32_t c) { return c >= 0xD800u ? c + 0x800u : c; })},
            |    {1, uniform(rc::gen::inRange<uint32_t>(0x10000u, 0x110000u))}});
            |}
            |
            |/// a String ROS can carry: the code points' UTF-8, as many as fit HAMR_STRING_CAPACITY bytes
            |inline hamr_String utf8(const std::vector<uint32_t> &cps) {
            |  hamr_String s;
            |  std::memset(&s, 0, sizeof s);
            |  for (uint32_t c : cps) {
            |    uint8_t b[4];
            |    uint32_t n = 0;
            |    if (c < 0x80u) {
            |      b[n++] = static_cast<uint8_t>(c);
            |    } else if (c < 0x800u) {
            |      b[n++] = static_cast<uint8_t>(0xC0u | (c >> 6));
            |      b[n++] = static_cast<uint8_t>(0x80u | (c & 0x3Fu));
            |    } else if (c < 0x10000u) {
            |      b[n++] = static_cast<uint8_t>(0xE0u | (c >> 12));
            |      b[n++] = static_cast<uint8_t>(0x80u | ((c >> 6) & 0x3Fu));
            |      b[n++] = static_cast<uint8_t>(0x80u | (c & 0x3Fu));
            |    } else {
            |      b[n++] = static_cast<uint8_t>(0xF0u | (c >> 18));
            |      b[n++] = static_cast<uint8_t>(0x80u | ((c >> 12) & 0x3Fu));
            |      b[n++] = static_cast<uint8_t>(0x80u | ((c >> 6) & 0x3Fu));
            |      b[n++] = static_cast<uint8_t>(0x80u | (c & 0x3Fu));
            |    }
            |    if (s.len + n > HAMR_STRING_CAPACITY) {
            |      break;
            |    }
            |    std::memcpy(s.bytes + s.len, b, n);
            |    s.len += n;
            |  }
            |  return s;
            |}
            |
            |/// Strings: mostly short, sometimes up to the capacity
            |inline rc::Gen<hamr_String> rosString() {
            |  return rc::gen::weightedOneOf<hamr_String>({
            |    {8, rc::gen::map(rc::gen::container<std::vector<uint32_t>>(codePoint()), utf8)},
            |    {1, rc::gen::map(rc::gen::mapcat(uniform(rc::gen::inRange<std::size_t>(HAMR_STRING_CAPACITY / 4, HAMR_STRING_CAPACITY + 1)),
            |                                     [](std::size_t n) { return rc::gen::container<std::vector<uint32_t>>(n, codePoint()); }),
            |                     utf8)}});
            |}""")
    return st"""// The RapidCheck generators of the C GUMBOX's types (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md):
               |// compositional, so they shrink; each produces only values the ROS adapters accept (a Character is a ROS char, a
               |// byte; a String is valid UTF-8 within the capacity).  A profile (test/<node>_gumbox_profiles.hpp) narrows them.
               |#ifndef HAMR_GUMBOX_GENERATORS_HPP
               |#define HAMR_GUMBOX_GENERATORS_HPP
               |
               |#include <cmath>
               |#include <cstddef>
               |#include <cstdint>
               |#include <cstring>
               |#include <initializer_list>
               |#include <limits>
               |#include <type_traits>
               |#include <utility>
               |#include <vector>
               |
               |#include <rapidcheck.h>
               |
               |#include "hamr_gumbox_types.h"
               |
               |namespace hamr {
               |namespace gumbox {
               |namespace gen {
               |
               |/// a bounded generator at RapidCheck's nominal size: rc::gen::inRange scales its range with the size (at size 0 it
               |/// yields only its minimum), and the size grows only with passing trials, so a range that must be covered from the
               |/// first trial (an enum's literals, a narrowed interval) is drawn at the full size; it still shrinks toward its minimum
               |template <typename T>
               |inline rc::Gen<T> uniform(rc::Gen<T> g) {
               |  return rc::gen::resize(100, std::move(g));
               |}
               |
               |/// lo..hi, both included (rc::gen::inRange excludes its maximum, so a type's maximum needs its own case)
               |template <typename T>
               |inline rc::Gen<T> inclusive(T lo, T hi) {
               |  if (lo == hi) {
               |    return rc::gen::just(lo);
               |  }
               |  if (hi < std::numeric_limits<T>::max()) {
               |    return uniform(rc::gen::inRange<T>(lo, static_cast<T>(hi + 1)));
               |  }
               |  return rc::gen::weightedOneOf<T>({{63, uniform(rc::gen::inRange<T>(lo, hi))}, {1, rc::gen::just(hi)}});
               |}
               |
               |/// every value of an integer type, its limits, 0 and 1 weighted in; shrinks toward 0
               |template <typename T>
               |inline rc::Gen<T> integral() {
               |  return rc::gen::weightedOneOf<T>({
               |    {8, rc::gen::arbitrary<T>()},
               |    {1, rc::gen::element<T>(std::numeric_limits<T>::min(), std::numeric_limits<T>::max(), T(0), T(1))}});
               |}
               |
               |/// every float, the special values weighted in: signed zeros, the smallest subnormal and normal, the extremes,
               |/// the infinities, a quiet NaN
               |template <typename F>
               |inline rc::Gen<F> floating() {
               |  using L = std::numeric_limits<F>;
               |  return rc::gen::weightedOneOf<F>({
               |    {8, rc::gen::arbitrary<F>()},
               |    {1, rc::gen::element<F>(F(0), -F(0), F(1), -F(1), L::denorm_min(), L::min(), L::max(), L::lowest(),
               |                            L::infinity(), -L::infinity(), L::quiet_NaN())}});
               |}
               |
               |/// one past / before a bound (a strict one): an integer's neighbour, a float's next representable value
               |template <typename T>
               |inline T after(T v) {
               |  if constexpr (std::is_integral<T>::value) {
               |    return v == std::numeric_limits<T>::max() ? v : static_cast<T>(v + 1);
               |  } else {
               |    return std::nextafter(v, std::numeric_limits<T>::infinity());
               |  }
               |}
               |
               |template <typename T>
               |inline T before(T v) {
               |  if constexpr (std::is_integral<T>::value) {
               |    return v == std::numeric_limits<T>::min() ? v : static_cast<T>(v - 1);
               |  } else {
               |    return std::nextafter(v, -std::numeric_limits<T>::infinity());
               |  }
               |}
               |
               |/// an integer in lo..hi: anywhere, near either end, or an end; shrinks toward lo
               |template <typename T>
               |inline rc::Gen<T> bounded(T lo, T hi) {
               |  if (lo == hi) {
               |    return rc::gen::just(lo);
               |  }
               |  using U = typename std::make_unsigned<T>::type;
               |  const U span = static_cast<U>(static_cast<U>(hi) - static_cast<U>(lo));
               |  const U near = span < U(100) ? span : U(100);
               |  const T loNear = static_cast<T>(static_cast<U>(lo) + near);
               |  const T hiNear = static_cast<T>(static_cast<U>(hi) - near);
               |  return rc::gen::weightedOneOf<T>({{4, inclusive<T>(lo, hi)}, {3, inclusive<T>(lo, loNear)},
               |                                   {2, inclusive<T>(hiNear, hi)}, {1, rc::gen::element(lo, hi)}});
               |}
               |
               |/// a float uniformly in lo..hi, both finite (a span beyond the type's range: interpolated); shrinks toward lo
               |template <typename F>
               |inline rc::Gen<F> uniformIn(F lo, F hi) {
               |  if (!(lo < hi)) {
               |    return rc::gen::just(lo);
               |  }
               |  // an infinite end is sampled at the finite extreme (inf * t and inf - inf would make NaNs)
               |  lo = std::isfinite(lo) ? lo : std::numeric_limits<F>::lowest();
               |  hi = std::isfinite(hi) ? hi : std::numeric_limits<F>::max();
               |  return rc::gen::map(uniform(rc::gen::inRange<uint32_t>(0u, (1u << 24) + 1u)), [lo, hi](uint32_t k) {
               |    const F t = static_cast<F>(k) / static_cast<F>(1u << 24);
               |    const F v = std::isfinite(hi - lo) ? lo + (hi - lo) * t : lo * (F(1) - t) + hi * t;
               |    return v < lo ? lo : (v > hi ? hi : v);
               |  });
               |}
               |
               |/// a float in lo..hi (either end may be infinite): anywhere between finite ends, near a finite end, or an end;
               |/// never a NaN (which fails every bound)
               |template <typename F>
               |inline rc::Gen<F> boundedFloat(F lo, F hi) {
               |  if (!(lo < hi)) {
               |    return rc::gen::just(lo);
               |  }
               |  const bool flo = std::isfinite(lo);
               |  const bool fhi = std::isfinite(hi);
               |  if (!flo && !fhi) {
               |    // no finite end: every non-NaN float, ends included
               |    return rc::gen::weightedOneOf<F>({{6, uniformIn<F>(lo, hi)}, {1, rc::gen::element(lo, hi)}});
               |  }
               |  // a one-sided bound: mostly within max(100, |bound|) of it (so that relations between bounded fields, such as
               |  // low <= high, often hold), sometimes anywhere beyond it
               |  const auto wide = rc::gen::map(rc::gen::arbitrary<F>(), [](F d) { return std::isnan(d) ? F(0) : std::fabs(d); });
               |  const rc::Gen<F> ends = rc::gen::element(lo, hi);
               |  if (flo && fhi) {
               |    const F q = std::isfinite(hi - lo) ? (hi - lo) / F(16) : hi / F(16) - lo / F(16);
               |    return rc::gen::weightedOneOf<F>({{4, uniformIn<F>(lo, hi)}, {2, uniformIn<F>(lo, lo + q)},
               |                                     {2, uniformIn<F>(hi - q, hi)}, {1, ends}});
               |  }
               |  if (flo) {
               |    const F span = std::fabs(lo) > F(100) ? std::fabs(lo) : F(100);
               |    const F top = std::isfinite(lo + span) ? lo + span : std::numeric_limits<F>::max();
               |    return rc::gen::weightedOneOf<F>({{6, uniformIn<F>(lo, top)},
               |      {1, rc::gen::map(wide, [lo](F d) { const F v = lo + d; return std::isfinite(v) ? v : lo; })}, {1, ends}});
               |  }
               |  const F span = std::fabs(hi) > F(100) ? std::fabs(hi) : F(100);
               |  const F bottom = std::isfinite(hi - span) ? hi - span : std::numeric_limits<F>::lowest();
               |  return rc::gen::weightedOneOf<F>({{6, uniformIn<F>(bottom, hi)},
               |    {1, rc::gen::map(wide, [hi](F d) { const F v = hi - d; return std::isfinite(v) ? v : hi; })}, {1, ends}});
               |}
               |
               |/// a number within every lower bound (los) and every upper bound (his), the tightest of each (an empty set of
               |/// values, no value meeting them: the lower bound, which the precondition then discards)
               |template <typename T>
               |inline rc::Gen<T> narrowed(std::initializer_list<T> los, std::initializer_list<T> his) {
               |  T lo;
               |  T hi;
               |  if constexpr (std::is_integral<T>::value) {
               |    lo = std::numeric_limits<T>::min();
               |    hi = std::numeric_limits<T>::max();
               |  } else {
               |    lo = -std::numeric_limits<T>::infinity();
               |    hi = std::numeric_limits<T>::infinity();
               |  }
               |  for (T l : los) {
               |    if (l > lo) {
               |      lo = l;
               |    }
               |  }
               |  for (T h : his) {
               |    if (h < hi) {
               |      hi = h;
               |    }
               |  }
               |  if (hi < lo) {
               |    return rc::gen::just(lo);
               |  }
               |  if constexpr (std::is_integral<T>::value) {
               |    return bounded<T>(lo, hi);
               |  } else {
               |    return boundedFloat<T>(lo, hi);
               |  }
               |}
               |
               |/// a Character ROS can carry (a byte: the code points 0-255), mostly printable ASCII
               |inline rc::Gen<uint32_t> rosCharacter() {
               |  return rc::gen::weightedOneOf<uint32_t>({{8, uniform(rc::gen::inRange<uint32_t>(0x20u, 0x7Fu))},
               |                                          {1, uniform(rc::gen::inRange<uint32_t>(0u, 0x100u))}});
               |}
               |$stringGens
               |
               |${(defs, "\n\n")}
               |
               |}  // namespace gen
               |}  // namespace gumbox
               |}  // namespace hamr
               |
               |#endif  // HAMR_GUMBOX_GENERATORS_HPP
               |"""
  }

  /** an input's assignment in a vector: a data port's value; a trigger's presence (and payload) by the property's
    * trigger; another event port's presence (and payload) from the profile */
  @pure def inputSet(p: Ros2GumboxHarness.Port, trigNames: ISZ[String]): ST = {
    if (p.kind == GumboCGen.Kind.InData) {
      return st"p.${p.field} = *Profile::${p.field}();"
    }
    val presence: ST =
      if (ops.ISZOps(trigNames).contains(p.name)) st"trigger == Trigger::${p.name}"
      else st"*Profile::${p.field}_present()"
    if (p.kind == GumboCGen.Kind.InEvent) {
      return st"p.${p.field}_present = $presence;"
    }
    return st"""p.${p.field}_present = $presence;
               |if (p.${p.field}_present) {
               |  p.${p.field} = *Profile::${p.field}();
               |}"""
  }

  /** The node's properties header. */
  @pure def propertiesHeader(pkgName: String, node: Ros2GumboxC.Node, thread: AadlThread, symbolTable: SymbolTable,
                             sporadic: B, triggers: ISZ[AadlPort], tf: GumboCGen.ThreadFiles,
                             ins: ISZ[Ros2GumboxHarness.Port], svs: ISZ[Ros2GumboxHarness.StateVar]): ST = {
    // the bounds of the thread's integration and compute assumes, by container path (api_<port>.., In_<state>..)
    val ivs = Ros2GumboxNarrowing.threadIntervals(thread, symbolTable)
    def relative(key: String): Map[String, Ros2GumboxNarrowing.Interval] = {
      var r = Map.empty[String, Ros2GumboxNarrowing.Interval]
      for (e <- ivs.entries) {
        if (e._1 == key) {
          r = r + "" ~> e._2
        } else if (ops.StringOps(e._1).startsWith(s"$key.")) {
          r = r + ops.StringOps(e._1).substring(key.size, e._1.size) ~> e._2
        }
      }
      return r
    }
    val n = node.nodeName
    val prefix = node.prefix
    val trigNames: ISZ[String] = for (t <- triggers) yield t.identifier
    def valueType(field: String): AadlType = {
      for (q <- tf.pre if q.cName == field) {
        return q.valueType.get
      }
      halt(s"no pre-state field $field")
    }
    val stateGens: ISZ[ST] = for (v <- svs) yield
      st"""static rc::Gen<${GumboCTypes.cName(valueType(v.preField))}> ${v.preField}() {
          |  return ${genExpr(valueType(v.preField), relative(s"In_${v.name}"), symbolTable)};
          |}"""
    val inputGens: ISZ[ST] = for (p <- ins if p.kind != GumboCGen.Kind.InEvent) yield
      st"""static rc::Gen<${GumboCTypes.cName(valueType(p.field))}> ${p.field}() {
          |  return ${genExpr(valueType(p.field), relative(s"api_${p.name}"), symbolTable)};
          |}"""
    // a non-trigger event port's presence: sporadic, absent (frozen with the trigger when present); periodic, either
    val presenceGens: ISZ[ST] = for (p <- ins if p.kind != GumboCGen.Kind.InData && !ops.ISZOps(trigNames).contains(p.name)) yield
      st"static rc::Gen<bool> ${p.field}_present() { return ${if (sporadic) "rc::gen::just(false)" else "rc::gen::arbitrary<bool>()"}; }"
    val caseCounts: ISZ[ST] = for (k <- tf.caseCoverage) yield
      st"""cases["$k"] += gx::compute_case_${k}_assume_Container(pre).holds() ? 1 : 0;"""
    val stateSets: ISZ[ST] = for (v <- svs) yield st"p.${v.preField} = *Profile::${v.preField}();"
    val inputSets: ISZ[ST] = for (p <- ins) yield inputSet(p, trigNames)
    return st"""// The C GUMBOX property tests' parts of node $n (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md): the
               |// default profile, the vectors of a trigger's property, the configuration, and one property's run.  Your profiles and
               |// configurations are test/${profilesName(n)} and test/${configsName(n)}.
               |#pragma once
               |
               |#include <cstdint>
               |#include <functional>
               |#include <map>
               |#include <string>
               |#include <utility>
               |#include <vector>
               |
               |#include "$pkgName/gumbox/${Ros2GumboxC.rcCompatHeader}"
               |#include "$pkgName/test/$generatorsHeaderName"
               |#include "$pkgName/test/${Ros2GumboxHarness.nodeHeaderName(n)}"
               |
               |namespace ${n}_gumbox {
               |
               |/// What a property draws: a generator per field of the pre-state container, within the bounds of the thread's
               |/// integration and compute assumes and its types' invariants that codegen recognizes (a profile derives from this
               |/// and replaces what it narrows further; one this class gains later is then the default)
               |struct DefaultProfile {
               |  // the state variables' candidate pre-state (the PS form installs it; the P form observes the initialized one)
               |  ${(stateGens, "\n")}
               |  // the inputs: a data port's value, an event-data port's payload
               |  ${(inputGens, "\n")}
               |  // the presence of an event port that is not the property's trigger
               |  ${(presenceGens, "\n")}
               |};
               |
               |/// A vector of the trigger's property: the trigger's event present, the other triggers' absent
               |template <class Profile>
               |rc::Gen<PreState> preState(Trigger trigger) {
               |  return rc::gen::exec([trigger] {
               |    (void) trigger;
               |    PreState p{};
               |    ${(stateSets, "\n")}
               |    ${(inputSets, "\n")}
               |    return p;
               |  });
               |}
               |
               |/// One configuration of the properties (arsit's UnitTestConfiguration, plus the seed, the form and the profile)
               |struct Configuration {
               |  std::string name;
               |  int numTests = 100;                  // passing trials wanted (RapidCheck's max_success)
               |  int numTestVectorGenRetries = 100;   // discards allowed per wanted trial: RapidCheck's max_discard_ratio, a
               |                                       // budget over the whole property, not per vector (approximately arsit's)
               |  bool failOnUnsatPreconditions = false;  // RapidCheck gave up (too many discards): a failure, else a warning
               |  bool verbose = false;                 // print each property's report
               |  std::uint64_t seed = 0;              // RapidCheck's seed (fixed: a run is reproducible)
               |  std::string form = "PS";             // "PS": the generated state installed; "P": the initialized state
               |  std::string profile;                 // the profile's name, for the reports
               |  std::function<rc::Gen<PreState>(Trigger)> vectors;
               |
               |  template <class Profile>
               |  static Configuration of(const std::string &name, const std::string &profileName) {
               |    Configuration c;
               |    c.name = name;
               |    c.profile = profileName;
               |    c.vectors = [](Trigger t) { return preState<Profile>(t); };
               |    return c;
               |  }
               |
               |  /// why the configuration cannot run ("" if it can)
               |  std::string problem() const {
               |    if (name.empty()) {
               |      return "a configuration needs a name";
               |    }
               |    if (numTests < 1) {
               |      return "configuration " + name + ": numTests must be at least 1, not " + std::to_string(numTests);
               |    }
               |    if (numTestVectorGenRetries < 0) {
               |      return "configuration " + name + ": numTestVectorGenRetries must not be negative, not " +
               |             std::to_string(numTestVectorGenRetries);
               |    }
               |    if (form != "P" && form != "PS") {
               |      return "configuration " + name + ": form must be P or PS, not '" + form + "'";
               |    }
               |    if (!vectors) {
               |      return "configuration " + name + " has no profile (use Configuration::of<Profile>)";
               |    }
               |    return "";
               |  }
               |};
               |
               |/// A text as an escaped C++ string literal (a newline continues it on the next line)
               |inline std::string cppEscaped(const std::string &text) {
               |  std::string s = "\"";
               |  for (char c : text) {
               |    if (c == '"' || c == '\\') {
               |      s += '\\';
               |      s += c;
               |    } else if (c == '\n') {
               |      s += "\\n\"\n      \"";  // a newline: an escape, and the literal continued on the next line
               |    } else if (c == '\r') {
               |      s += "\\r";
               |    } else if (c == '\t') {
               |      s += "\\t";
               |    } else if (static_cast<unsigned char>(c) < 0x20u) {
               |      static const char *hex = "0123456789abcdef";
               |      s += "\\x";
               |      s += hex[(static_cast<unsigned char>(c) >> 4) & 0xF];
               |      s += hex[static_cast<unsigned char>(c) & 0xF];
               |      s += "\"\"";  // ends the hex escape
               |    } else {
               |      s += c;
               |    }
               |  }
               |  return s + "\"";
               |}
               |
               |/// A record or JSON as a C++ string literal: raw, unless the text holds the raw delimiter
               |inline std::string cppLiteral(const std::string &text) {
               |  if (text.find(")hamr\"") == std::string::npos) {
               |    return "R\"hamr(" + text + ")hamr\"";
               |  }
               |  return cppEscaped(text);
               |}
               |
               |/// The fingerprint (D12): the model, the thread, the contract, the semantics, the containers' schemas (milestone 1's
               |/// descriptors) and the implementation
               |inline std::string fingerprint() {
               |  return std::string("model ") + identity::kModel + ", thread " + identity::kThread + ", contract " +
               |         std::string(identity::kContract).substr(0, 16) + ", " + identity::kSemantics + ", pre-state schema " +
               |         std::string(${prefix}_PreState_desc.schema).substr(0, 16) + ", implementation " +
               |         std::string(identity::kImplementation).substr(0, 16);
               |}
               |
               |/// Case coverage: each compute case whose assume holds in the vector (its guarantee was then tested); a map
               |/// with every case of the thread, 0 for one no trial reached
               |inline void countCases(const PreState &pre, std::map<std::string, long> &cases) {
               |  (void) pre;
               |  (void) cases;
               |  ${(caseCounts, "\n")}
               |}
               |
               |/// One property's run: RapidCheck's result, the trials, the discards by clause, and the failure found (minimized)
               |struct PropertyReport {
               |  std::string property;      // <node>.<trigger>[<configuration>]
               |  std::string trigger;
               |  std::string configuration, profile, form;
               |  std::uint64_t seed = 0;
               |  hamr::rc_compat::Outcome rc;
               |  long trials = 0;           // vectors run (passing, discarded and failing, shrink candidates included)
               |  long passed = 0;
               |  long otherFailures = 0;    // cases that failed otherwise than the failure: shrink candidates refused
               |  std::map<std::string, long> discards;  // by the clause that discarded (owner kind id)
               |  std::map<std::string, long> cases;     // the trials (not discarded) in which each compute case's assume held
               |
               |  /// the compute cases no trial reached (their assume never held): their guarantees went untested
               |  std::vector<std::string> uncoveredCases() const {
               |    std::vector<std::string> u;
               |    for (const auto &k : cases) {
               |      if (k.second == 0) {
               |        u.push_back(k.first);
               |      }
               |    }
               |    return u;
               |  }
               |  bool hasFailure = false;
               |  Trial failure;             // the final (minimal) case of the failure, which keeps the first failure's identity
               |  std::string identity;      // the failure's identity (not the namespace identity: the build's replay metadata)
               |  std::string problem;       // the configuration's problem, if it could not run
               |  bool failOnGaveUp = false;
               |
               |  /// whether the failure's JSON holds every bit of its vector (sergen JSON writes every NaN as NaN)
               |  bool exactJson() const {
               |    PreState back{};
               |    std::string why;
               |    return decodePre(encodePre(failure.pre), &back, &why) && ${prefix}_PreState_equal(&failure.pre, &back);
               |  }
               |
               |  /// The failure's replay record (D12 metadata and the envelope of its minimal pre-state; "" without a failure)
               |  std::string replayRecord() const {
               |    if (!hasFailure) {
               |      return "";
               |    }
               |    return ${n}_gumbox::replayRecord(failure.pre, form, configuration + " seed=" + std::to_string(seed) + " profile=" + profile);
               |  }
               |
               |  /// A replay test of the failure to paste into test/$n${"_"}test.cpp: its replay record through the same harness,
               |  /// asserting the same identity ("" without a failure), with the configuration's test_reset() before the trial as
               |  /// the property ran it.  A P-form record replays through the P path.  The record's envelope carries the bits the
               |  /// JSON cannot (rawBits), so the replay is exact.
               |  std::string replayTest() const {
               |    if (!hasFailure) {
               |      return "";
               |    }
               |    const std::string json = replayRecord();
               |    std::uint32_t h = 2166136261u;
               |    for (char c : json + identity) {
               |      h = (h ^ static_cast<std::uint8_t>(c)) * 16777619u;
               |    }
               |    static const char *hex = "0123456789abcdef";
               |    std::string tag;
               |    for (int i = 7; i >= 0; i--) {
               |      tag += hex[(h >> (4 * i)) & 0xF];
               |    }
               |    std::string s = "// The replay of " + property + ": " + identity + "\n" +
               |                    "// (found with seed " + std::to_string(seed) + ", configuration " + configuration + ", profile " +
               |                    profile + ", form " + form + ";\n//  RapidCheck token " + rc.token + ";\n//  " +
               |                    fingerprint() + ")\n";
    s += "#include \"$pkgName/test/${Ros2GumboxHarness.nodeHeaderName(n)}\"\n"
               |         "#include \"${configsName(n)}\"\n"
               |         "TEST(Replay, $n${"_"}" + trigger + "_" + tag + ") {\n"
               |         "  $n${"_"}gumbox::Options o;\n"
               |         "  o.testReset = $n${"_"}gumbox_configs::test_reset;\n"
               |         "  $n${"_"}gumbox::Harness h(o);\n"
               |         "  const $n${"_"}gumbox::Trial t = h.testReplay($n${"_"}gumbox::Trigger::" + trigger + ",\n"
               |         "      " + cppLiteral(json) + ");\n"
               |         "  EXPECT_EQ(t.outcome.identity(), " + cppEscaped(identity) + ") << t.outcome.describe();\n"
               |         "}\n";
               |    return s;
               |  }
               |
               |  bool ok() const {
               |    if (!problem.empty()) {
               |      return false;
               |    }
               |    switch (rc.kind) {
               |      case hamr::rc_compat::Kind::Success: return true;
               |      case hamr::rc_compat::Kind::GaveUp: return !failOnGaveUp && rc.numSuccess > 0;  // none passing: vacuous
               |      default: return false;
               |    }
               |  }
               |
               |  std::string describe() const {
               |    if (!problem.empty()) {
               |      return property + ": " + problem;
               |    }
               |    std::string s = property + ": " + hamr::rc_compat::kindName(rc.kind) + ", " + std::to_string(rc.numSuccess) +
               |                    " passing, " + std::to_string(rc.discarded) + " discarded, " + std::to_string(rc.shrinksTried) +
               |                    " shrinks tried (" + std::to_string(rc.shrinksAccepted) + " accepted)";
               |    for (const auto &d : discards) {
               |      s += "\n  discarded by " + d.first + ": " + std::to_string(d.second);
               |    }
               |    for (const auto &k : cases) {
               |      s += "\n  compute case " + k.first + ": its assume held in " + std::to_string(k.second) + " trials" +
               |           (k.second == 0 ? " (not covered)" : "");
               |    }
               |    if (rc.kind == hamr::rc_compat::Kind::GaveUp) {
               |      s += std::string("\n  gave up: too many vectors discarded") +
               |           (rc.numSuccess == 0 ? " and none passed: a failure (the property tested nothing)"
               |            : failOnGaveUp ? " (failOnUnsatPreconditions: a failure)" : " (a warning: failOnUnsatPreconditions is off)");
               |    }
               |    if (hasFailure) {
               |      s += "\n  failure (minimized): " + failure.outcome.describe() + "\n  identity: " + identity +
               |           "\n  pre-state: " + encodePre(failure.pre);
               |      if (failure.hasPost) {
               |        s += "\n  post-state: " + encodePost(failure.post);
               |      }
               |      s += "\n  seed " + std::to_string(seed) + ", configuration " + configuration + ", profile " + profile + ", form " +
               |           form + "\n  RapidCheck token: " + rc.token + "\n  " + fingerprint() + "\n  shrink candidates that failed " +
               |           "otherwise (refused): " + std::to_string(otherFailures) + "\n" + replayTest();
               |    } else if (rc.kind == hamr::rc_compat::Kind::Failure || rc.kind == hamr::rc_compat::Kind::Error) {
               |      s += "\n  " + rc.description;
               |    }
               |    return s;
               |  }
               |};
               |
               |/// Runs the trigger's property under a configuration: a vector the harness discards is RapidCheck's discard; the first
               |/// failure fixes the identity, and a later case (a shrink candidate) fails only with that identity
               |inline PropertyReport runProperty(const Configuration &c, Trigger trigger, Options options = Options()) {
               |  PropertyReport r;
               |  r.property = std::string("$n.") + to_string(trigger) + "[" + c.name + "]";
               |  r.trigger = to_string(trigger);
               |  r.configuration = c.name;
               |  r.profile = c.profile;
               |  r.form = c.form;
               |  r.seed = c.seed;
               |  r.problem = c.problem();
               |  r.failOnGaveUp = c.failOnUnsatPreconditions;
               |  if (!r.problem.empty()) {
               |    return r;
               |  }
               |  Harness h(options);
               |  const rc::Gen<PreState> vectors = c.vectors(trigger);
               |  hamr::rc_compat::Settings s;
               |  s.seed = c.seed;
               |  s.maxSuccess = c.numTests;
               |  s.maxDiscardRatio = c.numTestVectorGenRetries;
               |  const bool p = c.form == "P";
               |  // the crash supervisor's record of each case: the property, the case, a shrink candidate once it failed
               |  Context ctx;
               |  ctx.property = r.property;
               |  ctx.configuration = c.name;
               |  ctx.profile = c.profile;
               |  ctx.seed = c.seed;
               |  ctx.fingerprint = fingerprint();
               |  r.rc = hamr::rc_compat::check(r.property, s, [&] {
               |    const PreState pre = *vectors;
               |    ctx.shrinking = r.hasFailure;
               |    ctx.ordinal = r.trials + 1;
               |    h.setContext(ctx);
               |    Trial t = p ? h.testComputeP(trigger, pre) : h.testComputePS(trigger, pre);
               |    ++r.trials;
               |    if (t.outcome.discarded()) {
               |      if (!r.hasFailure) {
               |        ++r.discards[t.outcome.clauseOwner + " " + t.outcome.clauseKind + " " + t.outcome.clauseId];
               |      }
               |      RC_DISCARD("Pre_Condition_Unsat");
               |    }
               |    if (!r.hasFailure) {
               |      countCases(t.pre, r.cases);
               |    }
               |    if (t.outcome.passed()) {
               |      ++r.passed;
               |      return;
               |    }
               |    const std::string id = t.outcome.identity();
               |    if (!r.hasFailure) {
               |      r.identity = id;
               |    } else if (id != r.identity) {
               |      ++r.otherFailures;
               |      return;  // another failure: not a smaller case of this one
               |    }
               |    r.hasFailure = true;
               |    r.failure = t;
               |    RC_FAIL(t.outcome.describe());
               |  });
               |  return r;
               |}
               |
               |/// The initialization's property: one trial (the initialization has no inputs)
               |inline Trial runInitialize(Options options = Options()) {
               |  Harness h(options);
               |  Context ctx;
               |  ctx.property = "$n.initialize";
               |  ctx.fingerprint = fingerprint();
               |  h.setContext(ctx);
               |  return h.testInitialize();
               |}
               |
               |/// A replay test of a failing initialization (runInitialize) to paste into test/$n${"_"}test.cpp: the initialization
               |/// again, with the configuration's test_reset() before it, asserting the same identity ("" if it passed)
               |inline std::string initializeReplayTest(const Trial &t) {
               |  if (t.outcome.passed()) {
               |    return "";
               |  }
               |  const std::string identity = t.outcome.identity();
               |  std::uint32_t h = 2166136261u;
               |  for (char c : identity) {
               |    h = (h ^ static_cast<std::uint8_t>(c)) * 16777619u;
               |  }
               |  static const char *hex = "0123456789abcdef";
               |  std::string tag;
               |  for (int i = 7; i >= 0; i--) {
               |    tag += hex[(h >> (4 * i)) & 0xF];
               |  }
               |  return "// The replay of $n.initialize: " + identity + "\n// (" + fingerprint() + ")\n" +
               |         "#include \"$pkgName/test/${Ros2GumboxHarness.nodeHeaderName(n)}\"\n"
               |         "#include \"${configsName(n)}\"\n"
               |         "TEST(Replay, $n${"_"}initialize_" + tag + ") {\n"
               |         "  $n${"_"}gumbox::Options o;\n"
               |         "  o.testReset = $n${"_"}gumbox_configs::test_reset;\n"
               |         "  $n${"_"}gumbox::Harness h(o);\n"
               |         "  const $n${"_"}gumbox::Trial t = h.testInitialize();\n"
               |         "  EXPECT_EQ(t.outcome.identity(), " + cppEscaped(identity) + ") << t.outcome.describe();\n"
               |         "}\n";
               |}
               |
               |}  // namespace ${n}_gumbox
               |"""
  }

  /** `test/<node>_gumbox_profiles.hpp`, generated once */
  @pure def profilesFile(pkgName: String, n: String, svs: ISZ[Ros2GumboxHarness.StateVar], ins: ISZ[Ros2GumboxHarness.Port]): ST = {
    val example: String =
      if (ins.nonEmpty && ins(0).kind != GumboCGen.Kind.InEvent) ins(0).field
      else if (svs.nonEmpty) svs(0).preField
      else ""
    val exampleLine: Option[ST] =
      if (example == "") None()
      else Some(st"""//   static rc::Gen<...> $example() { return ...; }  // e.g. narrower than DefaultProfile::$example()""")
    return st"""// ${CommentTemplate.safeToEditComment}
               |// The profiles of node $n's C GUMBOX property tests: yours to edit (codegen writes this file once and then leaves
               |// it).  A profile derives from ${n}_gumbox::DefaultProfile and replaces the generators it narrows, e.g.
               |$exampleLine
               |// with RapidCheck generators (hamr::gumbox::gen::inclusive(lo, hi) includes both ends).
               |#pragma once
               |
               |#include "$pkgName/test/${propertiesHeaderName(n)}"
               |
               |namespace ${n}_gumbox_profiles {
               |
               |struct Profile : ${n}_gumbox::DefaultProfile {
               |};
               |
               |}  // namespace ${n}_gumbox_profiles
               |"""
  }

  /** `test/<node>_gumbox_configs.hpp`, generated once */
  @pure def configsFile(n: String): ST = {
    return st"""// ${CommentTemplate.safeToEditComment}
               |// The configurations of node $n's C GUMBOX property tests: yours to edit (codegen writes this file once and then
               |// leaves it).  Every configuration runs each property; the test fails with the message of an invalid one.
               |#pragma once
               |
               |#include <vector>
               |
               |#include "${profilesName(n)}"
               |
               |namespace ${n}_gumbox_configs {
               |
               |/// before each trial's construction: reset what your code keeps outside the node (globals, files, threads)
               |inline void test_reset() {
               |}
               |
               |inline std::vector<${n}_gumbox::Configuration> configurations() {
               |  ${n}_gumbox::Configuration c = ${n}_gumbox::Configuration::of<${n}_gumbox_profiles::Profile>("default", "Profile");
               |  c.numTests = 100;
               |  c.numTestVectorGenRetries = 100;
               |  c.failOnUnsatPreconditions = false;
               |  c.verbose = false;
               |  return {c};
               |}
               |
               |}  // namespace ${n}_gumbox_configs
               |"""
  }

  /** `test/<node>_test.cpp`, generated once: the node's example tests, where a failing property's replay test is
    * pasted (the C GUMBOX library links it when the property tests are built) */
  @pure def exampleTest(pkgName: String, n: String): ST = {
    return st"""// ${CommentTemplate.safeToEditComment}
               |// Example tests of node $n: yours to edit (codegen writes this file once and then leaves it).  The test API
               |// ($pkgName/test/${n}_test_api.hpp) puts inputs, calls entry points and reads outputs and state.  When a C GUMBOX
               |// property fails (test/${n}_gumbox_test.cpp), it prints a replay test, TEST(Replay, ...), of the minimal vector:
               |// paste it at the end of this file to keep the case (it needs the property tests' build, HAMR_PROPERTY_TESTS on).
               |#include <gtest/gtest.h>
               |
               |#include "$pkgName/test/${n}_test_api.hpp"
               |
               |TEST($n, constructs) {
               |  hamr::TestContext ctx;
               |  ${n}_test_access node(ctx.get());
               |  EXPECT_TRUE(node.failures().empty());
               |}
               |"""
  }

  /** `test/<node>_gumbox_test.cpp`, regenerated: the initialization test and one property test per trigger, each
    * configuration's passing trials recorded in the gtest result (hamr_trials_<i>) for compile mode to check */
  @pure def propertyTest(pkgName: String, n: String, path: ISZ[String], trigNames: ISZ[String]): ST = {
    val tests: ISZ[ST] = for (t <- trigNames) yield
      st"""TEST(${n}_gumbox, compute_$t) {
          |  const std::vector<${n}_gumbox::Configuration> configurations = ${n}_gumbox_configs::configurations();
          |  EXPECT_FALSE(configurations.empty()) << "test/${configsName(n)} gives no configuration: nothing is tested";
          |  int i = 0;
          |  for (const ${n}_gumbox::Configuration &c : configurations) {
          |    const ${n}_gumbox::PropertyReport r = ${n}_gumbox::runProperty(c, ${n}_gumbox::Trigger::$t, options());
          |    recordTrials(i++, c, r);
          |    const bool uncovered = r.ok() && !r.uncoveredCases().empty();
          |    if (c.verbose || !r.ok() || r.rc.kind == hamr::rc_compat::Kind::GaveUp || uncovered) {
          |      std::cout << r.describe() << std::endl;
          |    }
          |    if (uncovered) {
          |      std::cout << "warning: " << r.property << " reached no vector of compute case(s)";
          |      for (const std::string &k : r.uncoveredCases()) {
          |        std::cout << " " << k;
          |      }
          |      std::cout << ": a profile reaching them tests their guarantees" << std::endl;
          |    }
          |    EXPECT_TRUE(r.ok()) << r.describe();
          |  }
          |}"""
    return st"""// The C GUMBOX property tests of node $n (thread ${(path, ".")}): milestone 3 of
               |// doc/CppPythonTestingAndMonitoring-design.md.
               |// ${CommentTemplate.doNotEditComment}
               |// One test per entry point (the initialization, each dispatch trigger or the periodic entry point), each running
               |// every configuration of test/${configsName(n)} (your profiles: test/${profilesName(n)}).  Each trial runs on a
               |// fresh node; what your code keeps outside the node is reset by test_reset() there.  The binary runs under the
               |// crash supervisor (${Ros2GumboxC.supervisorHeader}): a crash is reported with its vector as a replay test.  Each
               |// configuration's passing trials are in the test's result (hamr_trials_<i>).
               |#include <gtest/gtest.h>
               |
               |#include <iostream>
               |#include <string>
               |
               |#include "${Ros2GumboxC.supervisorGtestHeader}"
               |#include "${configsName(n)}"
               |
               |static ${n}_gumbox::Options options() {
               |  ${n}_gumbox::Options o;
               |  o.testReset = ${n}_gumbox_configs::test_reset;
               |  return o;
               |}
               |
               |// the passing trials of configuration i in the test's result (gtest XML: hamr_trials_<i>), so that a property that
               |// passes having run fewer trials than wanted (RapidCheck gave up and failOnUnsatPreconditions is off) shows there
               |static void recordTrials(int i, const ${n}_gumbox::Configuration &c, const ${n}_gumbox::PropertyReport &r) {
               |  ::testing::Test::RecordProperty("hamr_trials_" + std::to_string(i), c.name + ": " + std::to_string(r.rc.numSuccess) +
               |                                  " of " + std::to_string(c.numTests) + " passing trials, " +
               |                                  hamr::rc_compat::kindName(r.rc.kind));
               |}
               |
               |TEST(${n}_gumbox, initialize) {
               |  const ${n}_gumbox::Trial t = ${n}_gumbox::runInitialize(options());
               |  if (!t.outcome.passed()) {
               |    std::cout << ${n}_gumbox::initializeReplayTest(t) << std::endl;
               |  }
               |  EXPECT_TRUE(t.outcome.passed()) << t.outcome.describe() << "\n  post-state: " << ${n}_gumbox::encodePost(t.post);
               |}
               |
               |${(tests, "\n\n")}
               |
               |int main(int argc, char **argv) {
               |  return hamr::gumbox::supervisor::gtestMain(argc, argv);
               |}
               |"""
  }
}
