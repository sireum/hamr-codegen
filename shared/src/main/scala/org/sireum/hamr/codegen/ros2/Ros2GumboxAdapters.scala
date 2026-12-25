// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.gumboc.{GumboCGen, GumboCTypes}
import org.sireum.hamr.codegen.common.types.{AadlType, ArrayType, BaseType, EnumType, RecordType}

/** The ROS 2 C++ adapters of the C GUMBOX (milestone 3, piece 3d, of doc/CppPythonTestingAndMonitoring-design.md,
  * section 1 "Adapters" and "Representability"): `hamr_gumbox_ros_adapters.hpp` in `include/<pkg>/gumbox/`
  * (regenerated), one `from_ros` (ROS message -> portable C value) and one `to_ros` (portable C value -> ROS
  * message) per type of the package's C GUMBOX containers and what they reach, overloaded on the ROS type:
  *
  * - a base type's wrapper message: its `data` field; a Character is the message's `char` (a byte: the code point
  *   0-255; a larger code point cannot be sent: rejected), a String its `string` (rejected, both ways, when longer
  *   than the portable capacity in bytes or not valid UTF-8);
  * - an enum message: its one `uint8` field, a value outside the literals rejected both ways;
  * - an array message: its `arr` field, element by element (the C GUMBOX's arrays are fixed and one-dimensional);
  * - a record message: field by field (the message's names are `RosUtil.rosFieldName` of the model's);
  * - a platform-provided type: its mirror fields only, the native fields of the same names (a compile-time check
  *   that each has the C type the mirror declares); `to_ros` leaves the undisclosed fields as they are
  *   (default-constructed, in a test). A mirror field that is an enum, an array or a model-defined record has no
  *   adapter yet (reported).
  *
  * A rejection returns false with the reason and the value path below the converted value (`.field` and `[index]`
  * with the model's names, as the codec's and the replay sidecar's paths), which the caller prefixes with the port
  * or state variable; the output is then partially written. */
object Ros2GumboxAdapters {

  val headerName: String = "hamr_gumbox_ros_adapters.hpp"

  /** The adapters header, and the types without an adapter: (type name, why). */
  @datatype class Result(val header: ST, val unsupported: ISZ[(String, String)])

  /** The types of the threads' container parameters, each after the types it reaches (unique by name). */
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
          // a mirror's base-typed fields are the native message's own fields, not wrapper messages: only a mirror
          // field that is itself platform-provided has an adapter of its own
          for (f <- r.fields.values if !RosUtil.isPlatformProvided(t) || RosUtil.isPlatformProvided(f)) {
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

  @pure def lookup(datatypeMap: Map[AadlType, Ros2Datatype], t: AadlType): Option[Ros2Datatype] = {
    for (e <- datatypeMap.entries if e._1.name == t.name) {
      return Some(e._2)
    }
    return None()
  }

  @pure def isString(t: AadlType): B = {
    return t.name == GumboCTypes.stringTypeName
  }

  @pure def isCharacter(t: AadlType): B = {
    return t.name == "Base_Types::Character"
  }

  /** whether the portable value is passed by value (a scalar) or by const reference */
  @pure def byValue(t: AadlType): B = {
    return !isString(t) && (t.isInstanceOf[BaseType] || t.isInstanceOf[EnumType])
  }

  def generate(pkgName: String, threads: ISZ[GumboCGen.ThreadFiles], datatypeMap: Map[AadlType, Ros2Datatype]): Result = {
    val interfacesPkg = s"${pkgName}_interfaces"
    var unsupported = ISZ[(String, String)]()
    var done = Set.empty[String]
    var rosTypes = ISZ[String]()
    var defs = ISZ[ST]()

    def fail(t: AadlType, why: String): Unit = {
      unsupported = unsupported :+ ((t.name, why))
      return
    }

    /** a mirror field's conversion statements (from_ros, to_ros), or why it has none */
    def mirrorField(owner: String, native: String, fname: String, ft: AadlType): Either[(ST, ST), String] = {
      val cf = GumboCTypes.fieldName(fname)
      val ctype = GumboCTypes.cName(ft)
      if (isString(ft)) {
        return Either.Left((
          st"""static_assert(std::is_same<decltype($native::$fname), std::string>::value, "the mirror field $fname of $owner is a String: the native field must be a string");
              |if (!detail::string_from_ros(m.$fname, &out->$cf, e)) { e->within(".$fname"); return false; }""",
          st"""if (!detail::string_to_ros(v.$cf, &out->$fname, e)) { e->within(".$fname"); return false; }"""))
      }
      if (isCharacter(ft)) {
        return Either.Left((
          st"""static_assert(sizeof(decltype($native::$fname)) == 1 && std::is_integral<decltype($native::$fname)>::value && !std::is_same<decltype($native::$fname), bool>::value, "the mirror field $fname of $owner is a Character: the native field must be a char (a one-byte integer, not bool)");
              |out->$cf = detail::char_from_ros(m.$fname);""",
          st"""if (!detail::char_to_ros(v.$cf, &out->$fname, e)) { e->within(".$fname"); return false; }"""))
      }
      ft match {
        case _: BaseType =>
          return Either.Left((
            st"""static_assert(std::is_same<decltype($native::$fname), $ctype>::value, "the mirror field $fname of $owner is ${ft.name}: the native field must be a $ctype");
                |out->$cf = m.$fname;""",
            st"out->$fname = v.$cf;"))
        case _: RecordType if RosUtil.isPlatformProvided(ft) && done.contains(ft.name) =>
          return Either.Left((
            st"""if (!from_ros(m.$fname, &out->$cf, e)) { e->within(".$fname"); return false; }""",
            st"""if (!to_ros(v.$cf, &out->$fname, e)) { e->within(".$fname"); return false; }"""))
        case _: RecordType if RosUtil.isPlatformProvided(ft) =>
          return Either.Right(s"its mirror field $fname has the type ${ft.name}, which has no adapter")
        case _ =>
          return Either.Right(s"its mirror field $fname is ${ft.name}: a mirror field that is an enum, an array or a model-defined record has no adapter yet")
      }
    }

    /** the definitions of t's from_ros and to_ros, or why it has none */
    def adapters(t: AadlType, rt: String): Either[ST, String] = {
      val ct = GumboCTypes.cName(t)
      val vparam: ST = if (byValue(t)) st"$ct v" else st"const $ct& v"
      if (RosUtil.isPlatformProvided(t)) {
        t match {
          case r: RecordType =>
            var froms = ISZ[ST]()
            var tos = ISZ[ST]()
            for (f <- r.fields.entries) {
              mirrorField(t.name, rt, f._1, f._2) match {
                case Either.Left((a, b)) =>
                  froms = froms :+ a
                  tos = tos :+ b
                case Either.Right(why) => return Either.Right(why)
              }
            }
            return Either.Left(
              st"""// ${t.name}, platform-provided: its mirror fields only (to_ros leaves the native fields the model does not
                  |// disclose as they are)
                  |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) {
                  |  (void) m; (void) out; (void) e;
                  |  ${(froms, "\n")}
                  |  return true;
                  |}
                  |
                  |inline bool to_ros($vparam, $rt* out, AdapterError* e) {
                  |  (void) v; (void) out; (void) e;
                  |  ${(tos, "\n")}
                  |  return true;
                  |}""")
          case _ => return Either.Right("a platform-provided type that is not a record")
        }
      }
      if (isString(t)) {
        return Either.Left(
          st"""// ${t.name}: the message's string, at most HAMR_STRING_CAPACITY bytes of UTF-8
              |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) { return detail::string_from_ros(m.data, out, e); }
              |
              |inline bool to_ros($vparam, $rt* out, AdapterError* e) { return detail::string_to_ros(v, &out->data, e); }""")
      }
      if (isCharacter(t)) {
        return Either.Left(
          st"""// ${t.name}: the message's char, one byte (the code points 0-255)
              |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) { (void) e; *out = detail::char_from_ros(m.data); return true; }
              |
              |inline bool to_ros($vparam, $rt* out, AdapterError* e) { return detail::char_to_ros(v, &out->data, e); }""")
      }
      t match {
        case _: BaseType =>
          return Either.Left(
            st"""// ${t.name}
                |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) { (void) e; *out = m.data; return true; }
                |
                |inline bool to_ros($vparam, $rt* out, AdapterError* e) { (void) e; out->data = v; return true; }""")
        case en: EnumType =>
          val f = RosUtil.rosFieldName(t.name)
          val n = en.values.size
          return Either.Left(
            st"""// ${t.name}: the message's $f, one of its $n literals
                |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) {
                |  if (!detail::enum_in_range(m.$f, ${n}u, "${t.name}", e)) { return false; }
                |  *out = static_cast<$ct>(m.$f);
                |  return true;
                |}
                |
                |inline bool to_ros($vparam, $rt* out, AdapterError* e) {
                |  if (!detail::enum_in_range(v, ${n}u, "${t.name}", e)) { return false; }
                |  out->$f = static_cast<decltype(out->$f)>(v);
                |  return true;
                |}""")
        case a: ArrayType =>
          if (a.dimensions.size != 1 || a.dimensions(0) <= 0) {
            return Either.Right("not a fixed one-dimensional array")
          }
          if (!done.contains(a.baseType.name)) {
            return Either.Right(s"its element type ${a.baseType.name} has no adapter")
          }
          val dim = a.dimensions(0)
          return Either.Left(
            st"""// ${t.name}: the message's arr, $dim elements
                |static_assert(std::tuple_size<decltype($rt::arr)>::value == ${dim}u, "the message of ${t.name} has $dim elements");
                |
                |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) {
                |  for (std::size_t i = 0; i < ${dim}u; i++) {
                |    if (!from_ros(m.arr[i], &out->elems[i], e)) { e->within(detail::index(i)); return false; }
                |  }
                |  return true;
                |}
                |
                |inline bool to_ros($vparam, $rt* out, AdapterError* e) {
                |  for (std::size_t i = 0; i < ${dim}u; i++) {
                |    if (!to_ros(v.elems[i], &out->arr[i], e)) { e->within(detail::index(i)); return false; }
                |  }
                |  return true;
                |}""")
        case r: RecordType =>
          var froms = ISZ[ST]()
          var tos = ISZ[ST]()
          for (f <- r.fields.entries) {
            if (!done.contains(f._2.name)) {
              return Either.Right(s"its field ${f._1} has the type ${f._2.name}, which has no adapter")
            }
            val rf = RosUtil.rosFieldName(f._1)
            val cf = GumboCTypes.fieldName(f._1)
            froms = froms :+ st"""if (!from_ros(m.$rf, &out->$cf, e)) { e->within(".${f._1}"); return false; }"""
            tos = tos :+ st"""if (!to_ros(v.$cf, &out->$rf, e)) { e->within(".${f._1}"); return false; }"""
          }
          return Either.Left(
            st"""// ${t.name}
                |inline bool from_ros(const $rt& m, $ct* out, AdapterError* e) {
                |  (void) m; (void) out; (void) e;
                |  ${(froms, "\n")}
                |  return true;
                |}
                |
                |inline bool to_ros($vparam, $rt* out, AdapterError* e) {
                |  (void) v; (void) out; (void) e;
                |  ${(tos, "\n")}
                |  return true;
                |}""")
        case _ => return Either.Right("not a type of the C GUMBOX's profile")
      }
    }

    for (t <- closure(threads)) {
      lookup(datatypeMap, t) match {
        case Some(dt) =>
          val rt = dt.cppType(interfacesPkg)
          if (ops.ISZOps(rosTypes).contains(rt)) {
            fail(t, s"its message $rt is another adapted type's too")
          } else {
            adapters(t, rt) match {
              case Either.Left(d) =>
                done = done + t.name
                rosTypes = rosTypes :+ rt
                defs = defs :+ d
              case Either.Right(why) => fail(t, why)
            }
          }
        case _ => fail(t, "it has no ROS message")
      }
    }

    val includes = Generator.genCppHeaderFileMsgTypeIncludes(rosTypes)
    val header =
      st"""// The ROS 2 C++ adapters of the C GUMBOX of package $pkgName: each type of the C GUMBOX's containers from and
          |// to its ROS message (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md, section 1, "Adapters" and
          |// "Representability").  Each function returns false when the value cannot be represented on the other side,
          |// with the reason and the value path below the converted value in *e (*out is then partially written).
          |#ifndef HAMR_GUMBOX_ROS_ADAPTERS_HPP
          |#define HAMR_GUMBOX_ROS_ADAPTERS_HPP
          |
          |#include <array>
          |#include <cstddef>
          |#include <cstdint>
          |#include <cstring>
          |#include <string>
          |#include <type_traits>
          |
          |#include "hamr_gumbox_types.h"
          |
          |${(includes, "\n")}
          |
          |namespace hamr {
          |namespace gumbox {
          |namespace ros {
          |
          |/// Why a value could not be converted: the reason, and the value path below the converted value (".field" and
          |/// "[index]", with the model's names)
          |struct AdapterError {
          |  std::string path;
          |  std::string reason;
          |
          |  void fail(const std::string& why) {
          |    path.clear();
          |    reason = why;
          |  }
          |
          |  /// prefixes the path with an enclosing field or index, as a rejection returns through the enclosing values
          |  void within(const std::string& segment) {
          |    path = segment + path;
          |  }
          |};
          |
          |namespace detail {
          |
          |inline std::string index(std::size_t i) {
          |  return "[" + std::to_string(i) + "]";
          |}
          |
          |/// a ROS char (rosidl: a byte) as a code point, 0-255
          |template <typename T>
          |inline uint32_t char_from_ros(T c) {
          |  static_assert(sizeof(T) == 1, "a ROS char is one byte");
          |  return static_cast<uint32_t>(static_cast<uint8_t>(c));
          |}
          |
          |/// a code point as a ROS char: only 0-255 fit
          |template <typename T>
          |inline bool char_to_ros(uint32_t v, T* out, AdapterError* e) {
          |  static_assert(sizeof(T) == 1, "a ROS char is one byte");
          |  if (v > 0xFFu) {
          |    e->fail("the Character " + std::to_string(v) + " is not a ROS char (a byte: the code points 0-255)");
          |    return false;
          |  }
          |  *out = static_cast<T>(v);
          |  return true;
          |}
          |
          |#ifdef HAMR_STRING_CAPACITY
          |// (the model's Strings: hamr_gumbox_types.h defines hamr_String and its capacity only when the model has one)
          |inline bool string_from_ros(const std::string& s, hamr_String* out, AdapterError* e) {
          |  if (s.size() > HAMR_STRING_CAPACITY) {
          |    e->fail("a string of " + std::to_string(s.size()) + " bytes is longer than the String capacity of " +
          |            std::to_string(HAMR_STRING_CAPACITY) + " bytes");
          |    return false;
          |  }
          |  if (!hamr_utf8_valid(reinterpret_cast<const uint8_t*>(s.data()), static_cast<uint32_t>(s.size()))) {
          |    e->fail("the string is not valid UTF-8");
          |    return false;
          |  }
          |  out->len = static_cast<uint32_t>(s.size());
          |  std::memset(out->bytes, 0, sizeof(out->bytes));
          |  if (!s.empty()) {
          |    std::memcpy(out->bytes, s.data(), s.size());
          |  }
          |  return true;
          |}
          |
          |inline bool string_to_ros(const hamr_String& v, std::string* out, AdapterError* e) {
          |  if (v.len > HAMR_STRING_CAPACITY) {
          |    e->fail("the String's length " + std::to_string(v.len) + " exceeds its capacity of " +
          |            std::to_string(HAMR_STRING_CAPACITY) + " bytes");
          |    return false;
          |  }
          |  if (!hamr_utf8_valid(v.bytes, v.len)) {
          |    e->fail("the String is not valid UTF-8");
          |    return false;
          |  }
          |  out->assign(reinterpret_cast<const char*>(v.bytes), v.len);
          |  return true;
          |}
          |#endif
          |
          |template <typename T>
          |inline bool enum_in_range(T v, uint32_t literals, const char* type, AdapterError* e) {
          |  if (static_cast<uint64_t>(v) >= literals) {
          |    e->fail("the value " + std::to_string(static_cast<uint64_t>(v)) + " is outside the " + std::to_string(literals) +
          |            " literals of " + type);
          |    return false;
          |  }
          |  return true;
          |}
          |
          |}  // namespace detail
          |
          |${(defs, "\n\n")}
          |
          |}  // namespace ros
          |}  // namespace gumbox
          |}  // namespace hamr
          |
          |#endif  // HAMR_GUMBOX_ROS_ADAPTERS_HPP
          |"""
    return Result(header = header, unsupported = unsupported)
  }
}
