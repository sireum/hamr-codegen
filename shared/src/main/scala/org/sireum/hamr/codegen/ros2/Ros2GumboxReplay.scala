// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.gumboc.{GumboCDesc, GumboCGen}
import org.sireum.hamr.codegen.common.symbols.{AadlThread, GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, ArrayType, RecordType}

/** The replay metadata of the C GUMBOX property tests (milestone 3, piece 3f3; D12 of
  * doc/CppPythonTestingAndMonitoring-design.md): what a replay record binds besides milestone 1's envelope (which binds
  * the codec, the thread, the predicate and the containers' schemas, and carries the rawBits sidecar):
  *
  * - the model (the root system instance);
  * - the contract identity: SHA3-256 of the canonical text of the thread's contracts and their dependency closure --
  *   its GUMBO subclause (state, functions, integration constraints, initialize and compute clauses), the datatype
  *   invariants of every type its containers reach, and the model's GUMBO libraries (all of them: conservative, a
  *   library function the thread does not call changes it too), each pretty-printed (no positions, so moving text in
  *   the model does not change it);
  * - the semantics version of the C GUMBOX and its schema version;
  * - the form (P or PS: either replays as PS, the P form's pre-state being the one the trial observed), the schedule
  *   (none: a unit trial), and the configuration (recorded, for the report: the vector fully determines a unit trial);
  * - the implementation identity: SHA-256 of the node's user source and header, computed by CMake when it configures;
  *   a mismatch only warns (replaying against changed code is the point of a regression test).
  *
  * A record whose model, thread, contract, semantics or schedule differ from the replaying build's is rejected before
  * any component runs, as is one whose envelope does not fit the codec and the containers. */
object Ros2GumboxReplay {

  val recordVersion: String = "hamr-replay 1"

  val semanticsVersion: String = "hamr-gumbox-c semantics 1"

  @pure def semantics: String = {
    return s"$semanticsVersion; ${GumboCDesc.schemaVersion}"
  }

  @pure def modelName(symbolTable: SymbolTable): String = {
    return st"${(symbolTable.rootSystem.path, ".")}".render
  }

  /** the types a thread's containers reach (records and arrays, mirrors included), by name */
  @pure def reached(tf: GumboCGen.ThreadFiles): ISZ[AadlType] = {
    var r = ISZ[AadlType]()
    var seen = Set.empty[String]
    def visit(t: AadlType): Unit = {
      if (seen.contains(t.name)) {
        return
      }
      seen = seen + t.name
      r = r :+ t
      t match {
        case rt: RecordType =>
          for (f <- rt.fields.values) {
            visit(f)
          }
        case a: ArrayType => visit(a.baseType)
        case _ =>
      }
      return
    }
    for (p <- tf.pre ++ tf.post; vt <- p.valueType.toIS) {
      visit(vt)
    }
    return r
  }

  /** the canonical text of a thread's contracts and their dependency closure */
  @pure def contractText(thread: AadlThread, tf: GumboCGen.ThreadFiles, symbolTable: SymbolTable): String = {
    var parts = ISZ[ST](st"hamr-contract 1", st"thread ${(thread.path, ".")}")
    symbolTable.annexClauseInfos.get(thread.path) match {
      case Some(infos) =>
        for (info <- infos) {
          info match {
            case g: GclAnnexClauseInfo => parts = parts :+ st"subclause ${g.annex.prettyST}"
            case _ =>
          }
        }
      case _ =>
    }
    val names: ISZ[String] = ops.ISZOps(for (t <- reached(tf)) yield t.name).sortWith((a: String, b: String) => a < b)
    for (n <- names) {
      symbolTable.annexClauseInfos.get(ISZ(n)) match {
        case Some(infos) =>
          for (info <- infos) {
            info match {
              case g: GclAnnexClauseInfo if g.annex.invariants.nonEmpty =>
                parts = parts :+ st"invariants of $n ${g.annex.prettyST}"
              case _ =>
            }
          }
        case _ =>
      }
    }
    var libs = ISZ[(String, ST)]()
    for (l <- symbolTable.annexLibInfos) {
      l match {
        case g: GclAnnexLibInfo => libs = libs :+ ((st"${(g.name, "::")}".render, g.annex.prettyST))
        case _ =>
      }
    }
    for (l <- ops.ISZOps(libs).sortWith((a: (String, ST), b: (String, ST)) => a._1 < b._1)) {
      parts = parts :+ st"library ${l._1} ${l._2}"
    }
    return st"${(parts, "\n")}".render
  }

  @pure def contractHash(thread: AadlThread, tf: GumboCGen.ThreadFiles, symbolTable: SymbolTable): String = {
    return GumboCDesc.hashHex(contractText(thread, tf, symbolTable))
  }

  /** the CMake lines computing a node's implementation identity and giving it to the node's test targets */
  @pure def cmakeImplementation(pkgName: String, nodeName: String): ST = {
    val src = s"$${CMAKE_CURRENT_SOURCE_DIR}/src/user_code/${nodeName}${Generator.cpp_src_node_name_suffix}"
    val hdr = s"$${CMAKE_CURRENT_SOURCE_DIR}/include/$pkgName/user_headers/${nodeName}_src.hpp"
    val v = s"HAMR_IMPLEMENTATION_$nodeName"
    return st"""# the implementation identity of $nodeName for its replay records (a mismatch only warns): its user source and
               |# header's SHA-256, computed when CMake configures (editing either reconfigures)
               |set($v "unknown")
               |if(EXISTS "$src" AND EXISTS "$hdr")
               |    file(READ "$src" HAMR_IMPLEMENTATION_SRC)
               |    file(READ "$hdr" HAMR_IMPLEMENTATION_HDR)
               |    string(SHA256 $v "$${HAMR_IMPLEMENTATION_SRC}$${HAMR_IMPLEMENTATION_HDR}")
               |    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "$src" "$hdr")
               |endif()
               |target_compile_definitions(${nodeName}_gumbox_test PRIVATE $v="$${$v}")
               |if(TARGET ${nodeName}_test)
               |    target_compile_definitions(${nodeName}_test PRIVATE $v="$${$v}")
               |endif()"""
  }
}
