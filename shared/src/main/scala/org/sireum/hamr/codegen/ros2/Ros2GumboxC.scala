// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, MapValue, Store}
import org.sireum.hamr.codegen.common.containers.Marker
import org.sireum.hamr.codegen.common.gumboc.{GumboCDesc, GumboCGen, GumboCTypes}
import org.sireum.hamr.codegen.common.symbols.{AadlPort, AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes}
import org.sireum.message.Reporter

/** The C GUMBOX in the ROS 2 C++ node package (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md, M3-e):
  * the C GUMBOX of the package's strict C++ threads with contracts in `include/<pkg>/gumbox/` and
  * `src/gumbox/` (regenerated), built as the static library `<pkg>_gumbox` inside `if(BUILD_TESTING)`, and per
  * such node the generated property test `test/<node>_gumbox_test.cpp`, built as `<node>_gumbox_test` with
  * RapidCheck (the pinned commit's archive, hash-checked; `FETCHCONTENT_SOURCE_DIR_RAPIDCHECK` for an offline
  * build) and the C++ support header `hamr_rc_compat.hpp`, under the crash supervisor (`hamr_gumbox_supervisor.hpp`
  * and its gtest main, `hamr_gumbox_supervisor_gtest.hpp`: the test binary runs itself as its child, piece 3g); the
  * ROS adapters of the containers' types, `hamr_gumbox_ros_adapters.hpp` (Ros2GumboxAdapters).
  *
  * P and PS forms: the C containers are the PS form (milestone 1). A P-form trial runs on a freshly
  * initialized node, so its vector is recorded as a PS container whose pre-state is the state the trial
  * observed (its inputs, and the state once observed), with the form named in the replay metadata (3f): a P
  * record replays through the P path (construction, initialization, the inputs from the record), and the
  * descriptors, codec tags and schema hashes stay those of milestone 1. */
object Ros2GumboxC {

  val toolName: String = "Ros2GumboxC"

  val KEY_RUNTIME: String = "KEY_ROS2_GUMBOX_RUNTIME"

  /** RapidCheck's pinned commit and the SHA-256 of GitHub's archive of it (milestone 3, piece 3s) */
  val rapidcheckPin: String = "2c3c4365aca21ef4e612768fdc95b1ce8b39a651"
  val rapidcheckSha256: String = "d7c87d2a728b9cd7adec09aed44f34938cd1b0928b373f9b490c5b2f6d5ab9dc"

  val rcCompatHeader: String = "hamr_rc_compat.hpp"

  /** the crash supervisor (milestone 3, piece 3g): its runtime, and its gtest main for the property tests */
  val supervisorHeader: String = "hamr_gumbox_supervisor.hpp"
  val supervisorGtestHeader: String = "hamr_gumbox_supervisor_gtest.hpp"

  /** the runtime files the JVM side supplies, by "gumbox-c/<name>" and "gumbox-cpp/<name>" */
  @strictpure def getRuntime(store: Store): Map[String, String] =
    store.get(KEY_RUNTIME) match {
      case Some(m) => m.asInstanceOf[MapValue[String, String]].map
      case _ => Map.empty[String, String]
    }

  @strictpure def putRuntime(store: Store, files: Map[String, String]): Store =
    store + KEY_RUNTIME ~> MapValue(files)

  /** A node with a C GUMBOX: its node name (`<node>_lib`, `<node>_gumbox_test`), its thread's path and C prefix. */
  @datatype class Node(val nodeName: String, val path: IdPath, val prefix: String)

  /** What the package gets: its files (Generator's tuples), the library's sources (package-relative), the
    * libraries the library links, and the nodes with a C GUMBOX. */
  @datatype class Pkg(val files: ISZ[(ISZ[String], ST, B, ISZ[Marker])],
                      val sources: ISZ[String],
                      val libraries: ISZ[String],
                      val nodes: ISZ[Node]) {
    @strictpure def isEmpty: B = nodes.isEmpty
  }

  val empty: Pkg = Pkg(files = ISZ(), sources = ISZ(), libraries = ISZ(), nodes = ISZ())

  /** The C GUMBOX of `threads` (the package's strict C++ threads) for the package `pkgName`; empty when none
    * of them has contracts the C GUMBOX checks (then only the run's warnings are reported). The C GUMBOX's
    * errors (a contract it cannot translate yet, a name clash) are reported as **warnings**: the thread they
    * concern gets no C GUMBOX and no property test, and the node package is generated all the same (an error
    * would stop the whole ROS 2 generation of a model arsit accepts). `datatypeMap` holds the ROS messages of the
    * model's types (Ros2Codegen's), which the adapters convert from and to; a type without an adapter is reported
    * as a warning. */
  def generate(pkgName: String, threads: ISZ[AadlThread], symbolTable: SymbolTable, aadlTypes: AadlTypes,
               datatypeMap: Map[AadlType, Ros2Datatype], store: Store, maxStringSize: Z, reporter: Reporter): Pkg = {
    if (threads.isEmpty) {
      return empty
    }
    val r = Reporter.create
    val f = GumboCGen.generateFor(symbolTable = symbolTable, aadlTypes = aadlTypes, store = store,
      maxStringSize = maxStringSize, threads = for (t <- threads) yield t.path, reporter = r)
    var problems: Z = 0
    for (m <- r.messages) {
      if (m.isError && !m.isInternalError) {
        problems = problems + 1
        reporter.warn(m.posOpt, m.kind, m.text)
      } else if (!m.isInfo || f.threads.nonEmpty) {
        reporter.report(m)
      }
    }
    if (problems > 0) {
      reporter.warn(None(), toolName,
        s"The C GUMBOX reported $problems problem(s), above as warnings: the threads they concern get no C GUMBOX and no property test; the ROS 2 packages are generated without them")
    }
    if (f.threads.isEmpty) {
      return empty
    }

    val runtime = getRuntime(store)
    if (runtime.isEmpty) {
      reporter.error(None(), toolName,
        "The C GUMBOX runtime is not available on this platform (it is a JVM resource): the C++ nodes get no C GUMBOX")
      return empty
    }

    val incDir: ISZ[String] = ISZ("src", pkgName, "include", pkgName, "gumbox")
    val srcDir: ISZ[String] = ISZ("src", pkgName, "src", "gumbox")
    var files = ISZ[(ISZ[String], ST, B, ISZ[Marker])]()
    var sources = ISZ[String]()
    def header(name: String, content: ST): Unit = {
      files = files :+ ((incDir :+ name, regenerated(content), T, ISZ[Marker]()))
    }
    def source(name: String, content: ST): Unit = {
      files = files :+ ((srcDir :+ name, regenerated(content), T, ISZ[Marker]()))
      sources = sources :+ s"src/gumbox/$name"
    }
    def runtimeFile(dir: String, name: String): Option[ST] = {
      runtime.get(s"$dir/$name") match {
        case Some(text) => return Some(st"$text")
        case _ =>
          reporter.error(None(), toolName, s"The C GUMBOX runtime file $dir/$name is missing")
          return None()
      }
    }

    // the runtime: the header every file includes, and the codec backends' runtime sources and headers
    var rtHeaders = ISZ[String]("hamr_gumbox_rt.h")
    var rtSources = ISZ[String]()
    var libraries = ISZ[String]()
    for (c <- f.codecs) {
      for (h <- c.deps.runtimeHeaders if !ops.ISZOps(rtHeaders).contains(h)) {
        rtHeaders = rtHeaders :+ h
      }
      for (s <- c.deps.runtimeSources if !ops.ISZOps(rtSources).contains(s)) {
        rtSources = rtSources :+ s
      }
      for (l <- c.deps.libraries if !ops.ISZOps(libraries).contains(l)) {
        libraries = libraries :+ l
      }
    }
    for (h <- rtHeaders) {
      runtimeFile("gumbox-c", h) match {
        case Some(c) => header(h, c)
        case _ =>
      }
    }
    for (s <- rtSources) {
      runtimeFile("gumbox-c", s) match {
        case Some(c) => source(s, c)
        case _ =>
      }
    }
    for (h <- ISZ(rcCompatHeader, supervisorHeader, supervisorGtestHeader)) {
      runtimeFile("gumbox-cpp", h) match {
        case Some(c) => header(h, c)
        case _ =>
      }
    }

    // the model's files
    header("hamr_gumbox_types.h", f.types)
    header("hamr_gumbox.hpp", f.cppHeader)
    f.invariantsHeader match {
      case Some(h) => header(s"${GumboCGen.invariantsName}.h", h)
      case _ =>
    }
    f.invariantsSource match {
      case Some(s) => source(s"${GumboCGen.invariantsName}.c", s)
      case _ =>
    }
    f.invariantsCppHeader match {
      case Some(h) => header(s"${GumboCGen.invariantsName}.hpp", h)
      case _ =>
    }
    for (t <- f.threads) {
      header(s"${t.prefix}_gumbox.h", t.header)
      source(s"${t.prefix}_gumbox.c", t.source)
      header(s"${t.prefix}_gumbox.hpp", t.cppHeader)
      header(s"${t.prefix}_codec.h", t.codecHeader)
    }
    f.descHeader match {
      case Some(h) => header(GumboCDesc.headerName, h)
      case _ =>
    }
    f.descSource match {
      case Some(s) => source(GumboCDesc.sourceName, s)
      case _ =>
    }
    // (not the schema text, hamr_gumbox_schema.txt: the descriptors' hashes are over it as it is, and a regenerated
    // file must carry the do-not-edit comment; the hashes are compiled into the descriptors)
    for (c <- f.codecs; cf <- c.files) {
      if (ops.StringOps(cf._1).endsWith(".c")) {
        source(cf._1, cf._2)
      } else {
        header(cf._1, cf._2)
      }
    }

    // the ROS adapters of the containers' types
    val adapters = Ros2GumboxAdapters.generate(pkgName = pkgName, threads = f.threads, datatypeMap = datatypeMap)
    header(Ros2GumboxAdapters.headerName, adapters.header)
    for (u <- adapters.unsupported) {
      reporter.warn(None(), toolName,
        s"The C GUMBOX's type ${u._1} has no ROS adapter: ${u._2}; the property tests of the nodes using it cannot convert its values")
    }

    // the nodes, their harnesses and their generated property tests
    header(Ros2GumboxHarness.commonHeaderName, Ros2GumboxHarness.commonHeader)
    var nodes = ISZ[Node]()
    var harnessed = ISZ[String]()
    var propertyTests = ISZ[(String, ST)]()
    for (tf <- f.threads) {
      for (t <- threads if t.path == tf.path) {
        val node = Node(nodeName = Generator.genNodeName(t), path = t.path, prefix = tf.prefix)
        nodes = nodes :+ node
        val unadapted: ISZ[String] = for (rt <- Ros2GumboxReplay.reached(tf) if ops.ISZOps(adapters.unsupported).exists(
          (u: (String, String)) => u._1 == rt.name)) yield rt.name
        val described: Either[(ISZ[Ros2GumboxHarness.Port], ISZ[Ros2GumboxHarness.Port], ISZ[Ros2GumboxHarness.StateVar]), String] =
          if (unadapted.nonEmpty) Either.Right(st"its containers reach ${(unadapted, ", ")}, which the ROS adapters do not convert (see the warnings above)".render)
          else Ros2GumboxHarness.describeNode(thread = t, tf = tf, datatypeMap = datatypeMap, interfacesPkg = s"${pkgName}_interfaces")
        described match {
          case Either.Left((ins, outs, svs)) =>
            val sporadic = Generator.isSporadic(t)
            val h = Ros2GumboxHarness.nodeHeader(pkgName = pkgName, node = node, sporadic = sporadic,
              triggers = if (sporadic) Generator.dispatchTriggers(t) else ISZ(), tf = tf, ins = ins, outs = outs, svs = svs,
              model = Ros2GumboxReplay.modelName(symbolTable), contract = Ros2GumboxReplay.contractHash(t, tf, symbolTable))
            files = files :+ ((ISZ("src", pkgName, "include", pkgName, "test", Ros2GumboxHarness.nodeHeaderName(node.nodeName)),
              regenerated(h), T, ISZ[Marker]()))
            harnessed = harnessed :+ node.nodeName
            // the properties (milestone 3, piece 3f): regenerated parts, the user's profiles and configurations
            val triggers: ISZ[AadlPort] = if (sporadic) Generator.dispatchTriggers(t) else ISZ[AadlPort]()
            val trigNames: ISZ[String] = if (sporadic) for (p <- triggers) yield p.identifier else ISZ("timeTriggered")
            val ph = Ros2GumboxProperties.propertiesHeader(pkgName = pkgName, node = node, thread = t,
              symbolTable = symbolTable, sporadic = sporadic, triggers = triggers, tf = tf, ins = ins, svs = svs)
            files = files :+ ((ISZ("src", pkgName, "include", pkgName, "test", Ros2GumboxProperties.propertiesHeaderName(node.nodeName)),
              regenerated(ph), T, ISZ[Marker]()))
            files = files :+ ((ISZ("src", pkgName, "test", Ros2GumboxProperties.profilesName(node.nodeName)),
              Ros2GumboxProperties.profilesFile(pkgName, node.nodeName, svs, ins), F, ISZ[Marker]()))
            files = files :+ ((ISZ("src", pkgName, "test", Ros2GumboxProperties.configsName(node.nodeName)),
              Ros2GumboxProperties.configsFile(node.nodeName), F, ISZ[Marker]()))
            files = files :+ ((ISZ("src", pkgName, "test", s"${node.nodeName}_test.cpp"),
              Ros2GumboxProperties.exampleTest(pkgName, node.nodeName), F, ISZ[Marker]()))
            propertyTests = propertyTests :+ ((node.nodeName,
              Ros2GumboxProperties.propertyTest(pkgName = pkgName, n = node.nodeName, path = node.path, trigNames = trigNames)))
          case Either.Right(why) =>
            reporter.warn(None(), toolName, s"The node ${node.nodeName} gets no C GUMBOX harness: $why")
        }
      }
    }
    val names: ISZ[String] = for (t <- threads) yield Generator.genNodeName(t)
    for (n <- nodes; other <- names if other == s"${n.nodeName}_gumbox") {
      reporter.error(None(), toolName,
        s"The node ${n.nodeName}'s property test ${n.nodeName}_gumbox_test would have the name of node ${other}'s test: rename one of them")
    }
    if (propertyTests.nonEmpty) {
      files = files :+ ((ISZ("src", pkgName, "include", pkgName, "test", Ros2GumboxProperties.generatorsHeaderName),
        regenerated(Ros2GumboxProperties.generatorsHeader(f.threads, symbolTable)), T, ISZ[Marker]()))
    }
    for (n <- nodes) {
      val test: ST = propertyTestOf(propertyTests, n.nodeName) match {
        case Some(p) => p
        case _ => genPropertyTest(pkgName, n, ops.ISZOps(harnessed).contains(n.nodeName))
      }
      files = files :+ ((ISZ("src", pkgName, "test", s"${n.nodeName}_gumbox_test.cpp"), regenerated(test), T, ISZ[Marker]()))
    }
    return Pkg(files = files, sources = sources, libraries = libraries, nodes = nodes)
  }

  @pure def propertyTestOf(tests: ISZ[(String, ST)], nodeName: String): Option[ST] = {
    for (t <- tests if t._1 == nodeName) {
      return Some(t._2)
    }
    return None()
  }

  /** a regenerated C or C++ file: with the do-not-edit comment ResourceUtil requires (the runtime and the C
    * GUMBOX's own files say "Do not edit: generated by HAMR codegen" in their own words) */
  @pure def regenerated(content: ST): ST = {
    if (ops.StringOps(content.render).contains(CommentTemplate.doNotEditComment)) {
      return content
    }
    return st"""/* ${CommentTemplate.doNotEditComment} */
               |$content"""
  }

  /** `test/<node>_gumbox_test.cpp` (regenerated) of a node without a harness: the build of the property test binary
    * only -- the C GUMBOX library, RapidCheck through hamr_rc_compat.hpp, the ROS adapters, the node's test API in one
    * gtest, under the crash supervisor's main (the properties, Ros2GumboxProperties.propertyTest, need a harness). */
  @pure def genPropertyTest(pkgName: String, n: Node, hasHarness: B): ST = {
    val ns = GumboCTypes.mangle(n.path)
    val harnessInclude: Option[ST] =
      if (hasHarness) Some(st"#include \"$pkgName/test/${Ros2GumboxHarness.nodeHeaderName(n.nodeName)}\"") else None()
    val harnessCheck: Option[ST] =
      if (hasHarness) Some(st"EXPECT_FALSE(${n.nodeName}_gumbox::triggers().empty()) << \"the harness has an entry point\";") else None()
    return st"""// The C GUMBOX property tests of node ${n.nodeName} (thread ${(n.path, ".")}): milestone 3 of
               |// doc/CppPythonTestingAndMonitoring-design.md.
               |// ${CommentTemplate.doNotEditComment}
               |// This version checks the build: the C GUMBOX library (${pkgName}_gumbox), RapidCheck through
               |// $rcCompatHeader, the ROS adapters, the node's harness and test API in one test binary; the properties come with 3f.
               |#include <gtest/gtest.h>
               |
               |#include <type_traits>
               |
               |#include "$rcCompatHeader"
               |#include "$supervisorGtestHeader"
               |#include "${n.prefix}_gumbox.hpp"
               |#include "${Ros2GumboxAdapters.headerName}"
               |#include "$pkgName/test/${n.nodeName}_test_api.hpp"
               |$harnessInclude
               |
               |namespace gx = hamr::gumbox::$ns;
               |
               |TEST(${n.nodeName}_gumbox, Builds) {
               |  static_assert(std::is_trivially_copyable<gx::PreState>::value, "a pre-state container is plain data");
               |  static_assert(std::is_trivially_copyable<gx::PostState>::value, "a post-state container is plain data");
               |  const hamr::rc_compat::Outcome o =
               |    hamr::rc_compat::check("${n.nodeName}_gumbox.builds", hamr::rc_compat::Settings(), [] { RC_ASSERT(true); });
               |  EXPECT_EQ(o.kind, hamr::rc_compat::Kind::Success) << o.description;
               |  $harnessCheck
               |}
               |
               |int main(int argc, char **argv) {
               |  return hamr::gumbox::supervisor::gtestMain(argc, argv);
               |}
               |"""
  }

  /** The package CMakeLists.txt's part inside `if(BUILD_TESTING)`: the library, RapidCheck, and each node's
    * property test (`packages`: the ROS packages a node's targets depend on, besides rclcpp). */
  @pure def cmakeBlock(pkgName: String, p: Pkg, packages: ISZ[String]): ST = {
    val lib = s"${pkgName}_gumbox"
    val libs: ISZ[String] = for (l <- p.libraries) yield (if (l == "pthread") "Threads::Threads" else l)
    val tests: ISZ[ST] = for (n <- p.nodes) yield
      st"""# its own main: the crash supervisor's (${supervisorGtestHeader})
          |ament_add_ros_isolated_gtest(${n.nodeName}_gumbox_test test/${n.nodeName}_gumbox_test.cpp SKIP_LINKING_MAIN_LIBRARIES)
          |target_link_libraries(${n.nodeName}_gumbox_test ${n.nodeName}_lib $lib rapidcheck)
          |ament_target_dependencies(${n.nodeName}_gumbox_test rclcpp ${(packages, " ")})
          |target_compile_features(${n.nodeName}_gumbox_test PRIVATE cxx_std_17)
          |if(DEFINED ${n.nodeName}_TEST_LIBRARIES)
          |    target_link_libraries(${n.nodeName}_gumbox_test $${${n.nodeName}_TEST_LIBRARIES})
          |endif()
          |# a replay test pasted into test/${n.nodeName}_test.cpp runs the C GUMBOX harness, with the configurations' reset
          |# (test/${n.nodeName}_gumbox_configs.hpp, which includes the properties and RapidCheck)
          |if(TARGET ${n.nodeName}_test)
          |    target_link_libraries(${n.nodeName}_test $lib rapidcheck)
          |endif()
          |${Ros2GumboxReplay.cmakeImplementation(pkgName, n.nodeName)}"""
    return st"""# The C GUMBOX (include/$pkgName/gumbox and src/gumbox, regenerated) of the nodes with contracts, and
               |# each such node's generated property test, test/<node>_gumbox_test.cpp, built as <node>_gumbox_test
               |# (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md).  They fetch RapidCheck: build with
               |# -DHAMR_PROPERTY_TESTS=OFF to leave them out (an offline build without the source override below).
               |option(HAMR_PROPERTY_TESTS "Build the C GUMBOX property tests (fetches RapidCheck)" ON)
               |if(HAMR_PROPERTY_TESTS)
               |if(CMAKE_VERSION VERSION_LESS 3.15)
               |    message(FATAL_ERROR "The C GUMBOX property tests need CMake 3.15 or later (FetchContent, generator expressions); build with -DHAMR_PROPERTY_TESTS=OFF")
               |endif()
               |find_package(Threads REQUIRED)
               |add_library($lib STATIC
               |    ${(p.sources, "\n")})
               |set_target_properties($lib PROPERTIES C_STANDARD 11 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF
               |    POSITION_INDEPENDENT_CODE ON)
               |target_include_directories($lib PUBLIC include/$pkgName/gumbox)
               |target_link_libraries($lib PUBLIC ${(libs, " ")})
               |# the C GUMBOX's float semantics: no contraction of float expressions (and no -ffast-math), in the C GUMBOX
               |# and in the C++ that links it
               |target_compile_options($lib PUBLIC
               |    $$<$$<COMPILE_LANG_AND_ID:C,GNU,Clang,AppleClang>:-ffp-contract=off>
               |    $$<$$<COMPILE_LANG_AND_ID:CXX,GNU,Clang,AppleClang>:-ffp-contract=off>)
               |# RapidCheck: the pinned commit's archive, hash-checked; for an offline build set
               |# FETCHCONTENT_SOURCE_DIR_RAPIDCHECK to an unpacked copy of that commit.  Its tests, examples and test
               |# framework integrations stay off (ament's googletest is the only one), and it is not installed.
               |include(FetchContent)
               |if(POLICY CMP0135)
               |    cmake_policy(SET CMP0135 NEW)
               |endif()
               |foreach(HAMR_RC_OPTION RC_ENABLE_TESTS RC_ENABLE_EXAMPLES RC_INSTALL_ALL_EXTRAS RC_ENABLE_GTEST RC_ENABLE_GMOCK
               |        RC_ENABLE_CATCH RC_ENABLE_DOCTEST RC_ENABLE_BOOST RC_ENABLE_BOOST_TEST)
               |    set($${HAMR_RC_OPTION} OFF CACHE BOOL "" FORCE)
               |endforeach()
               |FetchContent_Declare(rapidcheck
               |    URL https://github.com/emil-e/rapidcheck/archive/$rapidcheckPin.tar.gz
               |    URL_HASH SHA256=$rapidcheckSha256)
               |FetchContent_GetProperties(rapidcheck)
               |if(NOT rapidcheck_POPULATED)
               |    FetchContent_Populate(rapidcheck)
               |    add_subdirectory($${rapidcheck_SOURCE_DIR} $${rapidcheck_BINARY_DIR} EXCLUDE_FROM_ALL)
               |endif()
               |${(tests, "\n")}
               |endif()"""
  }
}
