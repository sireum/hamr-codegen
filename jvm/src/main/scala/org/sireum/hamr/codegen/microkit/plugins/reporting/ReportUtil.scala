// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.message.{FlatPos, Position, Reporter}
import org.sireum.hamr.codegen.common.StringUtil
import org.sireum.hamr.codegen.common.symbols.{AadlThread, GclAnnexClauseInfo}
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers.system
import org.sireum.hamr.codegen.microkit.reporting._
import org.sireum.hamr.ir.{Direction, GclMethod }

object ReportUtil {

  @pure def deWin(url: String): String = {
    if (Os.isWin) {
      return ops.StringOps(url).replaceAllChars('\\', '/')
    } else {
      return url
    }
  }

  @pure def buildPos(beginLine: Z, endLine: Z, file: Os.Path,
                     workspaceDir: Os.Path, reportDir: Os.Path): Position = {
    return buildPosH(
      beginLine = beginLine + 1, endLine = endLine + 1,
      beginCol = 0, endCol = 0,
      offset = 0, length = 0,
      file = file, workspaceDir = workspaceDir, reportDir = reportDir)
  }

  @pure def buildPosA(portPos: Position, workspaceRoot: Os.Path, sel4OutputDir: Os.Path): Position = {
    return buildPosH(beginLine = portPos.beginLine, endLine = portPos.endLine,
      beginCol = portPos.beginColumn, endCol = portPos.endColumn,
      offset = portPos.offset, length = portPos.length,
      file = Os.path(portPos.uriOpt.get), workspaceDir = workspaceRoot, reportDir = sel4OutputDir)
  }

  @pure def buildPosH(beginLine: Z, endLine: Z, beginCol: Z, endCol: Z, offset: Z, length: Z,
                      file: Os.Path, workspaceDir: Os.Path, reportDir: Os.Path): Position = {
    assert (beginLine != -1)
    assert (endLine != -1)
    assert (beginLine <= endLine)

    val f: Os.Path =
      if (file.exists) {
        file
      } else {

        val nameo = ops.StringOps(deWin(file.value))
        if (nameo.startsWith("file")) {
          // probably from sysml
          Os.Path.fromUri(nameo.s)
        } else {
          // probably from osate so drop the aadl project prefix
          // e.g. /isolette-artifacts-sel4/aadl/packages/Regulate.aadl
          assert(nameo.startsWith("/"), nameo.s)
          val sub = nameo.substring(nameo.indexOfFrom('/', 1) + 1, nameo.size)
          workspaceDir / sub
        }
      }

    assert(f.exists, f.value)
    val rel = reportDir.relativize(f)

    return FlatPos(
      uriOpt = Some(deWin(rel.value)),
      beginLine32 = conversions.Z.toU32(beginLine),
      beginColumn32 = conversions.Z.toU32(beginCol),
      endLine32 = conversions.Z.toU32(endLine),
      endColumn32 = conversions.Z.toU32(endCol),
      offset32 = conversions.Z.toU32(offset),
      length32 = conversions.Z.toU32(length))
  }

  @pure def createFullLink(name: String, title: String, position: Position): ST = {
    return st"<a title='$title' href='${createLink(position)}'>$name</a>"
  }

  @pure def createLink(position: Position): ST = {

    val fp = position.asInstanceOf[FlatPos]

    return st"${fp.uriOpt.get}#L${fp.beginLine32.toZ}" //-L${fp.endLine32.toZ}"
  }

  @pure def locateText(str: String, singleLine: B, region: ISZ[String]): (Z, Z) = {
    for (i <- 0 until region.size) {
      if (ops.StringOps(region(i)).contains(str)) {
        if (singleLine) {
          return (i, i + 1)
        } else {
          for (j <- i + 1 until region.size) {
            if (ops.StringOps(ops.StringOps(region(i)).trim).startsWith("//")) {
              return (i, j)
            } else {
              return (-1, -1)
            }
          }
        }
      }
    }
    return (-1, -1)
  }

  @pure def relativize(dir: Os.Path, root: Os.Path): Os.Path = {
    return root.relativize(dir)
  }

  /** The AADL model as the system report reads it (`doc/RobustParsers-phase5-plan.md`, step 7): its packages by name,
    * and the names of packages declared in more than one file (`ambiguous`, not in `packages`: the robust reader only;
    * the old scanner keeps the last one it reads). */
  @datatype class ModelReport(val packages: Map[String, ModelPackageReport],
                              val ambiguous: ISZ[String])

  /** A package: its classifiers by name as written (`T`, `T.i`), its GUMBO library's position by annex name
    * (`libraryAnnexes`), and the names of classifiers it declares more than once, in any case (`ambiguous`, not in
    * `components`: the robust reader only). */
  @datatype class ModelPackageReport(val components: Map[String, ModelComponentReport],
                                     val libraryAnnexes: Map[String, Position],
                                     val ambiguous: ISZ[String])

  /** A classifier: its position (lines only), its GUMBO subclause's position by annex name (`annexSubclauses`), whether
    * recovery from a syntax error touched it (`uncertain`) or its subclause (`uncertainAnnexes`), and the annex names
    * it has more than one subclause for (`ambiguousAnnexes`, not in `annexSubclauses`); the last three from the robust
    * reader only. */
  @datatype class ModelComponentReport(val pos: Position,
                                       val annexSubclauses: Map[String, Position],
                                       val uncertain: B,
                                       val uncertainAnnexes: ISZ[String],
                                       val ambiguousAnnexes: ISZ[String])

  /** The old AADL scanner (`HAMR_AADL_PARSER=legacy`, the default; inventory §B.4): a line scanner of the
    * `.aadl` files under `workspaceRoot` that reads lower-case `system`, `thread`, and `data` classifiers at the start of
    * a line, their begin one line before the header, their end the first line containing `end <name>`, and the
    * subclause `annex GUMBO` to the next line containing `**};`; one package per file (else it halts). */
  @pure def parseAadl(workspaceRoot: Os.Path, reportDir: Os.Path): Map[String, ModelPackageReport] = {
    var packages = Map.empty[String, ModelPackageReport]
    var libraryAnnexes = Map.empty[String, Position]

    val aadlFiles = Os.Path.walk(workspaceRoot, T, F, p => p.ext == "aadl")

    for(f <- aadlFiles) {
      var components = Map.empty[String, ModelComponentReport]
      var packageName: Option[String] = None()

      val content = StringUtil.split_PreserveEmptySegments(f.read, c => c == '\n')

      var currentComponent: Option[(String, Z)] = None()
      var gumbo: Option[Position] = None()

      for (i <- 0 until content.size) {
        val lineLower = ops.StringOps(ops.StringOps(ops.StringOps(content(i)).trim).toLower)
        val line = ops.StringOps(ops.StringOps(content(i)).trim)

        if (!line.startsWith("--")) {
          if (line.contains("package ")) {
            assert(packageName.isEmpty)
            packageName = Some(ParsingUtil.getNameH("package", line, F, T).get)
          }

          if (currentComponent.nonEmpty) {
            //println(s"searching for '${currentComponent.get._1}'")
            if (lineLower.contains(s"end ${ops.StringOps(currentComponent.get._1).toLower}")) {
              components = components + currentComponent.get._1 ~> ModelComponentReport(
                pos = buildPos(currentComponent.get._2 - 1, i, f, workspaceRoot, reportDir),
                annexSubclauses =
                  if (gumbo.nonEmpty) Map.empty[String, Position] + "GUMBO" ~> gumbo.get
                  else Map.empty,
                uncertain = F, uncertainAnnexes = ISZ(), ambiguousAnnexes = ISZ())
              currentComponent = None()
              gumbo = None()
            }
            else if (line.contains(s"annex ")) {
              val annexName = ParsingUtil.getNameH("annex", line, F, T).get
              if (annexName == "GUMBO") {
                assert(gumbo.isEmpty, s"There should only be only one gumbo subclause per component: $f")
                gumbo = Some(buildPos(i, i, f, workspaceRoot, reportDir))
              }
            }
            else if (line.contains("**};") && gumbo.nonEmpty) {
              gumbo = Some(buildPos(gumbo.get.beginLine - 1, i, f, workspaceRoot, reportDir))
            }
          }
          else if (line.startsWith("**}") && gumbo.nonEmpty) {
            libraryAnnexes = libraryAnnexes + "GUMBO" ~> buildPos(gumbo.get.beginLine - 1, i, f, workspaceRoot, reportDir)
            gumbo = None()
          }
          else {
            if (line.startsWith("system implementation ")) {
              currentComponent = Some((ParsingUtil.getNameH("system implementation", line, F, T).get, i))
            }
            else if (line.startsWith("system ")) {
              currentComponent = Some((ParsingUtil.getNameH("system", line, F, T).get, i))
            }
            else if (line.startsWith("thread implementation ")) {
              currentComponent = Some((ParsingUtil.getNameH("thread implementation", line, F, T).get, i))
            }
            else if (line.startsWith("thread ")) {
              currentComponent = Some((ParsingUtil.getNameH("thread", line, F, T).get, i))
            }
            else if (line.startsWith("data implementation")) {
              currentComponent = Some((ParsingUtil.getNameH("data implementation", line, F, T).get, i))
            }
            else if (line.startsWith("data ")) {
              currentComponent = Some((ParsingUtil.getNameH("data", line, F, T).get, i))
            }
            else if (line.startsWith("annex GUMBO")) {
              // must be a library annex
              gumbo = Some(buildPos(i, i, f, workspaceRoot, reportDir))
            }
          }
        }
      } // line iter

      if (packageName.nonEmpty) {
        packages = packages + packageName.get ~> ModelPackageReport(components, libraryAnnexes, ISZ())
        packageName = None()
      }

    } // file iter
    return packages
  }

  @pure def getArchDiagram(workspaceRoot: Os.Path): Option[Os.Path] = {
    val diagramDir = workspaceRoot / "diagrams"
    if (diagramDir.exists) {
      if ((diagramDir / "arch.svg").exists) {
        return Some(diagramDir / "arch.svg")
      } else if ((diagramDir / "arch.png").exists) {
        return Some(diagramDir / "arch.png")
      }
    }
    return None()
  }

  /** A classifier's path (its segments between `::`) as (its package, `P::Q` for a package named so; the component,
    * `T` or `T.i`); the package is empty for a path of one segment, both for none. */
  @strictpure def splitClassifier(classifier: ISZ[String]): (String, String) =
    (st"${(ops.ISZOps(classifier).dropRight(1), "::")}".render,
      if (classifier.isEmpty) "" else classifier(classifier.size - 1))

  /** a Markdown link to the AADL classifier `name` at `crOpt`'s position, or the bare name when it was not found */
  @strictpure def classifierLink(name: String, crOpt: Option[ModelComponentReport]): ST = crOpt match {
    case Some(cr) => st"[$name](${createLink(cr.pos)})"
    case _ => st"$name"
  }

  /** a table cell linking to `posOpt` labelled `label`, or an empty cell when the artifact was not found */
  @pure def linkCell(posOpt: Option[Position], label: String): ST = {
    posOpt match {
      case Some(pos) => return st"<td><a href=${createLink(pos)}>$label</a></td>"
      case _ => return st"<td></td>"
    }
  }

  /** the GUMBOX function `name`, guarded (`ReportLookup`) */
  @pure def gumboxFn(gumboXReport: GumboXReport, name: String, component: AadlThread, reporter: Reporter): Option[Position] = {
    return ReportLookup.named(gumboXReport.gumboxMethods.get(name), s"the GUMBOX function $name of ${component.identifier}", reporter)
  }

  @pure def generateGumboReport(gumboReport: GumboReport,
                                gumboXReport: GumboXReport,
                                component: AadlThread,
                                gumboOpt: Option[GclAnnexClauseInfo],
                                workspaceDir: Os.Path,
                                rootDir: Os.Path,
                                reporter: Reporter): ST = {
    val stateReport: Option[ST] =
      if (gumboReport.stateReport.nonEmpty) {
        var s = st"""<table>
                    |<tr><th colspan=3>State Variables</th></tr>"""
        for (e <- gumboReport.stateReport.entries) {
          val modelCand = gumboOpt.get.annex.state.filter(p => p.name == e._1)
          assert (modelCand.size == 1, e.string)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)
          s =
            st"""$s
                |<tr><td>${e._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(e._2)}>Verus</a></td></tr>"""
        }
        Some(st"$s</table>")
      } else {
        None()
      }

    val methodsReport: Option[ST] =
      if(gumboReport.methodsReport.nonEmpty) {
        var s = st"""<table>
                    |<tr><th colspan=4>GUMBO Methods</th></tr>"""
        for (m <- gumboReport.methodsReport.entries) {
          val modelCand: ISZ[GclMethod] = gumboOpt.get.annex.methods.filter(p => p.sig.id.value == m._1)
          assert (modelCand.size == 1, m.string)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, m._1, component, reporter)
          s =
            st"""$s
                |<tr><td>${m._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(m._2)}>Verus</a></td>
                |${linkCell(gumbox, "GUMBOX")}
                |</tr>"""
        }
        Some(st"$s</table>")
      }
      else {
        None()
      }

    val invariantsReport: Option[ST] = {
      None()
    }

    val integrationReport: Option[ST] =
      if (gumboReport.integrationReport.nonEmpty){
        var s = st"""<table>
                    |<tr><th colspan=4>Integration</th></tr>"""

        val threadsPortSpecs = gumboOpt.get.gclSymbolTable.integrationMap.entries.filter(p => ops.ISZOps(p._1.path).dropRight(1) == component.path)

        for(port <- threadsPortSpecs if port._1.direction == Direction.Out) {
          val specName = port._2.id
          val codegenLoc = gumboReport.integrationReport.get.guaranteesReport.get(specName)
          val modelCand = threadsPortSpecs.filter(p => p._2.id == specName)
          assert (modelCand.size == 1, specName.string)
          val modelPos = buildPosA(modelCand(0)._2.posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"I_Guar_${port._1.identifier}", component, reporter)

          s = st"""$s
                  |<tr><td>guarantee ${specName}</td>
                  |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                  |${linkCell(codegenLoc, "Verus")}
                  |${linkCell(gumbox, "GUMBOX")}
                  |</tr>"""
        }

        for(port <- threadsPortSpecs if port._1.direction == Direction.In) {
          val specName = port._2.id
          val codegenLoc = gumboReport.integrationReport.get.assumesReport.get(specName)

          val modelCand = threadsPortSpecs.filter(p => p._2.id == specName)
          assert (modelCand.size == 1, specName.string)
          val modelPos = buildPosA(modelCand(0)._2.posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"I_Assm_${port._1.identifier}", component, reporter)

          s = st"""$s
                  |<tr><td>assume ${specName}</td>
                  |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                  |${linkCell(codegenLoc, "Verus")}
                  |${linkCell(gumbox, "GUMBOX")}
                  |</tr>"""
        }
        Some(st"$s</table>")
      }
      else {
        None()
      }

    val intializeReport: Option[ST] =
      if (gumboReport.initializeReport.nonEmpty) {
        var s =
          st"""<table>
              |<tr><th colspan=4>Initialize</th></tr>"""
        for (i <- gumboReport.initializeReport.entries) {
          val modelCand = gumboOpt.get.annex.initializes.get.guarantees.filter(p => p.id == i._1)
          assert (modelCand.size == 1, i._1)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"initialize_${i._1}", component, reporter)
          s =
            st"""$s
                |<tr><td>guarantee ${i._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(i._2)}>Verus</a></td>
                |${linkCell(gumbox, "GUMBOX")}
                |</tr>"""
        }
        Some(st"$s</table>")
      } else {
        None()
      }

    val computeReport: Option[ST] =
    if (gumboReport.computeReport.nonEmpty) {
      var s = st"""<table>
          |<tr><th colspan=4>Compute</th></tr>"""
      if (gumboReport.computeReport.get.assumesReport.nonEmpty) {
        for (a <- gumboReport.computeReport.get.assumesReport.entries) {
          val modelCand = gumboOpt.get.annex.compute.get.assumes.filter(p => p.id == a._1)
          assert(modelCand.size == 1)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"compute_spec_${a._1}_assume", component, reporter)
          s =
            st"""$s
                |<tr><td>assume ${a._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(a._2)}>Verus</a></td>
                |${linkCell(gumbox, "GUMBOX")}
                |</tr>"""
        }
      }
      if (gumboReport.computeReport.get.guaranteesReport.nonEmpty) {
        for (a <- gumboReport.computeReport.get.guaranteesReport.entries) {
          val modelCand = gumboOpt.get.annex.compute.get.guarantees.filter(p => p.id == a._1)
          assert(modelCand.size == 1)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"compute_spec_${a._1}_guarantee", component, reporter)
          s =
            st"""$s
                |<tr><td>guarantee ${a._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(a._2)}>Verus</a></td>
                |${linkCell(gumbox, "GUMBOX")}
                |</tr>"""
        }
      }
      if (gumboReport.computeReport.get.casesReport.nonEmpty) {
        for (a <- gumboReport.computeReport.get.casesReport.entries) {
          val modelCand = gumboOpt.get.annex.compute.get.cases.filter(p => p.id == a._1)
          assert(modelCand.size == 1)
          val modelPos = buildPosA(modelCand(0).posOpt.get, workspaceDir, rootDir)

          val gumbox = gumboxFn(gumboXReport, s"compute_case_${a._1}", component, reporter)
          s =
            st"""$s
                |<tr><td>case ${a._1}</td>
                |<td><a href=${createLink(modelPos)}>GUMBO</a></td>
                |<td><a href=${createLink(a._2)}>Verus</a></td>
                |${linkCell(gumbox, "GUMBOX")}
                |</tr>"""
        }
      }
      Some(st"$s</table>")
    } else {
      None()
    }

    return(
    st"""- **GUMBO**
        |
        |    $stateReport
        |    $integrationReport
        |    $intializeReport
        |    $computeReport
        |    $methodsReport
        |    $invariantsReport""")
  }

  @pure def generateApiReport(apiReport: RustApiReport, thread: AadlThread, workspaceRoot: Os.Path, sel4OutputDir: Os.Path): ST = {
    var s = st"""<table>
                |<tr><th colspan=3>Ports</th></tr>"""

    for (a <- apiReport.developerApiReport.entries) {
      val port = thread.getPortByPath(thread.path :+ a._1).get
      val portPos = port.feature.identifier.pos.get

      val portPosRel = buildPosA(portPos, workspaceRoot, sel4OutputDir)

      s = st"""$s
              |<tr><td>${a._1}</td>
              |<td><a href=${createLink(portPosRel)}>Model</a></td>
              |<td><a href=${createLink(a._2)}>Rust API</a></td>"""
    }
    return st"$s</table>"
  }

  @pure def writeOutResource(content: ST, path: Os.Path, makeCrlf: B, verbose: B): Unit = {
    val lineSep: String = if (Os.isWin) "\r\n" else "\n" // ST render uses System.lineSep
    val replace: String = if (makeCrlf) "\r\n" else "\n"
    val c: String =
      if (lineSep == replace) content.render
      else ops.StringOps(content.render).replaceAllLiterally(lineSep, replace)
    writeOutResourceH(c, path, makeCrlf, verbose)
  }

  @pure def writeOutResourceH(content: String, path: Os.Path, makeCrlf: B,verbose: B): Unit = {
    path.writeOver(content)

    if (makeCrlf) {
      path.chmod("770")
    }

    if (verbose) {
      println(s"Wrote: $path")
    }
  }
}
