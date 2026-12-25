// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.message.{FlatPos, Position, Reporter}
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

  // The model source file a position names, for the Microkit and attestation reports alike:
  // - the path itself, if it exists;
  // - a file: URI's file (SysML through the CLI);
  // - else a path relative to the workspace root: as given (checked-in SysML AIR, e.g.
  //   /Devices.sysml or /sysml-stubs/Stubs.sysml, and microkit artifacts), or, when that doesn't
  //   exist, without its first segment (OSATE's project prefix, e.g.
  //   /isolette-artifacts-sel4/aadl/packages/Regulate.aadl).
  // The two reports used to disagree on the last case (one always dropped the first segment, the
  // other only for .aadl files), so no workspace root suited a two-segment SysML path.
  @pure def resolveModelFile(file: Os.Path, workspaceDir: Os.Path): Os.Path = {
    if (file.exists) {
      return file
    }
    val nameo = ops.StringOps(deWin(file.value))
    if (nameo.startsWith("file")) {
      return Os.Path.fromUri(nameo.s)
    }
    val path: String = if (nameo.startsWith("/")) nameo.substring(1, nameo.size) else nameo.s
    val asGiven = workspaceDir / path
    if (asGiven.exists) {
      return asGiven
    }
    val i = ops.StringOps(path).indexOfFrom('/', 0)
    if (i < 0) {
      return asGiven
    }
    return workspaceDir / ops.StringOps(path).substring(i + 1, path.size)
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

    val f: Os.Path = resolveModelFile(file, workspaceDir)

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
    * and the names of packages declared in more than one file (`ambiguous`, not in `packages`; the old scanner, deleted
    * in Phase 9, kept the last one it read). */
  @datatype class ModelReport(val packages: Map[String, ModelPackageReport],
                              val ambiguous: ISZ[String])

  /** A package: its classifiers by name as written (`T`, `T.i`), its GUMBO library's position by annex name
    * (`libraryAnnexes`), and the names of classifiers it declares more than once, in any case (`ambiguous`, not in
    * `components`). */
  @datatype class ModelPackageReport(val components: Map[String, ModelComponentReport],
                                     val libraryAnnexes: Map[String, Position],
                                     val ambiguous: ISZ[String])

  /** A classifier: its position (lines only), its GUMBO subclause's position by annex name (`annexSubclauses`), whether
    * recovery from a syntax error touched it (`uncertain`) or its subclause (`uncertainAnnexes`), and the annex names
    * it has more than one subclause for (`ambiguousAnnexes`, not in `annexSubclauses`). */
  @datatype class ModelComponentReport(val pos: Position,
                                       val annexSubclauses: Map[String, Position],
                                       val uncertain: B,
                                       val uncertainAnnexes: ISZ[String],
                                       val ambiguousAnnexes: ISZ[String])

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
