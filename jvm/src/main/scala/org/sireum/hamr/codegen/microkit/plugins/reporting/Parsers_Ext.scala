package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.microkit.plugins.reporting.CContainers.CFile
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers.system
import org.sireum.hamr.codegen.common.parsers.rust.RustItemParser
import org.sireum.hamr.codegen.microkit.plugins.reporting.RustContainers.RustReportFile
import org.sireum.message.{Level, Reporter}

object Parsers_Ext {

  /** The reader of the C sources (`doc/RobustParsers-phase4-plan.md`): the C index (`CSyntax`), projected onto the
    * reporting containers (`CLegacyProjection`). The recovered index is used also when the file has syntax errors,
    * which are passed on as warnings; only a file that cannot be read gives none. Since the Phase 9 switch-over
    * (`doc/RobustParsers-phase9-c-plan.md`) it is the only reader: the old scanner and its selector are gone, its
    * results frozen as the parity baseline (`c-baseline` in the test resources). */
  def parseC(f: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[CFile] = {
    val text: String =
      try f.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $f: $e")
          return None()
      }
    val uri = rootDir.relativize(f).value
    val local = Reporter.create
    val idx = org.sireum.hamr.codegen.common.parsers.c.CSyntax.parse(
      org.sireum.hamr.codegen.common.parsers.SourceText.create(Some(uri), text), local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return Some(CLegacyProjection.project(idx, Some(uri)))
  }

  /** The reader of the Rust sources (`doc/RobustParsers-phase3-plan.md`, D3): the Rust/Verus index
    * (`RustItemParser`), projected onto the reporting containers (`RustLegacyProjection`). The recovered index is used
    * also when the file has syntax errors, which are passed on as warnings; only a file that cannot be read gives none.
    * The guarded lookups of the reporter use the keys of uncertain and ambiguous artifacts. Since the Phase 9
    * switch-over (`doc/RobustParsers-phase9-rust-plan.md`) it is the only reader: the old scanner and its selector are
    * gone, its results frozen as the parity baseline (`rust-baseline` in the test resources). */
  def parseRust(f: Os.Path, rootDir: Os.Path, userModifable: B, reporter: Reporter): Option[RustReportFile] = {
    val text: String =
      try f.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $f: $e")
          return None()
      }
    val uri = rootDir.relativize(f).value
    val local = Reporter.create
    val idx = RustItemParser.parseText(Some(uri), text, local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return Some(RustLegacyProjection.projectReport(idx, Some(uri), userModifable))
  }

  /** the `.aadl` files under `workspaceRoot` (symbolic links not followed, as the old scanner walked) */
  def aadlFiles(workspaceRoot: Os.Path): ISZ[Os.Path] =
    for (p <- Os.Path.walk(workspaceRoot, F, F, p => p.ext.value == "aadl") if p.isFile) yield p

  /** The reader of the AADL models (`doc/RobustParsers-phase5-plan.md`): every `.aadl` file's AADL/GUMBO index
    * (`AadlSyntax`), projected onto the system report's model (`AadlLegacyProjection`). Each file's recovered index is
    * used also when it has syntax errors, which are passed on as warnings; a file that cannot be read gives a warning
    * and is left out. Since the Phase 9 switch-over (`doc/RobustParsers-phase9-aadl-plan.md`) it is the only reader:
    * the old scanner and its selector are gone, its results frozen as the parity baseline (`aadl-baseline` in the test
    * resources). */
  def parseAadlModel(workspaceRoot: Os.Path, reportDir: Os.Path, reporter: Reporter): ReportUtil.ModelReport = {
    var files = ISZ[(Os.Path, org.sireum.hamr.codegen.common.parsers.aadl.AadlIndex)]()
    for (f <- aadlFiles(workspaceRoot)) {
      val textOpt: scala.Option[String] =
        try scala.Some(f.read)
        catch {
          case scala.util.control.NonFatal(e) =>
            reporter.warn(None(), "Parsers", s"Could not read $f: $e")
            scala.None
        }
      textOpt match {
        case scala.Some(text) =>
          val uri = reportDir.relativize(f).value
          val local = Reporter.create
          val idx = org.sireum.hamr.codegen.common.parsers.aadl.AadlSyntax.parse(
            org.sireum.hamr.codegen.common.parsers.SourceText.create(Some(uri), text), local)
          reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
          files = files :+ ((f, idx))
        case _ =>
      }
    }
    return AadlLegacyProjection.project(files, workspaceRoot, reportDir)
  }

  /** The reader of the Microkit system description: the general-purpose XML parser's index, projected onto the
    * reporting containers (`MsdLegacyProjection`). Syntax errors are passed on as warnings and the recovered index is
    * used. Only a file that cannot be read, or one without a `system` root, gives none (the report is then suspended).
    * Since the Phase 9 switch-over (`doc/RobustParsers-phase9-msd-plan.md`) it is the only reader: the old SAX reader
    * and its selector are gone, its results frozen as the parity baseline (`msd-baseline` in the test resources). */
  def parseMSD(xml: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[system] = {
    val text: String =
      try xml.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $xml: $e")
          return None()
      }
    val uri = rootDir.relativize(xml).value
    val local = Reporter.create
    val idx = org.sireum.hamr.codegen.common.parsers.xml.XmlSyntax.parse(
      org.sireum.hamr.codegen.common.parsers.SourceText.create(Some(uri), text), local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return MsdLegacyProjection.project(idx, rootDir, reporter)
  }

}
