package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.microkit.plugins.reporting.CContainers.CFile
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers.system
import org.sireum.hamr.codegen.common.parsers.rust.RustItemParser
import org.sireum.hamr.codegen.microkit.plugins.reporting.RustContainers.RustReportFile
import org.sireum.message.{Level, Reporter}

object Parsers_Ext {

  // The reporting parsers are hand-written and only approximate C, Rust, and the MSD
  // format, so a parse failure must not fail codegen. Each parser runs against a local
  // reporter; its errors (and any exception it throws) are passed on to 'reporter' as
  // warnings and None is returned so the caller can suspend report generation.
  def tryParse[T](f: Os.Path, reporter: Reporter, parser: Reporter => Option[T]): Option[T] = {
    val localReporter = Reporter.create
    System.setProperty("org.sireum.silenthalt", "true")
    val r: Option[T] =
      try {
        parser(localReporter)
      } catch {
        case scala.util.control.NonFatal(e) =>
          if (!localReporter.hasError) {
            localReporter.error(None(), "Parsers", s"Exception while parsing $f: $e")
          }
          None()
      } finally {
        System.setProperty("org.sireum.silenthalt", "false")
      }
    reporter.reports(for (m <- localReporter.messages) yield
      if (m.level == Level.Error) m(level = Level.Warning) else m)
    return if (localReporter.hasError) None() else r
  }

  /** The selector of the C reader (`doc/RobustParsers-phase4-plan.md`, DC3, as D4 for Rust): the system property
    * `org.sireum.hamr.codegen.parsers.c`, else the environment variable `HAMR_C_PARSER`, `legacy` (the default) or
    * `robust`; an unknown value gives a warning and the old reader. */
  val cParserProperty: Predef.String = "org.sireum.hamr.codegen.parsers.c"
  val cParserEnv: Predef.String = "HAMR_C_PARSER"

  def cParser(reporter: Reporter): Predef.String = {
    val v = scala.Option(System.getProperty(cParserProperty)).orElse(scala.Option(System.getenv(cParserEnv))).getOrElse("legacy").trim
    v match {
      case "legacy" | "robust" => v
      case _ =>
        reporter.warn(None(), "Parsers", s"Unknown C parser '$v' ($cParserProperty or $cParserEnv: legacy or robust); using legacy")
        "legacy"
    }
  }

  def parseC(f: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[CFile] = {
    if (cParser(reporter) == "robust") {
      return parseCRobust(f, rootDir, reporter)
    }
    return tryParse(f, reporter, (r: Reporter) => Some(CParser.parse(f, rootDir, r)))
  }

  /** The robust C reader: the recovered index is used also when the file has syntax errors, which are passed on as
    * warnings; only a file that cannot be read gives none (as `parseRustRobust`). */
  def parseCRobust(f: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[CFile] = {
    val text: String =
      try f.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $f: $e")
          return None()
      }
    val uri = rootDir.relativize(f).value
    // (the report records which reader produced it: once per run)
    val note = s"C sources were read with the robust parser ($cParserProperty=robust)"
    if (!reporter.messages.elements.exists(m => m.text.value == note)) {
      reporter.warn(None(), "Parsers", note)
    }
    val local = Reporter.create
    val idx = org.sireum.hamr.codegen.common.parsers.c.CSyntax.parse(
      org.sireum.hamr.codegen.common.parsers.SourceText.create(Some(uri), text), local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return Some(CLegacyProjection.project(idx, Some(uri)))
  }

  /** The selector of the Rust reader (`doc/RobustParsers-phase3-plan.md`, D4): the system property
    * `org.sireum.hamr.codegen.parsers.rust`, else the environment variable `HAMR_RUST_PARSER`, `legacy` (the default)
    * or `robust`; an unknown value gives a warning and the old reader. */
  val rustParserProperty: Predef.String = "org.sireum.hamr.codegen.parsers.rust"
  val rustParserEnv: Predef.String = "HAMR_RUST_PARSER"

  def rustParser(reporter: Reporter): Predef.String = {
    val v = scala.Option(System.getProperty(rustParserProperty)).orElse(scala.Option(System.getenv(rustParserEnv))).getOrElse("legacy").trim
    v match {
      case "legacy" | "robust" => v
      case _ =>
        reporter.warn(None(), "Parsers", s"Unknown Rust parser '$v' ($rustParserProperty or $rustParserEnv: legacy or robust); using legacy")
        "legacy"
    }
  }

  def isRobustRust(reporter: Reporter): B = rustParser(reporter) == "robust"

  def parseRust(f: Os.Path, rootDir: Os.Path, userModifable: B, reporter: Reporter): Option[RustReportFile] = {
    if (isRobustRust(reporter)) {
      return parseRustRobust(f, rootDir, userModifable, reporter)
    }
    return tryParse(f, reporter, (r: Reporter) => Some(RustReportFile(file = RustParser.parse(f, rootDir, userModifable, r), uncertain = ISZ(), ambiguous = ISZ())))
  }

  /** The robust reader (§8 step 5, D3): the recovered index is used also when the file has syntax errors, which are
    * passed on as warnings; only a file that cannot be read gives none. The guarded lookups of the reporter use the
    * keys of uncertain and ambiguous artifacts. */
  def parseRustRobust(f: Os.Path, rootDir: Os.Path, userModifable: B, reporter: Reporter): Option[RustReportFile] = {
    val text: String =
      try f.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $f: $e")
          return None()
      }
    val uri = rootDir.relativize(f).value
    // (the report records which reader produced it, D4: once per run)
    val note = s"Rust sources were read with the robust parser ($rustParserProperty=robust)"
    if (!reporter.messages.elements.exists(m => m.text.value == note)) {
      reporter.warn(None(), "Parsers", note)
    }
    val local = Reporter.create
    val idx = RustItemParser.parseText(Some(uri), text, local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return Some(org.sireum.hamr.codegen.microkit.plugins.reporting.RustLegacyProjection.projectReport(idx, Some(uri), userModifable))
  }

  /** The selector of the AADL reader (`doc/RobustParsers-phase5-plan.md`, DA4, as D4 for Rust): the system property
    * `org.sireum.hamr.codegen.parsers.aadl`, else the environment variable `HAMR_AADL_PARSER`, `legacy` (the default)
    * or `robust`; an unknown value gives a warning and the old reader. */
  val aadlParserProperty: Predef.String = "org.sireum.hamr.codegen.parsers.aadl"
  val aadlParserEnv: Predef.String = "HAMR_AADL_PARSER"

  def aadlParser(reporter: Reporter): Predef.String = {
    val v = scala.Option(System.getProperty(aadlParserProperty)).orElse(scala.Option(System.getenv(aadlParserEnv))).getOrElse("legacy").trim
    v match {
      case "legacy" | "robust" => v
      case _ =>
        reporter.warn(None(), "Parsers", s"Unknown AADL parser '$v' ($aadlParserProperty or $aadlParserEnv: legacy or robust); using legacy")
        "legacy"
    }
  }

  /** the `.aadl` files under `workspaceRoot` (directories and symbolic links not followed, as the old scanner walks) */
  def aadlFiles(workspaceRoot: Os.Path): ISZ[Os.Path] =
    for (p <- Os.Path.walk(workspaceRoot, F, F, p => p.ext.value == "aadl") if p.isFile) yield p

  def parseAadlModel(workspaceRoot: Os.Path, reportDir: Os.Path, reporter: Reporter): ReportUtil.ModelReport = {
    if (aadlParser(reporter) == "robust") {
      return parseAadlModelRobust(workspaceRoot, reportDir, reporter)
    }
    // (the old scanner halts on a file with two packages, among others: no link then, codegen goes on)
    return tryParse(workspaceRoot, reporter, (_: Reporter) => Some(ReportUtil.parseAadl(workspaceRoot, reportDir))) match {
      case Some(packages) => ReportUtil.ModelReport(packages = packages, ambiguous = ISZ())
      case _ => ReportUtil.ModelReport(packages = Map.empty, ambiguous = ISZ())
    }
  }

  /** The robust AADL reader: every file's recovered index is used also when it has syntax errors, which are passed on
    * as warnings; a file that cannot be read gives a warning and is left out (as `parseCRobust`). */
  def parseAadlModelRobust(workspaceRoot: Os.Path, reportDir: Os.Path, reporter: Reporter): ReportUtil.ModelReport = {
    // (the report records which reader produced it: once per run)
    val note = s"AADL models were read with the robust parser ($aadlParserProperty=robust)"
    if (!reporter.messages.elements.exists(m => m.text.value == note)) {
      reporter.warn(None(), "Parsers", note)
    }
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

  /** The selector of the Microkit system description reader (`doc/RobustParsers-phase6-plan.md`, DF3, as D4 for
    * Rust): the system property `org.sireum.hamr.codegen.parsers.msd`, else the environment variable
    * `HAMR_MSD_PARSER`, `legacy` (the default) or `robust`; an unknown value gives a warning and the old reader. */
  val msdParserProperty: Predef.String = "org.sireum.hamr.codegen.parsers.msd"
  val msdParserEnv: Predef.String = "HAMR_MSD_PARSER"

  def msdParser(reporter: Reporter): Predef.String = {
    val v = scala.Option(System.getProperty(msdParserProperty)).orElse(scala.Option(System.getenv(msdParserEnv))).getOrElse("legacy").trim
    v match {
      case "legacy" | "robust" => v
      case _ =>
        reporter.warn(None(), "Parsers", s"Unknown MSD parser '$v' ($msdParserProperty or $msdParserEnv: legacy or robust); using legacy")
        "legacy"
    }
  }

  def parseMSD(xml: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[system] = {
    if (msdParser(reporter) == "robust") {
      return parseMSDRobust(xml, rootDir, reporter)
    }
    return tryParse(xml, reporter, (r: Reporter) => MSDParser.parse(xml, rootDir, r))
  }

  /** The robust reader of the system description: the general-purpose XML parser's index, projected
    * (`MsdLegacyProjection`); syntax errors are passed on as warnings and the recovered index is used. Only a file that
    * cannot be read, or one without a `system` root, gives none (the report is then suspended, as when the old reader
    * fails). */
  def parseMSDRobust(xml: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[system] = {
    val text: String =
      try xml.read
      catch {
        case scala.util.control.NonFatal(e) =>
          reporter.warn(None(), "Parsers", s"Could not read $xml: $e")
          return None()
      }
    val uri = rootDir.relativize(xml).value
    // (the report records which reader produced it: once per run)
    val note = s"The Microkit system description was read with the robust parser ($msdParserProperty=robust)"
    if (!reporter.messages.elements.exists(m => m.text.value == note)) {
      reporter.warn(None(), "Parsers", note)
    }
    val local = Reporter.create
    val idx = org.sireum.hamr.codegen.common.parsers.xml.XmlSyntax.parse(
      org.sireum.hamr.codegen.common.parsers.SourceText.create(Some(uri), text), local)
    reporter.reports(for (m <- local.messages) yield if (m.level == Level.Error) m(level = Level.Warning) else m)
    return MsdLegacyProjection.project(idx, rootDir, reporter)
  }

}
