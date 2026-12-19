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

  def parseC(f: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[CFile] = {
    return tryParse(f, reporter, (r: Reporter) => Some(CParser.parse(f, rootDir, r)))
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

  def parseMSD(xml: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[system] = {
    return tryParse(xml, reporter, (r: Reporter) => MSDParser.parse(xml, rootDir, r))
  }

}
