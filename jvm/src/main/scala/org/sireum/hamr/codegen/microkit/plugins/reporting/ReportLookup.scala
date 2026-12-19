// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.microkit.plugins.reporting.RustContainers.{RustFn, RustReportFile}
import org.sireum.message.{Position, Reporter}

/** The reporter's guarded lookups (requirements §8 step 3, `doc/RobustParsers-phase3-plan.md`): an artifact that is
  * missing or ambiguous gives a warning naming it and its file, and no link; one that is uncertain after damage gives a
  * warning and keeps its link. Reporting continues in every case. */
object ReportLookup {

  val kind: String = "MicrokitReporter"

  /** `value`, the artifact with the key `key` (`RustReportFile`) found in `file`'s containers, guarded */
  @pure def guard[T](file: RustReportFile, path: String, key: String, value: Option[T], reporter: Reporter): Option[T] = {
    if (file.isAmbiguous(key)) {
      reporter.warn(None(), kind, s"Several candidates for '$key' in $path; it is not linked")
      return None()
    }
    value match {
      case Some(v) =>
        if (file.isUncertain(key)) {
          reporter.warn(None(), kind, s"'$key' in $path may not be what the source means (it is near a syntax error)")
        }
        return Some(v)
      case _ =>
        reporter.warn(None(), kind, s"Could not find '$key' in $path; it is not linked")
        return None()
    }
  }

  /** the position of the GUMBO clause `id` in `fn`'s `requires` (`isRequires`) or `ensures`, guarded */
  @pure def clausePos(fn: RustFn, isRequires: B, id: String, path: String, reporter: Reporter): Option[Position] = {
    val blockOpt: Option[RustContainers.VerusBlock] = if (isRequires) fn.requires else fn.ensures
    blockOpt match {
      case Some(b) =>
        val cs: ISZ[RustContainers.GumboClause] = for (c <- b.gumboClauses if ops.StringOps(c.id).trim == id) yield c
        if (cs.size == 1) {
          return Some(cs(0).pos)
        } else if (cs.size > 1) {
          reporter.warn(None(), kind, s"Several GUMBO clauses '$id' in ${fn.name} in $path; it is not linked")
          return None()
        }
      case _ =>
    }
    val clause: String = if (isRequires) "requires" else "ensures"
    reporter.warn(None(), kind, s"Could not find the GUMBO clause '$id' in the $clause of ${fn.name} in $path; it is not linked")
    return None()
  }

  /** the one candidate of `cands` (`what`, found in `path`), guarded: none or several give a warning and no link */
  @pure def unique[T](cands: ISZ[T], what: String, path: String, reporter: Reporter): Option[T] = {
    if (cands.size == 1) {
      return Some(cands(0))
    } else if (cands.isEmpty) {
      reporter.warn(None(), kind, s"Could not find $what in $path; it is not linked")
    } else {
      reporter.warn(None(), kind, s"Several candidates for $what in $path; it is not linked")
    }
    return None()
  }

  /** a value looked up by name in a report map, guarded */
  @pure def named[T](value: Option[T], what: String, reporter: Reporter): Option[T] = {
    if (value.isEmpty) {
      reporter.warn(None(), kind, s"Could not find $what; it is not linked")
    }
    return value
  }
}
