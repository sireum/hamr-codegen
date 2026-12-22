// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.Span
import org.sireum.hamr.codegen.common.parsers.aadl.{AadlIndex, AadlSymbol, AadlSymbolKind}
import org.sireum.hamr.codegen.microkit.plugins.reporting.ReportUtil.{ModelComponentReport, ModelPackageReport, ModelReport}
import org.sireum.message.Position

/** The robust AADL index (`AadlIndex`) of a workspace's `.aadl` files projected onto the system report's `ModelReport`
  * (`RobustParsers-phase5-plan.md`, step 7; the compatibility matrix rows A1–A6):
  *  - every package of every file (A1; several per file allowed), by its name as written; a package declared in more
  *    than one file, in any case, is ambiguous and left out;
  *  - every classifier of a package (A2: component types and implementations of every category, feature group types),
  *    by its name as written (`T`, `T.i`); one declared more than once in the package, in any case, is ambiguous and left
  *    out;
  *  - a classifier's position (A3, DA1 (b)): lines only, as the old scanner gives them (columns, offset, and length 0),
  *    from its header's own line (the old scanner begins one line before it) to its `end T;` line;
  *  - its GUMBO subclause (A4, DA2 (b)): an annex named `GUMBO` in any case, from its `annex` line to its own `**};`
  *    line, under the key `GUMBO`; more than one is ambiguous and left out;
  *  - a package's GUMBO library (A5: not consumed), the last one in the package, under the key `GUMBO`.
  * Damaged declarations (`AadlSymbolKind.Error`) are not projected; a classifier or subclause recovery touched is
  * marked uncertain. */
object AadlLegacyProjection {

  val gumboKey: String = "GUMBO"

  @strictpure def isProjected(k: AadlSymbolKind.Type): B =
    k == AadlSymbolKind.ComponentType || k == AadlSymbolKind.ComponentImplementation ||
      k == AadlSymbolKind.FeatureGroupType

  /** the projection of `files` (each `.aadl` file with its index); positions are relative to `reportDir` */
  @pure def project(files: ISZ[(Os.Path, AadlIndex)], workspaceRoot: Os.Path, reportDir: Os.Path): ModelReport = {
    // (the packages by their case-folded name, in walk order, each with its name as written and its report)
    var byLower = HashSMap.empty[String, ISZ[(String, ModelPackageReport)]]
    for (fi <- files) {
      val f = fi._1
      val idx = fi._2
      for (pkg <- idx.symbols if pkg.kind == AadlSymbolKind.Package) {
        val r = packageReport(idx, pkg, f, workspaceRoot, reportDir)
        val prev: ISZ[(String, ModelPackageReport)] = byLower.get(pkg.lower) match {
          case Some(v) => v
          case _ => ISZ()
        }
        byLower = byLower + pkg.lower ~> (prev :+ ((pkg.name, r)))
      }
    }
    var packages = Map.empty[String, ModelPackageReport]
    var ambiguous = ISZ[String]()
    for (e <- byLower.values) {
      if (e.size == 1) {
        packages = packages + e(0)._1 ~> e(0)._2
      } else {
        for (p <- e if !ops.ISZOps(ambiguous).contains(p._1)) {
          ambiguous = ambiguous :+ p._1
        }
      }
    }
    return ModelReport(packages = packages, ambiguous = ambiguous)
  }

  /** the lines of `span` in `f` as a position relative to `reportDir` (columns, offset, and length 0, as the old
    * scanner's) */
  @pure def linePos(idx: AadlIndex, span: Span, f: Os.Path, workspaceRoot: Os.Path, reportDir: Os.Path): Position = {
    val last: Z = if (span.length > 0) span.offset + span.length - 1 else span.offset
    return ReportUtil.buildPosH(
      beginLine = idx.source.lineOf(span.offset), endLine = idx.source.lineOf(last),
      beginCol = 0, endCol = 0, offset = 0, length = 0,
      file = f, workspaceDir = workspaceRoot, reportDir = reportDir)
  }

  @pure def packageReport(idx: AadlIndex, pkg: AadlSymbol, f: Os.Path, workspaceRoot: Os.Path,
                          reportDir: Os.Path): ModelPackageReport = {
    // (the classifiers by their case-folded name, in source order)
    var byLower = HashSMap.empty[String, ISZ[AadlSymbol]]
    for (c <- idx.owned(pkg.id, isProjected _)) {
      val prev: ISZ[AadlSymbol] = byLower.get(c.lower) match {
        case Some(v) => v
        case _ => ISZ()
      }
      byLower = byLower + c.lower ~> (prev :+ c)
    }
    var components = Map.empty[String, ModelComponentReport]
    var ambiguous = ISZ[String]()
    for (cs <- byLower.values) {
      if (cs.size == 1) {
        components = components + cs(0).name ~> componentReport(idx, cs(0), f, workspaceRoot, reportDir)
      } else {
        for (c <- cs if !ops.ISZOps(ambiguous).contains(c.name)) {
          ambiguous = ambiguous :+ c.name
        }
      }
    }
    var libraryAnnexes = Map.empty[String, Position]
    for (a <- idx.annex(pkg.id, gumboKey) if a.kind == AadlSymbolKind.AnnexLibrary) {
      libraryAnnexes = libraryAnnexes + gumboKey ~> linePos(idx, a.span, f, workspaceRoot, reportDir)
    }
    return ModelPackageReport(components = components, libraryAnnexes = libraryAnnexes, ambiguous = ambiguous)
  }

  @pure def componentReport(idx: AadlIndex, c: AadlSymbol, f: Os.Path, workspaceRoot: Os.Path,
                            reportDir: Os.Path): ModelComponentReport = {
    val subclauses: ISZ[AadlSymbol] =
      for (a <- idx.annex(c.id, gumboKey) if a.kind == AadlSymbolKind.AnnexSubclause) yield a
    val annexSubclauses: Map[String, Position] =
      if (subclauses.size == 1) Map.empty[String, Position] + gumboKey ~> linePos(idx, subclauses(0).span, f, workspaceRoot, reportDir)
      else Map.empty
    return ModelComponentReport(
      pos = linePos(idx, c.span, f, workspaceRoot, reportDir),
      annexSubclauses = annexSubclauses,
      uncertain = c.uncertain,
      uncertainAnnexes = if (subclauses.size == 1 && subclauses(0).uncertain) ISZ(gumboKey) else ISZ(),
      ambiguousAnnexes = if (subclauses.size > 1) ISZ(gumboKey) else ISZ())
  }
}
