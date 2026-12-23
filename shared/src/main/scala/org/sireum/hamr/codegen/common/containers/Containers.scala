// #Sireum

package org.sireum.hamr.codegen.common.containers

import org.sireum._

object Resource {
  @pure def projectTranspilerConfigs(auxResources: ISZ[Resource]): ISZ[SireumSlangTranspilersCOption] = {
    var ret: ISZ[SireumSlangTranspilersCOption] = ISZ()
    for (r <- auxResources) {
      r match {
        case t: SireumSlangTranspilersCOption => ret = ret :+ t
        case _ =>
      }
    }
    return ret
  }

  @pure def projectSergenConfigs(auxResources: ISZ[Resource]): ISZ[SireumToolsSergenOption] = {
    var ret: ISZ[SireumToolsSergenOption] = ISZ()
    for (r <- auxResources) {
      r match {
        case t: SireumToolsSergenOption => ret = ret :+ t
        case _ =>
      }
    }
    return ret
  }

  @pure def projectSlangCheckConfigs(auxResources: ISZ[Resource]): ISZ[SireumToolsSlangcheckGeneratorOption] = {
    var ret: ISZ[SireumToolsSlangcheckGeneratorOption] = ISZ()
    for (r <- auxResources) {
      r match {
        case t: SireumToolsSlangcheckGeneratorOption => ret = ret :+ t
        case _ =>
      }
    }
    return ret
  }
}

@sig trait Resource

// Requests removal of a generated file that is no longer applicable.  This is
// intentionally separate from FileResource because it has no content to emit.
@datatype class RemoveResource(val dstPath: String,
                               val generatedContentMarker: String) extends Resource

// Asks the writer to move developer-owned functions out of an existing user-editable file (a GUMBO
// library crate's src/lib.rs generated before plan step 8 of GumboVerusInvariants-design.md) into
// preserved files of their own, before it writes anything else (CodeGen.writeOutResources,
// MarkerMigration.relocate).  All moves of one resource happen or none does: when one can't be
// made safely, or `srcPath` or a file of `alsoBlocked` couldn't take its new regions afterwards,
// the writer reports why and writes none of `srcPath`, the moves' destinations and `alsoBlocked`
// (every file whose new content relies on the moves).  `libraries`: the GUMBO libraries, whose
// library-crate paths a function moving into data_inv may not use.  When `srcPath` doesn't exist
// (a new project) there is nothing to move.
@datatype class RelocateResource(val srcPath: String,
                                 val moves: ISZ[RelocateMove],
                                 val libraries: ISZ[String],
                                 val alsoBlocked: ISZ[String]) extends Resource

// One function to move: `fnName`, from the source into a new file `dstPath` holding `header`, then
// the function inside `verus! { .. }`.  `otherCrate`: the destination belongs to another crate
// (data_inv), so the function may use nothing else the source file defines or imports.
@datatype class RelocateMove(val fnName: String,
                             val dstPath: String,
                             val header: String,
                             val otherCrate: B)

@sig trait FileResource extends Resource {
  def dstPath: String

  @pure def name: String = {
    return ops.ISZOps(ops.StringOps(dstPath).split(c => c == '/')).last
  }
}

object Marker {
  @strictpure def createSlashMarker(id: String): BlockMarker =
    BlockMarker(
      id = id,
      beginPrefix = "// BEGIN",
      optBeginSuffix = None(),
      endPrefix = s"// END",
      optEndSuffix = None())

  @strictpure def createHashMarker(id: String): BlockMarker = BlockMarker(
    id = id,
    beginPrefix = "# BEGIN",
    optBeginSuffix = None(),
    endPrefix = "# END",
    optEndSuffix = None())

  @strictpure def createXmlMarker(id: String): BlockMarker = BlockMarker(
    id = id,
    beginPrefix = "<!-- BEGIN",
    optBeginSuffix = Some("-->"),
    endPrefix = "<!-- END",
    optEndSuffix = Some("-->"))

  @strictpure def createSlashPlaceholderMarker(s: String): PlaceholderMarker = PlaceholderMarker(s, "//", None())

  @strictpure def createHashPlaceholderMarker(s: String): PlaceholderMarker = PlaceholderMarker(s, "#", None())
}

@sig trait Marker {
  @strictpure def id: String
}

@datatype class PlaceholderMarker(val id: String,

                                  val commentPrefix: String, // e.g. '//', '#', '<!--'
                                  val optCommentSuffix: Option[String]) extends Marker {

  override def string: String = {
    return marker
  }

  val marker: String = s"$commentPrefix PLACEHOLDER $id${if (optCommentSuffix.nonEmpty) s" ${optCommentSuffix.get}" else ""}"
}

@datatype class BlockMarker(val id: String,

                            val beginPrefix: String,
                            val optBeginSuffix: Option[String],

                            val endPrefix: String,
                            val optEndSuffix: Option[String]) extends Marker {
  override def string: String = {
    return (
      st"""$beginMarker
          |$endMarker""".render)
  }

  val beginMarker: String = s"$beginPrefix $id${if (optBeginSuffix.nonEmpty) s" ${optBeginSuffix.get}" else ""}"

  val endMarker: String =  s"$endPrefix $id${if (optEndSuffix.nonEmpty) s" ${optEndSuffix.get}" else ""}"
}

@sig trait InternalResource extends FileResource {
  def dstPath: String
  def content: ST
  def markers: ISZ[Marker]
  def invertMarkers: B
  def overwrite: B
  def makeExecutable: B
  def makeCRLF: B
  def isDatatype: B
}

// Internal Resource
@datatype class IResource(val dstPath: String,
                          val content: ST,
                          val markers: ISZ[Marker],
                          val invertMarkers: B,
                          val overwrite: B,
                          val makeExecutable: B,
                          val makeCRLF: B,

                          // isDataype indicates whether resource should be added to sergen/slangcheck
                          val isDatatype: B
                         ) extends InternalResource {

  // overwrite should be false if invertMarkers is true
  @spec def validFlags = Invariant(
    invertMarkers -->: !overwrite
  )
}

@sig trait ExternalResource extends FileResource {
  def srcPath: String
  def symLink: B
}

// External Resource
@datatype class EResource(val srcPath: String,
                          val dstPath: String,
                          val symLink: B) extends ExternalResource

@sig trait ConfigResource extends Resource

@datatype class SireumSlangTranspilersCOption(val help: String,
                                              val args: ISZ[String],
                                              val sourcepath: ISZ[String],
                                              val output: Option[String],
                                              val verbose: B,
                                              val apps: ISZ[String],
                                              val bitWidth: Z,
                                              val projectName: Option[String],
                                              val stackSize: Option[String],
                                              val customArraySizes: ISZ[String],
                                              val maxArraySize: Z,
                                              val maxStringSize: Z,
                                              val cmakeIncludes: ISZ[String],
                                              val exts: ISZ[String],
                                              val libOnly: B,
                                              val excludeBuild: ISZ[String],
                                              val plugins: ISZ[String],
                                              val fingerprint: Z,
                                              val stableTypeId: B,
                                              val unroll: B,
                                              val save: Option[String],
                                              val load: Option[String],
                                              val customConstants: ISZ[String],
                                              val forwarding: ISZ[String]) extends ConfigResource

@enum object SireumProyekIveEdition {
  "Community"
  "Ultimate"
  "Server"
}

@datatype class SireumProyekIveOption(val help: String,
                                      val args: ISZ[String],
                                      val force: B,
                                      val edition: SireumProyekIveEdition.Type,
                                      val javac: ISZ[String],
                                      val scalac: ISZ[String],
                                      val ignoreRuntime: B,
                                      val json: Option[String],
                                      val name: Option[String],
                                      val outputDirName: Option[String],
                                      val project: Option[String],
                                      val slice: ISZ[String],
                                      val symlink: B,
                                      val versions: ISZ[String],
                                      val cache: Option[String],
                                      val docs: B,
                                      val sources: B,
                                      val repositories: ISZ[String]) extends ConfigResource

@enum object SireumToolsSergenSerializerMode {
  'Json
  'Msgpack
}

@datatype class SireumToolsSergenOption(val help: String,
                                        val args: ISZ[String],
                                        val modes: ISZ[SireumToolsSergenSerializerMode.Type],
                                        val packageName: ISZ[String],
                                        val name: Option[String],
                                        val license: Option[String],
                                        val outputDir: Option[String]) extends ConfigResource

@datatype class SireumToolsSlangcheckGeneratorOption(val help: String,
                                                     val args: ISZ[String],
                                                     val license: Option[String],
                                                     val packageName: ISZ[String],
                                                     val outputDir: Option[String],
                                                     val testDir: Option[String]) extends ConfigResource
