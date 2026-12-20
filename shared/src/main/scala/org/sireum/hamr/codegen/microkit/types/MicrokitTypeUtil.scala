// #Sireum
package org.sireum.hamr.codegen.microkit.types

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.properties.{HamrProperties, OsateProperties, PropertyUtil}
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlEventPort, AadlFeatureData, AadlPort, GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypeNameProvider, AadlTypes, ArraySizeKind, ArrayType, BaseType, BitType, EnumType, RecordType, SlangType, TypeKind, TypeUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.connections._
import org.sireum.hamr.codegen.microkit.plugins.c.types.{CTypePlugin, CTypeProvider}
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypePlugin, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil.brand
import org.sireum.hamr.ir
import org.sireum.hamr.ir.{GclMethod, GclStateVar}
import org.sireum.lang.{ast => SAST}
import org.sireum.lang.ast.{Param, Typed}
import org.sireum.message.{Position, Reporter}
import org.sireum.hamr.codegen.microkit.{rust => RAST}

object MicrokitTypeUtil {

  val rustBoolType: RAST.Ty = RAST.TyPath(ISZ(ISZ("bool")), None())

  val cTypesDir: String = "types"

  val allTypesFilenamePrefix: String = "types"
  val cAllTypesFilename: String = brand(s"${allTypesFilenamePrefix}.h")

  val aadlTypesFilenamePrefix: String = brand("aadl_types")
  val cAadlTypesFilename: String = s"${aadlTypesFilenamePrefix}.h"

  val make_TYPE_OBJS: String = "TYPE_OBJS"

  val make_TYPES_LIB: String = "TYPES_LIB"

  // TYPE_OBJS as an archive, which protection domains link against: the linker pulls in only
  // the queue objects a protection domain uses, so it does not carry every other queue's
  // code and staging buffer (SharedMemorySafety-design.md, D6)
  @strictpure def typesLibDecl: ST =
    st"""# The queue objects as an archive: each protection domain's link pulls in only the
        |# queues it uses, not every queue in the system
        |$make_TYPES_LIB := libhamr_types.a"""

  @strictpure def typesLibRule: ST =
    st"""$$($make_TYPES_LIB): $$($make_TYPE_OBJS)
        |${MicrokitUtil.TAB}rm -f $$@
        |${MicrokitUtil.TAB}$$(AR) rcs $$@ $$^"""

  val eventPortTypeName: String = "AADL_EVENT_PORT_TYPE"

  val eventPortRustValue: String = "0u8"

  val eventPortType: AadlType = {
    BaseType(
      classifier = ISZ("Base_Types::Unsigned_8"),
      nameProvider =
        AadlTypeNameProvider(
          basePackageName = "",
          classifier = ISZ("Base_Types::Unsigned_8"),
          enumValues = ISZ(),
          kind = TypeKind.Base),
      container = None(),
      bitSize = Some(8),
      slangType = SlangType.U8)
  }

  val cTypesFilename: String = brand(s"types.h")

  val eventCounterFilenamePrefix: String = brand("event_counter")
  val cEventCounterFilename: String = s"$eventCounterFilenamePrefix.h"

  val eventCounterTypename: String = brand("event_counter_t")

  val cEventCounterContent: ST =
    st"""#pragma once
        |
        |#include <stdint.h>
        |
        |${CommentTemplate.doNotEditComment_slash}
        |
        |typedef _Atomic uintmax_t ${eventCounterTypename};
        |"""


  // An executable default value of `a`.  A type with a data invariant gets its witness
  // (GumboVerusInvariants-design.md §4.2a): a record through its Default, which returns it, and
  // an array (an alias, which can't have a Default of its own) through `<A>_default()`.  Not the
  // witness constant itself: callers borrow the value mutably, and `&mut` of a const is a rustc
  // warning (a fresh temporary each time).
  @pure def getCRustTypeDefaultValue(a: AadlType, cRustTypeProvider: CRustTypeProvider): String = {
    (cRustTypeProvider.witnessConstOpt(a), cRustTypeProvider.getRepresentativeType(a)) match {
      case (Some(_), _: ArrayType) => return s"${cRustTypeProvider.getTypeNameProvider(a).qualifiedRustName}_default()"
      case _ =>
    }
    cRustTypeProvider.getRepresentativeType(a) match {
      case b: BaseType => return MicrokitTypeUtil.getRustPrimitiveDefaultValue(a.name)
      case _ if a.name == "Base_Types::String" => return "[0; Base_Types::Base_Types_String_DIM_0]"
      case at: ArrayType =>
        assert(at.dimensions.size == 1, "Need to handle multi-dim arrays")
        val np = cRustTypeProvider.getTypeNameProvider(at)
        val dim0 = CRustTypePlugin.getArrayDimName(np, 0)
        val baseTypeDefault = getCRustTypeDefaultValue(at.baseType, cRustTypeProvider)
        val dimConst = st"${(ops.ISZOps(np.qualifiedRustNameS).dropRight(1), "::")}"
        return st"[$baseTypeDefault; $dimConst::$dim0]".render
      case x => return s"${cRustTypeProvider.getTypeNameProvider(x).qualifiedRustName}::default()"
    }
  }

  // A default value of `a` written as a literal, for the ghost initializers of init_api() and
  // compute_api().  A type with a data invariant gets its witness constant (§4.2a).
  @pure def getCRustTypeDefaultVerusValue(a: AadlType, cRustTypeProvider: CRustTypeProvider): ST = {
    cRustTypeProvider.witnessConstOpt(a) match {
      case Some(w) => return st"$w"
      case _ =>
    }
    cRustTypeProvider.getRepresentativeType(a) match {
      case b: BaseType => return st"${MicrokitTypeUtil.getRustPrimitiveDefaultValue(a.name)}"
      case _ if a.name == "Base_Types::String" => return st"[0; Base_Types::Base_Types_String_DIM_0]"
      case at: ArrayType =>
        assert(at.dimensions.size == 1, "Need to handle multi-dim arrays")
        val np = cRustTypeProvider.getTypeNameProvider(at)
        val baseTypeDefault = getCRustTypeDefaultVerusValue(at.baseType, cRustTypeProvider)
        val values: ISZ[ST] = for (i <- 0 until at.dimensions(0)) yield baseTypeDefault
        return st"[${(values, ",")}]"

      case e: EnumType =>
        val np = cRustTypeProvider.getTypeNameProvider(e)
        return st"${np.qualifiedRustName}::${e.values(0)}"
      case r: RecordType =>
        val fields: ISZ[ST] = for (f <- r.fields.entries) yield st"${f._1}: ${getCRustTypeDefaultVerusValue(f._2, cRustTypeProvider)}"
        val np = cRustTypeProvider.getTypeNameProvider(r)
        return st"${np.qualifiedRustName} { ${(fields, ", ")} }"
    }
  }

  def getPortType(p: AadlPort): AadlType = {
    val ret: AadlType = p match {
      case _: AadlEventPort => MicrokitTypeUtil.eventPortType
      case p: AadlEventDataPort => p.aadlType
      case p: AadlDataPort => p.aadlType
      case _ => halt("Infeasible")
    }
    return ret
  }

  def getTypeApiContributions(aadlType: AadlType, CTypeProvider: CTypeProvider, queueSize: Z, peekApi: B): TypeApiContributions = {
    val cTypeNameProvider = CTypeProvider.getTypeNameProvider(aadlType)
    val queueElementTypeName = cTypeNameProvider.mangledName
    return DefaultTypeApiContributions(
      aadlType = aadlType,
      simpleFilename = QueueTemplate.getTypeQueueName(queueElementTypeName, queueSize),
      header = QueueTemplate.header(queueElementTypeName, queueSize,
        MicrokitLayout.queueRegionBytes(aadlType, CTypeProvider.substitutions, queueSize), peekApi),
      implementation = QueueTemplate.implementation(
        aadlType = aadlType,
        queueElementTypeName = queueElementTypeName,
        queueSize = queueSize,
        cTypeNameProvider = cTypeNameProvider,
        validate = MicrokitLayout.hasInvalidBitPatterns(aadlType, CTypeProvider.substitutions),
        peekApi = peekApi))
  }

  def translateBaseTypeToC(c: String): String = {
    c match {
      case "Base_Types::Boolean" => return "bool"

      case "Base_Types::Integer" => return "intmax_t"

      case "Base_Types::Integer_8" => return s"int8_t"
      case "Base_Types::Integer_16" => return s"int16_t"
      case "Base_Types::Integer_32" => return s"int32_t"
      case "Base_Types::Integer_64" => return s"int64_t"

      case "Base_Types::Unsigned_8" => return s"uint8_t"
      case "Base_Types::Unsigned_16" => return s"uint16_t"
      case "Base_Types::Unsigned_32" => return s"uint32_t"
      case "Base_Types::Unsigned_64" => return s"uint64_t"

      case "Base_Types::Float_32" => return "float"
      case "Base_Types::Float_64" => return "double"

      case "Base_Types::Character" => return "char"

      // Base_Types::String is now substituted for one that is defined in an AadlArray
      //case "Base_Types::String" => return "String"

      case x =>
        halt(s"Unexpected base types: $x")
    }
  }

  def translateBaseTypeToRust(c: String): String = {
    c match {
      case "Base_Types::Boolean" => return "bool"

      case "Base_Types::Integer" => return "usize"

      case "Base_Types::Integer_8" => return s"i8"
      case "Base_Types::Integer_16" => return s"i16"
      case "Base_Types::Integer_32" => return s"i32"
      case "Base_Types::Integer_64" => return s"i64"

      case "Base_Types::Unsigned_8" => return s"u8"
      case "Base_Types::Unsigned_16" => return s"u16"
      case "Base_Types::Unsigned_32" => return s"u32"
      case "Base_Types::Unsigned_64" => return "u64"

      case "Base_Types::Float_32" => return "f32"
      case "Base_Types::Float_64" => return "f64"

      // AADL does not specify Unicode support for Character, so do not use Rust's char,
      // which is a 4-byte Unicode scalar. Instead, treat it as a raw byte (u8)
      case "Base_Types::Character" => return "u8"

      // Base_Types::String is now substituted for one that is defined in an AadlArray
      //case "Base_Types::String" => return "Base_Types::String"

      case x =>
        halt(s"Unexpected base type: $x")
    }
  }

  def getRustPrimitiveDefaultValue(c: String): String = {
    c match {
      case "Base_Types::Boolean" => return "false"

      case "Base_Types::Integer" => return s"0"

      case "Base_Types::Integer_8" => return s"0"
      case "Base_Types::Integer_16" => return s"0"
      case "Base_Types::Integer_32" => return s"0"
      case "Base_Types::Integer_64" => return s"0"

      case "Base_Types::Unsigned_8" => return s"0"
      case "Base_Types::Unsigned_16" => return s"0"
      case "Base_Types::Unsigned_32" => return s"0"
      case "Base_Types::Unsigned_64" => return "0"

      case "Base_Types::Float_32" => return "0.0"
      case "Base_Types::Float_64" => return "0.0"

      // AADL does not specify Unicode support for Character, so do not use Rust's char,
      // which is a 4-byte Unicode scalar. Instead, treat it as a raw byte (u8)
      case "Base_Types::Character" => return "0"

      // Base_Types::String is now substituted for one that is defined in an AadlArray
      //case "Base_Types::String" => return "Base_Types::String"

      case x =>
        halt(s"Unexpected base type: $x")
    }
  }

  @pure def isNumericType(t: Typed): B = {
    val ret: B = t match {
      case tn: SAST.Typed.Name =>
        tn.ids match {
          case ISZ("Base_Types", "Integer") => T

          case ISZ("Base_Types", "Integer_8") => T
          case ISZ("Base_Types", "Integer_16") => T
          case ISZ("Base_Types", "Integer_32") => T
          case ISZ("Base_Types", "Integer_64") => T

          case ISZ("Base_Types", "Unsigned_8") => T
          case ISZ("Base_Types", "Unsigned_16") => T
          case ISZ("Base_Types", "Unsigned_32") => T
          case ISZ("Base_Types", "Unsigned_64") => T

          case ISZ("Base_Types", "Float") => T

          case ISZ("Base_Types", "Float_32") => T
          case ISZ("Base_Types", "Float_64") => T

          case _ => F
        }
      case _ => F
    }
    return ret
  }

  @pure def getAadlTypeFromSlangTypeH(slangType: SAST.Typed.Name, aadlTypes: AadlTypes): AadlType = {
    return getAadlTypeFromSlangType(slangType.ids, aadlTypes)
  }

  @pure def getAadlTypeFromSlangType(slangType: ISZ[String], aadlTypes: AadlTypes): AadlType = {
    slangType match {
      case ISZ("org", "sireum", baseType) =>
        baseType match {

          case "C" => return aadlTypes.typeMap.get("Base_Types::Character").get

          case "B" => return aadlTypes.typeMap.get("Base_Types::Boolean").get

          case "Z" => return aadlTypes.typeMap.get("Base_Types::Integer").get

          case "S8" => return aadlTypes.typeMap.get("Base_Types::Integer_8").get
          case "S16" => return aadlTypes.typeMap.get("Base_Types::Integer_16").get
          case "S32" => return aadlTypes.typeMap.get("Base_Types::Integer_32").get
          case "S64" => return aadlTypes.typeMap.get("Base_Types::Integer_64").get

          case "U8" => return aadlTypes.typeMap.get("Base_Types::Unsigned_8").get
          case "U16" => return aadlTypes.typeMap.get("Base_Types::Unsigned_16").get
          case "U32" => return aadlTypes.typeMap.get("Base_Types::Unsigned_32").get
          case "U64" => return aadlTypes.typeMap.get("Base_Types::Unsigned_64").get

          case "F32" => return aadlTypes.typeMap.get("Base_Types::Float_32").get
          case "F64" => return aadlTypes.typeMap.get("Base_Types::Float_64").get

          case "R" => return aadlTypes.typeMap.get("Base_Types::Float").get

          case x =>
            halt(s"Unexpected base type: $x")

        }
      case _ =>
        if (slangType(slangType.lastIndex) == "Type") {
          return aadlTypes.getTypeByPath(ops.ISZOps(slangType).dropRight(1))
        } else {
          return aadlTypes.getTypeByPath(slangType)
        }
    }
  }

  /** Also lints the touched types for Microkit (SharedMemorySafety-design.md, D1-D3).
    *
    * @param maxStringSize the string length when no String in the model declares a dimension
    *                      (--max-string-size)
    * @return a tuple. First is an ordered sequence of types based on their dependencies (e.g. field types
    *         appear before records that use them). Second is a substitution map (e.g. Base_Types::String
    *         will be mapped to an array based version where the dimension is the largest String dimension
    *         seen in the model, or maxStringSize when none declares one)
    */
  @pure def getAllTouchedTypes(aadlTypes: AadlTypes, symbolTable: SymbolTable, maxStringSize: Z, store: Store, reporter: Reporter): (ISZ[String], Map[String, AadlType]) = {
    var ret: Set[AadlType] = Set.empty

    var maxStringDim: Z = 0
    var strings: ISZ[BaseType] = ISZ()
    var maxString: Option[BaseType] = None()

    def add(posOpt: Option[Position], aadlType: AadlType): Unit = {
      aadlType.name match {
        case "Base_Types::Float" =>
          reporter.error(posOpt, MicrokitCodegen.toolName, "Unbounded Float is not supported for Microkit")
        case "Base_Types::Integer" =>
          reporter.error(posOpt, MicrokitCodegen.toolName, "Unbounded Integer is not supported for Microkit")
        case "Base_Types::String" =>
          strings = strings :+ aadlType.asInstanceOf[BaseType]
          TypeUtil.getArrayDimensions(aadlType.container.get) match {
            case ISZ() =>
            case ISZ(dim) =>
              if (dim > maxStringDim) {
                maxStringDim = dim
                maxString = Some(aadlType.asInstanceOf[BaseType])
              }
            case _ =>
              reporter.error(posOpt, MicrokitCodegen.toolName, s"Only a single dimension is allowed for Strings")
          }
        // don't add to ret as strings are treated as arrays by introducing an ArrayType
        case _ => {
          aadlType match {
            case t: ArrayType =>
              t.kind match {
                case ArraySizeKind.Fixed =>
                case x =>
                  reporter.error(posOpt, MicrokitCodegen.toolName, s"Only Fixed arrays are currently supported: ${t.name} (attach 'HAMR::Array_Size_Kind => Fixed' to the data component)")
              }
              // A missing dimension arrives as no dimension, or as 0 when the type resolver has
              // already classified the array as unbounded (SharedMemorySafety-design.md, D3).
              val noDimension: String = s"Array ${t.name} does not declare its dimension; unbounded arrays are not supported on Microkit, so attach Data_Model::Dimension to the data component"
              t.dimensions match {
                case ISZ() =>
                  reporter.error(posOpt, MicrokitCodegen.toolName, noDimension)
                case ISZ(dim) =>
                  if (dim == 0) {
                    reporter.error(posOpt, MicrokitCodegen.toolName, noDimension)
                  } else if (dim < 0) {
                    reporter.error(posOpt, MicrokitCodegen.toolName, s"Array dimension must by >= 1: ${t.name}")
                  }
                case _ =>
                  reporter.error(posOpt, MicrokitCodegen.toolName, s"Multi dimensional arrays are not currently supported: ${t.name}")
              }
              // No Data_Size is required: HAMR computes every Microkit size itself (D1), and a
              // declared one is only checked against it, below.
              if (PropertyUtil.getUnitPropZ(aadlType.properties, HamrProperties.HAMR__BIT_CODEC_MAX_SIZE).nonEmpty) {
                reporter.error(posOpt, MicrokitCodegen.toolName, s"${HamrProperties.HAMR__BIT_CODEC_MAX_SIZE} is not supported on Microkit: ${t.name}")
              }

              add(posOpt, t.baseType)
            case t: RecordType =>
              for (f <- t.fields.values) {
                add(posOpt, f)
              }
            case _ =>
          }
          ret = ret + aadlType
        }
      }
    }

    for (thread <- symbolTable.getThreads()) {
      for (port <- thread.getPorts()) {
        port match {
          case d: AadlFeatureData => add(port.feature.identifier.pos, d.aadlType)
          case _ =>
        }
      }
    }

    // Process force-touched types registered via CTypePlugin.addToForceTouchedTypes.
    // These are types that must appear in the generated C type artifacts even though
    // no thread port references them (e.g. MCS scheduler types when runtime monitoring
    // is disabled).  The add() call handles transitive dependencies (record fields,
    // array base types) so only the top-level classifiers need to be registered.
    for (forcedTypeClassifier <- CTypePlugin.getForceTouchedTypes(store)) {
      aadlTypes.typeMap.get(forcedTypeClassifier) match {
        case Some(t) => add(None(), t)
        case _ =>
      }
    }

    def processState(s: GclStateVar): Unit = {
      add(s.posOpt, aadlTypes.typeMap.get(s.classifier).get)
    }

    def processType(typed: org.sireum.lang.ast.Typed.Name, posOpt: Option[Position]): Unit = {
      val name = TypeUtil.getAadlTypeFromSlangType(typed.ids)
      add(posOpt, aadlTypes.typeMap.get(name).get)
    }

    def processParam(p: Param): Unit = {
      p.tipe.typedOpt match {
        case Some(typed: org.sireum.lang.ast.Typed.Name) => processType(typed, p.id.attr.posOpt)
        case _ =>
      }
    }

    def processMethod(m: GclMethod): Unit = {
      m.sig.returnType.typedOpt match {
        case Some(t: org.sireum.lang.ast.Typed.Name) => processType(t, m.posOpt)
        case _ =>
      }
      for (p <- m.sig.params) {
        processParam(p)
      }
    }

    for (annexes <- symbolTable.annexClauseInfos.values; a <- annexes) {
      a match {
        case g: GclAnnexClauseInfo =>
          for (s <- g.annex.state) {
            processState(s)
          }
          for (m <- g.annex.methods) {
            processMethod(m)
          }
      }
    }
    for (gclLib <- symbolTable.annexLibInfos) {
      gclLib match {
        case lib: GclAnnexLibInfo =>
          for (m <- lib.annex.methods) {
            processMethod(m)
          }
        case _ =>
      }
    }

    if (reporter.hasError) {
      return (ISZ(), Map.empty)
    }

    var subs: Map[String, AadlType] = Map.empty

    if (strings.nonEmpty) {
      val max: BaseType = maxString match {
        case Some(b) => b
        case _ => strings(0)
      }

      // +1 for the null character
      val size: Z = 1 + (if (maxStringDim == 0) maxStringSize else maxStringDim)
      var container = max.container.get
      container = container(properties = ir.Property(
        name = ir.Name(ISZ("Data_Model::Dimension"), None()),
        propertyValues = ISZ(ir.UnitProp((size).string, None())),
        appliesTo = ISZ()) +: container.properties.filter(p => p.name.name != ISZ("Data_Model::Dimension")))
      val arrayString = ArrayType(
        classifier = ISZ("Base_Types", "String"),
        nameProvider = max.nameProvider,
        container = Some(container),
        bitSize = Some(size * 8),
        dimensions = ISZ(size),
        kind = ArraySizeKind.Fixed,
        baseType = BaseType(
          classifier = ISZ("Base_Types", "Character"),
          nameProvider = max.nameProvider,
          container = None(),
          bitSize = Some(8),
          slangType = SlangType.C))
      ret = ret + arrayString
      subs = subs + "Base_Types::String" ~> arrayString
    }

    // A declared Memory_Properties::Data_Size is checked against HAMR's own layout.  It used
    // to be trusted: array copies used it as their byte count, so a wrong value overflowed or
    // truncated shared memory (F1).  The AADL frontend flattens inherited properties and
    // records no origin, so a type extending a base type carries the base type's Data_Size;
    // only a value that differs from the computed size is an error.
    for (t <- ret.elements if !subs.contains(t.name)) {
      val declared: Option[Z] = t match {
        case _: BaseType => t.bitSize
        case _: EnumType => t.bitSize
        case _: ArrayType => t.bitSize
        case _: RecordType => t.bitSize
        case _ => None()
      }
      declared match {
        case Some(bits) =>
          val computed = MicrokitLayout.layoutOf(t, subs).size
          if (bits != computed * 8) {
            val declaredText: String = if (bits % 8 == 0) s"${bits / 8} bytes" else s"$bits bits"
            val posOpt: Option[Position] = t.container match {
              case Some(c) => c.identifier.pos
              case _ => None()
            }
            reporter.error(posOpt, MicrokitCodegen.toolName,
              s"${OsateProperties.MEMORY_PROPERTIES__DATA_SIZE} of ${t.name} is $declaredText, but its Microkit size is $computed bytes. HAMR computes Microkit sizes itself: remove the property or correct it")
          }
        case _ =>
      }
    }

    return (TypeUtil.orderTypeDependencies(ret.elements), subs)
  }
}
