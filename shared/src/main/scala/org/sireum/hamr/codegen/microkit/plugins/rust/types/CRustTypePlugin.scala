// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.rust.types

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{BoolValue, IdPath, Store, StoreValue}
import org.sireum.hamr.codegen.common.StringUtil
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.symbols.SymbolTable
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.common.util.HamrCli.CodegenHamrPlatform
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.gumbo.{GumboRustDataInv, GumboRustPlugin, GumboRustWitness}
import org.sireum.hamr.codegen.microkit.plugins.linters.MicrokitLinterPlugin
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitFinalizePlugin, MicrokitPlugin, MicrokitTypePlugin}
import org.sireum.hamr.codegen.microkit.rust.Visibility
import org.sireum.hamr.codegen.microkit.types.{MicrokitLayout, MicrokitTypeUtil}
import org.sireum.hamr.codegen.microkit.util.RustUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.Aadl
import org.sireum.message.Reporter

// a type provider for C + Rust microkit components (ie. a C microkit component that
// calls out to a rust crate)
object CRustTypePlugin {

  val KEY_CRustTypeProvider: String = "KEY_MICROKIT_CRUST_TYPE_PROVIDER"

  @strictpure def hasCRustTypeProvider(store: Store): B = store.contains(KEY_CRustTypeProvider)

  @strictpure def getCRustTypeProvider(store: Store): Option[CRustTypeProvider] = store.get(KEY_CRustTypeProvider).asInstanceOf[Option[CRustTypeProvider]]

  @strictpure def putCRustTypeProvider(c: CRustTypeProvider, store: Store): Store = store + KEY_CRustTypeProvider ~> c

  val usePath: String = "data::*"

  // TODO: maybe move everything below into the Store

  @strictpure def getArrayDimName(arrayTypeNampeProvider: CRustTypeNameProvider, dim: Z): String = st"${(arrayTypeNampeProvider.qualifiedRustNameS, "_")}_DIM_$dim".render

  @strictpure def dataDirectory(options: HamrCli.CodegenOption): String = s"${options.sel4OutputDir.get}/crates/data"
}

@sig trait CRustTypeNameProvider {
  @strictpure def qualifiedRustNameS: ISZ[String]

  @strictpure def simpleRustName: String = qualifiedRustNameS(qualifiedRustNameS.lastIndex)

  @strictpure def qualifiedRustName: String = st"${(qualifiedRustNameS, "::")}".render

  @strictpure def packageRustNames: ISZ[String] =
    if (qualifiedRustNameS.isEmpty) ISZ()
    else ops.ISZOps(qualifiedRustNameS).dropRight(1)
}

@datatype class DefaultCRustTypeNameProvider(val qualifiedRustNameS: ISZ[String]) extends CRustTypeNameProvider

@sig trait CRustTypeProvider extends StoreValue {
  @pure def getTypeNameProvider(aadlType: AadlType): CRustTypeNameProvider

  @pure def getRepresentativeType(aadlType: AadlType): AadlType

  @pure def rustTypeDefs: HashSMap[String, ISZ[RAST.Item]]

  // The qualified witness constant of a type with a data invariant (`data`'s
  // `<Pkg>::<T>_WITNESS`, GumboVerusInvariants-design.md §4.2a), which every default value of
  // the type must use; None for the others
  @pure def witnessConstOpt(aadlType: AadlType): Option[String] = {
    return None()
  }
}

@datatype class DefaultCRustTypeProvider(val rustTypeDefs: HashSMap[String, ISZ[RAST.Item]],

                                         // use getTypeNameProvider rather than the following fields
                                         val PRIVATE_typeNameProvider: Map[String, CRustTypeNameProvider],
                                         val PRIVATE_substitutions: Map[String, AadlType],
                                         // AADL type name ~> qualified witness constant
                                         val PRIVATE_witnesses: Map[String, String]) extends CRustTypeProvider {

  @pure override def witnessConstOpt(aadlType: AadlType): Option[String] = {
    return PRIVATE_witnesses.get(getRepresentativeType(aadlType).name)
  }

  @pure override def getRepresentativeType(aadlType: AadlType): AadlType = {
    return PRIVATE_substitutions.getOrElse(aadlType.name, aadlType)
  }

  @pure override def getTypeNameProvider(aadlType: AadlType): CRustTypeNameProvider = {
    val t = getRepresentativeType(aadlType)
    PRIVATE_typeNameProvider.get(t.name) match {
      case Some(tProvider) => return tProvider
      case _ =>
        t match {
          // a base type has no generated definition, so it has its name whether or not the model's ports and
          // fields use it, e.g. Integer_32 as the target of a GUMBO conversion x.toS32 in a model without one
          case b: BaseType if !TypeUtil.isBaseTypesStringS(b.name) =>
            return DefaultCRustTypeNameProvider(qualifiedRustNameS = ISZ(MicrokitTypeUtil.translateBaseTypeToRust(b.name)))
          case _ => halt(s"Infeasible: $aadlType")
        }
    }
  }
}

@sig trait CRustTypePlugin extends MicrokitTypePlugin with MicrokitFinalizePlugin {

  @strictpure def haveProcessedTypes(store: Store): B = CRustTypePlugin.hasCRustTypeProvider(store)

  @strictpure def alreadyFinalized(store: Store): B = store.contains(s"FINALIZED_${name}")

  @strictpure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B =
    options.platform == CodegenHamrPlatform.Microkit &&
      !isDisabled(store) &&
    // TODO this should probably be modelIsCRusty indicating there are components that will be C + Rust rather
      //      than just pure Rust
      MicrokitPlugin.modelIsRusty(store) &&
      MicrokitLinterPlugin.getTouchedTypesOpt(store).nonEmpty &&
      !haveProcessedTypes(store)

  @pure override def canFinalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return (
      !reporter.hasError &&
        options.platform == CodegenHamrPlatform.Microkit &&
        !isDisabled(store) &&
        // TODO this should probably be modelIsCRusty indicating there are components that will be C + Rust rather
        //      than just pure Rust
        MicrokitPlugin.modelIsRusty(store) &&
      haveProcessedTypes(store) &&
        ~alreadyFinalized(store))
  }

  @pure override def handle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var resources: ISZ[Resource] = ISZ()

    val touchedTypes = MicrokitLinterPlugin.getTouchedTypes(store)

    val typeNameProvider = (Map.empty[String, CRustTypeNameProvider] ++
      (for (aadlTypeName <- touchedTypes.orderedDependencies) yield
        aadlTypeName ~> getTypeNameProvider(types.typeMap.get(aadlTypeName).get, touchedTypes.substitutionTypeMap, reporter))) +
      MicrokitTypeUtil.eventPortTypeName ~> getTypeNameProvider(MicrokitTypeUtil.eventPortType, touchedTypes.substitutionTypeMap, reporter) +
      MicrokitTypeUtil.eventPortType.name ~> getTypeNameProvider(MicrokitTypeUtil.eventPortType, touchedTypes.substitutionTypeMap, reporter)

    // Witness defaults of the types with data invariants (plan step 2), only when the GUMBO Rust
    // plugin is integrating contracts (its init recorded the datatypes with contracts, and ran
    // the float lint): that plugin generates data_inv, whose lemmas prove the witnesses
    val witnesses: GumboRustWitness.WitnessStore =
      if (store.contains(GumboRustPlugin.KEY_dwc))
        GumboRustWitness.derive(
          touchedTypes = touchedTypes.orderedDependencies,
          types = types,
          symbolTable = symbolTable,
          substitutions = touchedTypes.substitutionTypeMap,
          nameProviders = typeNameProvider,
          reporter = reporter)
      else GumboRustWitness.WitnessStore(HashSMap.empty)

    val rustItems = HashSMap.empty[String, ISZ[RAST.Item]] ++ (
      for (aadlTypeName <- touchedTypes.orderedDependencies if !TypeUtil.isBaseTypeS(aadlTypeName) || TypeUtil.isBaseTypesStringS(aadlTypeName)) yield
        aadlTypeName ~> getRustItems(types.typeMap.get(aadlTypeName).get, options, typeNameProvider, touchedTypes.substitutionTypeMap, witnesses.witnesses))

    val witnessConsts: Map[String, String] = Map.empty[String, String] ++
      (for (w <- witnesses.witnesses.values) yield w.aadlTypeName ~> w.qualifiedConstName)
    val ret = DefaultCRustTypeProvider(
      rustTypeDefs = rustItems,
      PRIVATE_typeNameProvider = typeNameProvider,
      PRIVATE_substitutions = touchedTypes.substitutionTypeMap,
      PRIVATE_witnesses = witnessConsts)
    return (CRustTypePlugin.putCRustTypeProvider(ret, GumboRustWitness.putWitnesses(witnesses, store)), resources)
  }

  @pure override def finalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var resources: ISZ[Resource] = ISZ()
    val typeProvider = CRustTypePlugin.getCRustTypeProvider(store).get

    // TODO verus doesn't play too well with having a common types library (ie. each create depends on ../data)
    //      A workaround until cargo+verus is improved is to nest the library into each crate

    val rootDataDir = CRustTypePlugin.dataDirectory(options)
    val rootDataSrcDir = s"$rootDataDir/src"

    val witnesses: HashSMap[String, GumboRustWitness.Witness] = GumboRustWitness.getWitnesses(store) match {
      case Some(ws) => ws.witnesses
      case _ => HashSMap.empty
    }

      var modIncludes: Map[IdPath, ISZ[ST]] = Map.empty
      for(e <- typeProvider.rustTypeDefs.entries) {
        val nameProvider = typeProvider.getTypeNameProvider(types.typeMap.get(e._1).get)
        val fname = s"${nameProvider.simpleRustName}.rs"
        val path = st"$rootDataSrcDir/${(nameProvider.packageRustNames, "/")}/$fname".render

        val content = st"${(for(i <- e._2) yield i.prettyST, "\n\n")}"

        resources = resources :+ ResourceUtil.createResourceH(
          path = path, content = content, overwrite = T, isDatatype = T)

        modIncludes = modIncludes +
          nameProvider.packageRustNames ~> (
            modIncludes.getOrElse(nameProvider.packageRustNames, ISZ()) :+ st"""include!("$fname");""")

        // a candidate witness lives in an editable file, written once and never overwritten.  A
        // dot can't occur in a type's file name, so no type's file can collide with it (Codex
        // step 2 review)
        witnesses.get(typeProvider.getRepresentativeType(types.typeMap.get(e._1).get).name) match {
          case Some(w) if !w.solved =>
            val wname = s"${nameProvider.simpleRustName}.witness.rs"
            val wcontent =
              st"""${CommentTemplate.safeToEditComment_slash}
                  |
                  |// The witness default of ${w.aadlTypeName}: a value that satisfies its data invariant.
                  |// HAMR could not derive it from every clause (${(w.unrecognized, ", ")}), so it wrote this
                  |// candidate once and never overwrites it: edit the value if data_inv's
                  |// lemma_${nameProvider.simpleRustName}_witness_inv fails (`make verus` in crates/data_inv).
                  |// If the lemma needs proof help, add it to lemma_${nameProvider.simpleRustName}_witness_hint in
                  |// data_inv's ${nameProvider.simpleRustName}.witness_hint.rs.
                  |
                  |verus! {
                  |
                  |  pub const ${w.constName}: ${nameProvider.simpleRustName} = ${w.literal};
                  |
                  |}
                  |"""
            resources = resources :+ ResourceUtil.createResourceH(
              path = st"$rootDataSrcDir/${(nameProvider.packageRustNames, "/")}/$wname".render,
              content = wcontent, overwrite = F, isDatatype = T)
            modIncludes = modIncludes +
              nameProvider.packageRustNames ~> (
                modIncludes.getOrElse(nameProvider.packageRustNames, ISZ()) :+ st"""include!("$wname");""")
          case _ =>
        }
      }

      // every witness must be proved: data_inv (GumboRustPlugin) has a lemma for each one
      if (witnesses.nonEmpty) {
        val lemmas: HashSMap[String, GumboRustDataInv.TypeInv] = GumboRustDataInv.getDataInv(store) match {
          case Some(d) => d.types
          case _ => HashSMap.empty
        }
        for (w <- witnesses.values) {
          lemmas.get(w.aadlTypeName) match {
            case Some(ti) if ti.witness == Some(w.qualifiedConstName) =>
            case _ =>
              reporter.error(w.posOpt, MicrokitCodegen.toolName,
                s"Internal error: the witness default of ${w.aadlTypeName} has no lemma in data_inv to prove it")
          }
        }
      }

      for(p <- modIncludes.entries) { // src/data/<package>/mod.rs
        val packageMod =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |${(p._2, "\n")}
              |
              |/*
              |NOTE: the include!("xx.rs") inlines the file contents directly so a module for
              |xx is not created.  An alternative would be to do
              |
              |pub mod xx.rs;
              |pub use xx::*;
              |
              |however this would create a module out of xx.rs so to refer to the datatype
              |it contains you'd have to do something like "use data::xx::xx"
              |in lib.rs. A workaround is to rename the file, e.g. xx_STRUCT.rs but leave the
              |file contents unchanged.  Then in this file do
              |
              |pub mod xx_STRUCT;
              |pub use xx_STRUCT::*;
              |
              |then xx would be imported in lib.rs via "use data::${(p._1, "::")}::*"
              |*/
              |"""
        val packageModPath = st"${rootDataSrcDir}/${(p._1, "/")}/mod.rs".render
        resources = resources :+ ResourceUtil.createResourceH(path = packageModPath, content = packageMod, overwrite = T, isDatatype = T)
      }

      { // src/data/sb_event_counter.rs
        val sbEventCounter =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |pub type sb_event_counter_t = usize;
              |"""
        val sbEventCounterPath = s"$rootDataSrcDir/sb_event_counter.rs"
        resources = resources :+ ResourceUtil.createResourceH(path = sbEventCounterPath, content = sbEventCounter, overwrite = T, isDatatype = T)
      }

      { // src/data/sb_microkit_types.rs
        val sbMicrokitTypes =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |pub type microkit_channel = u32;
              |"""
        val sbMicrokitTypesPath = s"$rootDataSrcDir/sb_microkit_types.rs"
        resources = resources :+ ResourceUtil.createResourceH(path = sbMicrokitTypesPath, content = sbMicrokitTypes, overwrite = T, isDatatype = T)
      }

      { // src/lib.rs
        val includes: ST =
          if (modIncludes.keys.isEmpty) st"use vstd::prelude::*;" // verus 2026.01.23 crashes if verus is not 'use'd somewhere
          else st"${(for (k <- modIncludes.keys) yield st"pub mod ${(k, "::")};", "\n")}"

        val dataMod =
          st"""#![cfg_attr(not(test), no_std)]
              |
              |${RustUtil.defaultCrateLevelAttributes}
              |
              |${CommentTemplate.doNotEditComment_slash}
              |
              |$includes
              |
              |include!("sb_event_counter.rs");
              |include!("sb_microkit_types.rs");
              |"""
        val dataModPath = s"${rootDataSrcDir}/lib.rs"
        resources = resources :+ ResourceUtil.createResourceH(path = dataModPath, content = dataMod, overwrite = T, isDatatype = T)
      }

    { // Cargo.toml
      val content = st"""${CommentTemplate.safeToEditComment_hash}
                        |
                        |[package]
                        |name = "data"
                        |version = "0.1.0"
                        |edition = "2021"
                        |
                        |[dependencies]
                        |${RustUtil.verusCargoDependencies(store)}
                        |
                        |${RustUtil.commonCargoTomlEntries}
                        |"""
      val cargoTomlPath = s"${rootDataDir}/Cargo.toml"
      resources = resources :+ ResourceUtil.createResourceH(path = cargoTomlPath, content = content, overwrite = F, isDatatype = T)
    }

    { // rust-toolchain.toml
      val content = RustUtil.defaultRustToolChainToml(store)

      val rusttoolchain = s"${rootDataDir}/rust-toolchain.toml"
      resources = resources :+ ResourceUtil.createResourceH(path = rusttoolchain, content = content, overwrite = F, isDatatype = T)
    }

    if (witnesses.nonEmpty) { // Makefile: verifies the witness Defaults' `ensures` (plan step 2)
      resources = resources :+ ResourceUtil.createResource(s"$rootDataDir/Makefile",
        GumboRustDataInv.verusCrateMakefile("data", "the witness defaults' Default impls"), T)
    }

    return (store + s"FINALIZED_$name" ~> BoolValue(true), resources)
  }

  @pure def getTypeNameProvider(aadlType: AadlType, substitutions: Map[String, AadlType], reporter: Reporter): CRustTypeNameProvider = {
    substitutions.getOrElse(aadlType.name, aadlType) match {
      case b: BaseType =>
        assert (b.name != "Base_Types::String", "This should be an AadlArray by now")
        val name = MicrokitTypeUtil.translateBaseTypeToRust(b.name)
        return DefaultCRustTypeNameProvider(qualifiedRustNameS = ISZ(name))
      case t =>
        val qualifiedNameS: ISZ[String] = for(c <- t.classifier) yield StringUtil.sanitizeName(c)
        return DefaultCRustTypeNameProvider(qualifiedRustNameS = qualifiedNameS)
    }
  }

  @pure def getRustItems(aadlType: AadlType,
                         options: HamrCli.CodegenOption,
                         typeNameProvider: Map[String, CRustTypeNameProvider],
                         substitutions: Map[String, AadlType],
                         // the witness defaults of the types with data invariants, by AADL type name
                         witnesses: HashSMap[String, GumboRustWitness.Witness]): ISZ[RAST.Item] = {
    @pure def getTypeSimpleName(a: AadlType): String = {
      return typeNameProvider.get(substitutions.getOrElse(a.name, a).name).get.simpleRustName
    }
    @pure def getTypePackageNamesName(a: AadlType): ISZ[String] = {
      return typeNameProvider.get(substitutions.getOrElse(a.name, a).name).get.qualifiedRustNameS
    }
    @pure def getCRustTypeDefaultValue(a: AadlType): String = {
      substitutions.getOrElse(a.name, a) match {
        case b: BaseType => return MicrokitTypeUtil.getRustPrimitiveDefaultValue(a.name)
        case _ if a.name == "Base_Types::String" => return "[0; Base_Types::Base_Types_String_DIM_0]"
        case at: ArrayType =>
          assert (at.dimensions.size == 1, "Need to handle multi-dim arrays")
          val np = typeNameProvider.get(at.name).get
          val dim0 = CRustTypePlugin.getArrayDimName(np, 0)
          val baseTypeDefault = getCRustTypeDefaultValue(at.baseType)
          val dimConst = st"${(ops.ISZOps(np.qualifiedRustNameS).dropRight(1), "::")}".render
          // an array with a D-Inv is an alias, with no Default of its own to return its witness
          witnesses.get(at.name) match {
            case Some(_) => return s"${np.qualifiedRustName}_default()"
            case _ => return s"[$baseTypeDefault; $dimConst::$dim0]"
          }
        case _ => return s"${typeNameProvider.get(a.name).get.qualifiedRustName}::default()"
      }
    }

    var ret: ISZ[RAST.Item] = ISZ()

    ret = ret :+ RAST.ItemST(st"${CommentTemplate.doNotEditComment_slash}")
    ret = ret :+ RAST.Use(ISZ(), RAST.IdentString("vstd::prelude::*"))
    ret = ret :+ RAST.Use(ISZ(), RAST.IdentString("super::*"))

    var uses: Set[RAST.IdentString] = Set.empty

    // TODO is it safe to always assume type defs will be in verus (ie. even if there are no contracts)
    var inVerusItems: ISZ[RAST.Item] = ISZ()

    val substituteType = substitutions.getOrElse(aadlType.name, aadlType)
    val aadlTypePackageName = ops.ISZOps(getTypePackageNamesName(substituteType)).dropRight(1)

    @pure def addType(t: AadlType): RAST.TypeAadl = {
      val subT = substitutions.getOrElse(t.name, t)
      val qualfiedName = getTypePackageNamesName(subT)
      val tPackageName = ops.ISZOps(qualfiedName).dropRight(1)
      if (!subT.isInstanceOf[BaseType] && aadlTypePackageName != tPackageName) {
        uses = uses + RAST.IdentString(st"super::${(tPackageName, "::")}::*".render)
      }
      return RAST.TypeAadl(
        qualifiedNameS = qualfiedName,
        aadlTypeName = subT.classifier)
    }

    var implBody: Option[ST] = None()
    substituteType match {
      case rt: RecordType =>
        var containsFloats: B = F
        var fields: ISZ[RAST.StructField] = ISZ()
        for (f <- rt.fields.entries) {
          containsFloats = containsFloats | ops.StringOps(f._2.name).startsWith("Base_Types::Float")

          fields = fields :+ RAST.StructField(
            visibility = Visibility.Public,
            isGhost = F,
            ident = RAST.IdentString(f._1),
            fieldType = addType(f._2))
        }
        inVerusItems = inVerusItems :+
          RAST.StructDef(
            comments = ISZ(),
            attributes = ISZ(
              RAST.AttributeST(F, st"repr(C)"),
              RAST.AttributeST(F, st"derive(Debug, Clone, Copy, PartialEq${if (containsFloats) "" else ", Eq"})")),
            visibility = Visibility.Public,
            ident = RAST.IdentString(getTypeSimpleName(rt)),
            items = fields.asInstanceOf[ISZ[RAST.Item]])

        val fieldDefaults: ISZ[ST] = for (f <- rt.fields.entries) yield
          st"${f._1}: ${getCRustTypeDefaultValue(f._2)}"
        implBody = Some(st"Self { ${(fieldDefaults, ", ")} }")

      case et: EnumType =>
        var enumValues : ISZ[RAST.EnumValue] = ISZ()
        for (i <- 0 until et.values.size) {
          enumValues = enumValues :+ RAST.EnumValue(
            visibility = Visibility.Public,
            ident = RAST.IdentString(et.values(i)),
            value = Some(RAST.IdentString(i.string)))
        }
        inVerusItems = inVerusItems :+
          RAST.EnumDef(
            attributes = ISZ(
              RAST.AttributeST(F, st"repr(C)"),
              RAST.AttributeST(F, st"derive(Copy, Clone, Debug, PartialEq, Eq, Structural)")),
            visibility = Visibility.Public,
            ident = RAST.IdentString(getTypeSimpleName(et)),
            items = enumValues)

        implBody = Some(st"${getTypeSimpleName(et)}::${et.values(0)}")

      case at: ArrayType =>
        val np = typeNameProvider.get(at.name).get
        var dims: ISZ[RAST.Ident] = ISZ()
        var companions: ISZ[RAST.Item] = ISZ()
        // No <T>_BYTE_SIZE constant: it used to carry the model's declared Data_Size, which
        // nothing in Rust read and which could disagree with the type (SharedMemorySafety-design.md, D1).
        for (i <- 0 until at.dimensions.size) {
          val dimName = CRustTypePlugin.getArrayDimName(np, i)
          companions = companions :+ RAST.ItemString(s"pub const $dimName: usize = ${at.dimensions(i)};")
          dims = dims :+ RAST.IdentString(dimName)
        }
        inVerusItems = inVerusItems :+
          RAST.Array(
            companions = companions,
            attributes = ISZ(),
            visibility = Visibility.Public,
            ident = RAST.IdentString(getTypeSimpleName(at)),
            dims = dims,
            elemType = addType(at.baseType))

        //assert(at.dimensions.size == 1, "Need to handle multi-dim arrays")
        //val lastDim = CRustTypePlugin.getArrayDimName(np, at.dimensions.lastIndex)
        //implBody = Some(st"[${getCRustTypeDefaultValue(at.baseType)}; $lastDim]")

      case _ => halt(s"Infeasible ${aadlType.name}")
    }

    for (u <- uses.elements) {
      ret = ret :+ RAST.Use(ISZ(), u)
    }

    // the witness default (plan step 2): the constant (unless it is a candidate, kept in the
    // editable <T>.witness.rs), and a Default that returns it
    val witnessOpt = witnesses.get(substituteType.name)
    witnessOpt match {
      case Some(w) =>
        if (w.solved) {
          inVerusItems = inVerusItems :+ RAST.ItemST(
            st"""// A value that satisfies the data invariant of ${substituteType.name}
                |// (proved by data_inv's lemma_${getTypeSimpleName(substituteType)}_witness_inv)
                |pub const ${w.constName}: ${getTypeSimpleName(substituteType)} = ${w.literal};""")
        }
        if (substituteType.isInstanceOf[ArrayType]) {
          // an array type is an alias: no Default impl of its own, so a function
          inVerusItems = inVerusItems :+ RAST.ItemST(
            st"""// the witness default of ${getTypeSimpleName(substituteType)} (an array type, which can't have a Default)
                |pub fn ${getTypeSimpleName(substituteType)}_default() -> (r: ${getTypeSimpleName(substituteType)})
                |  ensures r == ${w.constName},
                |{
                |  ${w.constName}
                |}""")
        }
        if (implBody.nonEmpty) {
          inVerusItems = inVerusItems :+ RAST.ItemST(
            st"""impl Default for ${getTypeSimpleName(aadlType)} {
                |  fn default() -> (r: Self)
                |    ensures r == ${w.constName},
                |  {
                |    ${w.constName}
                |  }
                |}""")
        }
      case _ =>
    }
    if (implBody.nonEmpty && witnessOpt.isEmpty) {
      inVerusItems = inVerusItems :+
        RAST.ImplBase(
          implIdent = Some(RAST.IdentString("Default")),
          forIdent = RAST.IdentString(getTypeSimpleName(aadlType)),
          items = ISZ(RAST.FnImpl(
            sig = RAST.FnSig(
              verusHeader = None(),
              fnHeader = RAST.FnHeader(F),
              ident = RAST.IdentString("default"),
              generics = None(),
              fnDecl = RAST.FnDecl(ISZ(), RAST.FnRetTyImpl(RAST.TypeRust(ISZ("Self"))))),
            comments = ISZ(), attributes = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(implBody.get)))))),
          comments = ISZ(),attributes = ISZ())
    }
    // The memory layout HAMR computed, asserted at compile time.  C components see the same
    // bytes through shared memory and assert the same numbers, so a compiler or flag that
    // lays the type out differently fails the build instead of the two sides silently
    // disagreeing (SharedMemorySafety-design.md, D5).  Outside verus!: plain Rust.
    val simpleName = getTypeSimpleName(substituteType)
    val layout = MicrokitLayout.layoutOf(substituteType, substitutions)
    val fieldAsserts: ISZ[ST] = for (f <- layout.fieldOffsets) yield
      st"const _: () = assert!(core::mem::offset_of!($simpleName, ${f._1}) == ${f._2});"
    val layoutAsserts = RAST.ItemST(
      st"""// Memory layout as HAMR computes it
          |const _: () = assert!(core::mem::size_of::<$simpleName>() == ${layout.size});
          |const _: () = assert!(core::mem::align_of::<$simpleName>() == ${layout.align});
          |${(fieldAsserts, "\n")}""")

    return ret :+ RAST.MacCall("verus", inVerusItems) :+ layoutAsserts
  }
}

@datatype class DefaultCRustTypePlugin extends CRustTypePlugin {

  @strictpure override def name: String = "DefaultCRustTypePlugin"

}