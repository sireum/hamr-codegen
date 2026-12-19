// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.rust.apis

import org.sireum._
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.AadlType
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypeNameProvider, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.Direction

object CRustApiUtil {

  // TODO: switch to verus attribute syntax once ghost struct fields and (res : Type)
  //   return-value naming have attribute-syntax equivalents
  val WRAPPED_IN_VERUS_MACRO: B = F

  // numInvalidApi: expose the port's invalid-message counter, whose C getter the connection
  // code generates for every port it receives on (not for synthetic ports such as a state
  // variable's injection port, whose getters come from elsewhere)
  def processInPort(dstThread: AadlThread, dstPort: AadlPort,
                    crustTypeProvider: CRustTypeProvider,
                    apiPorts: ISZ[AadlPort],
                    numInvalidApi: B): ComponentApiContributions = {
    val portType: AadlType = crustTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(dstPort))
    val portTypeNameProvider = crustTypeProvider.getTypeNameProvider(portType)

    val (externApiTestVariable, externApiMethod) = getCrustTestingArtifacts(dstPort, portType.classifier, portTypeNameProvider)

    // event ports carry no data, so nothing they receive can be invalid
    val hasNumInvalid: B = numInvalidApi && !dstPort.isInstanceOf[AadlEventPort]

    return ComponentApiContributions.empty(
      externCApis = ISZ[RAST.Item](getCExternMethodSig(dstPort, portType, portTypeNameProvider)) ++
        (if (hasNumInvalid) ISZ[RAST.Item](getCNumInvalidExternMethodSig(dstPort)) else ISZ[RAST.Item]()),
      unsafeExternCApiWrappers = ISZ[RAST.Item](getUnsafeGetWrapper(dstPort, portType, crustTypeProvider)) ++
        (if (hasNumInvalid) ISZ[RAST.Item](getUnsafeNumInvalidWrapper(dstPort)) else ISZ[RAST.Item]()),
      externApiTestMockVariables = ISZ(externApiTestVariable),
      externApiTestingApis = ISZ[RAST.Item](externApiMethod) ++
        (if (hasNumInvalid) ISZ[RAST.Item](getNumInvalidTestingApi(dstPort)) else ISZ[RAST.Item]()),

      //putApis = ISZ(),
      unverifiedGetApis = ISZ[RAST.Item](getBridgeGetApi(dstPort, portType, crustTypeProvider)) ++
        (if (hasNumInvalid) ISZ[RAST.Item](getBridgeNumInvalidApi(dstPort)) else ISZ[RAST.Item]()),

      //appApiDefaultPutters = ISZ(),
      appApiDefaultGetters = ISZ[RAST.Item](getApiDefaultGetter(dstPort, portType, crustTypeProvider, apiPorts)) ++
        (if (hasNumInvalid) ISZ[RAST.Item](getApiDefaultNumInvalid(dstPort)) else ISZ[RAST.Item]()),

      ghostVariables = ISZ(getGhostVariable(dstPort, portType, portTypeNameProvider)),
      ghostInitializations = ISZ(getGhostInitializations(dstPort, portType, crustTypeProvider))
    )
  }

  @pure def processOutPort(srcThread: AadlThread, srcPort: AadlPort,
                           crustTypeProvider: CRustTypeProvider,
                           apiPorts: ISZ[AadlPort]): ComponentApiContributions = {
    val portType: AadlType = crustTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(srcPort))
    val portTypeNameProvider = crustTypeProvider.getTypeNameProvider(portType)

    val (externApiTestVariable, externApiMethod) = getCrustTestingArtifacts(srcPort, portType.classifier, portTypeNameProvider)

    return ComponentApiContributions.empty(
      externCApis = ISZ(getCExternMethodSig(srcPort, portType, portTypeNameProvider)),
      unsafeExternCApiWrappers = ISZ(getUnsafePutWrapper(srcPort, portType, crustTypeProvider)),
      externApiTestMockVariables = ISZ(externApiTestVariable),
      externApiTestingApis = ISZ(externApiMethod),

      unverifiedPutApis = ISZ(getBridgePutApi(srcPort, portType, crustTypeProvider)),
      //getApis = ISZ(),

      appApiDefaultPutters = ISZ(getApiDefaultPutter(srcPort, portType, crustTypeProvider, apiPorts)),
      //appApiDefaultGetters = ISZ(),

      ghostVariables = ISZ(getGhostVariable(srcPort, portType, portTypeNameProvider)) ++
        (if (hasPutFlag(srcPort)) ISZ[RAST.Item](getPutFlagVariable(srcPort)) else ISZ[RAST.Item]()),
      ghostInitializations = ISZ(getGhostInitializations(srcPort, portType, crustTypeProvider)) ++
        (if (hasPutFlag(srcPort)) ISZ[RAST.Item](RAST.ItemST(st"${putFlagName(srcPort)}: false")) else ISZ[RAST.Item]())
    )
  }

  // AADL requires a component to put every output data port in its initialize entry point.
  // Each such port gets a ghost flag that its put sets; the initialize contract ensures every
  // flag (O3, GumboVerusInvariants-design.md).  Event and event data ports hold no value
  // between dispatches, so they get none.
  @strictpure def hasPutFlag(port: AadlPort): B =
    port.direction == Direction.Out && port.isInstanceOf[AadlDataPort]

  @strictpure def putFlagName(port: AadlPort): String = s"${port.identifier}_put"

  @pure def getPutFlagVariable(port: AadlPort): RAST.Item = {
    return RAST.StructField(
      visibility = RAST.Visibility.Public,
      isGhost = T,
      ident = RAST.IdentString(putFlagName(port)),
      fieldType = RAST.TyPath(ISZ(ISZ("bool")), None()))
  }

  @pure def processPeekPort(port: AadlPort,
                            crustTypeProvider: CRustTypeProvider): ComponentApiContributions = {
    val portType = crustTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(port))
    val portTypeNameProvider = crustTypeProvider.getTypeNameProvider(portType)

    return ComponentApiContributions.empty(
      externCApis = ISZ(getCPeekExternMethodSig(port, portType, portTypeNameProvider)),
      unsafeExternCApiWrappers = ISZ(getUnsafePeekWrapper(port, portType, crustTypeProvider)),
      externApiTestingApis = ISZ(getPeekTestingApi(port, portType.classifier, portTypeNameProvider)),
      unverifiedGetApis = ISZ(getBridgePeekApi(port, portType, crustTypeProvider)),
      appApiDefaultGetters = ISZ(getApiDefaultPeek(port, portType, crustTypeProvider)))
  }

  // The number of messages received on a port that were dropped because they held an invalid
  // bit pattern (SharedMemorySafety-design.md, D6), from the C getter
  // QueueTemplate.getClientNumInvalid_C_Method.  Not a port value, so it has no ghost state
  // and no contract.

  val numInvalidRustType: RAST.Ty = RAST.TyPath(ISZ(ISZ("u64")), None())

  @strictpure def numInvalidMethodName(port: AadlPort): String = s"get_${port.identifier}_num_invalid"

  @pure def getCNumInvalidExternMethodSig(port: AadlPort): RAST.FnSig = {
    return RAST.FnSig(
      verusHeader = None(),
      fnHeader = RAST.FnHeader(F),
      ident = RAST.IdentString(numInvalidMethodName(port)),
      generics = None(),
      fnDecl = RAST.FnDecl(inputs = ISZ(), outputs = RAST.FnRetTyImpl(numInvalidRustType)))
  }

  @pure def getUnsafeNumInvalidWrapper(port: AadlPort): RAST.Fn = {
    return RAST.FnImpl(
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString(s"unsafe_${numInvalidMethodName(port)}"),
        fnDecl = RAST.FnDecl(inputs = ISZ(), outputs = RAST.FnRetTyImpl(numInvalidRustType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), attributes = ISZ(), meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""unsafe {
            |  return ${numInvalidMethodName(port)}();
            |}""")))))
  }

  // Tests set port values through the mock variables, which hold only valid values
  @pure def getNumInvalidTestingApi(port: AadlPort): RAST.Item = {
    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"cfg(test)")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(numInvalidMethodName(port)),
        fnDecl = RAST.FnDecl(inputs = ISZ(), outputs = RAST.FnRetTyImpl(numInvalidRustType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"return 0;")))))
  }

  // A module-private free function of the bridge API module, like the other low-level
  // functions (O1, GumboVerusInvariants-design.md): only the high-level API can call it.
  @pure def getBridgeNumInvalidApi(port: AadlPort): RAST.FnImpl = {
    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"verifier::external_body")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(s"unverified_${numInvalidMethodName(port)}"),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(),
          outputs = RAST.FnRetTyImpl(numInvalidRustType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      comments = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(
        RAST.BodyItemST(st"return extern_api::unsafe_${numInvalidMethodName(port)}();")))))
  }

  @pure def getApiDefaultNumInvalid(port: AadlPort): RAST.Item = {
    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(numInvalidMethodName(port)),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(RAST.ParamFixMe(st"&self")),
          outputs = RAST.FnRetTyImpl(numInvalidRustType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      comments = ISZ(RAST.CommentRustDoc(ISZ(
        st"The number of messages received on ${port.identifier} that were dropped because they held",
        st"an invalid bit pattern (an out-of-range enum, a bool that is neither 0 nor 1, or a",
        st"string with no terminating NUL)"))),
      attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(
        RAST.BodyItemST(st"unverified_${numInvalidMethodName(port)}()")))))
  }

  @pure def getGhostInitializations(port: AadlPort, a: AadlType, crustTypeProvider: CRustTypeProvider): RAST.Item = {
    return (
      if (port.isInstanceOf[AadlDataPort])
      RAST.ItemST(st"${getGhostName(port)}: ${MicrokitTypeUtil.getCRustTypeDefaultVerusValue(a, crustTypeProvider)}")
      else RAST.ItemST(st"${getGhostName(port)}: None"))
  }

  @pure def getGhostName(port: AadlPort): String = {
    return port.identifier
  }

  @pure def getGhostVariable(port: AadlPort, aadlType: AadlType, typeNameProvider: CRustTypeNameProvider): RAST.Item = {
    val ghostName = getGhostName(port)
    val fieldType: ISZ[ISZ[String]] =
      port match {
        case i:AadlEventPort => ISZ(ISZ("Option"), typeNameProvider.qualifiedRustNameS)
        case i:AadlDataPort => ISZ(typeNameProvider.qualifiedRustNameS)
        case i:AadlEventDataPort => ISZ(ISZ("Option"), typeNameProvider.qualifiedRustNameS)
      }
    return RAST.StructField(
      visibility = RAST.Visibility.Public,
      isGhost = T,
      ident = RAST.IdentString(ghostName),
      fieldType = RAST.TyPath(fieldType, Some(aadlType.classifier)))
  }

  @pure def getCExternMethodSig(port: AadlPort, aadlType: AadlType, crustTypeNameProvider: CRustTypeNameProvider): RAST.FnSig = {
    val methodName: String =
      if (port.direction == Direction.In) s"get_${port.identifier}"
      else s"put_${port.identifier}"
    return getCExternMethodSigFor(port, aadlType, crustTypeNameProvider, methodName)
  }

  @pure def getCPeekExternMethodSig(port: AadlPort, aadlType: AadlType, crustTypeNameProvider: CRustTypeNameProvider): RAST.FnSig = {
    return getCExternMethodSigFor(port, aadlType, crustTypeNameProvider, s"peek_${port.identifier}")
  }

  @pure def getCExternMethodSigFor(port: AadlPort,
                                  aadlType: AadlType,
                                  crustTypeNameProvider: CRustTypeNameProvider,
                                  methodName: String): RAST.FnSig = {
    val args: ISZ[RAST.Param] =
      if (port.isInstanceOf[AadlEventPort]) ISZ()
      else ISZ(
        RAST.ParamImpl(
          ident = RAST.IdentString("value"),
          kind = RAST.TyPtr(
            RAST.MutTy(
              ty = RAST.TyPath(ISZ(crustTypeNameProvider.qualifiedRustNameS), Some(aadlType.classifier)),
              mutbl = RAST.Mutability.Mut))))
    return RAST.FnSig(
      verusHeader = None(),
      fnHeader = RAST.FnHeader(F),
      ident = RAST.IdentString(methodName),
      generics = None(),
      fnDecl = RAST.FnDecl(inputs = args, outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)))
  }

  @pure def getUnsafePutWrapper(srcPort: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider): RAST.Fn = {
    val isEventPort = srcPort.isInstanceOf[AadlEventPort]
    val externMethodName = s"put_${srcPort.identifier}"
    val unsafeMethodName = s"unsafe_$externMethodName"
    val tn = crustTypeProvider.getTypeNameProvider(aadlType)
    val inputs: ISZ[RAST.Param] =
      if (isEventPort) ISZ()
      else ISZ(
        RAST.ParamImpl(
          ident = RAST.IdentString("value"),
          kind = RAST.TyRef(
            lifetime = None(),
            mutty = RAST.MutTy(
              ty = RAST.TyPath(ISZ(tn.qualifiedRustNameS), Some(aadlType.classifier)),
              mutbl = RAST.Mutability.Not))))

    val arg: String = if (isEventPort) "" else s"value as *const ${tn.qualifiedRustName} as *mut ${tn.qualifiedRustName}"
    val body: ST =
      st"""unsafe {
          |  return $externMethodName($arg);
          |}"""
    return RAST.FnImpl(
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString(unsafeMethodName),
        fnDecl = RAST.FnDecl(
          inputs = inputs,
          outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)
        ),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), attributes = ISZ(), meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))))
  }

  @pure def getUnsafeGetWrapper(port: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider): RAST.Fn = {
    return getUnsafeReadWrapper(port, aadlType, crustTypeProvider, "get")
  }

  @pure def getUnsafePeekWrapper(port: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider): RAST.Fn = {
    return getUnsafeReadWrapper(port, aadlType, crustTypeProvider, "peek")
  }

  @pure def getUnsafeReadWrapper(port: AadlPort,
                                 aadlType: AadlType,
                                 crustTypeProvider: CRustTypeProvider,
                                 operation: String): RAST.Fn = {
    val tn = crustTypeProvider.getTypeNameProvider(aadlType)
    val externCMethodName = s"${operation}_${port.identifier}"
    val unsafeMethodName = s"unsafe_$externCMethodName"
    val defaultValue = MicrokitTypeUtil.getCRustTypeDefaultValue(aadlType, crustTypeProvider)
    var returnType: RAST.Ty = MicrokitTypeUtil.rustBoolType
    val body: ST =
      port match {
        case i: AadlEventDataPort =>
          returnType = RAST.TyPath(ISZ(ISZ("Option"), tn.qualifiedRustNameS), Some(aadlType.classifier))

          st"""unsafe {
              |  let value: *mut ${tn.qualifiedRustName} = &mut $defaultValue;
              |  if ($externCMethodName(value)) {
              |    return Some(*value);
              |  } else {
              |    return None;
              |  }
              |}"""
        case i: AadlDataPort =>
          returnType = RAST.TyPath(ISZ(tn.qualifiedRustNameS), Some(aadlType.classifier))

          st"""unsafe {
              |  let value: *mut ${tn.qualifiedRustName} = &mut $defaultValue;
              |  $externCMethodName(value);
              |  return *value;
              |}"""
        case i: AadlEventPort =>
          returnType = MicrokitTypeUtil.rustBoolType

          st"""unsafe {
              |  return $externCMethodName();
              |}"""
      }
    return RAST.FnImpl(
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString(unsafeMethodName),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(),
          outputs = RAST.FnRetTyImpl(returnType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), attributes = ISZ(), meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))))
  }

  // The returned expressions are postconditions of `&mut self` methods, so
  // post-state field references must be written as `final(self).<field>` --
  // Verus rejects a bare `self` deref in an `ensures` clause as ambiguous.
  @pure def getApiContract(srcPort: AadlPort, apiPorts: ISZ[AadlPort]): ISZ[RAST.Expr] = {
    val isEventPort = srcPort.isInstanceOf[AadlEventPort]
    var r: ISZ[RAST.Expr] = ISZ()
    for (otherPort <- apiPorts) {
      if (srcPort.path == otherPort.path) {
        if (srcPort.direction == Direction.Out) {
          srcPort match {
            case i: AadlEventPort =>
              r = r :+ RAST.ExprST(st"final(self).${srcPort.identifier} == Some(${MicrokitTypeUtil.eventPortRustValue})")
            case i: AadlDataPort =>
              r = r :+ RAST.ExprST(st"final(self).${srcPort.identifier} == ${CRustApiPlugin.apiParameterName}")
            case i: AadlEventDataPort =>
              r = r :+ RAST.ExprST(st"final(self).${srcPort.identifier} == Some(${CRustApiPlugin.apiParameterName})")
          }
        } else {
          r = r :+ RAST.ExprST(st"old(self).${otherPort.identifier} == final(self).${otherPort.identifier}")
          r = r :+ RAST.ExprST(st"${CRustApiPlugin.apiResultName} == final(self).${srcPort.identifier}${if(isEventPort) ".is_some()" else ""}")
        }
      } else {
        r = r :+ RAST.ExprST(st"old(self).${otherPort.identifier} == final(self).${otherPort.identifier}")
      }
    }
    // The put flags (O3): a data port's put sets its own flag; every other method keeps them
    for (otherPort <- apiPorts if hasPutFlag(otherPort)) {
      if (srcPort.path == otherPort.path) {
        r = r :+ RAST.ExprST(st"final(self).${putFlagName(otherPort)}")
      } else {
        r = r :+ RAST.ExprST(st"old(self).${putFlagName(otherPort)} == final(self).${putFlagName(otherPort)}")
      }
    }
    return r
  }

  @pure def getApiDefaultPutter(srcPort: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider, apiPorts: ISZ[AadlPort]): RAST.Item = {
    val isEventPort = srcPort.isInstanceOf[AadlEventPort]

    val methodName = s"put_${srcPort.identifier}"
    val unverifiedMethodName = s"unverified_$methodName"
    val ghostName = getGhostName(srcPort)
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    val ensures = getApiContract(srcPort, apiPorts)
    // The tracking field is `ghost`, so the update has to happen in ghost code --
    // Verus rejects assigning a spec-mode place from an executable context.  It is a field of
    // the private port state (CRustApiPlugin.apiStateFieldName): component code sees the port
    // state only through the read-only `Deref` and can't assign it (O1,
    // GumboVerusInvariants-design.md).
    val bodyGhost: RAST.BodyItem =
      srcPort match {
        case i: AadlEventPort => RAST.BodyItemST(st"proof { self.${CRustApiPlugin.apiStateFieldName}.${ghostName} = Some(${MicrokitTypeUtil.eventPortRustValue}); }")
        case i: AadlDataPort => RAST.BodyItemST(
          st"proof { self.${CRustApiPlugin.apiStateFieldName}.${ghostName} = ${CRustApiPlugin.apiParameterName}; self.${CRustApiPlugin.apiStateFieldName}.${putFlagName(srcPort)} = true; }")
        case i: AadlEventDataPort => RAST.BodyItemST(st"proof { self.${CRustApiPlugin.apiStateFieldName}.${ghostName} = Some(${CRustApiPlugin.apiParameterName}); }")
      }

    var inputs: ISZ[RAST.Param] = ISZ(RAST.ParamFixMe(st"&mut self"))
    if (!isEventPort) {
      inputs = inputs :+ RAST.ParamImpl(ident = RAST.IdentString(CRustApiPlugin.apiParameterName), kind = RAST.TyPath(ISZ(portTypeNP.qualifiedRustNameS), Some(aadlType.classifier)))
    }
    val arg: String = if(isEventPort) "" else CRustApiPlugin.apiParameterName
    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(
          inputs = inputs,
          outputs = RAST.FnRetTyDefault()),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO,
      contract = Some(RAST.FnContract(
        optEnsuresMarker = None(),
        ensures = ensures,
        optRequiresMarker = None(),
        requires = ISZ())),
      comments = ISZ(), attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      body = Some(RAST.MethodBody(
        ISZ(
          RAST.BodyItemST(st"${unverifiedMethodName}($arg);"),
          bodyGhost))))
  }

  @pure def getApiDefaultGetter(port: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider, apiPorts: ISZ[AadlPort]): RAST.Item = {
    val methodName = s"get_${port.identifier}"
    val unverifiedMethodName = s"unverified_$methodName"
    val ghostName = getGhostName(port)
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    val ensures = getApiContract(port, apiPorts)
    val retType: RAST.FnRetTy =
      port match {
        case i: AadlDataPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
          RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : ${portTypeNP.qualifiedRustName}"))))
        case i: AadlEventPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
          RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : bool"))))
        case i: AadlEventDataPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
          RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : Option<${portTypeNP.qualifiedRustName}>"))))
      }
    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(
            RAST.ParamFixMe(st"&mut self")),
          outputs = retType),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO,
      contract = Some(RAST.FnContract(
        optEnsuresMarker = None(),
        ensures = ensures,
        optRequiresMarker = None(),
        requires = ISZ())),
      comments = ISZ(), attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      body = Some(RAST.MethodBody(
        ISZ(RAST.BodyItemST(st"${unverifiedMethodName}(&Ghost(self.${CRustApiPlugin.apiStateFieldName}.${ghostName}))")))))
  }

  @pure def getApiDefaultPeek(port: AadlPort,
                              aadlType: AadlType,
                              crustTypeProvider: CRustTypeProvider): RAST.Item = {
    val methodName = s"peek_${port.identifier}"
    val unverifiedMethodName = s"unverified_$methodName"
    val ghostName = getGhostName(port)
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    val isEventPort = port.isInstanceOf[AadlEventPort]
    val retType: RAST.FnRetTy = port match {
      case _: AadlDataPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
        RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : ${portTypeNP.qualifiedRustName}"))))
      case _: AadlEventPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
        RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : bool"))))
      case _: AadlEventDataPort => RAST.FnRetTyImpl(RAST.TyTuple(ISZ(
        RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : Option<${portTypeNP.qualifiedRustName}>"))))
    }
    val ensures = RAST.ExprST(
      st"${CRustApiPlugin.apiResultName} == self.$ghostName${if (isEventPort) ".is_some()" else ""}")

    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(RAST.ParamFixMe(st"&self")),
          outputs = retType),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO,
      contract = Some(RAST.FnContract(
        optEnsuresMarker = None(),
        ensures = ISZ(ensures),
        optRequiresMarker = None(),
        requires = ISZ())),
      comments = ISZ(), attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      body = Some(RAST.MethodBody(
        ISZ(RAST.BodyItemST(st"$unverifiedMethodName(&Ghost(self.${CRustApiPlugin.apiStateFieldName}.$ghostName))")))))
  }

  // The low-level bridge functions (put, get, peek, num_invalid) are module-private free
  // functions of the bridge API module, called only by the high-level `put_*` / `get_*` /
  // `peek_*` methods, so verified component code can't reach them (O1,
  // GumboVerusInvariants-design.md).
  @pure def getBridgePutApi(port: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider): RAST.Item = {
    val methodName = s"unverified_put_${port.identifier}"
    val unsafeMethodName = s"unsafe_put_${port.identifier}"
    val isEventPort = port.isInstanceOf[AadlEventPort]
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    var args: ISZ[RAST.Param] = ISZ()
    if (!isEventPort) {
      args = args :+ RAST.ParamImpl(
        ident = RAST.IdentString(CRustApiPlugin.apiParameterName),
        kind = RAST.TyPath(ISZ(portTypeNP.qualifiedRustNameS), Some(aadlType.classifier)))
    }
    val body: RAST.BodyItem =
      if (isEventPort) RAST.BodyItemST(st"extern_api::$unsafeMethodName();")
      else RAST.BodyItemST(st"extern_api::$unsafeMethodName(&${CRustApiPlugin.apiParameterName});")
    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"verifier::external_body")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(args, RAST.FnRetTyDefault()),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(body))))
  }

  @pure def getBridgeGetApi(port: AadlPort, aadlType: AadlType, crustTypeProvider: CRustTypeProvider): RAST.FnImpl = {
    val methodName = s"unverified_get_${port.identifier}"
    val unsafeMethodName = s"unsafe_get_${port.identifier}"
    val isEventPort = port.isInstanceOf[AadlEventPort]
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    val ty: RAST.TyPath =
      if (port.isEvent) RAST.TyPath(ISZ(ISZ("Ghost"), ISZ("Option"), portTypeNP.qualifiedRustNameS), Some(aadlType.classifier))
      else  RAST.TyPath(ISZ(ISZ("Ghost"), portTypeNP.qualifiedRustNameS), Some(aadlType.classifier))
    val args: ISZ[RAST.Param] =
        ISZ(
          RAST.ParamImpl(
            ident = RAST.IdentString(CRustApiPlugin.apiParameterName),
            kind = RAST.TyRef(
              lifetime = None(),
              mutty = RAST.MutTy(
                ty = ty,
                mutbl = RAST.Mutability.Not))))

    val retType: RAST.FnRetTy =
      port match {
        case i: AadlEventPort => RAST.FnRetTyImpl(
          RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : bool"))))
        case i: AadlDataPort => RAST.FnRetTyImpl(
          RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : ${portTypeNP.qualifiedRustName}"))))
        case i: AadlEventDataPort => RAST.FnRetTyImpl(
          RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : Option<${portTypeNP.qualifiedRustName}>"))))
      }

    val ensures =
      st"${CRustApiPlugin.apiResultName} == ${CRustApiPlugin.apiParameterName}@${if (isEventPort) ".is_some()" else ""}"

    val body: RAST.BodyItem = RAST.BodyItemST(st"return extern_api::$unsafeMethodName();")
    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"verifier::external_body")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(
          inputs = args,
          outputs = retType),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      // TODO: probably move all verus to gumbo plug
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO,
      contract = Some(RAST.FnContract(
        optRequiresMarker = None(),
        requires = ISZ(),
        optEnsuresMarker = None(),
        ensures = ISZ(RAST.ExprST(ensures)))),
      comments = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(body))))
  }

  @pure def getBridgePeekApi(port: AadlPort,
                             aadlType: AadlType,
                             crustTypeProvider: CRustTypeProvider): RAST.FnImpl = {
    val methodName = s"unverified_peek_${port.identifier}"
    val unsafeMethodName = s"unsafe_peek_${port.identifier}"
    val isEventPort = port.isInstanceOf[AadlEventPort]
    val portTypeNP = crustTypeProvider.getTypeNameProvider(aadlType)
    val ghostType: RAST.TyPath =
      if (port.isEvent) RAST.TyPath(ISZ(ISZ("Ghost"), ISZ("Option"), portTypeNP.qualifiedRustNameS), Some(aadlType.classifier))
      else RAST.TyPath(ISZ(ISZ("Ghost"), portTypeNP.qualifiedRustNameS), Some(aadlType.classifier))
    val args: ISZ[RAST.Param] = ISZ(
      RAST.ParamImpl(
        ident = RAST.IdentString(CRustApiPlugin.apiParameterName),
        kind = RAST.TyRef(
          lifetime = None(),
          mutty = RAST.MutTy(
            ty = ghostType,
            mutbl = RAST.Mutability.Not))))
    val retType: RAST.FnRetTy = port match {
      case _: AadlEventPort => RAST.FnRetTyImpl(
        RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : bool"))))
      case _: AadlDataPort => RAST.FnRetTyImpl(
        RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : ${portTypeNP.qualifiedRustName}"))))
      case _: AadlEventDataPort => RAST.FnRetTyImpl(
        RAST.TyTuple(ISZ(RAST.TyFixMe(st"${CRustApiPlugin.apiResultName} : Option<${portTypeNP.qualifiedRustName}>"))))
    }
    val ensures = RAST.ExprST(
      st"${CRustApiPlugin.apiResultName} == ${CRustApiPlugin.apiParameterName}@${if (isEventPort) ".is_some()" else ""}")

    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"verifier::external_body")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(methodName),
        fnDecl = RAST.FnDecl(inputs = args, outputs = retType),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO,
      contract = Some(RAST.FnContract(
        optRequiresMarker = None(),
        requires = ISZ(),
        optEnsuresMarker = None(),
        ensures = ISZ(ensures))),
      comments = ISZ(), visibility = RAST.Visibility.Private, meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(
        RAST.BodyItemST(st"return extern_api::$unsafeMethodName();")))))
  }


  @pure def getPeekTestingApi(p: AadlPort,
                              aadlType: ISZ[String],
                              portTypeNameProvider: CRustTypeNameProvider): RAST.Item = {
    val isEventPort = p.isInstanceOf[AadlEventPort]
    val varName = s"${if (p.direction == Direction.In) "IN" else "OUT"}_${p.identifier}"
    val inputs: ISZ[RAST.Param] =
      if (isEventPort) ISZ()
      else ISZ(RAST.ParamImpl(
        ident = RAST.IdentString("value"),
        kind = RAST.TyPtr(mutty = RAST.MutTy(
          ty = RAST.TyPath(ISZ(portTypeNameProvider.qualifiedRustNameS), Some(aadlType)),
          mutbl = RAST.Mutability.Mut))))
    val body: ST =
      if (isEventPort) {
        st"return $varName.lock().unwrap_or_else(|e| e.into_inner()).is_some();"
      } else {
        st"""unsafe {
            |  match *$varName.lock().unwrap_or_else(|e| e.into_inner()) {
            |    Some(v) => {
            |      *value = v;
            |      return true;
            |    },
            |    None => return false,
            |  }
            |}"""
      }

    return RAST.FnImpl(
      attributes = ISZ(RAST.AttributeST(F, st"cfg(test)")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(s"peek_${p.identifier}"),
        fnDecl = RAST.FnDecl(
          inputs = inputs,
          outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))))
  }

  @pure def getCrustTestingArtifacts(p: AadlPort,
                                     aadlType: ISZ[String],
                                     portTypeNameProvider: CRustTypeNameProvider): (RAST.Item, RAST.Item) = {
    val isEventPort = p.isInstanceOf[AadlEventPort]
    if (p.direction == Direction.In) {
      val varName = s"IN_${p.identifier}"
      val optAssign: Option[String] = if (isEventPort) None() else Some("*value = v;")
      val externApiBody: ST =
        if (p.isEvent) {
          st"""unsafe {
              |  match *$varName.lock().unwrap_or_else(|e| e.into_inner()) {
              |    Some(v) => {
              |      ${optAssign}
              |      return true;
              |    },
              |    None => return false,
              |  }
              |}"""
        } else {
          // A data port always has a value at run time, so a test that never set one is a
          // test bug. The message names the port and, for component tests, its setter: a
          // test written before the port was added (tests.rs is preserved across
          // regeneration) does not set it, and the panic (which unwinds out of the
          // "C-unwind" entry point and fails that test) reports this message, so it is
          // what the test author sees. Monitor crates use this getter too but have no
          // test_apis setters.
          st"""unsafe {
              |  let guard = $varName.lock().unwrap_or_else(|e| e.into_inner());
              |  *value = guard.expect("incoming data port '${p.identifier}' has no value: set it before calling the entry point (in a component test, with test_apis::put_${p.identifier}(..))");
              |  true
              |}"""
        }

      val externApiTestVariable = RAST.ItemStatic(
        ident = RAST.IdentString(varName),
        visibility = RAST.Visibility.Public,
        ty = RAST.TyPath(ISZ(ISZ("Mutex"), ISZ("Option"), portTypeNameProvider.qualifiedRustNameS), Some(aadlType)),
        mutability = RAST.Mutability.Not,
        expr = RAST.ExprST(st"Mutex::new(None);"))

      val inputs: ISZ[RAST.Param] =
        if (isEventPort) ISZ()
        else  ISZ(RAST.ParamImpl(
          ident = RAST.IdentString("value"),
          kind = RAST.TyPtr(mutty =
            RAST.MutTy(
              ty = RAST.TyPath(ISZ(portTypeNameProvider.qualifiedRustNameS), Some(aadlType)),
              mutbl = RAST.Mutability.Mut))))

      val externApiMethod = RAST.FnImpl(
        attributes = ISZ(RAST.AttributeST(F, st"cfg(test)")),
        sig = RAST.FnSig(
          ident = RAST.IdentString(s"get_${p.identifier}"),
          fnDecl = RAST.FnDecl(
            inputs = inputs,
            outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
          verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
        comments = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
        verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(externApiBody)))))

      return (externApiTestVariable, externApiMethod)

    } else {
      val varName = s"OUT_${p.identifier}"
      val externApiTestVariable = RAST.ItemStatic(
        ident = RAST.IdentString(varName),
        visibility = RAST.Visibility.Public,
        ty = RAST.TyPath(ISZ(ISZ("Mutex"), ISZ("Option"), portTypeNameProvider.qualifiedRustNameS), Some(aadlType)),
        mutability = RAST.Mutability.Not,
        expr = RAST.ExprST(st"Mutex::new(None);"))
      val inputs: ISZ[RAST.Param] =
        if (isEventPort) ISZ()
        else
          ISZ(RAST.ParamImpl(
          ident = RAST.IdentString("value"),
          kind = RAST.TyPtr(mutty =
            RAST.MutTy(
              ty = RAST.TyPath(ISZ(portTypeNameProvider.qualifiedRustNameS), Some(aadlType)),
              mutbl = RAST.Mutability.Mut))))
      val value: String = if (isEventPort) MicrokitTypeUtil.eventPortRustValue else "*value"
      val externApiMethod = RAST.FnImpl(
        attributes = ISZ(RAST.AttributeST(F, st"cfg(test)")),
        sig = RAST.FnSig(
          ident = RAST.IdentString(s"put_${p.identifier}"),
          fnDecl = RAST.FnDecl(
            inputs = inputs,
            outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
          verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
        comments = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
        verusAttributeSyntax = WRAPPED_IN_VERUS_MACRO, contract = None(),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
          st"""unsafe {
              |  *$varName.lock().unwrap_or_else(|e| e.into_inner()) = Some($value);
              |  return true;
              |}""")))))

      return (externApiTestVariable, externApiMethod)
    }
  }
}