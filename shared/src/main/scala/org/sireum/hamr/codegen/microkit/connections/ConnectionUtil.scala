// #Sireum
package org.sireum.hamr.codegen.microkit.connections

import org.sireum._
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlEventPort, AadlFeatureEvent, AadlPort, AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.types.AadlType
import org.sireum.hamr.codegen.microkit.plugins.c.types.CTypeProvider
import org.sireum.hamr.codegen.microkit.types.{MicrokitLayout, MicrokitTypeUtil, QueueTemplate}
import org.sireum.hamr.codegen.microkit.util._
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustUtil
import org.sireum.hamr.codegen.microkit.plugins.monitors.UserLandMonitorInjector
import org.sireum.hamr.codegen.common.symbols.GclAnnexClauseInfo
import org.sireum.hamr.ir.{ConnectionInstance, Name}

object ConnectionUtil {

  // The C transport can expose peek for every port, but only components with an R2U2 monitor
  // consume it (see GumboR2U2Util.peekApiContributions, which gates the Rust side on the same
  // predicate). Emitting it unconditionally would perturb the generated C API of every model,
  // so gate per owning thread to keep monitor-free models byte-identical.
  @pure def needsPeekApi(thread: AadlThread, symbolTable: SymbolTable): B = {
    return GumboRustUtil.getGumboSubclauseOpt(thread.path, symbolTable).
      exists((info: GclAnnexClauseInfo) => info.annex.monitor.nonEmpty)
  }


  def processInPort(dstThread: AadlThread,
                    dstPort: AadlPort,
                    srcPort: Option[AadlPort],
                    cTypeProvider: CTypeProvider,
                    symbolTable: SymbolTable): UberConnectionContributions = {

    // linters should have guaranteed that if srcPort is populated then it must have the same
    // type as dstPort
    val aadlType = cTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(dstPort))

    val isDataPort = dstPort.isInstanceOf[AadlDataPort]
    val isEventPort = dstPort.isInstanceOf[AadlEventPort]
    val isEventDataPort = dstPort.isInstanceOf[AadlEventDataPort]

    val dstQueueSize: Z = if (isDataPort) 1
    else dstPort.asInstanceOf[AadlFeatureEvent].queueSize

    val cTypeNameProvider = cTypeProvider.getTypeNameProvider(aadlType)

    // the whole queue -- counter plus queue size + 1 elements -- in whole pages, from HAMR's

    // own layout; it used to be one element's declared size (SharedMemorySafety-design.md, D4)

    val memRegionsSize: Z = MicrokitLayout.queueRegionKiBytes(aadlType, cTypeProvider.substitutions, dstQueueSize)

    val cTypeName = cTypeNameProvider.mangledName

    val sharedMemTypeName = QueueTemplate.getTypeQueueTypeName(cTypeName, dstQueueSize)

    val sharedVarName = QueueTemplate.getClientDequeueSharedVarName(dstPort.identifier, dstQueueSize)
    val recvQueueTypeName = QueueTemplate.getClientRecvQueueTypeName(cTypeName, dstQueueSize)
    val recvQueueVarName = QueueTemplate.getClientRecvQueueName(dstPort.identifier)

    var cMethodApiSigs: ISZ[ST] = ISZ()
    var cMethodApis: ISZ[ST] = ISZ()

    val peekApi: B = needsPeekApi(dstThread, symbolTable)

    if (isEventPort || isEventDataPort) {
      cMethodApiSigs = cMethodApiSigs :+
        QueueTemplate.getClientIsEmpty_C_MethodSig(dstPort.identifier) :+
        QueueTemplate.getClientGetter_C_MethodPollSig(dstPort.identifier, cTypeName, isEventPort) :+
        QueueTemplate.getClientGetter_C_MethodSig(dstPort.identifier, cTypeName, isEventPort)

      cMethodApis = cMethodApis :+
        QueueTemplate.getClientIsEmpty_C_Method(dstPort.identifier, cTypeName, dstQueueSize) :+
        QueueTemplate.getClientGetter_C_MethodPoll(dstPort.identifier, cTypeName, dstQueueSize, isEventPort) :+
        QueueTemplate.getClientGetter_C_Method(dstPort.identifier, cTypeName, isEventPort)

      if (isEventDataPort) {
        cMethodApiSigs = cMethodApiSigs :+ QueueTemplate.getClientNumInvalid_C_MethodSig(dstPort.identifier)
        cMethodApis = cMethodApis :+ QueueTemplate.getClientNumInvalid_C_Method(dstPort.identifier, cTypeName, dstQueueSize)
      }

      if (peekApi) {
        cMethodApiSigs = cMethodApiSigs :+
          QueueTemplate.getClientPeek_C_MethodSig(dstPort.identifier, cTypeName, isEventPort)
        cMethodApis = cMethodApis :+
          QueueTemplate.getClientInputPeek_C_Method(dstPort.identifier, cTypeName, dstQueueSize, isEventPort)
      }
    } else {
      cMethodApiSigs = cMethodApiSigs :+
        QueueTemplate.getClientGetter_C_MethodSig(dstPort.identifier, cTypeName, F)

      cMethodApis = cMethodApis :+
        QueueTemplate.getClientDataGetter_C_Method(dstPort.identifier, cTypeName, dstQueueSize, aadlType, cTypeNameProvider)

      cMethodApiSigs = cMethodApiSigs :+ QueueTemplate.getClientNumInvalid_C_MethodSig(dstPort.identifier)
      cMethodApis = cMethodApis :+ QueueTemplate.getClientNumInvalid_C_Method(dstPort.identifier, cTypeName, dstQueueSize)

      // A runtime monitor's schedule-state port also says whether anything was published
      // since its last read: a read that overlaps a publish returns the state before it but
      // leaves the queue non-empty, which is how MonitorSync tells that the scheduler moved
      // on while a run read (GumboMonitorPlugin.monitorSyncItems)
      if (aadlType.name == UserLandMonitorInjector.schedStateClassifier) {
        cMethodApiSigs = cMethodApiSigs :+ QueueTemplate.getClientIsEmpty_C_MethodSig(dstPort.identifier)
        cMethodApis = cMethodApis :+ QueueTemplate.getClientIsEmpty_C_Method(dstPort.identifier, cTypeName, dstQueueSize)
      }

      if (peekApi) {
        cMethodApiSigs = cMethodApiSigs :+
          QueueTemplate.getClientPeek_C_MethodSig(dstPort.identifier, cTypeName, F)
        cMethodApis = cMethodApis :+
          QueueTemplate.getClientDataPeek_C_Method(dstPort.identifier, cTypeName, dstQueueSize, aadlType, cTypeNameProvider)
      }
    }

    var cEntrypointMethodSignatures: ISZ[ST] = ISZ()
    var cUserMethodDefaultImpls: ISZ[ST] = ISZ()
    var computeContributions: ISZ[ST] = ISZ()
    if (!dstThread.toVirtualMachine(symbolTable)) {
      if (dstThread.isSporadic()) {
        cEntrypointMethodSignatures = cEntrypointMethodSignatures :+ QueueTemplate.getClientEventHandlerMethodSig(dstPort.identifier)

        if (isEventPort || isEventDataPort) {
          computeContributions = computeContributions :+ QueueTemplate.getClientSporadicComputeContributions(dstPort.identifier)
        }

        cUserMethodDefaultImpls = cUserMethodDefaultImpls :+ QueueTemplate.getClientSporadicDefaultImplContributions(dstPort.identifier)
      }
    }

    val memoryRegionName: ISZ[String] = if(srcPort.nonEmpty) srcPort.get.path else dstPort.path

    return UberConnectionContributions(
      portName = dstPort.path,
      portPriority = None(),
      aadlType = aadlType,
      queueSize = dstQueueSize,
      sharedMemoryMapping = ISZ(
        PortSharedMemoryRegion(
          outgoingPortPath = memoryRegionName,
          queueSize = dstQueueSize,
          varAddr = sharedVarName,
          perms = ISZ(Perm.READ),
          sizeInKiBytes = memRegionsSize,
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = None())
      ),

      cContributions = cConnectionContributions(
        cBridge_EntrypointMethodSignatures = cEntrypointMethodSignatures,
        cUser_MethodDefaultImpls = cUserMethodDefaultImpls,
        cBridge_GlobalVarContributions = ISZ(
          PortVaddr(s"volatile $sharedMemTypeName", s"*$sharedVarName"),
          QueueVaddr(recvQueueTypeName, recvQueueVarName)
        ),
        cPortApiMethodSigs = cMethodApiSigs,
        cBridge_PortApiMethods = cMethodApis,
        cBridge_InitContributions = ISZ(QueueTemplate.getClientRecvInitMethodCall(dstPort.identifier, cTypeName, dstQueueSize)),
        cBridge_ComputeContributions = computeContributions)
    )
  }

  def processOutPort(srcThread: AadlThread,
                     srcPort: AadlPort,
                     receiverContributions: Map[ISZ[String], UberConnectionContributions],
                     cTypeProvider: CTypeProvider,
                     symbolTable: SymbolTable): UberConnectionContributions = {
    val peekApi: B = needsPeekApi(srcThread, symbolTable)
    val isEventPort = srcPort.isInstanceOf[AadlEventPort]

    var sharedMemoryMappings: ISZ[MemoryRegion] = ISZ()
    var cSharedMemoryVars: ISZ[GlobalVarContribution] = ISZ()
    var cInitContributions: ISZ[ST] = ISZ()
    var srcPutContributions: ISZ[ST] = ISZ()
    var srcPeekContribution: Option[ST] = None()

    var uniqueQueueSizes: Set[Z] = Set.empty

    val senderPortType: AadlType = cTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(srcPort))

    for (receiverContribution <- receiverContributions.values if !uniqueQueueSizes.contains(receiverContribution.queueSize)) {
      uniqueQueueSizes = uniqueQueueSizes + receiverContribution.queueSize

      if (receiverContribution.aadlType != senderPortType) {
        // TODO change to reporter or ensure linter prevents thsi
        halt("Connected ports must have the same type")
      }

      val cTypeName = cTypeProvider.getTypeNameProvider(receiverContribution.aadlType).mangledName

      // the whole queue -- counter plus queue size + 1 elements -- in whole pages, from HAMR's

      // own layout; it used to be one element's declared size (SharedMemorySafety-design.md, D4)

      val memRegionSize: Z = MicrokitLayout.queueRegionKiBytes(receiverContribution.aadlType, cTypeProvider.substitutions, receiverContribution.queueSize)

      val sharedMemVarName = QueueTemplate.getClientEnqueueSharedVarName(srcPort.identifier, receiverContribution.queueSize)
      srcPutContributions = srcPutContributions :+ QueueTemplate.getClientPutEntry(
        sharedMemoryVarName = sharedMemVarName,
        queueElementTypeName = cTypeName,
        queueSize = receiverContribution.queueSize,
        isEventPort = isEventPort)
      if (peekApi && srcPeekContribution.isEmpty) {
        srcPeekContribution = Some(QueueTemplate.getClientOutputPeek_C_Method(
          portName = srcPort.identifier,
          queueElementTypeName = cTypeName,
          queueSize = receiverContribution.queueSize,
          sharedMemoryVarName = sharedMemVarName,
          isEventPort = isEventPort))
      }

      val cPortType: String = cTypeProvider.getTypeNameProvider(receiverContribution.aadlType).mangledName
      val queueType = QueueTemplate.getTypeQueueTypeName(cPortType, receiverContribution.queueSize)
      val varName = QueueTemplate.getClientEnqueueSharedVarName(srcPort.identifier, receiverContribution.queueSize)
      cSharedMemoryVars = cSharedMemoryVars :+ QueueVaddr(s"volatile $queueType", s"*$varName")

      cInitContributions = cInitContributions :+ QueueTemplate.getQueueInitMethod(varName, cPortType, receiverContribution.queueSize)

      sharedMemoryMappings = sharedMemoryMappings :+
        PortSharedMemoryRegion(
          outgoingPortPath = srcPort.path,
          queueSize = receiverContribution.queueSize,
          varAddr = varName,
          perms = ISZ(Perm.READ, Perm.WRITE),
          sizeInKiBytes = memRegionSize,
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = None()
        )
    }

    if (receiverContributions.isEmpty) {
      val cTypeName = cTypeProvider.getTypeNameProvider(senderPortType).mangledName

      // the whole queue -- counter plus queue size + 1 elements -- in whole pages, from HAMR's

      // own layout; it used to be one element's declared size (SharedMemorySafety-design.md, D4)

      val memRegionSize: Z = MicrokitLayout.queueRegionKiBytes(senderPortType, cTypeProvider.substitutions, 1)

      val queueSize = 1

      val sharedMemVarName = QueueTemplate.getClientEnqueueSharedVarName(srcPort.identifier, queueSize)
      srcPutContributions = srcPutContributions :+ QueueTemplate.getClientPutEntry(
        sharedMemoryVarName = sharedMemVarName,
        queueElementTypeName = cTypeName,
        queueSize = queueSize,
        isEventPort = isEventPort)
      if (peekApi) {
        srcPeekContribution = Some(QueueTemplate.getClientOutputPeek_C_Method(
          portName = srcPort.identifier,
          queueElementTypeName = cTypeName,
          queueSize = queueSize,
          sharedMemoryVarName = sharedMemVarName,
          isEventPort = isEventPort))
      }

      val cPortType: String = cTypeProvider.getTypeNameProvider(senderPortType).mangledName
      val queueType = QueueTemplate.getTypeQueueTypeName(cPortType, queueSize)
      val varName = QueueTemplate.getClientEnqueueSharedVarName(srcPort.identifier, queueSize)
      cSharedMemoryVars = cSharedMemoryVars :+ QueueVaddr(s"volatile $queueType", s"*$varName")

      cInitContributions = cInitContributions :+ QueueTemplate.getQueueInitMethod(varName, cPortType, queueSize)

      sharedMemoryMappings = sharedMemoryMappings :+
        PortSharedMemoryRegion(
          outgoingPortPath = srcPort.path,
          queueSize = queueSize,
          varAddr = varName,
          perms = ISZ(Perm.READ, Perm.WRITE),
          sizeInKiBytes = memRegionSize,
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = None()
        )
    }

    val cPortType: String = cTypeProvider.getTypeNameProvider(senderPortType).mangledName
    val cPortApiMethodSig = QueueTemplate.getClientPut_C_MethodSig(srcPort.identifier, cPortType, isEventPort)
    val cApiMethod = QueueTemplate.getClientPut_C_Method(srcPort.identifier, cPortType, srcPutContributions, isEventPort)

    val cPortApiMethodSigs: ISZ[ST] =
      if (peekApi) ISZ(cPortApiMethodSig, QueueTemplate.getClientPeek_C_MethodSig(srcPort.identifier, cPortType, isEventPort))
      else ISZ(cPortApiMethodSig)
    val cBridgePortApiMethods: ISZ[ST] =
      if (peekApi) ISZ(cApiMethod, srcPeekContribution.get)
      else ISZ(cApiMethod)

    return UberConnectionContributions(
      portName = srcPort.path,
      portPriority = None(),
      aadlType = senderPortType,
      queueSize = 1, // outgoing port so queue size not relevant
      sharedMemoryMapping = sharedMemoryMappings,

      cContributions = cConnectionContributions(
        cBridge_EntrypointMethodSignatures = ISZ(),
        cUser_MethodDefaultImpls = ISZ(),
        cBridge_GlobalVarContributions = cSharedMemoryVars,
        cPortApiMethodSigs = cPortApiMethodSigs,
        cBridge_PortApiMethods = cBridgePortApiMethods,
        cBridge_InitContributions = cInitContributions,
        cBridge_ComputeContributions = ISZ())
    )
  }
}
