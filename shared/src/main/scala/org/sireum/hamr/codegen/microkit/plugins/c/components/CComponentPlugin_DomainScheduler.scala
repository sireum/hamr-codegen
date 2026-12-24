// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.c.components

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.properties.Hamr_Microkit_Properties
import org.sireum.hamr.codegen.common.symbols.{AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.{HamrCli, HamrTimeUnit, ResourceUtil, TimeUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.MicrokitCodegen.toolName
import org.sireum.hamr.codegen.microkit.connections.{ConnectionStore, VMRamVaddr, cConnectionContributions}
import org.sireum.hamr.codegen.microkit.plugins.StoreUtil
import org.sireum.hamr.codegen.microkit.plugins.c.connections.CConnectionProviderPlugin
import org.sireum.hamr.codegen.microkit.plugins.msd.SystemDescriptionProviderPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util._
import org.sireum.hamr.codegen.microkit.vm.{VmMakefileTemplate, VmUser, VmUtil}
import org.sireum.hamr.ir.Aadl
import org.sireum.message.Reporter

@datatype class CComponentPlugin_DomainScheduler extends CComponentPlugin {
  val name: String = "ComponentPlugin_DomainScheduler"

  val pacerName: String = "pacer"

  val pacerSchedulingDomain: Z = 1

  // the pacer's slot; schedule times are in us (MicrokitUtil.domainScheduleTarget)
  val pacerComputeExecutionTimePs: Z = 30 * TimeUtil.psPerMs

  override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return super.canHandle(model, options, types, symbolTable, store, reporter) &&
      !MicrokitUtil.isMCS(options, symbolTable.rootSystem)
  }

  override def handle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = markAsHandled(store)

    var resources = ISZ[Resource]()

    var usedBudget: Z = 0


    var makefileContainers: ISZ[MakefileContainer] = ISZ()
    var makefileCleanEntries: ISZ[ST] = ISZ()

    var xmlSchedulingDomains: ISZ[SchedulingDomain] = ISZ()
    var xmlProtectionDomains: ISZ[ProtectionDomain] = ISZ()
    var xmlChannels: ISZ[Channel] = ISZ()
    var xmlMemoryRegions: ISZ[MemoryRegion] = ISZ()

    var codePacerDefines: ISZ[ST] = ISZ()
    var codePacerPings: ISZ[ST] = ISZ()
    var pacerMonChannels: ISZ[String] = ISZ()
    var pacerHeldChannels: ISZ[String] = ISZ()
    var largestSchedulingDomain: Z = 2

    var portPacerToEndOfFrame: Z = -1
    var portEndOfFrameToPacer: Z = -1

    var nextPacerChannelId: Z = 61 // FIXME document indicates < 63, but build indicates < 62

    def getNextPacerChannelId: Z = {
      nextPacerChannelId = nextPacerChannelId - 1
      return nextPacerChannelId + 1
    }

    def addPacerComponent(): Unit = {
      xmlProtectionDomains = xmlProtectionDomains :+
        ProtectionDomain(
          name = pacerName,
          programImage = s"${pacerName}.elf",
          priority = None(),
          budget = None(),
          period = None(),
          passive = None(),
          stackSizeInKiBytes = None(),
          cpu = None(),
          id = None(),
          smc = None(),
          schedulingDomain = Some(pacerSchedulingDomain),
          memMaps = ISZ(),
          irqs = ISZ(),
          children = ISZ())

      portPacerToEndOfFrame = getNextPacerChannelId
      portEndOfFrameToPacer = getNextPacerChannelId

      val mk = MakefileContainer(
        resourceSuffix = pacerName,
        crateName = pacerName,
        relativePath = Some(s"${MicrokitCodegen.dirComponents}/${ops.StringOps(pacerName).toLower}"),
        hasHeader = F,
        isVM = F,
        isRustic = F,
        hasUserContent = F,
        hasMonitorCompanion = F,
        requiresR2U2 = F)
      makefileContainers = makefileContainers :+ mk

      val content =
        st"""#include <stdint.h>
            |#include <microkit.h>
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |${(codePacerDefines, "\n")}
            |
            |// Startup barrier (GumboVerusInvariants-design.md, O3): no thread computes until every
            |// thread has finished its initialize entry point.  Each _MON's first notification says
            |// its thread finished initializing; the pacer answers none until all have, then
            |// answers them all, which dispatches every thread's first compute.  A thread that
            |// faults in initialize never says so, and then no thread computes.
            |// Generated threads (the domain monitor) are in some system variants only, so they
            |// are not counted; their first notification is held until the barrier opens.
            |#define NUM_MONS ${pacerMonChannels.size}
            |
            |static const microkit_channel mons[NUM_MONS] = { ${(pacerMonChannels, ", ")} };
            |
            |static int started = 0;
            |
            |static int initialized = 0;
            |
            |${(for (h <- pacerHeldChannels) yield st"static int held_$h = 0;", "\n")}
            |
            |static void mon_initialized(void) {
            |  initialized++;
            |  if (initialized == NUM_MONS) {
            |    started = 1;
            |    for (int i = 0; i < NUM_MONS; i++) {
            |      microkit_notify(mons[i]);
            |    }
            |    ${(for (h <- pacerHeldChannels) yield st"if (held_$h) microkit_notify($h);", "\n")}
            |  }
            |}
            |
            |void init(void) {}
            |
            |void notified(microkit_channel channel) {
            |  switch(channel) {
            |    ${(codePacerPings, "\n")}
            |  }
            |}
            |"""
      val path = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.cImplFilename}"
      resources = resources :+ ResourceUtil.createResource(path, content, T)
    }

    def processThread(t: AadlThread,
                      connectionStore: ISZ[ConnectionStore]): Z = {

      val isVM = t.toVirtualMachine(symbolTable)
      val isRustic = MicrokitUtil.isRusty(t)

      val threadId = MicrokitUtil.getComponentIdPath(t)
      val threadMonId = st"${threadId}_MON"

      var nextMemAddressInKiBytes = 262144

      var sharedMemoryRegions: ISZ[MemoryRegion] = ISZ()

      var cCodeContributions = cConnectionContributions.empty

      val initializeMethodName = st"${threadId}_initialize"

      for (entry <- connectionStore if entry.codeContributions.contains(t.path)) {
        val codeContributions = entry.codeContributions.get(t.path).get
        cCodeContributions = cCodeContributions.combine(codeContributions.cContributions)
        sharedMemoryRegions = sharedMemoryRegions ++ codeContributions.sharedMemoryMapping
      }

      val r2u2Contributions: CComponentR2U2Contributions =
        CComponentPlugin.getCComponentR2U2ContributionsFor(t.path, localStore)

      val schedulingDomain: Z = t.getDomain(symbolTable) match {
        case Some(d) =>
          if (d == 0 || d == 1) { // TODO what's upper bound
            reporter.error(t.component.identifier.pos, toolName, s"Domain '$d' is reserved")
          }
          if (d > largestSchedulingDomain) {
            largestSchedulingDomain = d
          }
          d
        case _ => halt("Infeasible")
      }

      val mk = MakefileContainer(
        resourceSuffix = threadId,
        crateName = CRustComponentPlugin.componentCrateName(t, localStore),
        relativePath = Some(s"${MicrokitCodegen.dirComponents}/$threadId"),
        hasHeader = T,
        isVM = isVM,
        isRustic = isRustic,
        hasUserContent = !isVM,
        hasMonitorCompanion = F,
        requiresR2U2 = r2u2Contributions.requiresR2U2)
      makefileContainers = makefileContainers :+ mk

      // in us
      val computeExecutionTime: Z = MicrokitUtil.computeExecutionTime(t, HamrTimeUnit.us, reporter)

      val isUserPartition = !StoreUtil.isSynthetic(t.path, localStore)

      xmlSchedulingDomains = xmlSchedulingDomains :+
        SchedulingDomain(id = schedulingDomain, componentName = threadMonId.render, length = computeExecutionTime, unit = HamrTimeUnit.us, isUserPartition = isUserPartition)

      var childMemMaps: ISZ[MemoryMap] = ISZ()
      var childIrqs: ISZ[IRQ] = ISZ()

      var vms: ISZ[MicrokitDomain] = ISZ()
      if (isVM) {
        val vmName = s"${threadId}_VM"

        val guestRam = VirtualMachineMemoryRegion(
          typ = VirtualMemoryRegionType.RAM,
          threadPath = t.path,
          sizeInKiBytes = VmUtil.defaultVmRamSizeInKiBytes,
          pageSizeInKiBytes = Some(VmUtil.defaultVmPageSizeInKiBytes),
          physicalAddressInKiBytes = Some(VmUtil.defaultVmPhysicalAddress)
        )

        val hostVaddr = VMRamVaddr("uintptr_t", guestRam.vmmVaddrName)

        cCodeContributions = cCodeContributions(
          cBridge_GlobalVarContributions = cCodeContributions.cBridge_GlobalVarContributions :+ hostVaddr)

        childMemMaps = childMemMaps :+ MemoryMap(
          memoryRegion = guestRam.name,
          vaddrInKiBytes = 1048576, // 0x40_000_000
          perms = ISZ(Perm.READ, Perm.WRITE),
          varAddr = Some(hostVaddr.varName),
          cached = None())

        xmlMemoryRegions = xmlMemoryRegions :+ guestRam

        nextMemAddressInKiBytes = nextMemAddressInKiBytes + guestRam.sizeInKiBytes

        val gicRegion = VirtualMachineMemoryRegion(
          typ = VirtualMemoryRegionType.GIC,
          threadPath = t.path,
          sizeInKiBytes = 4, // 0x1000
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = Some(131328) // 0x8040000
        )
        xmlMemoryRegions = xmlMemoryRegions :+ gicRegion

        val serialRegion = VirtualMachineMemoryRegion(
          typ = VirtualMemoryRegionType.SERIAL,
          threadPath = t.path,
          sizeInKiBytes = 4, // 0x1000
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = Some(147456) // 0x9_000_000
        )
        xmlMemoryRegions = xmlMemoryRegions :+ serialRegion

        childIrqs = childIrqs :+ IRQ(id = 1, irq = 33)

        vms = vms :+ VirtualMachine(
          name = vmName,
          vcpuId = "0",
          schedulingDomain = Some(schedulingDomain),
          memMaps = ISZ(MemoryMap(
            memoryRegion = guestRam.name,
            vaddrInKiBytes = VmUtil.defaultVmGuestRamGpaInKiBytes,
            perms = ISZ(Perm.READ, Perm.WRITE, Perm.EXECUTE),
            varAddr = None(),
            cached = None()),

            // Any access to the GIC from
            //             0x8010000 - 0x8011000 will access the VCPU interface. All other
            //             accesses will result in virtual memory faults, routed to the VMM.
            MemoryMap(
              memoryRegion = gicRegion.name,
              vaddrInKiBytes = 131136, // 0x8_010_000
              perms = ISZ(Perm.READ, Perm.WRITE),
              varAddr = None(),
              cached = Some(F)
            ),
            MemoryMap(
              memoryRegion = serialRegion.name,
              vaddrInKiBytes = 147456, // 0x9_000_000
              perms = ISZ(Perm.READ, Perm.WRITE),
              varAddr = None(),
              cached = Some(F)
            ))
        )

        makefileCleanEntries = makefileCleanEntries :+ st"rm -rf $${TOP_DIR}/${mk.relativePath}/build"

        val boardPath = s"${options.sel4OutputDir.get}/${mk.relativePathVmBoardDir}/qemu_virt_aarch64"

        val vmmMake = VmMakefileTemplate.Makefile(threadId)
        resources = resources :+ ResourceUtil.createResource(s"${boardPath}/Makefile", vmmMake, F) // allow the user to customize vmm makefile

        val vmmLinuxDts = VmMakefileTemplate.linux_dts
        resources = resources :+ ResourceUtil.createResource(s"${boardPath}/linux.dts", vmmLinuxDts, F)

        val vmmOverlayDts = VmMakefileTemplate.overlay_dts
        resources = resources :+ ResourceUtil.createResource(s"${boardPath}/overlay.dts", vmmOverlayDts, F)

        val vmmSimpleSystem = VmMakefileTemplate.simple_system
        resources = resources :+ ResourceUtil.createResource(s"${boardPath}/simple.system", vmmSimpleSystem, F)

        val vmm_config = VmUtil.vmm_config(
          guestRamStartGpaInHex = MicrokitUtil.KiBytesToHexH(VmUtil.defaultVmGuestRamGpaInKiBytes, F),
          guestRamSizeInHex = MicrokitUtil.KiBytesToHexH(VmUtil.defaultVmRamSizeInKiBytes, F),
          guestDtbGpaInHex = VmUtil.defaultGuestDtbGpaInHex,
          guestInitRamDiskGpaInHex = VmUtil.defaultGuestInitRamDiskGpaInHex,
          maxIrqs = 1
        )
        resources = resources :+ ResourceUtil.createResource(s"${options.sel4OutputDir.get}/${mk.relativePathIncludeDir}/${threadId}_user.h", vmm_config, F)
      } // end isVM

      if (makefileCleanEntries.nonEmpty) {
        localStore = MakefileUtil.addMakefileTargets(
          ISZ("system.mk"),
          ISZ(MakefileTarget(name="clean", allowMultiple = T, dependencies = ISZ(), body = makefileCleanEntries)),
          localStore
        )
      }

      val childStackSizeInKiBytes: Option[Z] = t.stackSizeInBytes() match {
        case Some(bytes) => Some(MicrokitUtil.bytesToKiBytes(bytes))
        case _ => None()
      }

      for (r <- sharedMemoryRegions) {
        r match {
          case p: PortSharedMemoryRegion =>
            childMemMaps = childMemMaps :+ MemoryMap(
              memoryRegion = p.name,
              vaddrInKiBytes = nextMemAddressInKiBytes,
              perms = p.perms,
              varAddr = Some(p.varAddr),
              cached = None())
            // each region is followed by an unmapped guard page, so an access past its end
            // faults instead of reaching the next region (SharedMemorySafety-design.md, D7)
            nextMemAddressInKiBytes = nextMemAddressInKiBytes + p.sizeInKiBytes + MicrokitUtil.guardPageKiBytes
          case _ => halt("")
        }
      }

      val child =
        ProtectionDomain(
          name = threadId,
          programImage = mk.elfName,
          priority = None(),
          budget = None(),
          period = None(),
          passive = Hamr_Microkit_Properties.getPassive(t.properties),
          stackSizeInKiBytes = childStackSizeInKiBytes,
          cpu = None(),
          id = Some(s"1"),
          smc = Hamr_Microkit_Properties.getSmc(t.properties),
          schedulingDomain = Some(schedulingDomain),
          memMaps = childMemMaps,
          irqs = childIrqs,
          children = vms)

      xmlProtectionDomains = xmlProtectionDomains :+
        ProtectionDomain(
          name = threadMonId.render,
          programImage = mk.monElfName,
          priority = None(),
          budget = None(),
          period = None(),
          passive = None(),
          stackSizeInKiBytes = None(),
          cpu = None(),
          id = None(),
          smc = None(),
          schedulingDomain = Some(schedulingDomain),
          memMaps = ISZ(),
          irqs = ISZ(),
          children = ISZ(child))

      val pacerChannelId = getNextPacerChannelId

      xmlChannels = xmlChannels :+
        Channel(
          firstPD = pacerName, firstId = pacerChannelId,
          secondPD = threadMonId.render, secondId = pacerChannelId)

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C Monitor
      ///////////////////////////////////////////////////////////////////////////////////////////////////

      val threadMonCaps = s"PORT_TO_${ops.StringOps(threadMonId.render).toUpper}"

      codePacerDefines = codePacerDefines :+ st"""#define $threadMonCaps $pacerChannelId"""
      if (isUserPartition) {
        pacerMonChannels = pacerMonChannels :+ threadMonCaps
        codePacerPings = codePacerPings :+
          st"""case ${threadMonCaps}:
              |  if (started) {
              |    microkit_notify($threadMonCaps);
              |  } else {
              |    mon_initialized();
              |  }
              |  break;"""
      } else {
        pacerHeldChannels = pacerHeldChannels :+ threadMonCaps
        codePacerPings = codePacerPings :+
          st"""case ${threadMonCaps}:
              |  if (started) {
              |    microkit_notify($threadMonCaps);
              |  } else {
              |    held_$threadMonCaps = 1;
              |  }
              |  break;"""
      }

      val monChannelId = getNextPacerChannelId

      xmlChannels = xmlChannels :+ Channel(
        firstPD = threadMonId.render, firstId = monChannelId,
        secondPD = threadId, secondId = monChannelId)

      val cMonitorSource =
        st"""#include <microkit.h>
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |#define PORT_PACER $pacerChannelId
            |
            |#define PORT_TO_CHILD $monChannelId
            |
            |void init(void) {}
            |
            |void notified(microkit_channel channel) {
            |  switch (channel) {
            |    case PORT_TO_CHILD:
            |      // the thread finished its initialize entry point (the startup barrier, see the pacer)
            |      microkit_notify(PORT_PACER);
            |      break;
            |
            |    case PORT_PACER:
            |      // notify child
            |      microkit_notify(PORT_TO_CHILD);
            |
            |      // send response back to pacer
            |      microkit_notify(PORT_PACER);
            |      break;
            |  }
            |}
            |
            |// This monitor is the parent protection domain of its thread, so the kernel delivers the
            |// thread's faults -- a Rust panic traps into one -- here.  Report it with this monitor's
            |// name (which identifies the thread) and leave the thread suspended: returning seL4_False
            |// does not reply to the fault.  Without this entry point libmicrokit's default would
            |// fault this monitor too, and the report would name it instead of its thread.
            |seL4_Bool fault(microkit_child child, microkit_msginfo msginfo, microkit_msginfo *reply_msginfo) {
            |  (void) reply_msginfo;
            |  microkit_dbg_puts(microkit_name);
            |  microkit_dbg_puts(" | FAULT in user PD (child ");
            |  microkit_dbg_put32(child);
            |  microkit_dbg_puts("): seL4 fault label ");
            |  microkit_dbg_put32(microkit_msginfo_get_label(msginfo));
            |  microkit_dbg_puts("\n");
            |  return seL4_False;
            |}"""

      val cMonitorPath = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.monImplFilename}"
      resources = resources :+ ResourceUtil.createResource(cMonitorPath, cMonitorSource, T)

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C Bridge
      ///////////////////////////////////////////////////////////////////////////////////////////////////

      val cUserNotifyMethodName = st"${threadId}_notify"

      cCodeContributions = cCodeContributions(
        cBridge_InitContributions =
          ((cCodeContributions.cBridge_InitContributions :+ st"$initializeMethodName();") ++
            r2u2Contributions.initializePost) :+
            st"""// tell the _MON this thread finished initializing (the startup barrier, see the pacer)
                |microkit_notify(PORT_FROM_MON);""",
        cBridge_EntrypointMethodSignatures =
          st"void ${initializeMethodName}(void)" +:
            cCodeContributions.cBridge_EntrypointMethodSignatures :+
            st"void ${cUserNotifyMethodName}(microkit_channel channel)",
        cUser_MethodDefaultImpls = st"""void $initializeMethodName(void) {
                                       |  ${(CComponentPlugin.initializeStubBody(t, initializeMethodName, !isRustic && !isVM, localStore), "\n")}
                                       |}""" +: cCodeContributions.cUser_MethodDefaultImpls
      )

      if (t.isPeriodic()) {
        val timeTriggeredMethodName = st"${threadId}_timeTriggered"
        val timeTriggeredBody: ISZ[ST] = r2u2Contributions.inputGets :+
          st"printf(\"%s: $timeTriggeredMethodName invoked\\n\", microkit_name);"
        cCodeContributions = cCodeContributions(
          cBridge_EntrypointMethodSignatures = cCodeContributions.cBridge_EntrypointMethodSignatures :+ st"void ${timeTriggeredMethodName}(void)",
          cBridge_ComputeContributions =
            (((cCodeContributions.cBridge_ComputeContributions ++ r2u2Contributions.computePre) :+
              st"${timeTriggeredMethodName}();") ++ r2u2Contributions.computePost),
          cUser_MethodDefaultImpls =  cCodeContributions.cUser_MethodDefaultImpls :+
            st"""void $timeTriggeredMethodName(void) {
                |  ${(timeTriggeredBody, "\n")}
                |}""")
      }

      cCodeContributions = cCodeContributions(
        cUser_MethodDefaultImpls = cCodeContributions.cUser_MethodDefaultImpls :+
          st"""void $cUserNotifyMethodName(microkit_channel channel) {
              |  // this method is called when the monitor does not handle the passed in channel
              |  switch (channel) {
              |    default:
              |      printf("%s: Unexpected channel %d\n", microkit_name, channel);
              |  }
              |}""")

      var vaddrEntries: ISZ[ST] = ISZ()
      for (v <- cCodeContributions.cBridge_GlobalVarContributions) {
        if (!v.isInstanceOf[VMRamVaddr]) {
          vaddrEntries = vaddrEntries :+ st"${v.pretty};"
        }
      }

      val cHeaderFileName = s"${threadId}.h"

      val cBridgeSource =
        st"""#include "$cHeaderFileName"
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |${(for (u <- cCodeContributions.cBridge_EntrypointMethodSignatures) yield st"$u;", "\n")}
            |
            |${(vaddrEntries, "\n")}
            |
            |#define PORT_FROM_MON $monChannelId
            |
            |${(cCodeContributions.cBridge_PortApiMethods, "\n\n")}
            |
            |void init(void) {
            |  ${(cCodeContributions.cBridge_InitContributions, "\n\n")}
            |}
            |
            |void notified(microkit_channel channel) {
            |  switch (channel) {
            |    case PORT_FROM_MON:
            |      ${(cCodeContributions.cBridge_ComputeContributions, "\n\n")}
            |      break;
            |    default:
            |      ${cUserNotifyMethodName}(channel);
            |  }
            |}
            |"""

      val cBridgePath = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.cImplFilename}"
      resources = resources :+ ResourceUtil.createResource(cBridgePath, cBridgeSource, T)

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C User
      ///////////////////////////////////////////////////////////////////////////////////////////////////

      val cUserImplPath = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.cUserImplFilename}"
      val cUserImplSource: ST =
        if (isVM) {
          val cand = cCodeContributions.cBridge_GlobalVarContributions.filter(f => f.isInstanceOf[VMRamVaddr])
          assert(cand.size == 1, s"didn't find a guest ram vaddr for ${t.identifier}: ${cand.size}")
          VmUser.vmUserCode(threadId, cand(0))
        } else {
          st"""#include "$cHeaderFileName"
              |
              |${CommentTemplate.safeToEditComment_slash}
              |
              |${(cCodeContributions.cUser_MethodDefaultImpls, "\n\n")}
              |"""
        }
      resources = resources :+ ResourceUtil.createResource(cUserImplPath, cUserImplSource, F)

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C API
      ///////////////////////////////////////////////////////////////////////////////////////////////////

      val utilIncludes: ST =
        if (isVM)
          // libvmm's util.h maps printf onto sddf's, so it is all a VM component needs
          st"""#include <libvmm/util/util.h>"""
        else
          st"""${MicrokitUtil.microkit_util_imports}"""

      val cApiContent =
        st"""#pragma once
            |
            |$utilIncludes
            |
            |#include <stdint.h>
            |#include <microkit.h>
            |#include <${MicrokitTypeUtil.cAllTypesFilename}>
            |${(r2u2Contributions.headerIncludes, "\n")}
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |
            |${(cCodeContributions.cPortApiMethodSigs, ";\n")};
            |"""
      val cApiPath = s"${options.sel4OutputDir.get}/${mk.relativePathIncludeDir}/${mk.cHeaderFilename}"
      resources = resources :+ ResourceUtil.createResource(cApiPath, cApiContent, T)

      resources = resources ++ CComponentPlugin.r2u2Resources(t, options, r2u2Contributions)

      return computeExecutionTime
    } // end processThread





    val connectionStore = CConnectionProviderPlugin.getCConnectionStore(localStore)

    for (t <- symbolTable.getThreads()) {
      usedBudget = usedBudget + processThread(t, connectionStore)
    }

    addPacerComponent()

    // all budgets below are in us
    val pacerComputeExecutionTime: Z = MicrokitUtil.toScheduleUnit(pacerComputeExecutionTimePs, HamrTimeUnit.us, "the pacer's slot", None(), reporter)
    val pacerSlot = SchedulingDomain(id = pacerSchedulingDomain, componentName = "pacer", length = pacerComputeExecutionTime, unit = HamrTimeUnit.us, isUserPartition = F)
    val componentCount = xmlSchedulingDomains.size

    val componentUsage = usedBudget
    val pacerUsage = componentCount * pacerComputeExecutionTime

    usedBudget = usedBudget + pacerUsage

    val framePeriod: Z = MicrokitUtil.frameTimeUs(symbolTable, reporter)

    @strictpure def fmt(us: Z): String = MicrokitUtil.formatScheduleTime(us, HamrTimeUnit.us)

    if (usedBudget > framePeriod && !options.runtimeMonitoring) {
      reporter.error(None(), toolName, s"Frame period ${fmt(framePeriod)} is too small for the used budget ${fmt(usedBudget)} (${fmt(componentUsage)} for components, ${fmt(pacerUsage)} for Pacer)")
      return (localStore, resources)
    }

    var xmlScheds: ISZ[SchedulingDomain] = ISZ()
    for (x <- ops.ISZOps(xmlSchedulingDomains).sortWith((a, b) => a.id < b.id)) {
      xmlScheds = xmlScheds :+ pacerSlot :+ x
    }

    val padding: Z = framePeriod - usedBudget
    if (padding > 0) {
      xmlScheds = xmlScheds :+ SchedulingDomain(id = 0, componentName = "padding", length = padding, unit = HamrTimeUnit.us, isUserPartition = F)
    }

    for (e <- connectionStore;
         s <- e.systemContributions.sharedMemoryRegionContributions) {
      xmlMemoryRegions = xmlMemoryRegions :+ s
    }

    val normalName = "normal"
    val normalSd = SystemDescription(
      name = normalName,
      schedulingDomains = xmlScheds,
      protectionDomains = xmlProtectionDomains,
      memoryRegions = xmlMemoryRegions,
      channels = xmlChannels,
      templateContributions = ISZ(), templateTailContributions = ISZ())
    localStore = SystemDescriptionProviderPlugin.putMSD(normalName, normalSd, localStore)

    localStore = StoreUtil.addMakefileContainers(makefileContainers, localStore)

    return (localStore, resources)
  }
}
