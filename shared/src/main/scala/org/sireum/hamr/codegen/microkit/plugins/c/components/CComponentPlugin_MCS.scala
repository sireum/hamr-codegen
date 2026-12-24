// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.c.components

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.properties.Hamr_Microkit_Properties
import org.sireum.hamr.codegen.common.symbols.{AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.{HamrCli, HamrTimeUnit, ResourceUtil}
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

@datatype class CComponentPlugin_MCS extends CComponentPlugin {

  val name: String = "CComponentPlugin_MCS"


  override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return super.canHandle(model, options, types, symbolTable, store, reporter) &&
      MicrokitUtil.isMCS(options, symbolTable.rootSystem)
  }

  override def handle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = markAsHandled(store)

    var resources = ISZ[Resource]()

    var usedBudgetNs: Z = 0


    var makefileContainers: ISZ[MakefileContainer] = ISZ()

    var xmlSchedulingDomains: ISZ[SchedulingDomain] = ISZ()
    var xmlProtectionDomains: ISZ[ProtectionDomain] = ISZ()
    var xmlChannels: ISZ[Channel] = ISZ()
    var xmlMemoryRegions: ISZ[MemoryRegion] = ISZ()

    var makefileCleanEntries: ISZ[ST] = ISZ()
    var largestSchedulingDomain: Z = 2

    def processThread(t: AadlThread,
                      connectionStore: ISZ[ConnectionStore]): Unit = {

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
        hasMonitorCompanion = T,
        requiresR2U2 = r2u2Contributions.requiresR2U2)
      makefileContainers = makefileContainers :+ mk

      val computeExecutionTimeNs: Z = MicrokitUtil.computeExecutionTime(t, HamrTimeUnit.ns, reporter)

      val isUserPartition = !StoreUtil.isSynthetic(t.path, localStore)

      // An injected thread (a runtime monitor, the test controller) is not part of the image
      // this budget is about: the plugin that injected it rebuilds "normal" without its slot,
      // and schedules its own variant.  Counting it would reject a model that fits its frame.
      if (isUserPartition) {
        usedBudgetNs = usedBudgetNs + computeExecutionTimeNs
      }

      xmlSchedulingDomains = xmlSchedulingDomains :+
        SchedulingDomain(id = schedulingDomain, componentName = threadMonId.render, length = computeExecutionTimeNs, unit = HamrTimeUnit.ns, isUserPartition = isUserPartition)

      var childMemMaps: ISZ[MemoryMap] = ISZ()
      var childIrqs: ISZ[IRQ] = ISZ()

      var vms: ISZ[MicrokitDomain] = ISZ()
      if (isVM) {
        // VM name must differ from the PD name. Microkit SDK 2.2.0 generates
        // capdl object names from PD/VM names + vaddr, so a PD and its VM sharing
        // the same name and mapping the same region at the same vaddr causes a
        // "object names must be unique" panic. This was not required for SDK 1.4.1.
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
          physicalAddressInKiBytes = Some(131_328) // 0x8_040_000
        )
        xmlMemoryRegions = xmlMemoryRegions :+ gicRegion

        val serialRegion = VirtualMachineMemoryRegion(
          typ = VirtualMemoryRegionType.SERIAL,
          threadPath = t.path,
          sizeInKiBytes = 4, // 0x1000
          pageSizeInKiBytes = None(),
          physicalAddressInKiBytes = Some(147_456) // 0x9_000_000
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
        resources = resources :+ ResourceUtil.createResource(s"${boardPath}/Makefile", vmmMake, F)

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
      }

      if (makefileCleanEntries.nonEmpty) {
        localStore = MakefileUtil.addMakefileTargets(
          ISZ("system.mk"),
          ISZ(MakefileTarget(name = "clean", allowMultiple = T, dependencies = ISZ(), body = makefileCleanEntries)),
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
          priority = Some(140),
          budget = None(),
          period = None(),
          passive = Some(T),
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
          priority = Some(150),
          budget = None(),
          period = None(),
          passive = Some(T),
          stackSizeInKiBytes = None(),
          cpu = None(),
          id = None(),
          smc = None(),
          schedulingDomain = Some(schedulingDomain),
          memMaps = ISZ(),
          irqs = ISZ(),
          children = ISZ(child))

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C Monitor
      ///////////////////////////////////////////////////////////////////////////////////////////////////


      xmlChannels = xmlChannels :+ Channel(
        firstPD = "scheduler", firstId = schedulingDomain,
        secondPD = threadMonId.render, secondId = 0)

      xmlChannels = xmlChannels :+ Channel(
        firstPD = threadMonId.render, firstId = 1,
        secondPD = threadId, secondId = 0)

      val cMonitorSource =
        st"""#include <microkit.h>
            |#include <sddf/util/printf.h>
            |#define printf sddf_dprintf
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |#define SCHEDULER_CH 0
            |
            |#define USER_PD 1
            |
            |void partition_init();
            |void partition_startup();
            |
            |#if defined(HAMR_MON_FAULTED_COMPLETES)
            |// Runtime-monitoring variants only: their scheduler counts each dispatch until the thread
            |// notifies back.  A faulted thread never will, so this monitor answers for it -- once for
            |// each dispatch still in flight when it faulted, and at once for every later one, which
            |// it completes doing nothing -- and the monitors keep checking the other threads.
            |static int faulted = 0;
            |// dispatches forwarded and not yet completed: at most 2, as the scheduler counts them
            |static unsigned in_flight = 0;
            |// whether the thread has signalled that it initialized: the schedule starts only once
            |// every thread has
            |static int ready = 0;
            |#endif
            |
            |void init(void) {
            |  printf("%s | INIT!\n", microkit_name);
            |  partition_init();
            |}
            |
            |void notified(microkit_channel channel) {
            |  switch (channel) {
            |    case SCHEDULER_CH:
            |#if defined(HAMR_MON_FAULTED_COMPLETES)
            |      if (faulted) {
            |        microkit_notify(SCHEDULER_CH);
            |        break;
            |      }
            |      if (in_flight < 2) {
            |        in_flight++;
            |      }
            |#endif
            |      partition_startup();
            |      microkit_notify(USER_PD);
            |      break;
            |    case USER_PD:
            |      // The thread signals once it has initialized, and again each time it completes a
            |      // dispatch: the scheduler's start handshake, then its completion notify-back
            |#if defined(HAMR_MON_FAULTED_COMPLETES)
            |      if (!ready) {
            |        ready = 1;
            |      } else if (in_flight > 0) {
            |        in_flight--;
            |      }
            |#endif
            |      microkit_notify(SCHEDULER_CH);
            |      break;
            |  }
            |}
            |
            |static const char *fault_name(seL4_Word label) {
            |  switch (label) {
            |    case seL4_Fault_VMFault:        return "VM fault";
            |    case seL4_Fault_UserException:  return "user exception";
            |    case seL4_Fault_CapFault:       return "cap fault";
            |    case seL4_Fault_UnknownSyscall: return "unknown syscall";
            |    default:                        return "unrecognized fault";
            |  }
            |}
            |
            |// This monitor is the parent protection domain of its user partition, so the kernel
            |// delivers the partition's faults here. Report the fault with this monitor's name
            |// (which identifies the wrapped thread) and decoded fault details, then leave the
            |// partition suspended: returning seL4_False does not reply to the fault, so the
            |// faulted thread stays stopped while the rest of the schedule keeps running (the
            |// scheduler handshake above is a non-blocking signal).  In the runtime-monitoring
            |// variants this monitor then also answers the thread's dispatches (see faulted above).
            |seL4_Bool fault(microkit_child child, microkit_msginfo msginfo, microkit_msginfo *reply_msginfo) {
            |  (void) reply_msginfo;
            |  seL4_Word label = microkit_msginfo_get_label(msginfo);
            |  printf("%s | FAULT in user PD (child %d): %s\n", microkit_name, child, fault_name(label));
            |  switch (label) {
            |    case seL4_Fault_VMFault:
            |      printf("%s |   ip=0x%lx addr=0x%lx (%s) fsr=0x%lx\n", microkit_name,
            |             seL4_GetMR(seL4_VMFault_IP), seL4_GetMR(seL4_VMFault_Addr),
            |             seL4_GetMR(seL4_VMFault_PrefetchFault) ? "instruction" : "data",
            |             seL4_GetMR(seL4_VMFault_FSR));
            |      break;
            |    case seL4_Fault_UserException:
            |      printf("%s |   ip=0x%lx sp=0x%lx number=0x%lx code=0x%lx\n", microkit_name,
            |             seL4_GetMR(seL4_UserException_FaultIP), seL4_GetMR(seL4_UserException_SP),
            |             seL4_GetMR(seL4_UserException_Number), seL4_GetMR(seL4_UserException_Code));
            |      break;
            |    case seL4_Fault_CapFault:
            |      printf("%s |   ip=0x%lx addr=0x%lx in_recv=%lu\n", microkit_name,
            |             seL4_GetMR(seL4_CapFault_IP), seL4_GetMR(seL4_CapFault_Addr),
            |             seL4_GetMR(seL4_CapFault_InRecvPhase));
            |      break;
            |    case seL4_Fault_UnknownSyscall:
            |      printf("%s |   ip=0x%lx syscall=%ld\n", microkit_name,
            |             seL4_GetMR(seL4_UnknownSyscall_FaultIP), seL4_GetMR(seL4_UnknownSyscall_Syscall));
            |      break;
            |  }
            |#if defined(HAMR_MON_FAULTED_COMPLETES)
            |  // A thread that faulted while initializing never says it initialized, and nothing says it
            |  // for it: no thread may compute until every thread has finished initializing, so the
            |  // schedule does not start (GumboVerusInvariants-design.md, O3 startup barrier).
            |  // The faulted dispatch, and one pending behind it, will never complete
            |  faulted = 1;
            |  while (in_flight > 0) {
            |    in_flight--;
            |    microkit_notify(SCHEDULER_CH);
            |  }
            |#endif
            |  return seL4_False;
            |}
            |"""

      val cMonitorPath = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.monImplFilename}"
      resources = resources :+ ResourceUtil.createResource(cMonitorPath, cMonitorSource, T)

      val cMonitorUserSource =
        st"""${CommentTemplate.safeToEditComment_slash}
            |
            |void partition_init() {
            |  // Place all initialisation code here. Such as port creation etc.
            |}
            |
            |void partition_startup() {
            |  // This function is called at the start of every partition timeslice.
            |  // For now this can handle any port management needed Place all initialisation code here. Such as port creation etc.
            |}
          """

      val cMonitorUserPath = s"${options.sel4OutputDir.get}/${mk.relativePathSrcDir}/${mk.monImplUserFilename}"
      resources = resources :+ ResourceUtil.createResource(cMonitorUserPath, cMonitorUserSource, F)

      ///////////////////////////////////////////////////////////////////////////////////////////////////
      // C Bridge
      ///////////////////////////////////////////////////////////////////////////////////////////////////

      val cUserNotifyMethodName = st"${threadId}_notify"

      cCodeContributions = cCodeContributions(
        cBridge_InitContributions =
          (cCodeContributions.cBridge_InitContributions :+ st"$initializeMethodName();") ++
            r2u2Contributions.initializePost,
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
            |#define PORT_FROM_MON 0
            |
            |${(cCodeContributions.cBridge_PortApiMethods, "\n\n")}
            |
            |void init(void) {
            |  printf("%s | INIT!\n", microkit_name);
            |
            |  ${(cCodeContributions.cBridge_InitContributions, "\n\n")}
            |
            |  microkit_notify(PORT_FROM_MON);
            |}
            |
            |void notified(microkit_channel channel) {
            |  switch (channel) {
            |    case PORT_FROM_MON:
            |      ${(cCodeContributions.cBridge_ComputeContributions, "\n\n")}
            |      // Report that this dispatch has finished.  The _MON wrapper forwards it to
            |      // the scheduler.  The default scheduler ignores runtime signals from
            |      // partitions -- the schedule is static and each partition runs for its full
            |      // allotted time -- so this is inert there; the test scheduler uses it as the
            |      // slot-complete event, which is what lets it step as fast as threads run
            |      // rather than waiting out each slot's wall-clock budget.
            |      microkit_notify(PORT_FROM_MON);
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

    } // end processThread





    val connectionStore = CConnectionProviderPlugin.getCConnectionStore(localStore)

    for (t <- symbolTable.getThreads()) {
      processThread(t, connectionStore)
    }

    val framePeriodNs: Z = MicrokitUtil.frameTimeNs(symbolTable, reporter)

    if (usedBudgetNs > framePeriodNs) {
      reporter.error(None(), toolName, s"Frame period ${MicrokitUtil.formatScheduleTime(framePeriodNs, HamrTimeUnit.ns)} is too small for the used budget ${MicrokitUtil.formatScheduleTime(usedBudgetNs, HamrTimeUnit.ns)}")
      return (localStore, resources)
    }

    var xmlScheds: ISZ[SchedulingDomain] = ops.ISZOps(xmlSchedulingDomains).sortWith((a, b) => a.id < b.id)

    if (xmlScheds.nonEmpty && framePeriodNs - usedBudgetNs > 0) {
      xmlScheds = xmlScheds :+ SchedulingDomain(id = 0, componentName = "pad", length = framePeriodNs - usedBudgetNs, unit = HamrTimeUnit.ns, isUserPartition = F)
    }

    for (e <- connectionStore;
         s <- e.systemContributions.sharedMemoryRegionContributions) {
      xmlMemoryRegions = xmlMemoryRegions :+ s
    }

    val sdName = "normal"

    val sd = SystemDescription(
      name = sdName,
      schedulingDomains = xmlScheds,
      protectionDomains = xmlProtectionDomains,
      memoryRegions = xmlMemoryRegions,
      channels = xmlChannels,
      templateContributions = ISZ(), templateTailContributions = ISZ())

    localStore = SystemDescriptionProviderPlugin.putMSD(sdName, sd, localStore)
    localStore = StoreUtil.addMakefileContainers(makefileContainers, localStore)

    return (localStore, resources)
  }
}
