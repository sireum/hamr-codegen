// #Sireum
package org.sireum.hamr.codegen.microkit.util

import org.sireum._
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil.TAB

object MakefileTemplate {

  def mainMakefile(miscTargets: ISZ[MakefileTarget], hasRustCrates: B): ST = {
    val rustCommentOpt: Option[ST] =
      if (hasRustCrates)
        Some(st"""# By default, cargo-verus is used to build Rust crates, and it fails if verification does not succeed.
                 |# To skip verification, set the RUST_MAKE_TARGET environment variable to use a cargo build target.
                 |# Example:
                 |#
                 |#   RUST_MAKE_TARGET=build-release make
                 |""")
      else None()
    val miscTargetsOpt: Option[ST] =
      if(miscTargets.nonEmpty) Some(
        st"""${(for(t <- miscTargets) yield t.prettyST, "\n\n")}
            |""")
      else None()

    val content =
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |export TOP_DIR := $$(abspath $$(dir $${MAKEFILE_LIST}))
          |export TOP_BUILD_DIR := $$(abspath build)
          |
          |# Optional configuration file. Usage: make CONFIG=monitor.mk
          |# Variables defined with ?= below (e.g. MICROKIT_CONFIG) can be
          |# overridden by exporting them from the config file.
          |ifdef CONFIG
          |include $$(CONFIG)
          |endif
          |
          |override MICROKIT_SDK := $$(abspath $${MICROKIT_SDK})
          |
          |# SYSTEM_MAKEFILE points to the makefile containing all compile/link rules.
          |# Override this only if you want to substitute an entirely different rule set
          |SYSTEM_MAKEFILE ?= system.mk
          |
          |# By default we make a debug build so that the client debug prints can be seen.
          |export MICROKIT_CONFIG ?= debug
          |
          |export CPU = cortex-a53
          |export QEMU = qemu-system-aarch64
          |
          |export AR := llvm-ar
          |export CC := clang
          |export DTC := dtc
          |export LD := ld.lld
          |export RANLIB := llvm-ranlib
          |
          |export CRATES_DIR := $$(TOP_DIR)/crates
          |
          |export TARGET := aarch64-none-elf
          |
          |export MICROKIT_SDK := $$(abspath $$(MICROKIT_SDK))
          |export MICROKIT_TOOL := $$(abspath $$(MICROKIT_SDK)/bin/microkit)
          |export MICROKIT_BOARD_DIR := $$(abspath $$(MICROKIT_SDK)/board/$$(MICROKIT_BOARD)/$$(MICROKIT_CONFIG))
          |
          |IMAGE_FILE := $$(TOP_BUILD_DIR)/loader.img
          |REPORT_FILE := $$(TOP_BUILD_DIR)/report.txt
          |
          |${rustCommentOpt}
          |all: $${IMAGE_FILE}
          |
          |.PHONY: check_microkit
          |check_microkit:
          |${TAB}@if [ -z "$$(strip $$(MICROKIT_BOARD))" ]; then \
          |${TAB}${TAB}echo "MICROKIT_BOARD must be specified"; \
          |${TAB}${TAB}exit 1; \
          |${TAB}fi
          |${TAB}@if [ -z "$$(strip $$(MICROKIT_SDK))" ]; then \
          |${TAB}${TAB}echo "MICROKIT_SDK must be specified"; \
          |${TAB}${TAB}exit 1; \
          |${TAB}fi
          |
          |$${IMAGE_FILE}: check_microkit $${TOP_BUILD_DIR}/Makefile FORCE
          |${TAB}$${MAKE} -C $${TOP_BUILD_DIR} $$(notdir $$@)
          |
          |qemu $${REPORT_FILE}: $$(IMAGE_FILE)
          |${TAB}$${MAKE} -C $${TOP_BUILD_DIR} $$(notdir $$@)
          |
          |clean:: $${TOP_BUILD_DIR}/Makefile
          |${TAB}$${MAKE} -C $${TOP_BUILD_DIR} clean
          |
          |clobber:: clean
          |${TAB}rm -rf $$(TOP_DIR)/build
          |
          |$${TOP_BUILD_DIR}/Makefile: $$(SYSTEM_MAKEFILE)
          |${TAB}mkdir -p $${TOP_BUILD_DIR}
          |${TAB}cp $$(SYSTEM_MAKEFILE) $${TOP_BUILD_DIR}/Makefile
          |
          |$miscTargetsOpt
          |FORCE:
          |"""
    return content
  }

  // The Rust staticlibs' profile directory, and, for a model with data invariants, DINV_CHECKS=on
  // (GumboVerusInvariants-design.md section 4.6): the Rust components' getters count and log the received
  // values that break them, and still deliver them
  @pure def rustProfileSection(dInvChecks: B): ST = {
    val profile = st"RUST_PROFILE_DIR := $$(if $$(RUST_MAKE_TARGET),$$(if $$(filter %-release,$$(RUST_MAKE_TARGET)),release,debug),release)"
    if (!dInvChecks) {
      return profile
    }
    return (
      st"""$profile
          |
          |# DINV_CHECKS=on: the Rust components' getters count and log the received values that break
          |# their data invariant, and still deliver them (GumboVerusInvariants-design.md section 4.6).  It
          |# is a rustc cfg, passed to every crate's cargo through the environment, so cargo rebuilds the
          |# crates whenever it changes.  A RUSTFLAGS of your own goes in the environment: one given as a
          |# make argument would reach the crate builds as it is, without the cfg.
          |ifeq ($$(DINV_CHECKS),on)
          |ifeq ($$(origin RUSTFLAGS),command line)
          |$$(error DINV_CHECKS=on: set RUSTFLAGS in the environment (RUSTFLAGS='..' make DINV_CHECKS=on), not as a make argument, which make would hand to the crate builds unchanged)
          |endif
          |export RUSTFLAGS += --cfg hamr_dinv_checks
          |endif""")
  }

  // auxObjectNames/auxIncludeFlags stem from --sel4-aux-code-dirs: object files built from the
  // aux .c files and -I flags for the directories containing the aux headers. When both are
  // empty (i.e. the option was not used) the generated makefile is unchanged
  @pure def systemMakefileDomainScheduler(elfFiles: ISZ[String],
                                          typeObjectNames: ISZ[String],
                                          auxObjectNames: ISZ[String],
                                          auxIncludeFlags: ISZ[String],
                                          buildEntries: ISZ[ST],
                                          elfEntries: ISZ[String],
                                          miscTargets: ISZ[MakefileTarget],
                                          dInvChecks: B): ST = {
    val rustProfile = rustProfileSection(dInvChecks)

    val uniqueBuildEntries: ISZ[String] = (Set.empty[String] ++ (for(be <- buildEntries) yield be.render)).elements

    val miscTargetsOpt: Option[ST] =
      if (miscTargets.nonEmpty) Some(st"""${(for(t <- miscTargets) yield t.prettyST, "\n\n")}""")
      else None()

    var objVarLines: ISZ[ST] = ISZ(st"UTIL_OBJS = printf.o util.o")
    if (auxObjectNames.nonEmpty) {
      objVarLines = objVarLines :+ st"${MicrokitUtil.make_AUX_OBJS} = ${(auxObjectNames, " ")}"
    }
    if (auxIncludeFlags.nonEmpty) {
      objVarLines = objVarLines :+ st"${MicrokitUtil.make_AUX_INCLUDES} = ${(auxIncludeFlags, " ")}"
    }
    val objVars: ST = st"${(objVarLines, "\n")}"

    val auxIncludesRef: Option[String] =
      if (auxIncludeFlags.nonEmpty) Some(s" $$(${MicrokitUtil.make_AUX_INCLUDES})")
      else None()

    val content =
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |MICROKIT_TOOL ?= $$(MICROKIT_SDK)/bin/microkit
          |
          |# Which cargo profile directory the Rust staticlibs land in.  The crate Makefiles'
          |# default target is build-verus-release, and the *-release targets pass --release, so
          |# those produce target/<triple>/release; the plain build / build-verus targets do not
          |# and produce target/<triple>/debug.  The link rules below have to look in whichever
          |# one RUST_MAKE_TARGET actually populated.
          |$rustProfile
          |
          |CFLAGS := -mcpu=$$(CPU) \
          |${TAB}-mstrict-align \
          |${TAB}-ffreestanding \
          |${TAB}-nostdlib \
          |${TAB}-g3 \
          |${TAB}-O3 \
          |${TAB}-Wall -Wno-unused-function -Werror -Wno-unused-command-line-argument \
          |${TAB}-I$$(MICROKIT_BOARD_DIR)/include \
          |${TAB}-target $$(TARGET)
          |
          |LDFLAGS := -L$$(MICROKIT_BOARD_DIR)/lib
          |LIBS := --start-group -lmicrokit -Tmicrokit.ld --end-group
          |
          |MSD ?= ${MicrokitCodegen.microkitSystemXmlFilename}
          |
          |IMAGES := ${(elfFiles, " ")}
          |IMAGE_FILE = loader.img
          |REPORT_FILE = report.txt
          |
          |$objVars
          |
          |TYPES_DIR = $$(TOP_DIR)/types
          |TYPE_OBJS := ${(typeObjectNames, " ")}
          |
          |${MicrokitTypeUtil.typesLibDecl}
          |
          |# exporting TOP_TYPES_INCLUDE in case other makefiles need it
          |export TOP_TYPES_INCLUDE = -I$$(TYPES_DIR)/include
          |
          |TOP_INCLUDE = $$(TOP_TYPES_INCLUDE) -I$$(TOP_DIR)/util/include$auxIncludesRef
          |
          |all: $$(IMAGE_FILE)
          |${TAB}CHECK_FLAGS_BOARD_MD5:=.hamr_flags-$$(shell echo -- $${CFLAGS} $${MICROKIT_BOARD} $${MICROKIT_CONFIG}| shasum | sed 's/ *-//')
          |
          |$${CHECK_FLAGS_BOARD_MD5}:
          |${TAB}-rm -f .hamr_flags-*
          |${TAB}touch $$@
          |
          |%.o: $${TOP_DIR}/util/src/%.c Makefile
          |${TAB}$$(CC) -c $$(CFLAGS) $$< -o $$@ -I$$(TOP_DIR)/util/include
          |
          |${MicrokitTypeUtil.typesLibRule}
          |
          |${(uniqueBuildEntries, "\n\n")}
          |
          |${(elfEntries, "\n\n")}
          |
          |$$(IMAGE_FILE): $$(IMAGES) $$(TOP_DIR)/$$(MSD)
          |${TAB}xmllint --xinclude $$(TOP_DIR)/$$(MSD) | awk 'FNR==1{print; print "<!--"; print "  DO NOT EDIT: This file is generated by merging"; print "    $$(TOP_DIR)/$$(MSD)"; print "  and its xi:included files."; print "  Modify the source files and run make instead."; print "-->"; next}1' > $$(TOP_BUILD_DIR)/$$(MSD).merged
          |${TAB}$$(MICROKIT_TOOL) $$(TOP_BUILD_DIR)/$$(MSD).merged --search-path $$(TOP_BUILD_DIR) --board $$(MICROKIT_BOARD) --config $$(MICROKIT_CONFIG) -o $$(IMAGE_FILE) -r $$(REPORT_FILE)
          |
          |
          |qemu:
          |${TAB}$$(QEMU) -machine virt,virtualization=on \
          |${TAB}${TAB}${TAB}-cpu cortex-a53 \
          |${TAB}${TAB}${TAB}-serial mon:stdio \
          |${TAB}${TAB}${TAB}-device loader,file=$$(IMAGE_FILE),addr=0x70000000,cpu-num=0 \
          |${TAB}${TAB}${TAB}-m size=2G \
          |${TAB}${TAB}${TAB}-nographic
          |
          |clean::
          |${TAB}rm -f *.o
          |
          |$miscTargetsOpt
          |"""
    return content
  }


  // auxObjectNames stems from --sel4-aux-code-dirs: object files built from the aux .c files
  // (compiled via explicit rules the caller passes in buildEntries; the caller adds the aux
  // header dirs to includePaths). When empty the generated makefile is unchanged
  @pure def systemMakefileMCS(elfFiles: ISZ[String],
                              includePaths: ISZ[String],
                              sourcePaths: ISZ[String],
                              typeObjectNames: ISZ[String],
                              auxObjectNames: ISZ[String],
                              buildEntries: ISZ[ST],
                              elfEntries: ISZ[String],
                              miscTargets: ISZ[MakefileTarget],
                              dInvChecks: B): ST = {
    val rustProfile = rustProfileSection(dInvChecks)
    val miscTargetsOpt: Option[ST] =
      if (miscTargets.nonEmpty) Some(st"""${(for(t <- miscTargets) yield t.prettyST, "\n\n")}""")
      else None()

    val typeObjsSection: ST =
      if (auxObjectNames.nonEmpty)
        st"""TYPE_OBJS := \
            |${TAB}${(typeObjectNames, s" \\\n${TAB}")}
            |
            |${MicrokitTypeUtil.typesLibDecl}
            |
            |${MicrokitUtil.make_AUX_OBJS} := \
            |${TAB}${(auxObjectNames, s" \\\n${TAB}")}"""
      else
        st"""TYPE_OBJS := \
            |${TAB}${(typeObjectNames, s" \\\n${TAB}")}
            |
            |${MicrokitTypeUtil.typesLibDecl}"""

    val buildEntriesOpt: Option[ST] =
      if(buildEntries.isEmpty) None()
      else Some(st"""${(buildEntries, "\n\n")}
                    |""")

    val content =
      st"""${CommentTemplate.doNotEditComment_hash}
          |
          |SDDF ?= $$(LIONSOS)/dep/sddf
          |override SDDF := $$(abspath $$(SDDF))
          |ifeq ("$$(wildcard $$(SDDF)/util/util.mk)","")
          |$$(error Set SDDF to a copy of https://github.com/au-ts/sddf, or LIONSOS to a checkout that vendors it at dep/sddf)
          |endif
          |
          |
          |# Metaprogram that generates the system description file.
          |# Override to use an alternative schedule (e.g. monitor.mk).
          |MSD ?= $$(TOP_DIR)/meta.py
          |
          |# Header files containing config structs whose sizes the sdfgen helper
          |# needs to calculate. Override to point at a different config header.
          |SCHEDULER_CONFIG_HEADERS ?= $$(TOP_DIR)/scheduler/include/default.user_config.h
          |
          |# Scheduler C source file compiled into scheduler.elf.
          |# Override to substitute a different scheduler implementation
          |# (e.g. one that publishes schedule state for runtime monitoring).
          |SCHEDULER_C ?= $$(TOP_DIR)/scheduler/src/default.scheduler.c
          |
          |
          |TOOLCHAIN := clang
          |CC := clang
          |LD := ld.lld
          |RANLIB := llvm-ranlib
          |AR := llvm-ar
          |OBJCOPY := llvm-objcopy
          |MICROKIT_TOOL ?= $$(MICROKIT_SDK)/bin/microkit
          |DTC := dtc
          |PYTHON ?= python3
          |
          |# Which cargo profile directory the Rust staticlibs land in.  The crate Makefiles'
          |# default target is build-verus-release, and the *-release targets pass --release, so
          |# those produce target/<triple>/release; the plain build / build-verus targets do not
          |# and produce target/<triple>/debug.  The link rules below have to look in whichever
          |# one RUST_MAKE_TARGET actually populated.
          |$rustProfile
          |
          |SYSTEM_FILE := arinc_scheduling.system
          |IMAGE_FILE := loader.img
          |REPORT_FILE := report.txt
          |
          |SUPPORTED_BOARDS := qemu_virt_aarch64
          |
          |include $${SDDF}/tools/make/board/common.mk
          |
          |SDFGEN_HELPER := $$(TOP_DIR)/sdfgen_helper.py
          |
          |# Macros needed by sdfgen helper to calculate config struct sizes
          |SDFGEN_UNKOWN_MACROS := MAX_PARTITIONS=61 MAX_SCHEDULE_SLOTS=128
          |
          |SDDF_CUSTOM_LIBC := 1
          |
          |LDFLAGS := -L$$(BOARD_DIR)/lib -L$$(SDDF)/lib
          |LIBS := -lmicrokit -Tmicrokit.ld libsddf_util_debug.a
          |
          |SDDF_MAKEFILES := $${SDDF}/util/util.mk \
          |${TAB}$${SDDF}/drivers/timer/$${TIMER_DRIV_DIR}/timer_driver.mk \
          |${TAB}$${SDDF}/drivers/serial/$${UART_DRIV_DIR}/serial_driver.mk \
          |${TAB}$${SDDF}/serial/components/serial_components.mk
          |
          |include $${SDDF_MAKEFILES}
          |
          |# exporting TOP_TYPES_INCLUDE in case other makefiles need it
          |export TOP_TYPES_INCLUDE = -I$$(TOP_DIR)/types/include
          |
          |CFLAGS += \
          |${TAB}-I$$(SDDF)/include \
          |${TAB}-I$$(SDDF)/include/microkit \
          |${TAB}-I$$(TOP_DIR)/scheduler/include \
          |${TAB}$$(TOP_TYPES_INCLUDE) \
          |${TAB}$$(MON_CFLAGS) \
          |${TAB}${(includePaths, s" \\\n${TAB}")}
          |
          |
          |UTIL_OBJS :=
          |
          |$typeObjsSection
          |
          |
          |all: cache.o
          |
          |# Sentinel file whose name encodes a hash of build-affecting variables.
          |# When any of these change the old sentinel is removed and a new one is created,
          |# forcing dependent targets to rebuild.
          |# TESTS, LIST_TESTS, GUMBO_CHECKS, SYSVERIF_CHECKS and PROPTEST_SEED are part of the hash because they
          |# are patched into an ELF section by the MSD step below (all but TESTS through its
          |# environment, so a meta.py written before they existed still runs).  Without them,
          |# changing one leaves this stamp -- and therefore $$(SYSTEM_FILE) -- up to date, the
          |# metaprogram never re-runs, and the image silently keeps running the previous
          |# selection.  Each is hashed with its name: unlabelled, GUMBO_CHECKS=off and
          |# SYSVERIF_CHECKS=off hash alike, since an empty variable leaves no trace.
          |# TESTS reaches the MSD step through its environment ("$$$$TESTS"), so no character in it is
          |# re-parsed by the shell; in the hash, a quote is replaced (after %, so no two filters hash
          |# alike) so it cannot end the quoting.
          |export TESTS
          |CHECK_FLAGS_BOARD_MD5:=.hamr_flags-$$(shell echo -- $${CFLAGS} $${BOARD} $${MICROKIT_CONFIG} $${MICROKIT_SDK} $${MSD} $${SCHEDULER_C} $${SCHEDULER_CONFIG_HEADERS} 'TESTS=$$(subst ',%27,$$(subst %,%25,$$(TESTS)))' LIST_TESTS=$${LIST_TESTS} GUMBO_CHECKS=$${GUMBO_CHECKS} SYSVERIF_CHECKS=$${SYSVERIF_CHECKS} PROPTEST_SEED=$${PROPTEST_SEED}| shasum | sed 's/ *-//')
          |
          |$${CHECK_FLAGS_BOARD_MD5}:
          |${TAB}-rm -f .hamr_flags-*
          |${TAB}touch $$@
          |
          |# The stamp above relinks the images.  It is named .hamr_flags-*, not .board_cflags-*:
          |# sDDF's own stamp (board/common.mk), which every C object depends on, has that name, and
          |# each rule deletes its name's stamps, so sharing it made each delete the other and every
          |# make rebuild everything.  sDDF's hash is taken before CFLAGS is extended above, so it
          |# does not see a variant's MON_CFLAGS, and every variant builds here: an object compiled
          |# for one could be linked into another.  So when the final CFLAGS changes, every object
          |# and archive compiled here is removed before anything is built -- only in the build
          |# directory, where the top Makefile runs this one (make -C), never in a tree it is run
          |# from by hand.  sDDF's stamp is created with it: made only once objects exist, it would
          |# otherwise be newer than all of them on the build after a clean one, and recompile them.
          |CHECK_CFLAGS_MD5:=.cflags-$$(shell echo -- $${CFLAGS} | shasum | sed 's/ *-//')
          |ifeq ($$(CURDIR)$$(wildcard $$(CHECK_CFLAGS_MD5)),$$(abspath $$(TOP_BUILD_DIR)))
          |$$(shell find . \( -name '*.o' -o -name '*.a' -o -name '.cflags-*' \) -delete; touch $$(CHECK_CFLAGS_MD5) $$(CHECK_FLAGS_BOARD_HASH))
          |endif
          |
          |
          |vpath %.c $$(SDDF) \
          |${TAB}$$(TOP_DIR)/scheduler/src \
          |${TAB}$$(TOP_DIR)/types/src \
          |${TAB}${(sourcePaths, s" \\\n${TAB}")}
          |
          |
          |# EXTRA_IMAGES: protection domains only a variant has (the test controller, set by
          |# test_scheduler.mk); empty for the shipped image
          |IMAGES := timer_driver.elf scheduler.elf \
          |${TAB}${(elfFiles, s" \\\n${TAB}")} \
          |${TAB}$$(EXTRA_IMAGES)
          |
          |$${IMAGES}: libsddf_util_debug.a $${CHECK_FLAGS_BOARD_MD5}
          |
          |
          |$buildEntriesOpt
          |%.o: %.c $${SDDF}/include
          |${TAB}$${CC} $${CFLAGS} -c -o $$@ $$<
          |
          |SCHEDULER_OBJ := $$(notdir $$(basename $$(SCHEDULER_C))).o
          |
          |$$(SCHEDULER_OBJ): $$(SCHEDULER_C) $${SDDF}/include
          |${TAB}$${CC} $${CFLAGS} -c -o $$@ $$<
          |
          |${MicrokitTypeUtil.typesLibRule}
          |
          |scheduler.elf: $$(UTIL_OBJS) $$(SCHEDULER_OBJ) $$(TYPES_LIB) $${CHECK_FLAGS_BOARD_MD5}
          |${TAB}$$(LD) $$(LDFLAGS) $$(filter %.o, $$^) $$(TYPES_LIB) $$(LIBS) -o $$@
          |
          |${(elfEntries, "\n\n")}
          |
          |
          |
          |$$(SYSTEM_FILE): $$(IMAGES) $$(DTB) $${CHECK_FLAGS_BOARD_MD5}
          |${TAB}$$(PYTHON) $$(SDFGEN_HELPER) --macros "$$(SDFGEN_UNKOWN_MACROS)" --configs "$$(SCHEDULER_CONFIG_HEADERS)" --output $$(TOP_BUILD_DIR)/config_structs.py
          |${TAB}LIST_TESTS="$$(LIST_TESTS)" GUMBO_CHECKS="$$(GUMBO_CHECKS)" SYSVERIF_CHECKS="$$(SYSVERIF_CHECKS)" PROPTEST_SEED="$$(PROPTEST_SEED)" $$(PYTHON) $$(MSD) --sddf $$(SDDF) --board $$(MICROKIT_BOARD) --dtb $$(DTB) --output . --sdf $$(SYSTEM_FILE) --objcopy $$(OBJCOPY) --tests="$$$$TESTS"
          |${TAB}$$(OBJCOPY) --update-section .device_resources=timer_driver_device_resources.data timer_driver.elf
          |${TAB}$$(OBJCOPY) --update-section .timer_client_config=timer_client_scheduler.data scheduler.elf
          |
          |$$(IMAGE_FILE) $$(REPORT_FILE): $$(IMAGES) $$(SYSTEM_FILE)
          |${TAB}$$(MICROKIT_TOOL) $$(SYSTEM_FILE) --search-path $$(TOP_BUILD_DIR) --board $$(MICROKIT_BOARD) --config $$(MICROKIT_CONFIG) -o $$(IMAGE_FILE) -r $$(REPORT_FILE)
          |
          |
          |FORCE:
          |
          |qemu:
          |${TAB}$$(QEMU) -nographic $$(QEMU_ARCH_ARGS)
          |
          |clean::
          |${TAB}$${RM} -f *.elf .depend* $$
          |${TAB}find . -name \*.[do] |xargs --no-run-if-empty rm
          |
          |clobber:: clean
          |${TAB}rm -f *.a
          |${TAB}rm -f $${IMAGE_FILE} $${REPORT_FILE}
          |
          |$miscTargetsOpt
          |"""
    return content
  }
}
