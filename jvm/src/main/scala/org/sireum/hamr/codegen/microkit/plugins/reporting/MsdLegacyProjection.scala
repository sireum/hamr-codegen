// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.xml.{XmlIndex, XmlNode}
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers._
import org.sireum.message.{Position, Reporter}

/** The robust XML index (`XmlIndex`) of a `microkit.system` projected onto `MSDContainers.system`
  * (`RobustParsers-phase6-plan.md`, step 8; the compatibility matrix rows M1–M5). This is the only Microkit-specific
  * reading of the general-purpose XML index.
  *  - M1: the root `system` with its protection domains (nested, with their maps, irqs, and virtual machines),
  *    memory regions, channels, and `xi:include` as the `domain_schedule` (its `href`; the schedule file is checked to
  *    exist, as the old reader does, and not read). Elements and attributes are matched by name as written, as the
  *    old reader matches SAX's qualified names. Where the old reader throws, the projection warns and goes on: an
  *    element it does not know is skipped; a missing attribute is an empty value; a channel without exactly two `end`
  *    children is skipped; a missing `program_image`, `vcpu`, or `xi:include` is an empty one at its parent's
  *    position. A root other than `system`, or none, gives a warning and no system.
  *  - M2 (DF1 (b)): each element's position is its real span, from its start tag's `<` through its end tag's `>` (or
  *    its empty-element tag's), with offset and length, the end column inclusive (`SourceText.pos`).
  *  - M3: a protection domain's kind from its name (`pacer`; a name containing `_MON` is a monitor).
  *  - M4: attribute values are the index's logical values (references decoded, whitespace normalized), as SAX gives.
  *  - M5: document order.
  * A setvar is not kept, as the old reader does not keep it. An element recovery touched (`uncertain`) gives a warning
  * naming it and is projected. */
object MsdLegacyProjection {

  val kind: String = "MsdProjection"

  def project(idx: XmlIndex, rootDir: Os.Path, reporter: Reporter): Option[system] = {
    if (idx.rootElement < 0) {
      reporter.warn(None(), kind, "The system description has no root element")
      return None()
    }
    val root = idx.nodes(idx.rootElement)
    if (root.name != "system") {
      reporter.warn(Some(pos(idx, root)), kind, s"Expected the root element 'system', found '${root.name}'")
      return None()
    }
    note(idx, root, reporter)
    var schedule: Option[domain_schedule] = None()
    var pds = ISZ[protection_domain]()
    var mrs = ISZ[memory_region]()
    var chs = ISZ[channel]()
    for (c <- idx.childElements(root.id, "*")) {
      if (c.name == "protection_domain") {
        pds = pds :+ protectionDomain(idx, c, reporter)
      } else if (c.name == "memory_region") {
        note(idx, c, reporter)
        mrs = mrs :+ memory_region(name = attr(idx, c, "name", reporter), size = attr(idx, c, "size", reporter),
          pos = pos(idx, c))
      } else if (c.name == "channel") {
        note(idx, c, reporter)
        val ends = idx.childElements(c.id, "*")
        if (ends.size == 2 && ends(0).name == "end" && ends(1).name == "end") {
          chs = chs :+ channel(end1 = endOf(idx, ends(0), reporter), end2 = endOf(idx, ends(1), reporter), pos = pos(idx, c))
        } else {
          reporter.warn(Some(pos(idx, c)), kind, s"Expected a channel to have two 'end' children, found ${ends.size} children; the channel is skipped")
        }
      } else if (c.name == "xi:include") {
        note(idx, c, reporter)
        idx.attributeValue(c.id, "href") match {
          case Some(href) =>
            if ((rootDir / href).exists) {
              schedule = Some(domain_schedule(href = href, entries = ISZ(), pos = pos(idx, c)))
            } else {
              reporter.warn(Some(pos(idx, c)), kind, s"Didn't find file containing the static schedule at ${rootDir / href}")
            }
          case _ =>
            reporter.warn(Some(pos(idx, c)), kind, "An 'xi:include' without one 'href'")
        }
      } else {
        unknown(idx, c, "system", reporter)
      }
    }
    val ds: domain_schedule = schedule match {
      case Some(s) => s
      case _ =>
        reporter.warn(Some(pos(idx, root)), kind, "The system description includes no static schedule")
        domain_schedule(href = "", entries = ISZ(), pos = pos(idx, root))
    }
    return Some(system(domain_schedule = ds, protectionDomains = pds, memoryRegions = mrs, channels = chs,
      pos = pos(idx, root)))
  }

  /** an element's position (M2) */
  @pure def pos(idx: XmlIndex, nd: XmlNode): Position = {
    return idx.source.pos(nd.span)
  }

  /** an element recovery touched: a warning, and it is projected */
  def note(idx: XmlIndex, nd: XmlNode, reporter: Reporter): Unit = {
    if (nd.uncertain) {
      reporter.warn(Some(pos(idx, nd)), kind, s"'${nd.name}' may not be what the source means (it is near a syntax error)")
    }
  }

  def unknown(idx: XmlIndex, nd: XmlNode, parent: String, reporter: Reporter): Unit = {
    reporter.warn(Some(pos(idx, nd)), kind, s"Unexpected element '${nd.name}' in '$parent'; it is skipped")
  }

  /** attribute `name` of `nd`: a missing (or repeated) one gives a warning and an empty value */
  def attr(idx: XmlIndex, nd: XmlNode, name: String, reporter: Reporter): String = {
    idx.attributeValue(nd.id, name) match {
      case Some(v) => return v
      case _ =>
        reporter.warn(Some(pos(idx, nd)), kind, s"'${nd.name}' has no one attribute '$name'")
        return ""
    }
  }

  def endOf(idx: XmlIndex, nd: XmlNode, reporter: Reporter): end = {
    note(idx, nd, reporter)
    return end(pd = attr(idx, nd, "pd", reporter), id = attr(idx, nd, "id", reporter), pos = pos(idx, nd))
  }

  def mapOf(idx: XmlIndex, nd: XmlNode, reporter: Reporter): map = {
    note(idx, nd, reporter)
    return map(mr = attr(idx, nd, "mr", reporter), vaddr = attr(idx, nd, "vaddr", reporter),
      perms = attr(idx, nd, "perms", reporter), setvar_vaddr = idx.attributeValue(nd.id, "setvar_vaddr"),
      pos = pos(idx, nd))
  }

  def protectionDomain(idx: XmlIndex, pd: XmlNode, reporter: Reporter): protection_domain = {
    note(idx, pd, reporter)
    val name = attr(idx, pd, "name", reporter)
    val k: DomainKind.Type =
      if (name == "pacer") DomainKind.Pacer
      else if (ops.StringOps(name).contains("_MON")) DomainKind.Monitor
      else DomainKind.Thread
    var image: Option[String] = None()
    var maps = ISZ[map]()
    var irqs = ISZ[irq]()
    var pds = ISZ[protection_domain]()
    var vms = ISZ[virtual_machine]()
    for (c <- idx.childElements(pd.id, "*")) {
      if (c.name == "program_image") {
        note(idx, c, reporter)
        image = Some(attr(idx, c, "path", reporter))
      } else if (c.name == "map") {
        maps = maps :+ mapOf(idx, c, reporter)
      } else if (c.name == "irq") {
        note(idx, c, reporter)
        irqs = irqs :+ irq(irq = attr(idx, c, "irq", reporter), id = attr(idx, c, "id", reporter), pos = pos(idx, c))
      } else if (c.name == "setvar") {
        // (not kept, as the old reader does)
        note(idx, c, reporter)
      } else if (c.name == "protection_domain") {
        pds = pds :+ protectionDomain(idx, c, reporter)
      } else if (c.name == "virtual_machine") {
        vms = vms :+ virtualMachine(idx, c, reporter)
      } else {
        unknown(idx, c, "protection_domain", reporter)
      }
    }
    val img: String = image match {
      case Some(p) => p
      case _ =>
        reporter.warn(Some(pos(idx, pd)), kind, s"The protection domain '$name' has no program_image")
        ""
    }
    return protection_domain(name = name, kind = k, schedulingDomain = attr(idx, pd, "domain", reporter),
      optId = idx.attributeValue(pd.id, "id"), program_image = img, maps = maps, protection_domains = pds, irqs = irqs,
      virtual_machines = vms, pos = pos(idx, pd))
  }

  def virtualMachine(idx: XmlIndex, vm: XmlNode, reporter: Reporter): virtual_machine = {
    note(idx, vm, reporter)
    var cpu: Option[vcpu] = None()
    var maps = ISZ[map]()
    for (c <- idx.childElements(vm.id, "*")) {
      if (c.name == "vcpu") {
        note(idx, c, reporter)
        cpu = Some(vcpu(id = attr(idx, c, "id", reporter), pos = pos(idx, c)))
      } else if (c.name == "map") {
        maps = maps :+ mapOf(idx, c, reporter)
      } else {
        unknown(idx, c, "virtual_machine", reporter)
      }
    }
    val v: vcpu = cpu match {
      case Some(x) => x
      case _ =>
        reporter.warn(Some(pos(idx, vm)), kind, "A virtual machine without a vcpu")
        vcpu(id = "", pos = pos(idx, vm))
    }
    return virtual_machine(name = attr(idx, vm, "name", reporter), vcpu = v, maps = maps, pos = pos(idx, vm))
  }
}
