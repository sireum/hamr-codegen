// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.parsers.xml.{XmlIndex, XmlLexer, XmlNode}
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers._
import org.sireum.message.{Position, Reporter}

/** The robust XML index (`XmlIndex`) of a `microkit.system` projected onto `MSDContainers.system`
  * (`RobustParsers-phase6-plan.md`, step 8; the compatibility matrix rows M1–M5). This is the only Microkit-specific
  * reading of the general-purpose XML index. Since the Phase 9 switch-over (`RobustParsers-phase9-msd-plan.md`) it is
  * the only reader of the description; "the old reader" below is the deleted SAX reader (`MSDParser`), whose results
  * are frozen as the parity baseline (`msd-baseline` in the test resources).
  *  - M1: the root `system` with its protection domains (nested, with their maps, irqs, and virtual machines),
  *    memory regions, channels, and `xi:include` as the `domain_schedule` (its `href`; the schedule file is checked to
  *    exist, as the old reader does, and not read). Elements and attributes are matched by name as written, as the
  *    old reader matches SAX's qualified names. Where the old reader throws, the projection warns and goes on: an
  *    element it does not know is skipped; a missing attribute is an empty value; a channel without exactly two `end`
  *    children is skipped (two children of other names are read, as the old reader reads them, with a warning); a
  *    missing `program_image`, `vcpu`, or `xi:include` is an empty one at its parent's position. A root other than
  *    `system`, or none, gives a warning and no system.
  *  - M2 (DF1 (b)): each element's position is its real span, from its start tag's `<` through its end tag's `>` (or
  *    its empty-element tag's), with offset and length, the end column inclusive (`SourceText.pos`).
  *  - M3: a protection domain's kind from its name (`pacer`; a name containing `_MON` is a monitor).
  *  - M4: attribute values are the index's logical values (references decoded, whitespace normalized), as SAX gives,
  *    except for what only a DTD defines: the XML parser reads no DTD (DTD and schema support is a later layer, owner
  *    2026-12-23), so an entity reference other than the five predefined ones is kept as written, with a warning, and
  *    a DTD's attribute defaults and types are not applied.
  *  - M5: document order.
  * A setvar is not kept, as the old reader does not keep it. An element recovery touched (`uncertain`) gives a warning
  * naming it and is projected. No recursion (nested protection domains are built bottom-up from an explicit list) and
  * linear in the elements. */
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
    // (the protection domains built so far, by element id: one table for the whole projection, Codex p6c #5)
    val built = MSZ.create[Option[protection_domain]](idx.nodes.size, None())
    val pds = Buffer.create[protection_domain]()
    val mrs = Buffer.create[memory_region]()
    val chs = Buffer.create[channel]()
    for (c <- idx.childElements(root.id, "*")) {
      if (c.name == "protection_domain") {
        pds.append(protectionDomainTree(idx, c, built, reporter))
      } else if (c.name == "memory_region") {
        note(idx, c, reporter)
        mrs.append(memory_region(name = attr(idx, c, "name", reporter), size = attr(idx, c, "size", reporter),
          pos = pos(idx, c)))
      } else if (c.name == "channel") {
        note(idx, c, reporter)
        val ends = idx.childElements(c.id, "*")
        if (ends.size == 2) {
          for (e <- ends if e.name != "end") {
            reporter.warn(Some(pos(idx, e)), kind, s"A channel's child is '${e.name}', not 'end'; it is read as an end")
          }
          chs.append(channel(end1 = endOf(idx, ends(0), reporter), end2 = endOf(idx, ends(1), reporter), pos = pos(idx, c)))
        } else {
          reporter.warn(Some(pos(idx, c)), kind, s"Expected a channel to have two children, found ${ends.size}; the channel is skipped")
        }
      } else if (c.name == "xi:include") {
        note(idx, c, reporter)
        optAttr(idx, c, "href", reporter) match {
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
    return Some(system(domain_schedule = ds, protectionDomains = pds.toIS, memoryRegions = mrs.toIS, channels = chs.toIS,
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

  /** whether `raw`, an attribute value as written, holds an entity reference other than the five predefined ones
    * (which only a DTD could define). An `&` looks ahead only over the name characters after it, and the scan goes on
    * after them: linear (Codex p6c #6). */
  @pure def unexpanded(raw: String): B = {
    val cs = conversions.String.toCis(raw)
    var i: Z = 0
    while (i < cs.size) {
      if (cs(i) == '&' && i + 1 < cs.size && cs(i + 1) != '#') {
        var j = i + 1
        while (j < cs.size && XmlLexer.isNameChar(cs(j))) {
          j = j + 1
        }
        if (j < cs.size && cs(j) == ';' && j > i + 1) {
          val name = conversions.String.fromCis(ops.ISZOps(cs).slice(i + 1, j))
          if (name != "lt" && name != "gt" && name != "amp" && name != "apos" && name != "quot") {
            return T
          }
        }
        i = if (j > i + 1) j else i + 1
      } else {
        i = i + 1
      }
    }
    return F
  }

  /** attribute `name` of `nd`, if it has exactly one; an entity reference it keeps as written gives a warning */
  def optAttr(idx: XmlIndex, nd: XmlNode, name: String, reporter: Reporter): Option[String] = {
    val as = idx.attribute(nd.id, name)
    if (as.size != 1) {
      return None()
    }
    as(0).rawSpanOpt match {
      case Some(raw) if unexpanded(idx.source.text(raw)) =>
        reporter.warn(Some(pos(idx, nd)), kind,
          s"'${nd.name}' attribute '$name' uses an entity reference that is not expanded (no DTD processing); its value is kept as written")
      case _ =>
    }
    return Some(as(0).value)
  }

  /** attribute `name` of `nd`: a missing (or repeated) one gives a warning and an empty value */
  def attr(idx: XmlIndex, nd: XmlNode, name: String, reporter: Reporter): String = {
    optAttr(idx, nd, name, reporter) match {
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
      perms = attr(idx, nd, "perms", reporter), setvar_vaddr = optAttr(idx, nd, "setvar_vaddr", reporter),
      pos = pos(idx, nd))
  }

  /** the protection domain `top` with every one nested in it: their elements listed in preorder by an explicit stack,
    * then each built after the ones nested in it (no recursion) */
  def protectionDomainTree(idx: XmlIndex, top: XmlNode, built: MSZ[Option[protection_domain]], reporter: Reporter): protection_domain = {
    val order = Buffer.create[Z]()
    val stack = Buffer.create[Z]()
    stack.append(top.id)
    while (stack.size > 0) {
      val id = stack.data(stack.size - 1)
      stack.len = stack.size - 1
      order.append(id)
      val kids = idx.childElements(id, "protection_domain")
      var k = kids.size - 1
      while (k >= 0) {
        stack.append(kids(k).id)
        k = k - 1
      }
    }
    var j = order.size - 1
    while (j >= 0) {
      val id = order.data(j)
      built(id) = Some(protectionDomain(idx, idx.nodes(id), built, reporter))
      j = j - 1
    }
    return built(top.id).get
  }

  /** protection domain `pd`, its nested protection domains taken from `built` */
  def protectionDomain(idx: XmlIndex, pd: XmlNode, built: MSZ[Option[protection_domain]], reporter: Reporter): protection_domain = {
    note(idx, pd, reporter)
    val name = attr(idx, pd, "name", reporter)
    val k: DomainKind.Type =
      if (name == "pacer") DomainKind.Pacer
      else if (ops.StringOps(name).contains("_MON")) DomainKind.Monitor
      else DomainKind.Thread
    var image: Option[String] = None()
    val maps = Buffer.create[map]()
    val irqs = Buffer.create[irq]()
    val pds = Buffer.create[protection_domain]()
    val vms = Buffer.create[virtual_machine]()
    for (c <- idx.childElements(pd.id, "*")) {
      if (c.name == "program_image") {
        note(idx, c, reporter)
        image = Some(attr(idx, c, "path", reporter))
      } else if (c.name == "map") {
        maps.append(mapOf(idx, c, reporter))
      } else if (c.name == "irq") {
        note(idx, c, reporter)
        irqs.append(irq(irq = attr(idx, c, "irq", reporter), id = attr(idx, c, "id", reporter), pos = pos(idx, c)))
      } else if (c.name == "setvar") {
        // (not kept, as the old reader does)
        note(idx, c, reporter)
      } else if (c.name == "protection_domain") {
        pds.append(built(c.id).get)
      } else if (c.name == "virtual_machine") {
        vms.append(virtualMachine(idx, c, reporter))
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
      optId = optAttr(idx, pd, "id", reporter), program_image = img, maps = maps.toIS, protection_domains = pds.toIS,
      irqs = irqs.toIS, virtual_machines = vms.toIS, pos = pos(idx, pd))
  }

  def virtualMachine(idx: XmlIndex, vm: XmlNode, reporter: Reporter): virtual_machine = {
    note(idx, vm, reporter)
    var cpu: Option[vcpu] = None()
    val maps = Buffer.create[map]()
    for (c <- idx.childElements(vm.id, "*")) {
      if (c.name == "vcpu") {
        note(idx, c, reporter)
        cpu = Some(vcpu(id = attr(idx, c, "id", reporter), pos = pos(idx, c)))
      } else if (c.name == "map") {
        maps.append(mapOf(idx, c, reporter))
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
    return virtual_machine(name = attr(idx, vm, "name", reporter), vcpu = v, maps = maps.toIS, pos = pos(idx, vm))
  }
}
