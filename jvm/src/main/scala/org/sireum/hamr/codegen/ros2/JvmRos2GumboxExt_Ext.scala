package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.$internal.RC

object JvmRos2GumboxExt_Ext {

  def getRuntimeFiles: Map[String, String] = {
    val map = RC.text(Vector(
      "../../../../../../resources")) { (p, f) => p.size == 2 && (p.head == "gumbox-c" || p.head == "gumbox-cpp") }
    var r = Map.empty[String, String]
    for ((p, content) <- map) {
      r = r + String(s"${p.head}/${p.last}") ~> String(content)
    }
    r
  }
}
