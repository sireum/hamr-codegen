// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._

object JvmRos2Gumbox {
  /** the C GUMBOX runtime (resources/gumbox-c) and the property tests' C++ support headers
    * (resources/gumbox-cpp), by "<directory>/<file name>" */
  @pure def getRuntimeFiles: Map[String, String] = {
    return JvmRos2GumboxExt.getRuntimeFiles
  }
}

@ext object JvmRos2GumboxExt {
  @pure def getRuntimeFiles: Map[String, String] = $
}
