// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.message.Position

object CContainers {

  @sig trait PosElement {
    @strictpure def pos: Position
  }

  @sig trait CItem extends PosElement

  @datatype class CFile(val items: ISZ[CItem]) {
    @pure def getField(id: String): CField = {
      for(i <- items) {
        i match {
          case f: CField if f.identifier == id => return f
          case _ =>
        }
      }
      halt(s"didn't find $id")
    }

    /** the variables named `id`, in source order (several under conditional compilation) */
    @pure def fields(id: String): ISZ[CField] = {
      return for (i <- items if i.isInstanceOf[CField] && i.asInstanceOf[CField].identifier == id) yield i.asInstanceOf[CField]
    }

    /** the functions named `id`, in source order */
    @pure def methods(id: String): ISZ[CMethod] = {
      return for (i <- items if i.isInstanceOf[CMethod] && i.asInstanceOf[CMethod].identifier == id) yield i.asInstanceOf[CMethod]
    }

    @pure def getMethgod(id: String): CMethod = {
      for (i <- items) {
        i match {
          case m: CMethod if m.identifier == id => return m
          case _ =>
        }
      }
      halt(s"didn't find method $id")
    }
  }

  @datatype class CField(val identifier: String,
                         val typ: String,
                         val isVolatile: B,
                         val pos: Position) extends CItem

  @datatype class CMethod(val identifier: String,
                          val returnType: String,
                          val pos: Position) extends CItem
}
