// #Sireum
package org.sireum.hamr.codegen.common.parsers

import org.sireum._

/** A mutable hash table from strings to values: open addressing with linear probing, doubling when three quarters
  * full, so `put`, `get`, and `contains` take amortized constant time. The runtime's `HashSMap` and `HashSSet` are
  * immutable and copy their storage on every update, which makes building one entry by entry quadratic; the parsers
  * build their tables with this one instead. No removal. `dflt` fills the unused value slots. */
@record class StrTable[@imm V](var keys: MSZ[String],
                               var used: MSZ[B],
                               var vals: MSZ[V],
                               var size: Z,
                               val dflt: V) {

  /** the slot of `key`: where it is, or the free slot where it would go */
  def slot(key: String): Z = {
    val cap = keys.size
    var k = (key.hash % cap + cap) % cap
    while (used(k) && keys(k) != key) {
      k = (k + 1) % cap
    }
    return k
  }

  def get(key: String): Option[V] = {
    val k = slot(key)
    return if (used(k)) Some(vals(k)) else None()
  }

  def contains(key: String): B = {
    return used(slot(key))
  }

  def put(key: String, value: V): Unit = {
    if ((size + 1) * 4 > keys.size * 3) {
      grow()
    }
    val k = slot(key)
    if (!used(k)) {
      used(k) = T
      keys(k) = key
      size = size + 1
    }
    vals(k) = value
  }

  /** doubles the capacity, reinserting every entry */
  def grow(): Unit = {
    val oldKeys = keys
    val oldUsed = used
    val oldVals = vals
    val cap = keys.size * 2
    keys = MSZ.create(cap, "")
    used = MSZ.create(cap, F)
    vals = MSZ.create(cap, dflt)
    size = 0
    for (j <- 0 until oldKeys.size) {
      if (oldUsed(j)) {
        val k = slot(oldKeys(j))
        used(k) = T
        keys(k) = oldKeys(j)
        vals(k) = oldVals(j)
        size = size + 1
      }
    }
  }
}

object StrTable {

  def create[@imm V](dflt: V): StrTable[V] = {
    return StrTable(keys = MSZ.create(16, ""), used = MSZ.create(16, F), vals = MSZ.create(16, dflt), size = 0,
      dflt = dflt)
  }
}
