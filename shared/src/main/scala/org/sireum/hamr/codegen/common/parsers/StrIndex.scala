// #Sireum
package org.sireum.hamr.codegen.common.parsers

import org.sireum._

/** An immutable index from strings to the items carrying them, for the indexes' repeated lookups (an element's name, a
  * TOML key's path): built once in linear time, by hash bucket (a counting sort, stable, so the items of a key stay in
  * their order), and looked up in time proportional to the key's bucket. `keys(i)` is item `i`'s key; an item with no
  * key has `None`. */
@datatype class StrIndex(val keys: ISZ[Option[String]], val starts: ISZ[Z], val ids: ISZ[Z]) {

  /** the items whose key is `key`, in order */
  @pure def lookup(key: String): ISZ[Z] = {
    val b = StrIndex.bucket(key, starts.size - 1)
    val r = Buffer.create[Z]()
    var k = starts(b)
    while (k < starts(b + 1)) {
      val id = ids(k)
      if (keys(id) == Some(key)) {
        r.append(id)
      }
      k = k + 1
    }
    return r.toIS
  }
}

object StrIndex {

  @pure def bucket(key: String, cap: Z): Z = {
    return (key.hash % cap + cap) % cap
  }

  @pure def build(keys: ISZ[Option[String]]): StrIndex = {
    val n = keys.size
    val cap: Z = n * 2 + 1
    val counts = MSZ.create[Z](cap + 1, 0)
    val bs = MSZ.create[Z](n, -1)
    for (i <- 0 until n) {
      keys(i) match {
        case Some(k) =>
          val b = bucket(k, cap)
          bs(i) = b
          counts(b + 1) = counts(b + 1) + 1
        case _ =>
      }
    }
    for (b <- 1 to cap) {
      counts(b) = counts(b) + counts(b - 1)
    }
    val starts: ISZ[Z] = counts.toIS
    val fill = MSZ.create[Z](cap, 0)
    var total: Z = 0
    for (i <- 0 until n if bs(i) >= 0) {
      total = total + 1
    }
    val ids = MSZ.create[Z](total, 0)
    for (i <- 0 until n if bs(i) >= 0) {
      val b = bs(i)
      ids(starts(b) + fill(b)) = i
      fill(b) = fill(b) + 1
    }
    return StrIndex(keys = keys, starts = starts, ids = ids.toIS)
  }
}
