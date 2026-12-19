// #Sireum
package org.sireum.hamr.codegen.common.parsers.c

import org.sireum._

/** What an identifier stands for in the ordinary name space, as far as the parser needs it (§6.2, typedef ambiguity). */
@enum object CNameClass {
  /** not declared in the file, and not a standard typedef */
  "Unknown"
  /** a variable, function, parameter, or enumerator: it shadows a typedef of the same name */
  "Ordinary"
  "Typedef"
  /** a name from an unseen header taken as a type because only a declarator could follow it; marked as a guess */
  "Guess"
  /** conditionally ambiguous: a typedef in some paths through a conditional group and not in others (`cond` says
    * under which conditions it is a typedef) */
  "CondTypedef"
}

/** The scoped typedef-name table (§6.2). Entries form one stack, which is also the undo trail: a scope or a tentative
  * parse is a mark, and `undo` pops back to it, restoring each name's previous meaning. Names are interned once. */
@record class CTypeNames(val heads: MSZ[Z],
                         val nexts: Buffer[Z],
                         val names: Buffer[String],
                         val top: Buffer[Z],
                         val eName: Buffer[Z],
                         val eClass: Buffer[CNameClass.Type],
                         val eCond: Buffer[String],
                         val eGuess: Buffer[B],
                         val ePrev: Buffer[Z]) {

  /** the id of `name`, -1 if it never occurred */
  def find(name: String): Z = {
    var k = heads(CTypeNames.slot(name.hash, heads.size))
    while (k >= 0) {
      if (names.data(k) == name) {
        return k
      }
      k = nexts.data(k)
    }
    return -1
  }

  def intern(name: String): Z = {
    val k = find(name)
    if (k >= 0) {
      return k
    }
    val slot = CTypeNames.slot(name.hash, heads.size)
    val n = names.size
    names.append(name)
    nexts.append(heads(slot))
    top.append(-1)
    heads(slot) = n
    return n
  }

  def classOf(name: String): CNameClass.Type = {
    val k = find(name)
    return if (k < 0 || top.data(k) < 0) CNameClass.Unknown else eClass.data(top.data(k))
  }

  /** under which conditions a `CondTypedef` name is a typedef; empty for other classes */
  def condOf(name: String): String = {
    val k = find(name)
    return if (k < 0 || top.data(k) < 0) "" else eCond.data(top.data(k))
  }

  /** the meaning of `name` came from a guess (`Guess`, or a `CondTypedef` joined from one): what depends on it is a guess */
  def isGuessed(name: String): B = {
    val k = find(name)
    return k >= 0 && top.data(k) >= 0 && eGuess.data(top.data(k))
  }

  /** `name` means `c` from here on (under `cond` for `CondTypedef`); `guessed`: that meaning rests on a guess */
  def push(name: String, c: CNameClass.Type, cond: String, guessed: B): Unit = {
    val k = intern(name)
    eName.append(k)
    eClass.append(c)
    eCond.append(cond)
    eGuess.append(guessed || c == CNameClass.Guess)
    ePrev.append(top.data(k))
    top.data(k) = eName.size - 1
  }

  def mark: Z = {
    return eName.size
  }

  def undo(m: Z): Unit = {
    while (eName.size > m) {
      val e = eName.size - 1
      top.data(eName.data(e)) = ePrev.data(e)
      eName.len = e
      eClass.len = e
      eCond.len = e
      eGuess.len = e
      ePrev.len = e
    }
  }
}

object CTypeNames {

  @pure def slot(hash: Z, slots: Z): Z = {
    val r = hash % slots
    return if (r < 0) r + slots else r
  }

  /** the typedefs of the standard headers and of the GNU builtins, known without seeing them (§6.2) */
  val standard: ISZ[String] = ISZ(
    "size_t", "ssize_t", "ptrdiff_t", "wchar_t", "wint_t", "char16_t", "char32_t", "char8_t", "max_align_t", "nullptr_t",
    "int8_t", "int16_t", "int32_t", "int64_t", "uint8_t", "uint16_t", "uint32_t", "uint64_t",
    "int_least8_t", "int_least16_t", "int_least32_t", "int_least64_t", "uint_least8_t", "uint_least16_t",
    "uint_least32_t", "uint_least64_t", "int_fast8_t", "int_fast16_t", "int_fast32_t", "int_fast64_t", "uint_fast8_t",
    "uint_fast16_t", "uint_fast32_t", "uint_fast64_t", "intmax_t", "uintmax_t", "intptr_t", "uintptr_t",
    "bool", "FILE", "fpos_t", "va_list", "__builtin_va_list", "__gnuc_va_list", "off_t", "time_t", "clock_t",
    "sig_atomic_t", "mbstate_t", "div_t", "ldiv_t", "lldiv_t", "jmp_buf", "pid_t", "__int128_t", "__uint128_t",
    "float_t", "double_t", "errno_t", "rsize_t", "fenv_t", "fexcept_t", "imaxdiv_t", "wctrans_t", "wctype_t", "locale_t",
    "cnd_t", "mtx_t", "thrd_t", "tss_t", "tss_dtor_t", "thrd_start_t", "once_flag", "memory_order", "atomic_flag",
    "atomic_bool", "atomic_char", "atomic_schar", "atomic_uchar", "atomic_short", "atomic_ushort", "atomic_int",
    "atomic_uint", "atomic_long", "atomic_ulong", "atomic_llong", "atomic_ullong", "atomic_char16_t", "atomic_char32_t",
    "atomic_wchar_t", "atomic_intptr_t", "atomic_uintptr_t", "atomic_size_t", "atomic_ptrdiff_t", "atomic_intmax_t",
    "atomic_uintmax_t", "constraint_handler_t",
    // POSIX
    "uid_t", "gid_t", "mode_t", "dev_t", "ino_t", "nlink_t", "blksize_t", "blkcnt_t", "useconds_t", "suseconds_t",
    "socklen_t", "sa_family_t", "in_addr_t", "in_port_t", "key_t", "clockid_t", "timer_t", "id_t", "fsblkcnt_t",
    "fsfilcnt_t", "pthread_t", "pthread_attr_t", "pthread_mutex_t", "pthread_mutexattr_t", "pthread_cond_t",
    "pthread_condattr_t", "pthread_key_t", "pthread_once_t", "pthread_rwlock_t", "pthread_spinlock_t", "sigset_t",
    "nfds_t", "DIR", "regex_t", "regmatch_t", "regoff_t", "glob_t", "iconv_t", "wordexp_t", "posix_spawnattr_t",
    "posix_spawn_file_actions_t")

  /** a table with no names (the tag name space) */
  def createEmpty(expectedNames: Z): CTypeNames = {
    var slots: Z = 256
    while (slots < expectedNames) {
      slots = slots * 2
    }
    return CTypeNames(heads = MSZ.create(slots, -1), nexts = Buffer.create[Z](), names = Buffer.create[String](),
      top = Buffer.create[Z](), eName = Buffer.create[Z](), eClass = Buffer.create[CNameClass.Type](),
      eCond = Buffer.create[String](), eGuess = Buffer.create[B](), ePrev = Buffer.create[Z]())
  }

  def create(expectedNames: Z): CTypeNames = {
    var slots: Z = 256
    while (slots < expectedNames) {
      slots = slots * 2
    }
    val r = CTypeNames(heads = MSZ.create(slots, -1), nexts = Buffer.create[Z](), names = Buffer.create[String](),
      top = Buffer.create[Z](), eName = Buffer.create[Z](), eClass = Buffer.create[CNameClass.Type](),
      eCond = Buffer.create[String](), eGuess = Buffer.create[B](), ePrev = Buffer.create[Z]())
    for (s <- standard) {
      r.push(name = s, c = CNameClass.Typedef, cond = "", guessed = F)
    }
    return r
  }
}
