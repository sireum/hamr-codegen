/*
 * HAMR GUMBOX C runtime: the value semantics of GUMBO contracts in C, matching Slang's runtime on
 * the JVM (CppPythonTestingAndMonitoring-design.md, section 1, "Semantics: Slang's").
 *
 * Header only, C11, no allocation, no OS calls.  Every helper is total and free of undefined
 * behaviour; an operation that Slang reports as an error (division by zero, a range-checked
 * construction or conversion out of range, a Z result outside int64_t) returns false and leaves
 * *r unspecified.  Values are passed in their portable representations:
 *
 *   S8..S64 / U8..U64   int8_t..int64_t / uint8_t..uint64_t, wrapping at their width
 *   C (Character)       uint32_t bit pattern, operated on as a signed 32-bit int (C.scala)
 *   Z                   int64_t, every intermediate checked (the representation limit)
 *   non-wrapped types   int64_t with the type's bounds (@range types, non-wrapped @bits types,
 *                       generated array-index types); arithmetic is mathematical, then checked
 *   F32 / F64           float / double, IEEE; == compares raw bits, === compares values
 *
 * Requirements on the target and the compiler, checked where C allows: two's complement integers;
 * int at most 32 bits wide; IEEE binary32/binary64 float/double with the integer byte order; no
 * excess float precision (FLT_EVAL_METHOD == 0); no value-changing float optimizations (no
 * -ffast-math; -ffp-contract=off, which cannot be checked); a float environment, which also
 * cannot be checked here, that rounds to nearest, does not trap, and keeps subnormals (gradual
 * underflow: no flush-to-zero or denormals-are-zero mode).  F32/F64 % calls fmodf/fmod, so a program using it links the target's math library
 * (-lm; on a freestanding target such as seL4 Microkit, the C library provided for it).  Integer
 * overflow detection uses the GCC/Clang overflow builtins where available and portable checks
 * elsewhere (CompCert, MSVC, classic ICC), or always with HAMR_GUMBOX_NO_OVERFLOW_BUILTINS defined.
 * The header also compiles as C++11 or later.
 *
 * Where C and the JVM can disagree: a Z result outside int64_t fails in C; and a NaN produced by
 * F32/F64 arithmetic or by F32 to F64 widening has unspecified bits (see F32 / F64 below), so a
 * predicate observing those bits (Slang == on floats, raw conversions, negation of such a NaN) can
 * evaluate differently in C, on another JVM platform, or under another compiler.
 *
 * The conformance test in hamr-codegen's test suite (GumboxCSemanticsTest) checks every helper
 * against the Slang runtime on boundary values, under UBSan and optimized.
 */
#ifndef HAMR_GUMBOX_RT_H
#define HAMR_GUMBOX_RT_H

#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>

#ifdef __cplusplus
#define HAMR_STATIC_ASSERT(c, m) static_assert(c, m)
#else
#define HAMR_STATIC_ASSERT(c, m) _Static_assert(c, m)
#endif

HAMR_STATIC_ASSERT((-1 & 3) == 3, "HAMR GUMBOX C runtime requires two's complement integers");
HAMR_STATIC_ASSERT(INT_MAX <= INT32_MAX, "uint32_t must not promote to int (int wider than 32 bits)");
#if !defined(FLT_EVAL_METHOD) || FLT_EVAL_METHOD != 0
#error "HAMR GUMBOX C runtime requires FLT_EVAL_METHOD == 0 (no excess float precision)"
#endif
#if defined(__FAST_MATH__)
#error "HAMR GUMBOX C runtime must not be compiled with -ffast-math (it changes NaN, signed zero and IEEE comparisons)"
#endif
/* float and double must be IEEE binary32 and binary64 (the bit helpers copy exactly 4 and 8 bytes) */
HAMR_STATIC_ASSERT(sizeof(float) == 4 && sizeof(double) == 8, "float/double must be 32/64 bits");
#if FLT_RADIX != 2 || FLT_MANT_DIG != 24 || FLT_MAX_EXP != 128 || FLT_MIN_EXP != -125 || \
    DBL_MANT_DIG != 53 || DBL_MAX_EXP != 1024 || DBL_MIN_EXP != -1021
#error "HAMR GUMBOX C runtime requires IEEE binary32 float and binary64 double"
#endif
#if defined(__FLOAT_WORD_ORDER__) && defined(__BYTE_ORDER__) && __FLOAT_WORD_ORDER__ != __BYTE_ORDER__
#error "HAMR GUMBOX C runtime requires floats in the integer byte order"
#endif

/* GCC/Clang overflow builtins, unless unavailable (CompCert, MSVC) or disabled */
#if !defined(HAMR_GUMBOX_NO_OVERFLOW_BUILTINS) && !defined(__COMPCERT__)
#if defined(__has_builtin)
#if __has_builtin(__builtin_add_overflow) && __has_builtin(__builtin_sub_overflow) && __has_builtin(__builtin_mul_overflow)
#define HAMR_GUMBOX_OVERFLOW_BUILTINS 1
#endif
#elif defined(__GNUC__) && __GNUC__ >= 5 && !defined(__INTEL_COMPILER)
/* classic ICC reports the installed GCC's version without having these builtins */
#define HAMR_GUMBOX_OVERFLOW_BUILTINS 1
#endif
#endif

/* ---------------------------------------------------------------------------------------------
 * Bit-pattern reinterpretation (fully defined, no implementation-defined narrowing)
 * ------------------------------------------------------------------------------------------- */

static inline int8_t hamr_s8_of_bits(uint8_t x) {
  return x <= (uint8_t) INT8_MAX ? (int8_t) x : (int8_t) (-(int) (uint8_t) ~x - 1);
}
static inline int16_t hamr_s16_of_bits(uint16_t x) {
  return x <= (uint16_t) INT16_MAX ? (int16_t) x : (int16_t) (-(int32_t) (uint16_t) ~x - 1);
}
static inline int32_t hamr_s32_of_bits(uint32_t x) {
  return x <= (uint32_t) INT32_MAX ? (int32_t) x : (int32_t) (-(int32_t) (uint32_t) ~x - 1);
}
static inline int64_t hamr_s64_of_bits(uint64_t x) {
  return x <= (uint64_t) INT64_MAX ? (int64_t) x : (int64_t) (-(int64_t) (uint64_t) ~x - 1);
}

/* arithmetic right shift of a 32/64-bit signed value, count already in range */
static inline int32_t hamr_asr32(int32_t x, uint32_t c) {
  return x >= 0 ? (int32_t) ((uint32_t) x >> c) : (int32_t) ~(int32_t) ((uint32_t) ~x >> c);
}
static inline int64_t hamr_asr64(int64_t x, uint64_t c) {
  return x >= 0 ? (int64_t) ((uint64_t) x >> c) : (int64_t) ~(int64_t) ((uint64_t) ~x >> c);
}

/* ---------------------------------------------------------------------------------------------
 * Unsigned fixed-width types: wrap at the width.  U8/U16 mask a shift count to 3/4 bits, U32 to
 * 5 bits, U64 to 6 bits (Z.scala U._8 .. U._64); both right shifts are logical; / and % are
 * unsigned and fail on a zero divisor.
 * ------------------------------------------------------------------------------------------- */

#define HAMR_DEF_UNSIGNED(N, T, W, CMASK)                                                         \
  static inline T hamr_##N##_add(T a, T b) { return (T) ((W) a + (W) b); }                         \
  static inline T hamr_##N##_sub(T a, T b) { return (T) ((W) a - (W) b); }                         \
  static inline T hamr_##N##_mul(T a, T b) { return (T) ((W) a * (W) b); }                         \
  static inline T hamr_##N##_neg(T a) { return (T) ((W) 0 - (W) a); }                             \
  static inline T hamr_##N##_not(T a) { return (T) ~(W) a; }                                       \
  static inline T hamr_##N##_and(T a, T b) { return (T) ((W) a & (W) b); }                         \
  static inline T hamr_##N##_or(T a, T b) { return (T) ((W) a | (W) b); }                          \
  static inline T hamr_##N##_xor(T a, T b) { return (T) ((W) a ^ (W) b); }                         \
  static inline T hamr_##N##_shl(T a, T b) { return (T) ((W) a << ((W) b & (W) (CMASK))); }        \
  static inline T hamr_##N##_shr(T a, T b) { return (T) ((W) a >> ((W) b & (W) (CMASK))); }        \
  static inline T hamr_##N##_ushr(T a, T b) { return (T) ((W) a >> ((W) b & (W) (CMASK))); }       \
  static inline bool hamr_##N##_div(T a, T b, T *r) {                                              \
    if (b == 0) return false;                                                                      \
    *r = (T) ((W) a / (W) b);                                                                      \
    return true;                                                                                   \
  }                                                                                                \
  static inline bool hamr_##N##_rem(T a, T b, T *r) {                                              \
    if (b == 0) return false;                                                                      \
    *r = (T) ((W) a % (W) b);                                                                      \
    return true;                                                                                   \
  }                                                                                                \
  static inline bool hamr_##N##_lt(T a, T b) { return a < b; }                                     \
  static inline bool hamr_##N##_le(T a, T b) { return a <= b; }                                    \
  static inline bool hamr_##N##_gt(T a, T b) { return a > b; }                                     \
  static inline bool hamr_##N##_ge(T a, T b) { return a >= b; }                                    \
  static inline bool hamr_##N##_eq(T a, T b) { return a == b; }

HAMR_DEF_UNSIGNED(u8, uint8_t, uint32_t, 7)
HAMR_DEF_UNSIGNED(u16, uint16_t, uint32_t, 15)
HAMR_DEF_UNSIGNED(u32, uint32_t, uint32_t, 31)
HAMR_DEF_UNSIGNED(u64, uint64_t, uint64_t, 63)

/* ---------------------------------------------------------------------------------------------
 * Signed fixed-width types: wrap at the width.  S8/S16/S32 shift as JVM ints (the value
 * sign-extended to 32 bits, the count masked to 5 bits) and then narrow, >>> included; S64 masks
 * the count to 6 bits.  / truncates and % takes the dividend's sign; MIN / -1 is MIN and
 * MIN % -1 is 0, as on the JVM; a zero divisor fails.
 * ------------------------------------------------------------------------------------------- */

#define HAMR_DEF_SIGNED_COMMON(N, T, UN, UT, MINV)                                                \
  static inline T hamr_##N##_add(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_add((UT) a, (UT) b)); } \
  static inline T hamr_##N##_sub(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_sub((UT) a, (UT) b)); } \
  static inline T hamr_##N##_mul(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_mul((UT) a, (UT) b)); } \
  static inline T hamr_##N##_neg(T a) { return hamr_##N##_of_bits(hamr_##UN##_neg((UT) a)); }       \
  static inline T hamr_##N##_not(T a) { return hamr_##N##_of_bits(hamr_##UN##_not((UT) a)); }       \
  static inline T hamr_##N##_and(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_and((UT) a, (UT) b)); } \
  static inline T hamr_##N##_or(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_or((UT) a, (UT) b)); }   \
  static inline T hamr_##N##_xor(T a, T b) { return hamr_##N##_of_bits(hamr_##UN##_xor((UT) a, (UT) b)); } \
  static inline bool hamr_##N##_div(T a, T b, T *r) {                                              \
    if (b == 0) return false;                                                                      \
    *r = (a == (MINV) && b == -1) ? (MINV) : (T) (a / b);                                          \
    return true;                                                                                   \
  }                                                                                                \
  static inline bool hamr_##N##_rem(T a, T b, T *r) {                                              \
    if (b == 0) return false;                                                                      \
    *r = (b == -1) ? (T) 0 : (T) (a % b);                                                          \
    return true;                                                                                   \
  }                                                                                                \
  static inline bool hamr_##N##_lt(T a, T b) { return a < b; }                                     \
  static inline bool hamr_##N##_le(T a, T b) { return a <= b; }                                    \
  static inline bool hamr_##N##_gt(T a, T b) { return a > b; }                                     \
  static inline bool hamr_##N##_ge(T a, T b) { return a >= b; }                                    \
  static inline bool hamr_##N##_eq(T a, T b) { return a == b; }

HAMR_DEF_SIGNED_COMMON(s8, int8_t, u8, uint8_t, INT8_MIN)
HAMR_DEF_SIGNED_COMMON(s16, int16_t, u16, uint16_t, INT16_MIN)
HAMR_DEF_SIGNED_COMMON(s32, int32_t, u32, uint32_t, INT32_MIN)
HAMR_DEF_SIGNED_COMMON(s64, int64_t, u64, uint64_t, INT64_MIN)

/* S8/S16/S32 shifts: JVM int shifts on the sign-extended value, then narrowed */
#define HAMR_DEF_SIGNED_SHIFT32(N, T, UT)                                                         \
  static inline T hamr_##N##_shl(T a, T b) {                                                       \
    return hamr_##N##_of_bits((UT) ((uint32_t) (int32_t) a << ((uint32_t) (int32_t) b & 31u)));     \
  }                                                                                                \
  static inline T hamr_##N##_shr(T a, T b) {                                                       \
    return hamr_##N##_of_bits((UT) (uint32_t) hamr_asr32((int32_t) a, (uint32_t) (int32_t) b & 31u)); \
  }                                                                                                \
  static inline T hamr_##N##_ushr(T a, T b) {                                                      \
    return hamr_##N##_of_bits((UT) ((uint32_t) (int32_t) a >> ((uint32_t) (int32_t) b & 31u)));     \
  }

HAMR_DEF_SIGNED_SHIFT32(s8, int8_t, uint8_t)
HAMR_DEF_SIGNED_SHIFT32(s16, int16_t, uint16_t)
HAMR_DEF_SIGNED_SHIFT32(s32, int32_t, uint32_t)

static inline int64_t hamr_s64_shl(int64_t a, int64_t b) {
  return hamr_s64_of_bits((uint64_t) a << ((uint64_t) b & 63u));
}
static inline int64_t hamr_s64_shr(int64_t a, int64_t b) {
  return hamr_asr64(a, (uint64_t) b & 63u);
}
static inline int64_t hamr_s64_ushr(int64_t a, int64_t b) {
  return hamr_s64_of_bits((uint64_t) a >> ((uint64_t) b & 63u));
}

/* ---------------------------------------------------------------------------------------------
 * C (Character): a 32-bit pattern operated on as a signed JVM int (C.scala).  + - ~ wrap;
 * comparisons are signed; both right shifts are logical; shift counts are masked to 5 bits.
 * ------------------------------------------------------------------------------------------- */

static inline uint32_t hamr_c_add(uint32_t a, uint32_t b) { return a + b; }
static inline uint32_t hamr_c_sub(uint32_t a, uint32_t b) { return a - b; }
static inline uint32_t hamr_c_not(uint32_t a) { return ~a; }
static inline uint32_t hamr_c_and(uint32_t a, uint32_t b) { return a & b; }
static inline uint32_t hamr_c_or(uint32_t a, uint32_t b) { return a | b; }
static inline uint32_t hamr_c_xor(uint32_t a, uint32_t b) { return a ^ b; }
static inline uint32_t hamr_c_shl(uint32_t a, uint32_t b) { return a << (b & 31u); }
static inline uint32_t hamr_c_shr(uint32_t a, uint32_t b) { return a >> (b & 31u); }
static inline uint32_t hamr_c_ushr(uint32_t a, uint32_t b) { return a >> (b & 31u); }
static inline bool hamr_c_lt(uint32_t a, uint32_t b) { return hamr_s32_of_bits(a) < hamr_s32_of_bits(b); }
static inline bool hamr_c_le(uint32_t a, uint32_t b) { return hamr_s32_of_bits(a) <= hamr_s32_of_bits(b); }
static inline bool hamr_c_gt(uint32_t a, uint32_t b) { return hamr_s32_of_bits(a) > hamr_s32_of_bits(b); }
static inline bool hamr_c_ge(uint32_t a, uint32_t b) { return hamr_s32_of_bits(a) >= hamr_s32_of_bits(b); }
static inline bool hamr_c_eq(uint32_t a, uint32_t b) { return a == b; }

/* ---------------------------------------------------------------------------------------------
 * Z: mathematical integers represented as int64_t; any result outside int64_t fails (where the
 * JVM's Z would grow).  / truncates, % takes the dividend's sign.
 * ------------------------------------------------------------------------------------------- */

#ifdef HAMR_GUMBOX_OVERFLOW_BUILTINS
static inline bool hamr_z_add(int64_t a, int64_t b, int64_t *r) { return !__builtin_add_overflow(a, b, r); }
static inline bool hamr_z_sub(int64_t a, int64_t b, int64_t *r) { return !__builtin_sub_overflow(a, b, r); }
static inline bool hamr_z_mul(int64_t a, int64_t b, int64_t *r) { return !__builtin_mul_overflow(a, b, r); }
#else
/* portable: every test is made before the signed operation, which then cannot overflow */
static inline bool hamr_z_add(int64_t a, int64_t b, int64_t *r) {
  if ((b > 0 && a > INT64_MAX - b) || (b < 0 && a < INT64_MIN - b)) return false;
  *r = a + b;
  return true;
}
static inline bool hamr_z_sub(int64_t a, int64_t b, int64_t *r) {
  if ((b < 0 && a > INT64_MAX + b) || (b > 0 && a < INT64_MIN + b)) return false;
  *r = a - b;
  return true;
}
static inline bool hamr_z_mul(int64_t a, int64_t b, int64_t *r) {
  if (a > 0) {
    if (b > 0 ? a > INT64_MAX / b : b < INT64_MIN / a) return false;
  } else if (a < 0) {
    /* a < 0: b > 0 gives a negative product, b < 0 a positive one (the quotients cannot overflow:
       neither divisor is -1 with dividend INT64_MIN, as b > 0 or INT64_MAX / b is taken) */
    if (b > 0 ? a < INT64_MIN / b : (b < 0 && a < INT64_MAX / b)) return false;
  }
  *r = a * b;
  return true;
}
#endif
static inline bool hamr_z_neg(int64_t a, int64_t *r) {
  if (a == INT64_MIN) return false;
  *r = -a;
  return true;
}
static inline bool hamr_z_div(int64_t a, int64_t b, int64_t *r) {
  if (b == 0 || (a == INT64_MIN && b == -1)) return false;
  *r = a / b;
  return true;
}
static inline bool hamr_z_rem(int64_t a, int64_t b, int64_t *r) {
  if (b == 0) return false;
  *r = (b == -1) ? 0 : a % b;
  return true;
}
static inline bool hamr_z_lt(int64_t a, int64_t b) { return a < b; }
static inline bool hamr_z_le(int64_t a, int64_t b) { return a <= b; }
static inline bool hamr_z_gt(int64_t a, int64_t b) { return a > b; }
static inline bool hamr_z_ge(int64_t a, int64_t b) { return a >= b; }
static inline bool hamr_z_eq(int64_t a, int64_t b) { return a == b; }

/* ---------------------------------------------------------------------------------------------
 * Non-wrapped integer types (@range types such as Z8 or N, non-wrapped @bits types such as U1..U7,
 * generated array-index types): int64_t with the type's bounds [lo, hi]; arithmetic is Z's, then
 * the result is range checked, so leaving the range fails as Slang's checked constructor does.
 * Bounds above INT64_MAX (N, N64) are limited to INT64_MAX by the Z rule.
 * ------------------------------------------------------------------------------------------- */

static inline bool hamr_nw_check(int64_t v, int64_t lo, int64_t hi, int64_t *r) {
  if (v < lo || v > hi) return false;
  *r = v;
  return true;
}
#define HAMR_DEF_NW_BIN(OP)                                                                       \
  static inline bool hamr_nw_##OP(int64_t a, int64_t b, int64_t lo, int64_t hi, int64_t *r) {     \
    int64_t v;                                                                                     \
    return hamr_z_##OP(a, b, &v) && hamr_nw_check(v, lo, hi, r);                                   \
  }
HAMR_DEF_NW_BIN(add)
HAMR_DEF_NW_BIN(sub)
HAMR_DEF_NW_BIN(mul)
HAMR_DEF_NW_BIN(div)
HAMR_DEF_NW_BIN(rem)
static inline bool hamr_nw_neg(int64_t a, int64_t lo, int64_t hi, int64_t *r) {
  int64_t v;
  return hamr_z_neg(a, &v) && hamr_nw_check(v, lo, hi, r);
}

/* ---------------------------------------------------------------------------------------------
 * F32 / F64: IEEE arithmetic (% is fmod, as JVM %); <, <=, >, >=, ===, =!= compare values;
 * == (Slang equals) compares raw bits.  Compile without value-changing float optimizations
 * (no -ffast-math, -ffp-contract=off).
 *
 * NaN results of arithmetic (+ - * / %) and of F32 to F64 widening are some NaN, with an
 * unspecified sign and payload (on some hardware a canonical NaN, on other a propagated one): which
 * NaN comes out depends on the hardware, on the compiler (operands of + and * may be swapped, and
 * constant operations are evaluated at compile time), and on the JVM's platform alike, as Java does
 * not specify it.  Negation, raw conversions and == on given values are exact bit operations.
 * ------------------------------------------------------------------------------------------- */

static inline uint32_t hamr_f32_bits(float x) { uint32_t u; memcpy(&u, &x, sizeof u); return u; }
static inline float hamr_f32_of_bits(uint32_t u) { float x; memcpy(&x, &u, sizeof x); return x; }
static inline uint64_t hamr_f64_bits(double x) { uint64_t u; memcpy(&u, &x, sizeof u); return u; }
static inline double hamr_f64_of_bits(uint64_t u) { double x; memcpy(&x, &u, sizeof x); return x; }
/* NaN tests on the bits (all exponent bits set, nonzero significand), whatever the float flags */
static inline bool hamr_f32_is_nan(float x) {
  return (hamr_f32_bits(x) & UINT32_C(0x7fffffff)) > UINT32_C(0x7f800000);
}
static inline bool hamr_f64_is_nan(double x) {
  return (hamr_f64_bits(x) & UINT64_C(0x7fffffffffffffff)) > UINT64_C(0x7ff0000000000000);
}

#define HAMR_DEF_FLOAT(N, T, BITS, FMOD)                                                          \
  static inline T hamr_##N##_add(T a, T b) { return a + b; }                                       \
  static inline T hamr_##N##_sub(T a, T b) { return a - b; }                                       \
  static inline T hamr_##N##_mul(T a, T b) { return a * b; }                                       \
  static inline T hamr_##N##_div(T a, T b) { return a / b; }                                       \
  static inline T hamr_##N##_rem(T a, T b) { return FMOD(a, b); }                                  \
  static inline T hamr_##N##_neg(T a) { return -a; }                                               \
  static inline bool hamr_##N##_lt(T a, T b) { return a < b; }                                     \
  static inline bool hamr_##N##_le(T a, T b) { return a <= b; }                                    \
  static inline bool hamr_##N##_gt(T a, T b) { return a > b; }                                     \
  static inline bool hamr_##N##_ge(T a, T b) { return a >= b; }                                    \
  static inline bool hamr_##N##_ieee_eq(T a, T b) { return a == b; }                               \
  static inline bool hamr_##N##_ieee_ne(T a, T b) { return a != b; }                               \
  static inline bool hamr_##N##_eq(T a, T b) { return BITS(a) == BITS(b); }

HAMR_DEF_FLOAT(f32, float, hamr_f32_bits, fmodf)
HAMR_DEF_FLOAT(f64, double, hamr_f64_bits, fmod)

/* ---------------------------------------------------------------------------------------------
 * Conversions (conversions/extension.scala), each as the runtime implements it:
 *   - range checked: the source's mathematical value must lie in the target's range;
 *   - raw: the source's bits reinterpreted at the same width (toRaw...);
 *   - to B: value != 0.
 * A source value is passed as its mathematical value: int64_t, or uint64_t for U64.
 * ------------------------------------------------------------------------------------------- */

static inline bool hamr_in_range_i64(int64_t v, int64_t lo, int64_t hi) { return lo <= v && v <= hi; }
static inline bool hamr_in_range_u64(uint64_t v, int64_t lo, int64_t hi) {
  return hi >= 0 && v <= (uint64_t) hi && (lo <= 0 || v >= (uint64_t) lo);
}

#define HAMR_DEF_CHECKED_TO(N, T, LO, HI)                                                         \
  static inline bool hamr_to_##N##_from_i64(int64_t v, T *r) {                                     \
    if (!hamr_in_range_i64(v, (int64_t) (LO), (int64_t) (HI))) return false;                     \
    *r = (T) v;                                                                                    \
    return true;                                                                                   \
  }                                                                                                \
  static inline bool hamr_to_##N##_from_u64(uint64_t v, T *r) {                                    \
    if (!hamr_in_range_u64(v, (int64_t) (LO), (int64_t) (HI))) return false;                     \
    *r = (T) v;                                                                                    \
    return true;                                                                                   \
  }

HAMR_DEF_CHECKED_TO(s8, int8_t, INT8_MIN, INT8_MAX)
HAMR_DEF_CHECKED_TO(s16, int16_t, INT16_MIN, INT16_MAX)
HAMR_DEF_CHECKED_TO(s32, int32_t, INT32_MIN, INT32_MAX)
HAMR_DEF_CHECKED_TO(s64, int64_t, INT64_MIN, INT64_MAX)
HAMR_DEF_CHECKED_TO(u8, uint8_t, 0, UINT8_MAX)
HAMR_DEF_CHECKED_TO(u16, uint16_t, 0, UINT16_MAX)
HAMR_DEF_CHECKED_TO(u32, uint32_t, 0, UINT32_MAX)

static inline bool hamr_to_u64_from_i64(int64_t v, uint64_t *r) {
  if (v < 0) return false;
  *r = (uint64_t) v;
  return true;
}
static inline bool hamr_to_u64_from_u64(uint64_t v, uint64_t *r) { *r = v; return true; }

/* Z and the non-wrapped types: the mathematical value, within [lo, hi] (Z itself: int64_t) */
static inline bool hamr_to_nw_from_i64(int64_t v, int64_t lo, int64_t hi, int64_t *r) {
  return hamr_nw_check(v, lo, hi, r);
}
static inline bool hamr_to_nw_from_u64(uint64_t v, int64_t lo, int64_t hi, int64_t *r) {
  if (v > (uint64_t) INT64_MAX) return false;
  return hamr_nw_check((int64_t) v, lo, hi, r);
}

/* to B from a float: Slang's `n != 0.0` is equals, so it compares raw bits: -0.0 and NaN are T */
static inline bool hamr_f32_to_b(float x) { return hamr_f32_bits(x) != UINT32_C(0); }
static inline bool hamr_f64_to_b(double x) { return hamr_f64_bits(x) != UINT64_C(0); }

/* unsigned integers to floats (round to nearest, as the JVM) and float widening (exact, except
   that a NaN result's bits are unspecified, as for arithmetic) */
static inline float hamr_u32_to_f32(uint32_t x) { return (float) x; }
static inline double hamr_u64_to_f64(uint64_t x) { return (double) x; }
static inline double hamr_f32_to_f64(float x) { return (double) x; }

/* ---------------------------------------------------------------------------------------------
 * UTF-8 validity, for the portable String (whose value must be valid UTF-8): well-formed
 * sequences only -- no overlong forms, no surrogates (U+D800..U+DFFF), nothing above U+10FFFF.
 * ------------------------------------------------------------------------------------------- */

static inline bool hamr_utf8_valid(const uint8_t *s, uint32_t len) {
  uint32_t i = 0;
  while (i < len) {
    uint8_t c = s[i];
    uint32_t n;
    uint32_t cp;
    if (c < 0x80u) { i++; continue; }
    else if (c >= 0xC2u && c <= 0xDFu) { n = 1; cp = c & 0x1Fu; }
    else if (c >= 0xE0u && c <= 0xEFu) { n = 2; cp = c & 0x0Fu; }
    else if (c >= 0xF0u && c <= 0xF4u) { n = 3; cp = c & 0x07u; }
    else return false;
    if (len - i <= n) return false;
    for (uint32_t k = 1; k <= n; k++) {
      uint8_t d = s[i + k];
      if ((d & 0xC0u) != 0x80u) return false;
      cp = (cp << 6) | (d & 0x3Fu);
    }
    if ((n == 2 && (cp < 0x800u || (cp >= 0xD800u && cp <= 0xDFFFu))) || (n == 3 && (cp < 0x10000u || cp > 0x10FFFFu)))
      return false;
    i += n + 1;
  }
  return true;
}

/* ---------------------------------------------------------------------------------------------
 * Evaluation status of generated GUMBOX functions.  Every generated function returns true with its
 * value, or false having recorded why in `error` (one of HAMR_GX_ERR_*) and where in `site` (a
 * generated site number, listed in the generated code's comments).  `nan_site` is the first NaN
 * observation site that saw a NaN (-1 if none): its verdict may differ from the JVM's, where the
 * NaN's bits are unspecified (a computed NaN) or may be quieted (a signalling one).
 *   DIV_BY_ZERO       an integer / or % by zero
 *   Z_LIMIT           a value Slang has but the C core cannot hold (a Z or non-wrapped value
 *                     outside int64_t)
 *   TYPE_RANGE        a non-wrapped result outside its type
 *   CONVERSION_RANGE  a checked conversion's argument outside the target type
 *   INDEX_RANGE       an array index outside the array
 *   ABSENT_EVENT      an event-data port's payload read when no event arrived
 *   INVALID_INPUT     a predicate's input outside its type (an enum out of range, an invalid
 *                     String): a C caller's error, which Slang values cannot have
 * ------------------------------------------------------------------------------------------- */

enum {
  HAMR_GX_OK = 0,
  HAMR_GX_ERR_DIV_BY_ZERO = 1,
  HAMR_GX_ERR_Z_LIMIT = 2,
  HAMR_GX_ERR_TYPE_RANGE = 3,
  HAMR_GX_ERR_CONVERSION_RANGE = 4,
  HAMR_GX_ERR_INDEX_RANGE = 5,
  HAMR_GX_ERR_ABSENT_EVENT = 6,
  HAMR_GX_ERR_INVALID_INPUT = 7
};

typedef struct hamr_gx_ctx {
  uint32_t error;
  uint32_t site;
  int32_t nan_site;
} hamr_gx_ctx;

static inline void hamr_gx_init(hamr_gx_ctx *cx) {
  cx->error = HAMR_GX_OK;
  cx->site = 0;
  cx->nan_site = -1;
}

static inline bool hamr_gx_fail(hamr_gx_ctx *cx, uint32_t error, uint32_t site) {
  cx->error = error;
  cx->site = site;
  return false;
}

static inline void hamr_gx_nan(hamr_gx_ctx *cx, int32_t site, bool saw) {
  if (saw && cx->nan_site < 0) cx->nan_site = site;
}

/* ---------------------------------------------------------------------------------------------
 * A predicate's result.  `clause` identifies a GUMBO clause (a generated constant); `site` is a
 * site number of the file that defines the clause, which may lie in a GUMBO function the clause
 * calls.
 *   holds       the verdict, when error is HAMR_GX_OK
 *   clause      the first false clause, or the clause whose evaluation failed; NULL if it holds
 *               (and for INVALID_INPUT, whose site is the invalid parameter's 1-based position,
 *               an event's presence flag and payload counting as one parameter)
 *   nan_clause  the first clause, in evaluation order, with a NaN observation at nan_site (-1: none)
 * ------------------------------------------------------------------------------------------- */

/* A site of a generated file: an error site (`kind` one of the HAMR_GX_ERR_* names without the
 * prefix, e.g. "DIV_BY_ZERO") or a NaN observation site (`kind` "NAN"), with its source position
 * (`file` is the model file's name, without its directory; line and column 0 if unknown) and what
 * fails or is observed there. */
typedef struct hamr_gx_site {
  uint32_t id;
  const char *kind;
  const char *file;
  uint32_t line;
  uint32_t column;
  const char *what;
} hamr_gx_site;

typedef struct hamr_gx_clause {
  const char *owner;                /* the thread's or the datatype's name */
  const char *kind;                 /* e.g. "compute assume", "invariant" */
  const char *id;                   /* the clause's id */
  const hamr_gx_site *sites;        /* the error sites of the clause's file */
  uint32_t n_sites;
  const hamr_gx_site *nan_sites;    /* the NaN observation sites of the clause's file */
  uint32_t n_nan_sites;
} hamr_gx_clause;

static inline const hamr_gx_site *hamr_gx_find_site(const hamr_gx_site *ss, uint32_t n, uint32_t id) {
  for (uint32_t i = 0; i < n; i++) {
    if (ss[i].id == id) {
      return &ss[i];
    }
  }
  return NULL;
}

/* where a result's error happened: its site in the failing clause's file (NULL if unknown, or
 * for INVALID_INPUT, which has no clause) */
static inline const hamr_gx_site *hamr_gx_error_site(const hamr_gx_clause *c, uint32_t site) {
  return c != NULL ? hamr_gx_find_site(c->sites, c->n_sites, site) : NULL;
}

/* where a result's first NaN observation happened (NULL if none or unknown) */
static inline const hamr_gx_site *hamr_gx_nan_observation(const hamr_gx_clause *c, int32_t site) {
  return c != NULL && site >= 0 ? hamr_gx_find_site(c->nan_sites, c->n_nan_sites, (uint32_t) site) : NULL;
}

typedef struct hamr_gx_result {
  bool holds;
  uint32_t error;
  const hamr_gx_clause *clause;
  uint32_t site;
  const hamr_gx_clause *nan_clause;
  int32_t nan_site;
} hamr_gx_result;

static inline hamr_gx_result hamr_gx_holds(void) {
  hamr_gx_result r;
  r.holds = true;
  r.error = HAMR_GX_OK;
  r.clause = NULL;
  r.site = 0;
  r.nan_clause = NULL;
  r.nan_site = -1;
  return r;
}

/* a clause's result: `ok` is its evaluation's success, `v` its value */
static inline hamr_gx_result hamr_gx_clause_result(const hamr_gx_ctx *cx, bool ok, bool v, const hamr_gx_clause *c) {
  hamr_gx_result r = hamr_gx_holds();
  if (!ok) {
    r.holds = false;
    r.error = cx->error;
    r.clause = c;
    r.site = cx->site;
  } else if (!v) {
    r.holds = false;
    r.clause = c;
  }
  if (cx->nan_site >= 0) {
    r.nan_clause = c;
    r.nan_site = cx->nan_site;
  }
  return r;
}

/* an invalid input: the parameter's 1-based position */
static inline hamr_gx_result hamr_gx_invalid(uint32_t param) {
  hamr_gx_result r = hamr_gx_holds();
  r.holds = false;
  r.error = HAMR_GX_ERR_INVALID_INPUT;
  r.site = param;
  return r;
}

/* Combines the next constituent of an aggregate (evaluated in order) into r: an error becomes the
 * result (keeping an earlier NaN observation), and false is returned, so the aggregate stops there;
 * otherwise the first false clause and the first NaN observation are kept. */
static inline bool hamr_gx_and(hamr_gx_result *r, hamr_gx_result next) {
  if (next.error != HAMR_GX_OK) {
    if (r->nan_site >= 0) {
      next.nan_clause = r->nan_clause;
      next.nan_site = r->nan_site;
    }
    *r = next;
    return false;
  }
  if (r->nan_site < 0 && next.nan_site >= 0) {
    r->nan_clause = next.nan_clause;
    r->nan_site = next.nan_site;
  }
  if (r->holds && !next.holds) {
    r->holds = false;
    r->clause = next.clause;
  }
  return true;
}

/* a signalling NaN: a NaN whose quiet bit (the significand's top bit) is clear */
static inline bool hamr_f32_is_snan(float x) {
  return hamr_f32_is_nan(x) && (hamr_f32_bits(x) & UINT32_C(0x00400000)) == 0;
}
static inline bool hamr_f64_is_snan(double x) {
  return hamr_f64_is_nan(x) && (hamr_f64_bits(x) & UINT64_C(0x0008000000000000)) == 0;
}

#endif /* HAMR_GUMBOX_RT_H */
