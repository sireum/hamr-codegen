/* The rawBits sidecar (CppPythonTestingAndMonitoring-design.md, section 3, "Replay"): the exact bits of
 * the values a codec cannot hold, recorded beside its payload so that a replay is exact whatever the
 * format. It walks the descriptors only (hamr_desc.h), so it serves every backend.
 *
 * - Which values: a NaN other than the canonical one (0x7fc00000, 0x7ff8000000000000) under a codec
 *   without HAMR_CAP_NAN_BITS, and a Character above U+10FFFF under one without HAMR_CAP_ANY_CHAR.
 *   Such a codec writes a placeholder instead (the canonical NaN, U+FFFD), so the decoded value holds
 *   the placeholder and the sidecar the bits.
 * - Value paths name an entry: field names and [index] from the root (api_rec.vals[3]; a root array's
 *   path starts with [i]); an option's value is transparent (api_er.f), and only present values are
 *   walked. The replay envelope prefixes the container (pre: or post:).
 * - Entries follow the descriptor walk (fields in order, elements by index), so a record is
 *   reproducible; reading requires that order, which also rules out duplicates.
 * - Bits are applied with memcpy, never through a float.
 * - No allocation: the caller gives the entries' storage (hamr_rawbits_max entries suffice).
 * - Not an integrity check: deleting an entry leaves a valid placeholder, which replays as the
 *   canonical value. */
#ifndef HAMR_RAWBITS_H
#define HAMR_RAWBITS_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#include "hamr_codec.h"
#include "hamr_desc.h"

#ifdef __cplusplus
extern "C" {
#endif

/* the canonical NaNs (what the JVM reads back) and the Character placeholder */
#define HAMR_RAWBITS_F32_NAN 0x7fc00000u
#define HAMR_RAWBITS_F64_NAN 0x7ff8000000000000u
#define HAMR_RAWBITS_CHAR_PLACEHOLDER 0xFFFDu

/* the bits' text: "0x" and 8 (F32, Character) or 16 (F64) lower-case hex digits, NUL-terminated */
#define HAMR_RAWBITS_HEX_BUF 19

/* an entry: a value's bits, where it is, and its index among the root's F32, F64 and Character values
 * in walk order (absent options' values counted too, so the index depends on the descriptor only) */
typedef struct hamr_rawbits_entry {
  uint32_t ordinal;
  uint32_t offset;  /* the value's byte offset in the root value */
  uint32_t kind;    /* HAMR_K_F32, HAMR_K_F64 or HAMR_K_CHAR */
  uint64_t bits;    /* the raw bits (F32 and Character: the low 32) */
} hamr_rawbits_entry;

/* a sidecar: n entries in caller-given storage of cap entries */
typedef struct hamr_rawbits {
  hamr_rawbits_entry *entries;
  size_t cap;
  size_t n;
} hamr_rawbits;

/* an empty sidecar over storage[0..cap) */
void hamr_rawbits_init(hamr_rawbits *s, hamr_rawbits_entry *storage, size_t cap);

/* the number of F32, F64 and Character values of d: no sidecar of a value of d has more entries (an entry
 * takes sizeof(hamr_rawbits_entry) bytes; with less storage, collect and add are ERR_FULL) */
uint32_t hamr_rawbits_max(const hamr_desc *d);

/* For sizing a sidecar's text: the longest value path of an F32, F64 or Character value of d, and the
 * sum of all their paths' lengths (SIZE_MAX if it does not fit size_t). With hamr_rawbits_max and the hex
 * widths (at most 18), a writer bounds its text exactly. */
size_t hamr_rawbits_path_max(const hamr_desc *d);
size_t hamr_rawbits_paths_size(const hamr_desc *d);

/* whether a value of kind with these bits needs an entry under a codec's capabilities */
bool hamr_rawbits_needed(uint32_t caps, uint32_t kind, uint64_t bits);

/* Records the entries a value of d needs under caps, in walk order, replacing s's. HAMR_CODEC_ERR_FULL
 * if s is too small (err->path: the first value that did not fit). */
hamr_codec_status hamr_rawbits_collect(uint32_t caps, const hamr_desc *d, const void *value, hamr_rawbits *s,
                                       hamr_codec_error *err);

/* Reads an entry (a path and its bits' text, neither NUL-terminated) for the decoded value of d under
 * caps and appends it to s. err->offset is 0 (a reader of the sidecar's text sets it). HAMR_CODEC_ERR_RAWBITS,
 * with err->path the path as given (truncated), if:
 * the path is malformed or names no F32, F64 or Character value of d (a missing field, an index out of
 * range, an absent option's value, another kind); the entry does not follow s's last one in walk order
 * (a duplicate or out of order); the bits' text is malformed or of the wrong width; the codec holds
 * values of the kind itself (a capability); the bits are ones the codec holds itself (not a NaN, the
 * canonical NaN, a Unicode code point); the decoded value is not the placeholder. HAMR_CODEC_ERR_FULL
 * if s is full. */
hamr_codec_status hamr_rawbits_add(uint32_t caps, const hamr_desc *d, const void *value, const char *path,
                                   size_t path_len, const char *hex, size_t hex_len, hamr_rawbits *s,
                                   hamr_codec_error *err);

/* Writes each entry's bits into the value of d (memcpy). The entries must come from
 * hamr_rawbits_collect or hamr_rawbits_add over d; HAMR_CODEC_ERR_RAWBITS if one lies outside d. */
hamr_codec_status hamr_rawbits_apply(const hamr_desc *d, void *value, const hamr_rawbits *s, hamr_codec_error *err);

/* An entry's value path in d, written NUL-terminated to buf[0..cap); false if the offset is no F32,
 * F64 or Character value of d, if a field on the way has a name that is empty or holds '.' or '[' (it
 * would not read back), or if the path does not fit (buf then holds as much of its beginning as fits). *len: its
 * length. */
bool hamr_rawbits_path(const hamr_desc *d, const hamr_rawbits_entry *e, char *buf, size_t cap, size_t *len);

/* An entry's bits' text into buf[HAMR_RAWBITS_HEX_BUF]; its length (10 or 18). */
size_t hamr_rawbits_hex(const hamr_rawbits_entry *e, char *buf);

#ifdef __cplusplus
}
#endif

#endif /* HAMR_RAWBITS_H */
