/* HAMR's codec interface: encoding and decoding values described by hamr_desc.h, with one backend
 * per serialization format (CppPythonTestingAndMonitoring-design.md, section 3, "Replay"). The
 * first backend is sergen's JSON (hamr_codec_sergen_json.h).
 *
 * - encode writes through a hamr_writer; a full writer is an error, never a truncation. It reads an
 *   option's presence first and never reads an absent value. A backend without HAMR_CAP_NAN_BITS
 *   writes the canonical NaN for every NaN, one without HAMR_CAP_ANY_CHAR writes U+FFFD for a
 *   Character outside Unicode; the real bits are recorded separately (the rawBits sidecar).
 * - decode reads exactly len bytes from in (no NUL terminator is needed, none is read past). It
 *   checks type validity only (integer and enum ranges, String capacity and UTF-8, tags, fields,
 *   array lengths), not datatype invariants. It zeroes absent values and String bytes past the
 *   length. With allow_trailing, input may follow the value and *consumed says where it ended;
 *   otherwise only whitespace the format allows may. On an error the value's contents are
 *   unspecified.
 * - max_size is the exact worst-case size of a value of a descriptor (0: the backend cannot
 *   encode the descriptor, or the size does not fit size_t, as on a 32-bit target with a huge
 *   String capacity).
 * - On an encode error, discard what was written; with a writer of max_size bytes, an error is
 *   always the value's, never HAMR_CODEC_ERR_FULL.
 * - err may be NULL (no details); consumed may be NULL when allow_trailing is false.
 * - Framing with allow_trailing is safe for objects (containers, records, arrays, enums); a top-level
 *   scalar followed directly by more digits reads them as its own (12 then 34 is 1234). */
#ifndef HAMR_CODEC_H
#define HAMR_CODEC_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#include "hamr_desc.h"

#ifdef __cplusplus
extern "C" {
#endif

/* capabilities */
#define HAMR_CAP_NAN_BITS 1u   /* every NaN's bits survive */
#define HAMR_CAP_ANY_CHAR 2u   /* every Character value survives, Unicode or not */
#define HAMR_CAP_NO_ALLOC 4u   /* never allocates once hamr_codec_init() has run */

/* wire kinds: how the replay envelope embeds a payload */
#define HAMR_WIRE_JSON 1u      /* a JSON value, embedded as is */
#define HAMR_WIRE_TEXT 2u      /* text, embedded as a JSON string */
#define HAMR_WIRE_BINARY 3u    /* bytes, embedded as a base64 string */

/* status */
typedef uint32_t hamr_codec_status;
#define HAMR_CODEC_OK 0u
#define HAMR_CODEC_ERR_SYNTAX 1u       /* malformed input */
#define HAMR_CODEC_ERR_TAG 2u          /* a wrong or missing type tag */
#define HAMR_CODEC_ERR_FIELD 3u        /* a missing, extra or out-of-order field */
#define HAMR_CODEC_ERR_RANGE 4u        /* an integer or enum outside its type */
#define HAMR_CODEC_ERR_STRING 5u       /* over capacity, invalid UTF-8, a bad escape or Character */
#define HAMR_CODEC_ERR_LENGTH 6u       /* an array of the wrong length */
#define HAMR_CODEC_ERR_TRAILING 7u     /* input after the value */
#define HAMR_CODEC_ERR_FULL 8u         /* the writer is full */
#define HAMR_CODEC_ERR_DEPTH 9u        /* (reserved: the backends walk the descriptors, so deeper input
                                        * is a syntax, tag or field error) */
#define HAMR_CODEC_ERR_UNSUPPORTED 10u /* a value or descriptor the backend cannot handle */
#define HAMR_CODEC_ERR_RAWBITS 11u     /* a rawBits sidecar entry that is not valid (hamr_rawbits.h) */
#define HAMR_CODEC_ERR_ENVELOPE 12u    /* a replay envelope that is malformed or binds another thread, predicate,
                                        * schema or codec (hamr_replay.h) */

#define HAMR_CODEC_PATH_MAX 256

/* an error: its kind, the input's byte offset (decode), the value path within the value encoded or
 * decoded (api_r.f[2]; truncated to fit; the replay envelope prefixes pre: or post:) and a static
 * message */
typedef struct hamr_codec_error {
  hamr_codec_status kind;
  size_t offset;
  char path[HAMR_CODEC_PATH_MAX];
  const char *message;
} hamr_codec_error;

/* A writer: write(ctx, bytes, n) appends n bytes, or returns false if it cannot (nothing written). */
typedef struct hamr_writer {
  bool (*write)(void *ctx, const uint8_t *bytes, size_t n);
  void *ctx;
} hamr_writer;

/* a writer into a fixed buffer */
typedef struct hamr_buffer_writer {
  uint8_t *buf;
  size_t cap;
  size_t len;
} hamr_buffer_writer;

/* a writer appending to b, which starts empty over buf[0..cap) */
hamr_writer hamr_buffer_writer_init(hamr_buffer_writer *b, uint8_t *buf, size_t cap);

typedef struct hamr_codec hamr_codec;

/* A codec: a backend with its per-model annotations and its options. */
struct hamr_codec {
  const char *id;                     /* e.g. "sergen-json" */
  uint32_t version;                   /* the wire format's version */
  uint32_t caps;                      /* HAMR_CAP_* */
  uint32_t wire;                      /* HAMR_WIRE_* */
  const void *annotations;            /* the backend's generated table for this model, or NULL */
  const char *const *annotations_hashes; /* by descriptor id: a container's annotation hash (hex) over
                                          * the annotations its value uses, else NULL; NULL if none */
  uint32_t n_annotations_hashes;      /* the table's length (descriptor ids at or past it have none) */
  const void *options;                /* backend options, or NULL */
  hamr_codec_status (*encode)(const hamr_codec *c, const hamr_desc *d, const void *value,
                              hamr_writer *out, hamr_codec_error *err);
  hamr_codec_status (*decode)(const hamr_codec *c, const hamr_desc *d, const uint8_t *in, size_t len,
                              bool allow_trailing, size_t *consumed, void *value, hamr_codec_error *err);
  size_t (*max_size)(const hamr_codec *c, const hamr_desc *d);
};

/* The float seam, for backends: a finite float's text, exact on reading back (9 / 17 significant
 * digits: not the shortest, 0.1f is 0.100000001), in the C locale's syntax
 * ([-]digits[.digits][e[+-]digits]) whatever the process's locale, written NUL-terminated into
 * buf[HAMR_FMT_BUF]; its length, at most HAMR_FMT_F32_MAX / HAMR_FMT_F64_MAX, or 0 if formatting
 * failed. Exactness needs a correctly rounding printf/strtod (glibc, musl, macOS, UCRT; newlib-nano
 * needs _printf_float). A platform without snprintf replaces these two, keeping the bounds and the
 * readers' grammar. */
#define HAMR_FMT_BUF 32
#define HAMR_FMT_F32_MAX 15
#define HAMR_FMT_F64_MAX 24
size_t hamr_fmt_f32(float x, char *buf);
size_t hamr_fmt_f64(double x, char *buf);

/* The float seam's reader: a NUL-terminated token of the grammar
 * -?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)? (lexed by the backend: no hex, inf, nan, sign
 * or space reaches libc), at most HAMR_PARSE_BUF - 1 characters (a longer or empty token: false),
 * read as the correctly rounded value in the C locale's syntax whatever the process's locale
 * (strtof_l/strtod_l with a C locale where the C library has them; elsewhere, or with
 * HAMR_CODEC_NO_STRTOD_L, the locale's decimal point substituted, which is not thread-safe if
 * another thread changes the locale meanwhile). ERANGE is not an error (0, a subnormal or an
 * infinity results), and errno is left unchanged; false if the C library does not read the whole
 * token. */
#define HAMR_PARSE_BUF 64
bool hamr_parse_f32(const char *tok, float *x);
bool hamr_parse_f64(const char *tok, double *x);

/* Prepares the codec runtime once (the float reader's C locale, an allocation of the C library's):
 * thread-safe and idempotent. Call it before a phase that must not allocate (HAMR_CAP_NO_ALLOC holds
 * from then on); without it the first float read does it, also thread-safely. */
void hamr_codec_init(void);

static inline hamr_codec_status hamr_codec_encode(const hamr_codec *c, const hamr_desc *d, const void *value,
                                                  hamr_writer *out, hamr_codec_error *err) {
  return c->encode(c, d, value, out, err);
}

static inline hamr_codec_status hamr_codec_decode(const hamr_codec *c, const hamr_desc *d, const uint8_t *in,
                                                  size_t len, bool allow_trailing, size_t *consumed, void *value,
                                                  hamr_codec_error *err) {
  return c->decode(c, d, in, len, allow_trailing, consumed, value, err);
}

static inline size_t hamr_codec_max_size(const hamr_codec *c, const hamr_desc *d) {
  return c->max_size(c, d);
}

#ifdef __cplusplus
}
#endif

#endif /* HAMR_CODEC_H */
