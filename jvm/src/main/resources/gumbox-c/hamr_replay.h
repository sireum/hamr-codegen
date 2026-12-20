/* The replay envelope (CppPythonTestingAndMonitoring-design.md, section 3, "Replay"): a record of the
 * containers one predicate of one thread was evaluated on, in any codec, with the rawBits sidecar, bound
 * to the thread, the predicate and the containers' schemas so that it cannot be replayed against
 * another contract. Version 1, written as (whitespace is free between tokens; keys in this order):
 *
 *   { "envelope" : 1,
 *     "codec" : { "id" : "sergen-json", "version" : 1, "annotations" : { "pre" : "<hash>", "post" : "<hash>" } },
 *     "thread" : "top_impl_Instance.cp.t", "predicate" : "CEP-Post",
 *     "schema" : { "pre" : "<pre root hash>", "post" : "<post root hash>" },
 *     "pre" : <payload>, "post" : <payload>,
 *     "rawBits" : { "pre:api_f" : "0x7fc00001" } }
 *
 * - The predicate (CEP-Pre, CEP-Post, IEP-Post) says which containers the record holds: CEP-Pre pre,
 *   CEP-Post pre and post, IEP-Post post; "annotations" and "schema" name exactly those; "annotations"
 *   is null for a codec without annotation hashes.
 * - A payload is embedded by the codec's wire kind: HAMR_WIRE_JSON as the JSON value itself,
 *   HAMR_WIRE_TEXT as a JSON string of the text, HAMR_WIRE_BINARY as a base64 string (RFC 4648, padded).
 * - "rawBits" (hamr_rawbits.h) is always there, {} when empty; keys are pre: or post: and a value path,
 *   pre's entries first, each root's in walk order.
 * - Header strings (ids, hashes, the thread, the predicate, sidecar keys and bits) are printable ASCII
 *   without escapes.
 * - Reading checks, before any payload is decoded: the envelope version, the codec's id and version,
 *   each annotation hash, the thread, the predicate and each root hash against the replaying thread's
 *   descriptors and the codec; then decodes each payload, reads the sidecar against the decoded values
 *   and applies it. Any failure is an error and the containers are then unspecified: a rejected record
 *   never reaches a predicate.
 * - No allocation: the caller gives scratch space (payloads of TEXT and BINARY codecs are unescaped or
 *   decoded into it) and the sidecar's storage. */
#ifndef HAMR_REPLAY_H
#define HAMR_REPLAY_H

#include "hamr_codec.h"
#include "hamr_rawbits.h"

#ifdef __cplusplus
extern "C" {
#endif

#define HAMR_ENVELOPE_VERSION 1u

/* the predicates a record replays */
#define HAMR_PRED_CEP_PRE 1u   /* "CEP-Pre": pre */
#define HAMR_PRED_CEP_POST 2u  /* "CEP-Post": pre and post */
#define HAMR_PRED_IEP_POST 3u  /* "IEP-Post": post */

/* a predicate's name in the envelope, or NULL */
const char *hamr_replay_predicate_name(uint32_t predicate);

/* whether a predicate needs the pre- / post-state container */
bool hamr_replay_needs_pre(uint32_t predicate);
bool hamr_replay_needs_post(uint32_t predicate);

/* A thread's containers for a predicate: the descriptors (pre_desc NULL when the predicate needs no pre,
 * post_desc likewise) and the values (read from by the writer, written to by the reader). */
typedef struct hamr_replay_roots {
  const hamr_desc *pre_desc;
  void *pre;
  const hamr_desc *post_desc;
  void *post;
} hamr_replay_roots;

/* Writes an envelope of the codec's payloads of the containers for the predicate. entries[0..cap) is the
 * sidecar's storage (max(hamr_rawbits_max(pre), hamr_rawbits_max(post)) entries suffice).
 * HAMR_CODEC_ERR_ENVELOPE if the roots do not fit the predicate (a container or its value missing or
 * extra, not a container of its role, two threads), the codec's wire kind is unknown or it lacks a
 * container's annotation hash; HAMR_CODEC_ERR_FULL if the writer is full or the sidecar's storage too
 * small (err->path then names the entry); a payload's error otherwise (err->path prefixed pre: or post:).
 * On an error, discard what was written (it may end in the middle of a payload). */
hamr_codec_status hamr_envelope_write(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots,
                                      hamr_rawbits_entry *entries, size_t cap, hamr_writer *out, hamr_codec_error *err);

/* The longest envelope hamr_envelope_write can write for these descriptors (an upper bound; 0 if it does
 * not fit size_t, or the codec cannot encode one of them, or the roots do not fit the predicate: the value
 * pointers must be set, though only the descriptors are used). */
size_t hamr_envelope_max_size(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots);

/* Reads an envelope in[0..len) into the roots' values, for the predicate (0: whichever the record names,
 * reported in *predicate_out, which may be NULL), checking it against the codec and the roots'
 * descriptors as described above. scratch[0..scratch_cap) holds a TEXT or BINARY payload while it is
 * decoded (the codec's max_size of each root suffices; NULL for a JSON codec); entries[0..cap) the
 * sidecar (hamr_rawbits_max(pre) + hamr_rawbits_max(post) entries suffice); *n_raw_bits, if not NULL,
 * the number of sidecar entries (a record with any is not exact on a reader without the capabilities).
 * HAMR_CODEC_ERR_ENVELOPE for the envelope's own errors (err->offset in the envelope, at the offending
 * token); HAMR_CODEC_ERR_FULL if the scratch space or the sidecar's storage is too small (the caller's,
 * not the record's); a payload's or the sidecar's error otherwise (err->path prefixed pre: or post:; err->offset in the envelope for a
 * JSON payload, at the payload's string for others). */
hamr_codec_status hamr_envelope_read(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots, const uint8_t *in,
                                     size_t len, uint8_t *scratch, size_t scratch_cap, hamr_rawbits_entry *entries, size_t cap,
                                     uint32_t *predicate_out, size_t *n_raw_bits, hamr_codec_error *err);

#ifdef __cplusplus
}
#endif

#endif /* HAMR_REPLAY_H */
