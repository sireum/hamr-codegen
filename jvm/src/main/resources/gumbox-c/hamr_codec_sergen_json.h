/* The sergen JSON backend of HAMR's codec (hamr_codec.h): the container JSON that arsit's
 * sergen-generated JSON.scala prints and parses, written exactly and read with a strict grammar
 * (CppPythonTestingAndMonitoring-design.md, section 3, "Replay").
 *
 * Its per-model annotations are the sergen type tags, generated in hamr_gumbox_sergen_json.{h,c}:
 * tags[id] is the tag of descriptor id (relative to sergen's -p package), or NULL for a built-in
 * type; root_hashes[id] is a container's hash over the tags its value uses, else NULL.
 * Capabilities: HAMR_CAP_NO_ALLOC only (every NaN prints as NaN, a Character outside Unicode as
 * U+FFFD; their bits go to the rawBits sidecar). */
#ifndef HAMR_CODEC_SERGEN_JSON_H
#define HAMR_CODEC_SERGEN_JSON_H

#include "hamr_codec.h"

#ifdef __cplusplus
extern "C" {
#endif

#define HAMR_SERGEN_JSON_ID "sergen-json"
#define HAMR_SERGEN_JSON_VERSION 1u

/* a model's sergen tags, indexed by descriptor id */
typedef struct hamr_sergen_json_annotations {
  uint32_t n;
  const char *const *tags;
  const char *const *root_hashes;
} hamr_sergen_json_annotations;

/* the writer's layout: sergen's compact text (renderCompact) or pretty text (render, with \n) */
typedef struct hamr_sergen_json_options {
  bool pretty;
} hamr_sergen_json_options;

/* the codec over a model's annotations; options may be NULL (compact) */
hamr_codec hamr_sergen_json_codec(const hamr_sergen_json_annotations *a, const hamr_sergen_json_options *o);

#ifdef __cplusplus
}
#endif

#endif /* HAMR_CODEC_SERGEN_JSON_H */
