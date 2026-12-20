/* HAMR's value descriptors: a format-neutral description of the C GUMBOX's portable types and
 * per-thread containers, which every codec backend walks (CppPythonTestingAndMonitoring-design.md,
 * section 3, "Replay"). The generator emits one table per model (hamr_gumbox_desc.{h,c}).
 *
 * A descriptor gives a value's kind, its C layout (size, and offsets within it) and its Slang names
 * (qualified type name, field names, enum element names). It carries no format facts: a backend's
 * own per-model facts (tags, ids) are a parallel table indexed by the descriptor's id.
 *
 * Options (event ports) are described per field, not per type: a container field that is an option
 * holds both its presence flag's offset and its value's offset, each relative to the container. A
 * pure event's value is HAMR_K_EMPTY with no storage. */
#ifndef HAMR_DESC_H
#define HAMR_DESC_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* a descriptor's kind */
#define HAMR_K_BOOL 1u      /* bool */
#define HAMR_K_CHAR 2u      /* uint32_t: any value; a Unicode code point when the model's is */
#define HAMR_K_S8 3u
#define HAMR_K_S16 4u
#define HAMR_K_S32 5u
#define HAMR_K_S64 6u
#define HAMR_K_U8 7u
#define HAMR_K_U16 8u
#define HAMR_K_U32 9u
#define HAMR_K_U64 10u
#define HAMR_K_F32 11u
#define HAMR_K_F64 12u
#define HAMR_K_STRING 13u   /* hamr_String: uint32_t len at offset 0, bytes at bytes_offset */
#define HAMR_K_ENUM 14u     /* uint32_t, below n_names */
#define HAMR_K_RECORD 15u   /* fields, in the model's order */
#define HAMR_K_ARRAY 16u    /* length elements of elem, from elems_offset */
#define HAMR_K_EMPTY 17u    /* art.Empty: a pure event's value; no storage */
#define HAMR_K_CONTAINER 18u /* a thread's pre- or post-state container: fields in arsit's order */

/* a container's role */
#define HAMR_ROLE_NONE 0u   /* not a container */
#define HAMR_ROLE_PRE 1u    /* the pre-state container: incoming ports, pre-state values */
#define HAMR_ROLE_POST 2u   /* the post-state container: outgoing ports, post-state values */

/* a compile-time check, in C11 and C++17 (the generated tables check that every size fits uint32_t) */
#ifdef __cplusplus
#define HAMR_DESC_STATIC_ASSERT(c, m) static_assert(c, m)
#else
#define HAMR_DESC_STATIC_ASSERT(c, m) _Static_assert(c, m)
#endif

/* an offset of nothing: a pure event's value, a field that is not an option's presence */
#define HAMR_DESC_NO_STORAGE UINT32_MAX

typedef struct hamr_desc hamr_desc;

/* A field of a record or container: its Slang name (api_x, In_s, s, or a record field's), its
 * value's descriptor, and its value's offset in the enclosing value. An option (an event port)
 * also has its bool presence flag's offset; otherwise present_offset is HAMR_DESC_NO_STORAGE. */
typedef struct hamr_field {
  const char *name;
  const hamr_desc *type;
  uint32_t offset;
  uint32_t present_offset;
} hamr_field;

/* A descriptor. Members a kind does not use are 0 or NULL. */
struct hamr_desc {
  uint32_t id;                /* its index in the model's table: backends' annotations use it */
  uint32_t kind;              /* HAMR_K_* */
  const char *name;           /* the model's qualified type name, "Empty", or the container's */
  uint32_t size;              /* sizeof its C type (0 for HAMR_K_EMPTY) */
  uint32_t n_fields;          /* record, container */
  const hamr_field *fields;
  uint32_t length;            /* array */
  const hamr_desc *elem;
  uint32_t elems_offset;
  uint32_t n_names;           /* enum: its element names, in order */
  const char *const *names;
  uint32_t capacity;          /* String: the model's capacity in bytes */
  uint32_t bytes_offset;
  const char *schema;         /* container: its root hash (hex), over the logical schema; else NULL */
  const char *thread;         /* container: its thread's instance path (a.b.t); else NULL */
  uint32_t role;              /* HAMR_ROLE_* */
};

/* Whether a and b, two values of d, are equal: floats by bits (as Slang's ==: -0 differs from 0, NaN
 * payloads count); Booleans and presence flags by truth (read as bytes); Strings by length, then
 * bytes up to it (a String over capacity is unequal, even to itself); absent options' values
 * ignored, pure events by flag; padding never read; an unknown kind unequal. Every codec check and
 * replay assertion uses it. */
bool hamr_desc_equal(const hamr_desc *d, const void *a, const void *b);

#ifdef __cplusplus
}
#endif

#endif /* HAMR_DESC_H */
