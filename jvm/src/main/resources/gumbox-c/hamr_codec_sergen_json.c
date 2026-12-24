/* The sergen JSON backend (hamr_codec_sergen_json.h): the writer, max_size and the strict reader. The text is what
 * sergen's generated JSON.scala prints (4a's format record, ~/devel/archive/ros2-unit-testing/m1/
 * step4/PLAN.md), except that finite floats come from the float seam (hamr_fmt_f32/f64), whose
 * digits differ from Java's.
 *
 * One walk serves both: encode writes a value, max_size walks the descriptor alone ("measure"),
 * adding each scalar's longest text and taking every option as present, so the two cannot drift
 * apart. */
#include <float.h>
#include <string.h>

#include "hamr_codec_sergen_json.h"

typedef struct sj {
  const hamr_sergen_json_annotations *a;
  bool pretty;
  bool measure;              /* max_size: no value; scalars count their longest text */
  size_t count;              /* measure: the bytes so far */
  hamr_writer *out;
  hamr_codec_error *err;
  hamr_codec_status status;
  char path[HAMR_CODEC_PATH_MAX];
  size_t path_len;
} sj;

/* --- errors and the value path --- */

static void sj_fail(sj *s, hamr_codec_status kind, const char *message) {
  if (s->status != HAMR_CODEC_OK) {
    return;
  }
  s->status = kind;
  if (s->err != NULL) {
    s->err->kind = kind;
    s->err->offset = 0;
    memcpy(s->err->path, s->path, s->path_len + 1);
    s->err->message = message;
  }
}

static void sj_path_append(sj *s, const char *t, size_t n) {
  size_t room = sizeof s->path - 1 - s->path_len;
  if (n > room) {
    n = room;
  }
  memcpy(s->path + s->path_len, t, n);
  s->path_len += n;
  s->path[s->path_len] = '\0';
}

static size_t sj_push_field(sj *s, const char *name) {
  size_t saved = s->path_len;
  if (s->path_len > 0) {
    sj_path_append(s, ".", 1);
  }
  sj_path_append(s, name, strlen(name));
  return saved;
}

static size_t sj_push_index(sj *s, uint32_t i) {
  size_t saved = s->path_len;
  char b[16];
  size_t n = 0;
  char digits[10];
  size_t k = 0;
  do {
    digits[k++] = (char) ('0' + i % 10u);
    i /= 10u;
  } while (i > 0);
  b[n++] = '[';
  while (k > 0) {
    b[n++] = digits[--k];
  }
  b[n++] = ']';
  sj_path_append(s, b, n);
  return saved;
}

static void sj_pop(sj *s, size_t saved) {
  s->path_len = saved;
  s->path[saved] = '\0';
}

/* --- output --- */

static void sj_put(sj *s, const char *t, size_t n) {
  if (s->status != HAMR_CODEC_OK) {
    return;
  }
  if (s->measure) {
    if (n > SIZE_MAX - s->count) {
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "the maximum size does not fit size_t");
      return;
    }
    s->count += n;
  } else if (!s->out->write(s->out->ctx, (const uint8_t *) t, n)) {
    sj_fail(s, HAMR_CODEC_ERR_FULL, "the writer is full");
  }
}

static void sj_puts(sj *s, const char *t) {
  sj_put(s, t, strlen(t));
}

static void sj_indent(sj *s, uint32_t n) {
  static const char spaces[] = "                                ";
  while (n > 0) {
    uint32_t k = n < 32u ? n : 32u;
    sj_put(s, spaces, k);
    n -= k;
  }
}

/* --- objects: { "type" : "T", "k" : v ... } in sergen's compact or pretty layout ---
 * Compact (ST.renderCompact): the top-level object opens with two spaces, every other with one;
 * no space after a field's comma or before }. Pretty (ST.render, with \n): fields on their own
 * lines, two spaces deeper than the line the object starts on. */

static void sj_begin(sj *s, const char *tag, uint32_t indent, bool top) {
  if (s->pretty) {
    sj_puts(s, "{\n");
    sj_indent(s, indent + 2u);
  } else {
    sj_puts(s, top ? "{  " : "{ ");
  }
  sj_puts(s, "\"type\" : \"");
  sj_puts(s, tag);
  sj_puts(s, "\"");
}

static void sj_key(sj *s, const char *key, uint32_t indent) {
  if (s->pretty) {
    sj_puts(s, ",\n");
    sj_indent(s, indent + 2u);
  } else {
    sj_puts(s, ",");
  }
  sj_puts(s, "\"");
  sj_puts(s, key);
  sj_puts(s, "\" : ");
}

static void sj_end(sj *s, uint32_t indent) {
  if (s->pretty) {
    sj_puts(s, "\n");
    sj_indent(s, indent);
  }
  sj_puts(s, "}");
}

/* --- scalars --- */

static const char hex[] = "0123456789ABCDEF";

/* one code point, as printString escapes it */
static void sj_code_point(sj *s, uint32_t c) {
  char b[12];
  switch (c) {
    case '"': sj_put(s, "\\\"", 2); return;
    case '\\': sj_put(s, "\\\\", 2); return;
    case '/': sj_put(s, "\\/", 2); return;
    case 0x08: sj_put(s, "\\b", 2); return;
    case 0x0C: sj_put(s, "\\f", 2); return;
    case 0x0A: sj_put(s, "\\n", 2); return;
    case 0x0D: sj_put(s, "\\r", 2); return;
    case 0x09: sj_put(s, "\\t", 2); return;
    default: break;
  }
  if ((c >= 0x20u && c <= 0x7Eu)) {
    b[0] = (char) c;
    sj_put(s, b, 1);
  } else if (c >= 0x80u && c <= 0xFEu) {
    /* raw, UTF-8 encoded */
    b[0] = (char) (0xC0u | (c >> 6));
    b[1] = (char) (0x80u | (c & 0x3Fu));
    sj_put(s, b, 2);
  } else if (c <= 0xFFFFu) {
    /* controls, U+007F, U+00FF and above (lone surrogates included) */
    b[0] = '\\';
    b[1] = 'u';
    b[2] = hex[(c >> 12) & 0xFu];
    b[3] = hex[(c >> 8) & 0xFu];
    b[4] = hex[(c >> 4) & 0xFu];
    b[5] = hex[c & 0xFu];
    sj_put(s, b, 6);
  } else {
    uint32_t v = c - 0x10000u;
    sj_code_point(s, 0xD800u + (v >> 10));
    sj_code_point(s, 0xDC00u + (v & 0x3FFu));
  }
}

/* the next code point of valid UTF-8 at p (n bytes left); 0 bytes if invalid */
static size_t utf8_next(const uint8_t *p, size_t n, uint32_t *cp) {
  uint8_t b = p[0];
  size_t k;
  uint32_t c;
  uint32_t min;
  if (b < 0x80u) {
    *cp = b;
    return 1;
  } else if ((b & 0xE0u) == 0xC0u) {
    k = 2; c = b & 0x1Fu; min = 0x80u;
  } else if ((b & 0xF0u) == 0xE0u) {
    k = 3; c = b & 0x0Fu; min = 0x800u;
  } else if ((b & 0xF8u) == 0xF0u) {
    k = 4; c = b & 0x07u; min = 0x10000u;
  } else {
    return 0;
  }
  if (k > n) {
    return 0;
  }
  for (size_t i = 1; i < k; i++) {
    if ((p[i] & 0xC0u) != 0x80u) {
      return 0;
    }
    c = (c << 6) | (p[i] & 0x3Fu);
  }
  if (c < min || c > 0x10FFFFu || (c >= 0xD800u && c <= 0xDFFFu)) {
    return 0;
  }
  *cp = c;
  return k;
}

/* a JSON string of valid UTF-8 bytes */
static bool sj_utf8_string(sj *s, const uint8_t *p, size_t n) {
  sj_put(s, "\"", 1);
  size_t i = 0;
  while (i < n) {
    uint32_t c;
    size_t k = utf8_next(p + i, n - i, &c);
    if (k == 0) {
      return false;
    }
    sj_code_point(s, c);
    i += k;
  }
  sj_put(s, "\"", 1);
  return true;
}

static void sj_u64(sj *s, uint64_t v, bool negative) {
  char b[21];
  size_t n = sizeof b;
  do {
    b[--n] = (char) ('0' + (int) (v % 10u));
    v /= 10u;
  } while (v > 0);
  if (negative) {
    b[--n] = '-';
  }
  sj_put(s, b + n, sizeof b - n);
}

static void sj_s64(sj *s, int64_t v) {
  /* the magnitude of INT64_MIN does not fit in int64_t */
  uint64_t m = v < 0 ? (uint64_t) 0 - (uint64_t) v : (uint64_t) v;
  sj_u64(s, m, v < 0);
}

/* the longest text of each scalar kind (measure); a String's is per capacity, an enum's per names */
static size_t sj_scalar_max(const hamr_desc *d) {
  switch (d->kind) {
    case HAMR_K_BOOL: return 5;   /* false */
    case HAMR_K_CHAR: return 14;  /* "😀" */
    case HAMR_K_S8: return 4;     /* -128 */
    case HAMR_K_S16: return 6;
    case HAMR_K_S32: return 11;
    case HAMR_K_S64: return 20;
    case HAMR_K_U8: return 3;
    case HAMR_K_U16: return 5;
    case HAMR_K_U32: return 10;
    case HAMR_K_U64: return 20;
    case HAMR_K_F32: return HAMR_FMT_F32_MAX; /* (the bare tokens are shorter) */
    case HAMR_K_F64: return HAMR_FMT_F64_MAX;
    case HAMR_K_STRING: /* every byte a control: \u00XX (SIZE_MAX: does not fit size_t) */
#if (SIZE_MAX - 2u) / 6u >= UINT32_MAX
      /* every uint32_t capacity fits (a test that could only be false warns under -Wtype-limits) */
      return 2u + 6u * (size_t) d->capacity;
#else
      return (size_t) d->capacity > (SIZE_MAX - 2u) / 6u ? SIZE_MAX : 2u + 6u * (size_t) d->capacity;
#endif
    default: return 0;
  }
}

static void sj_f32(sj *s, const uint8_t *v) {
  float x;
  memcpy(&x, v, sizeof x);
  if (x != x) {
    sj_puts(s, "NaN"); /* every NaN: its bits go to rawBits */
  } else if (x > FLT_MAX) {
    sj_puts(s, "Infinity");
  } else if (x < -FLT_MAX) {
    sj_puts(s, "-Infinity");
  } else {
    char b[HAMR_FMT_BUF];
    size_t n = hamr_fmt_f32(x, b);
    if (n == 0) {
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "the C library could not format a float");
    }
    sj_put(s, b, n);
  }
}

static void sj_f64(sj *s, const uint8_t *v) {
  double x;
  memcpy(&x, v, sizeof x);
  if (x != x) {
    sj_puts(s, "NaN");
  } else if (x > DBL_MAX) {
    sj_puts(s, "Infinity");
  } else if (x < -DBL_MAX) {
    sj_puts(s, "-Infinity");
  } else {
    char b[HAMR_FMT_BUF];
    size_t n = hamr_fmt_f64(x, b);
    if (n == 0) {
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "the C library could not format a float");
    }
    sj_put(s, b, n);
  }
}

/* --- values --- */

static bool sj_simple(const hamr_desc *d) {
  return d->kind >= HAMR_K_BOOL && d->kind <= HAMR_K_STRING; /* sergen's built-in types: inline in an array */
}

static void sj_value(sj *s, const hamr_desc *d, const uint8_t *v, uint32_t indent, bool top);

static void sj_tag_check(sj *s, const hamr_desc *d, const char **tag) {
  *tag = (s->a != NULL && d->id < s->a->n) ? s->a->tags[d->id] : NULL;
  if (*tag == NULL) {
    sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "no sergen tag for the descriptor");
    *tag = "";
  }
}

static void sj_fields(sj *s, const hamr_desc *d, const uint8_t *v, uint32_t indent, bool top) {
  const char *tag;
  sj_tag_check(s, d, &tag);
  sj_begin(s, tag, indent, top);
  for (uint32_t i = 0; i < d->n_fields && s->status == HAMR_CODEC_OK; i++) {
    const hamr_field *f = &d->fields[i];
    size_t saved = sj_push_field(s, f->name);
    sj_key(s, f->name, indent);
    if (f->present_offset != HAMR_DESC_NO_STORAGE) {
      /* an option: Some(value) or None; a pure event's value is art.Empty */
      bool present = true;
      if (!s->measure) {
        uint8_t p;
        memcpy(&p, v + f->present_offset, 1);
        if (p > 1u) {
          sj_fail(s, HAMR_CODEC_ERR_RANGE, "a presence flag that is neither false nor true");
        }
        present = p == 1u;
      }
      if (present) {
        sj_begin(s, "Some", indent + 2u, false);
        sj_key(s, "value", indent + 2u);
        sj_value(s, f->type, f->offset == HAMR_DESC_NO_STORAGE ? NULL : (s->measure ? NULL : v + f->offset), indent + 4u, false);
        sj_end(s, indent + 2u);
      } else {
        sj_begin(s, "None", indent + 2u, false);
        sj_end(s, indent + 2u);
      }
    } else {
      sj_value(s, f->type, s->measure ? NULL : v + f->offset, indent + 2u, false);
    }
    sj_pop(s, saved);
  }
  sj_end(s, indent);
}

/* an array object's elements, its "value" field's value; the field's line is at indent + 2 */
/* a * b + c, or SIZE_MAX if it does not fit size_t */
static size_t sj_mul_add(size_t a, size_t b, size_t c) {
  if (a != 0 && b > (SIZE_MAX - c) / a) {
    return SIZE_MAX;
  }
  return a * b + c;
}

static void sj_elements(sj *s, const hamr_desc *d, const uint8_t *v, uint32_t indent) {
  uint32_t line = indent + 2u;
  bool simple = sj_simple(d->elem);
  if (s->measure) {
    /* every element has the same longest text: measure one, then count (checked) */
    sj one = *s;
    one.count = 0;
    sj_value(&one, d->elem, NULL, line + 2u, false);
    if (one.status != HAMR_CODEC_OK) {
      sj_fail(s, one.status, "the maximum size does not fit size_t");
      return;
    }
    size_t n = d->length; /* >= 1 */
    size_t open = 2u; /* "[", or "[\n" / "[ " */
    if (simple) open = 1u;
    size_t each = one.count + ((!simple && s->pretty) ? (size_t) line + 2u : 0u);
    size_t sep = simple ? 2u : (s->pretty ? 2u : 1u);
    size_t close = (!simple && s->pretty) ? 1u + (size_t) line + 1u : 1u;
    size_t body = sj_mul_add(n, each, 0);
    size_t seps = sj_mul_add(n - 1u, sep, 0);
    if (body == SIZE_MAX || seps == SIZE_MAX || one.count == SIZE_MAX) {
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "the maximum size does not fit size_t");
      return;
    }
    sj_put(s, NULL, open);
    sj_put(s, NULL, body);
    sj_put(s, NULL, seps);
    sj_put(s, NULL, close);
    return;
  }
  sj_puts(s, simple ? "[" : (s->pretty ? "[\n" : "[ "));
  for (uint32_t i = 0; i < d->length && s->status == HAMR_CODEC_OK; i++) {
    if (i > 0) {
      sj_puts(s, simple ? ", " : (s->pretty ? ",\n" : ","));
    }
    if (!simple && s->pretty) {
      sj_indent(s, line + 2u);
    }
    size_t saved = sj_push_index(s, i);
    sj_value(s, d->elem, s->measure ? NULL : v + d->elems_offset + (size_t) i * d->elem->size, line + 2u, false);
    sj_pop(s, saved);
  }
  if (!simple && s->pretty) {
    sj_puts(s, "\n");
    sj_indent(s, line);
  }
  sj_puts(s, "]");
}

static void sj_value(sj *s, const hamr_desc *d, const uint8_t *v, uint32_t indent, bool top) {
  if (s->status != HAMR_CODEC_OK) {
    return;
  }
  if (s->measure && d->kind >= HAMR_K_BOOL && d->kind <= HAMR_K_STRING) {
    size_t m = sj_scalar_max(d);
    if (m == SIZE_MAX) {
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "the maximum size does not fit size_t");
    } else {
      sj_put(s, NULL, m);
    }
    return;
  }
  switch (d->kind) {
    case HAMR_K_BOOL: {
      uint8_t b;
      memcpy(&b, v, 1);
      if (b > 1u) {
        sj_fail(s, HAMR_CODEC_ERR_RANGE, "a Boolean that is neither false nor true");
        return;
      }
      sj_puts(s, b ? "true" : "false");
      return;
    }
    case HAMR_K_CHAR: {
      uint32_t c;
      memcpy(&c, v, sizeof c);
      sj_put(s, "\"", 1);
      sj_code_point(s, c > 0x10FFFFu ? 0xFFFDu : c); /* outside Unicode: the placeholder (rawBits) */
      sj_put(s, "\"", 1);
      return;
    }
    case HAMR_K_S8: { int8_t x; memcpy(&x, v, sizeof x); sj_s64(s, x); return; }
    case HAMR_K_S16: { int16_t x; memcpy(&x, v, sizeof x); sj_s64(s, x); return; }
    case HAMR_K_S32: { int32_t x; memcpy(&x, v, sizeof x); sj_s64(s, x); return; }
    case HAMR_K_S64: { int64_t x; memcpy(&x, v, sizeof x); sj_s64(s, x); return; }
    case HAMR_K_U8: { uint8_t x; memcpy(&x, v, sizeof x); sj_u64(s, x, false); return; }
    case HAMR_K_U16: { uint16_t x; memcpy(&x, v, sizeof x); sj_u64(s, x, false); return; }
    case HAMR_K_U32: { uint32_t x; memcpy(&x, v, sizeof x); sj_u64(s, x, false); return; }
    case HAMR_K_U64: { uint64_t x; memcpy(&x, v, sizeof x); sj_u64(s, x, false); return; }
    case HAMR_K_F32: sj_f32(s, v); return;
    case HAMR_K_F64: sj_f64(s, v); return;
    case HAMR_K_STRING: {
      uint32_t len;
      memcpy(&len, v, sizeof len);
      if (len > d->capacity || !sj_utf8_string(s, v + d->bytes_offset, len)) {
        sj_fail(s, HAMR_CODEC_ERR_STRING, len > d->capacity ? "a String over capacity" : "a String that is not valid UTF-8");
      }
      return;
    }
    case HAMR_K_ENUM: {
      const char *tag;
      sj_tag_check(s, d, &tag);
      sj_begin(s, tag, indent, top);
      sj_key(s, "value", indent);
      if (s->measure) {
        /* the longest name, as written */
        size_t best = 0;
        for (uint32_t i = 0; i < d->n_names; i++) {
          sj sub = *s;
          sub.count = 0;
          sj_utf8_string(&sub, (const uint8_t *) d->names[i], strlen(d->names[i]));
          if (sub.count > best) {
            best = sub.count;
          }
        }
        s->count += best;
      } else {
        uint32_t e;
        memcpy(&e, v, sizeof e);
        if (e >= d->n_names) {
          sj_fail(s, HAMR_CODEC_ERR_RANGE, "an enum value outside its type");
          return;
        }
        if (!sj_utf8_string(s, (const uint8_t *) d->names[e], strlen(d->names[e]))) {
          sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "an enum name that is not valid UTF-8");
        }
      }
      sj_end(s, indent);
      return;
    }
    case HAMR_K_EMPTY: {
      const char *tag;
      sj_tag_check(s, d, &tag);
      sj_begin(s, tag, indent, top);
      sj_end(s, indent);
      return;
    }
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      sj_fields(s, d, v, indent, top);
      return;
    case HAMR_K_ARRAY: {
      const char *tag;
      sj_tag_check(s, d, &tag);
      sj_begin(s, tag, indent, top);
      sj_key(s, "value", indent);
      sj_elements(s, d, v, indent);
      sj_end(s, indent);
      return;
    }
    default:
      sj_fail(s, HAMR_CODEC_ERR_UNSUPPORTED, "an unknown descriptor kind");
      return;
  }
}

static void sj_init(sj *s, const hamr_codec *c, bool measure, hamr_writer *out, hamr_codec_error *err) {
  s->a = (const hamr_sergen_json_annotations *) c->annotations;
  s->pretty = c->options != NULL && ((const hamr_sergen_json_options *) c->options)->pretty;
  s->measure = measure;
  s->count = 0;
  s->out = out;
  s->err = err;
  s->status = HAMR_CODEC_OK;
  s->path[0] = '\0';
  s->path_len = 0;
  if (err != NULL) {
    err->kind = HAMR_CODEC_OK;
    err->offset = 0;
    err->path[0] = '\0';
    err->message = NULL;
  }
}

static hamr_codec_status sj_encode(const hamr_codec *c, const hamr_desc *d, const void *value, hamr_writer *out,
                                   hamr_codec_error *err) {
  sj s;
  sj_init(&s, c, false, out, err);
  sj_value(&s, d, (const uint8_t *) value, 0, true);
  return s.status;
}

/* --- the strict reader (4b-3): sergen's grammar as 4a recorded it, stricter where 4a's table says ---
 * - the value starts at offset 0 (no leading whitespace); whitespace (space, tab, CR, LF) between
 *   tokens; after the value only whitespace, unless allow_trailing;
 * - objects: "type" first with the exact tag, then exactly the descriptor's fields in order, one ","
 *   between them and one "}"; keys, tags and enum names compared as raw bytes (no escapes);
 * - integers -?(0|[1-9][0-9]*) within their type ("-0" rejected); floats
 *   -?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)? or NaN, Infinity, -Infinity;
 * - Strings: valid UTF-8 within capacity, escapes \" \\ \/ \b \f \n \r \t \uXXXX (pairs combined; a
 *   lone surrogate rejected), no raw control character; a Character: one code point, a lone
 *   surrogate allowed (as sergen);
 * - arrays of exactly their length; options Some/None; absent values and String bytes past the
 *   length zeroed. */


typedef struct sr {
  const hamr_sergen_json_annotations *a;
  const uint8_t *in;
  size_t len;
  size_t pos;
  hamr_codec_error *err;
  hamr_codec_status status;
  char path[HAMR_CODEC_PATH_MAX];
  size_t path_len;
} sr;

static void sr_fail(sr *r, hamr_codec_status kind, const char *message) {
  if (r->status != HAMR_CODEC_OK) {
    return;
  }
  r->status = kind;
  if (r->err != NULL) {
    r->err->kind = kind;
    r->err->offset = r->pos;
    memcpy(r->err->path, r->path, r->path_len + 1);
    r->err->message = message;
  }
}

/* the value path, as the writer's */
static void sr_path_append(sr *r, const char *t, size_t n) {
  size_t room = sizeof r->path - 1 - r->path_len;
  if (n > room) {
    n = room;
  }
  memcpy(r->path + r->path_len, t, n);
  r->path_len += n;
  r->path[r->path_len] = '\0';
}

static size_t sr_push_field(sr *r, const char *name) {
  size_t saved = r->path_len;
  if (r->path_len > 0) {
    sr_path_append(r, ".", 1);
  }
  sr_path_append(r, name, strlen(name));
  return saved;
}

static size_t sr_push_index(sr *r, uint32_t i) {
  size_t saved = r->path_len;
  char digits[10];
  size_t k = 0;
  char b[16];
  size_t n = 0;
  do {
    digits[k++] = (char) ('0' + i % 10u);
    i /= 10u;
  } while (i > 0);
  b[n++] = '[';
  while (k > 0) {
    b[n++] = digits[--k];
  }
  b[n++] = ']';
  sr_path_append(r, b, n);
  return saved;
}

static void sr_pop(sr *r, size_t saved) {
  r->path_len = saved;
  r->path[saved] = '\0';
}

static bool sr_ok(const sr *r) {
  return r->status == HAMR_CODEC_OK;
}

static int sr_peek(const sr *r) {
  return r->pos < r->len ? r->in[r->pos] : -1;
}

static void sr_ws(sr *r) {
  while (r->pos < r->len) {
    uint8_t c = r->in[r->pos];
    if (c != ' ' && c != '\t' && c != '\r' && c != '\n') {
      return;
    }
    r->pos++;
  }
}

static void sr_expect(sr *r, char c, hamr_codec_status kind, const char *message) {
  if (!sr_ok(r)) {
    return;
  }
  sr_ws(r);
  if (sr_peek(r) != (unsigned char) c) {
    sr_fail(r, kind, message);
    return;
  }
  r->pos++;
}

/* a quoted key, tag or enum name: raw bytes, no escapes; true if it is exactly t */
static bool sr_raw_string(sr *r, const char *t, hamr_codec_status kind, const char *message) {
  if (!sr_ok(r)) {
    return false;
  }
  sr_ws(r);
  if (sr_peek(r) != '"') {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a string expected");
    return false;
  }
  size_t start = ++r->pos;
  while (r->pos < r->len && r->in[r->pos] != '"') {
    if (r->in[r->pos] == '\\') {
      sr_fail(r, kind, message);
      return false;
    }
    r->pos++;
  }
  if (r->pos >= r->len) {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "an unterminated string");
    return false;
  }
  size_t n = r->pos - start;
  r->pos++;
  if (t != NULL && (strlen(t) != n || memcmp(r->in + start, t, n) != 0)) {
    r->pos = start; /* the error's offset: the string's contents */
    sr_fail(r, kind, message);
    return false;
  }
  return true;
}

/* the index of a quoted enum name among names, or -1 (an error is reported) */
static long sr_next_cp(sr *r, bool allow_lone);
static size_t utf8_put(uint32_t c, uint8_t *b);

/* the index of a quoted enum name among names, or -1 (an error is reported). The name is decoded as
 * any JSON string (sergen and the writer escape a name's characters at U+00FF and above), then
 * compared as UTF-8. */
static long sr_enum_name(sr *r, const char *const *names, uint32_t n) {
  sr_ws(r);
  if (sr_peek(r) != '"') {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "an enum name expected");
    return -1;
  }
  size_t start = r->pos;
  r->pos++;
  uint8_t name[256];
  size_t len = 0;
  bool fits = true;
  for (;;) {
    long c = sr_next_cp(r, false);
    if (c == -1) break;
    if (c == -2) return -1;
    uint8_t b[4];
    size_t k = utf8_put((uint32_t) c, b);
    if (len + k > sizeof name) {
      fits = false;
    } else {
      memcpy(name + len, b, k);
      len += k;
    }
  }
  for (uint32_t i = 0; fits && i < n; i++) {
    if (strlen(names[i]) == len && memcmp(name, names[i], len) == 0) {
      return (long) i;
    }
  }
  r->pos = start + 1;
  sr_fail(r, HAMR_CODEC_ERR_RANGE, "an unknown enum name");
  return -1;
}

/* "{" "type" ":" "<tag>" */
static void sr_begin(sr *r, const char *tag) {
  sr_expect(r, '{', HAMR_CODEC_ERR_SYNTAX, "an object expected");
  sr_raw_string(r, "type", HAMR_CODEC_ERR_FIELD, "\"type\" expected first");
  sr_expect(r, ':', HAMR_CODEC_ERR_SYNTAX, "\":\" expected");
  sr_raw_string(r, tag, HAMR_CODEC_ERR_TAG, "a wrong type tag");
}

/* "," "<key>" ":" */
static void sr_key(sr *r, const char *key) {
  if (!sr_ok(r)) {
    return;
  }
  sr_ws(r);
  if (sr_peek(r) == '}') {
    sr_fail(r, HAMR_CODEC_ERR_FIELD, "a missing field");
    return;
  }
  sr_expect(r, ',', HAMR_CODEC_ERR_SYNTAX, "\",\" expected");
  sr_raw_string(r, key, HAMR_CODEC_ERR_FIELD, "a wrong or out-of-order field");
  sr_expect(r, ':', HAMR_CODEC_ERR_SYNTAX, "\":\" expected");
}

static void sr_end(sr *r) {
  if (!sr_ok(r)) {
    return;
  }
  sr_ws(r);
  if (sr_peek(r) == ',') {
    sr_fail(r, HAMR_CODEC_ERR_FIELD, "an extra field");
    return;
  }
  sr_expect(r, '}', HAMR_CODEC_ERR_SYNTAX, "\"}\" expected");
}

/* an integer token: its sign and magnitude (saturated; *over if it does not fit 64 bits) */
static bool sr_integer(sr *r, bool *negative, uint64_t *mag, bool *over) {
  sr_ws(r);
  size_t start = r->pos;
  *negative = false;
  *mag = 0;
  *over = false;
  if (sr_peek(r) == '-') {
    *negative = true;
    r->pos++;
  }
  int c = sr_peek(r);
  if (c < '0' || c > '9') {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "an integer expected");
    return false;
  }
  if (c == '0') {
    r->pos++;
    c = sr_peek(r);
    if (c >= '0' && c <= '9') {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a leading zero");
      return false;
    }
  } else {
    while ((c = sr_peek(r)) >= '0' && c <= '9') {
      uint64_t d = (uint64_t) (c - '0');
      if (*mag > (UINT64_MAX - d) / 10u) {
        *over = true;
      } else {
        *mag = *mag * 10u + d;
      }
      r->pos++;
    }
  }
  c = sr_peek(r);
  if (c == '.' || c == 'e' || c == 'E') {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a fraction or exponent in an integer");
    return false;
  }
  if (*negative && *mag == 0 && !*over) {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "-0 is not an integer");
    return false;
  }
  return true;
}

static void sr_signed(sr *r, int64_t min, int64_t max, uint8_t *v, size_t size) {
  bool neg, over;
  uint64_t mag;
  sr_ws(r);
  size_t start = r->pos; /* an error's offset: the token */
  if (!sr_integer(r, &neg, &mag, &over)) {
    return;
  }
  uint64_t lim = neg ? (uint64_t) 0 - (uint64_t) min : (uint64_t) max; /* |min|, max */
  if (over || mag > lim) {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_RANGE, "an integer outside its type");
    return;
  }
  /* (mag >= 1 when neg: -0 is rejected; no implementation-defined unsigned-to-signed conversion) */
  int64_t x = neg ? -(int64_t) (mag - 1u) - 1 : (int64_t) mag;
  switch (size) {
    case 1: { int8_t y = (int8_t) x; memcpy(v, &y, 1); break; }
    case 2: { int16_t y = (int16_t) x; memcpy(v, &y, 2); break; }
    case 4: { int32_t y = (int32_t) x; memcpy(v, &y, 4); break; }
    default: memcpy(v, &x, 8); break;
  }
}

static void sr_unsigned(sr *r, uint64_t max, uint8_t *v, size_t size) {
  bool neg, over;
  uint64_t mag;
  sr_ws(r);
  size_t start = r->pos;
  if (!sr_integer(r, &neg, &mag, &over)) {
    return;
  }
  if (neg || over || mag > max) {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_RANGE, "an integer outside its type");
    return;
  }
  switch (size) {
    case 1: { uint8_t y = (uint8_t) mag; memcpy(v, &y, 1); break; }
    case 2: { uint16_t y = (uint16_t) mag; memcpy(v, &y, 2); break; }
    case 4: { uint32_t y = (uint32_t) mag; memcpy(v, &y, 4); break; }
    default: memcpy(v, &mag, 8); break;
  }
}

static bool sr_word(sr *r, const char *w) {
  size_t n = strlen(w);
  if (r->len - r->pos >= n && memcmp(r->in + r->pos, w, n) == 0) {
    r->pos += n;
    return true;
  }
  return false;
}

/* a float token: NaN, Infinity, -Infinity (*special: 1, 2, 3), or the finite grammar copied,
 * NUL-terminated, into buf (at most HAMR_PARSE_BUF - 1 characters) */
static bool sr_float_token(sr *r, char *buf, int *special) {
  sr_ws(r);
  size_t start = r->pos;
  *special = 0;
  if (sr_word(r, "NaN")) { *special = 1; return true; }
  if (sr_word(r, "Infinity")) { *special = 2; return true; }
  if (sr_word(r, "-Infinity")) { *special = 3; return true; }
  if (sr_peek(r) == '-') r->pos++;
  int c = sr_peek(r);
  if (c < '0' || c > '9') {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a number expected");
    return false;
  }
  if (c == '0') {
    r->pos++;
    c = sr_peek(r);
    if (c >= '0' && c <= '9') {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a leading zero");
      return false;
    }
  } else {
    while ((c = sr_peek(r)) >= '0' && c <= '9') r->pos++;
  }
  if (sr_peek(r) == '.') {
    r->pos++;
    if ((c = sr_peek(r)) < '0' || c > '9') {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a digit expected after \".\"");
      return false;
    }
    while ((c = sr_peek(r)) >= '0' && c <= '9') r->pos++;
  }
  c = sr_peek(r);
  if (c == 'e' || c == 'E') {
    r->pos++;
    c = sr_peek(r);
    if (c == '+' || c == '-') r->pos++;
    if ((c = sr_peek(r)) < '0' || c > '9') {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a digit expected in an exponent");
      return false;
    }
    while ((c = sr_peek(r)) >= '0' && c <= '9') r->pos++;
  }
  size_t n = r->pos - start;
  if (n >= HAMR_PARSE_BUF) {
    r->pos = start;
    sr_fail(r, HAMR_CODEC_ERR_UNSUPPORTED, "a number too long");
    return false;
  }
  memcpy(buf, r->in + start, n);
  buf[n] = '\0';
  return true;
}

/* --- strings --- */

static int sr_hex(int c) {
  if (c >= '0' && c <= '9') return c - '0';
  if (c >= 'a' && c <= 'f') return c - 'a' + 10;
  if (c >= 'A' && c <= 'F') return c - 'A' + 10;
  return -1;
}

/* \uXXXX after the "\u": its code unit, or -1 */
static long sr_u4(sr *r) {
  if (r->len - r->pos < 4) return -1;
  long v = 0;
  for (int i = 0; i < 4; i++) {
    int h = sr_hex(r->in[r->pos + (size_t) i]);
    if (h < 0) return -1;
    v = v * 16 + h;
  }
  r->pos += 4;
  return v;
}

/* the next code point of a string's contents (after its opening quote), or -1 at its closing quote
 * (consumed); -2 on an error (reported). allow_lone: a lone surrogate is a code point (Characters). */
static long sr_next_cp(sr *r, bool allow_lone) {
  if (r->pos >= r->len) {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "an unterminated string");
    return -2;
  }
  uint8_t b = r->in[r->pos];
  if (b == '"') {
    r->pos++;
    return -1;
  }
  if (b < 0x20u) {
    sr_fail(r, HAMR_CODEC_ERR_STRING, "a raw control character in a string");
    return -2;
  }
  if (b == '\\') {
    size_t at = r->pos;
    r->pos++;
    int e = sr_peek(r);
    r->pos++;
    switch (e) {
      case '"': return '"';
      case '\\': return '\\';
      case '/': return '/';
      case 'b': return 0x08;
      case 'f': return 0x0C;
      case 'n': return 0x0A;
      case 'r': return 0x0D;
      case 't': return 0x09;
      case 'u': {
        long u = sr_u4(r);
        if (u < 0) {
          r->pos = at;
          sr_fail(r, HAMR_CODEC_ERR_STRING, "a bad \\u escape");
          return -2;
        }
        if (u >= 0xD800 && u <= 0xDBFF && r->len - r->pos >= 6 && r->in[r->pos] == '\\' && r->in[r->pos + 1] == 'u') {
          size_t back = r->pos;
          r->pos += 2;
          long lo = sr_u4(r);
          if (lo >= 0xDC00 && lo <= 0xDFFF) {
            return 0x10000 + ((u - 0xD800) << 10) + (lo - 0xDC00);
          }
          r->pos = back;
        }
        if (u >= 0xD800 && u <= 0xDFFF && !allow_lone) {
          r->pos = at;
          sr_fail(r, HAMR_CODEC_ERR_STRING, "a lone surrogate in a String");
          return -2;
        }
        return u;
      }
      default:
        r->pos = at;
        sr_fail(r, HAMR_CODEC_ERR_STRING, "an unknown escape");
        return -2;
    }
  }
  uint32_t cp;
  size_t k = utf8_next(r->in + r->pos, r->len - r->pos, &cp);
  if (k == 0) {
    sr_fail(r, HAMR_CODEC_ERR_STRING, "invalid UTF-8");
    return -2;
  }
  r->pos += k;
  return (long) cp;
}

static size_t utf8_put(uint32_t c, uint8_t *b) {
  if (c < 0x80u) { b[0] = (uint8_t) c; return 1; }
  if (c < 0x800u) { b[0] = (uint8_t) (0xC0u | (c >> 6)); b[1] = (uint8_t) (0x80u | (c & 0x3Fu)); return 2; }
  if (c < 0x10000u) {
    b[0] = (uint8_t) (0xE0u | (c >> 12)); b[1] = (uint8_t) (0x80u | ((c >> 6) & 0x3Fu)); b[2] = (uint8_t) (0x80u | (c & 0x3Fu));
    return 3;
  }
  b[0] = (uint8_t) (0xF0u | (c >> 18)); b[1] = (uint8_t) (0x80u | ((c >> 12) & 0x3Fu));
  b[2] = (uint8_t) (0x80u | ((c >> 6) & 0x3Fu)); b[3] = (uint8_t) (0x80u | (c & 0x3Fu));
  return 4;
}

static void sr_string(sr *r, const hamr_desc *d, uint8_t *v) {
  sr_ws(r);
  if (sr_peek(r) != '"') {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a string expected");
    return;
  }
  size_t start = r->pos++;
  uint8_t *bytes = v + d->bytes_offset;
  uint32_t len = 0;
  for (;;) {
    long c = sr_next_cp(r, false);
    if (c == -1) break;
    if (c == -2) return;
    uint8_t b[4];
    size_t k = utf8_put((uint32_t) c, b);
    if (len + k > d->capacity) {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_STRING, "a String over capacity");
      return;
    }
    memcpy(bytes + len, b, k);
    len += (uint32_t) k;
  }
  memset(bytes + len, 0, d->capacity - len);
  memcpy(v, &len, sizeof len);
}

static void sr_char(sr *r, uint8_t *v) {
  sr_ws(r);
  if (sr_peek(r) != '"') {
    sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a Character string expected");
    return;
  }
  size_t start = r->pos++;
  long c = sr_next_cp(r, true);
  if (c == -2) return;
  if (c == -1 || sr_next_cp(r, true) != -1) {
    if (sr_ok(r)) {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_STRING, "a Character of other than one code point");
    }
    return;
  }
  uint32_t x = (uint32_t) c;
  memcpy(v, &x, sizeof x);
}

/* --- values --- */

static void sr_value(sr *r, const hamr_desc *d, uint8_t *v);

static const char *sr_tag(sr *r, const hamr_desc *d) {
  const char *t = (r->a != NULL && d->id < r->a->n) ? r->a->tags[d->id] : NULL;
  if (t == NULL) sr_fail(r, HAMR_CODEC_ERR_UNSUPPORTED, "no sergen tag for the descriptor");
  return t;
}

static void sr_float(sr *r, const hamr_desc *d, uint8_t *v) {
  char tok[HAMR_PARSE_BUF];
  int special;
  sr_ws(r);
  size_t start = r->pos;
  if (!sr_float_token(r, tok, &special)) return;
  if (d->kind == HAMR_K_F32) {
    /* the canonical NaN and the infinities by their bits, never through NAN or INFINITY */
    uint32_t bits = special == 1 ? 0x7fc00000u : special == 2 ? 0x7f800000u : 0xff800000u;
    float x;
    if (special != 0) {
      memcpy(v, &bits, 4);
    } else if (!hamr_parse_f32(tok, &x)) {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a number the C library does not read");
    } else {
      memcpy(v, &x, 4);
    }
  } else {
    uint64_t bits = special == 1 ? 0x7ff8000000000000u : special == 2 ? 0x7ff0000000000000u : 0xfff0000000000000u;
    double x;
    if (special != 0) {
      memcpy(v, &bits, 8);
    } else if (!hamr_parse_f64(tok, &x)) {
      r->pos = start;
      sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "a number the C library does not read");
    } else {
      memcpy(v, &x, 8);
    }
  }
}

/* a container's or record's fields; an option is Some(value) or None, an absent value zeroed */
static void sr_fields(sr *r, const hamr_desc *d, uint8_t *v) {
  const char *tag = sr_tag(r, d);
  if (tag == NULL) return;
  sr_begin(r, tag);
  for (uint32_t i = 0; i < d->n_fields && sr_ok(r); i++) {
    const hamr_field *f = &d->fields[i];
    size_t saved = sr_push_field(r, f->name);
    sr_key(r, f->name);
    if (f->present_offset != HAMR_DESC_NO_STORAGE) {
      sr_expect(r, '{', HAMR_CODEC_ERR_SYNTAX, "an object expected");
      sr_raw_string(r, "type", HAMR_CODEC_ERR_FIELD, "\"type\" expected first");
      sr_expect(r, ':', HAMR_CODEC_ERR_SYNTAX, "\":\" expected");
      sr_ws(r);
      size_t at = r->pos;
      if (sr_ok(r) && sr_raw_string(r, NULL, HAMR_CODEC_ERR_TAG, "an escape in a tag")) {
        size_t n = r->pos - at - 2;
        bool some = n == 4 && memcmp(r->in + at + 1, "Some", 4) == 0;
        bool none = n == 4 && memcmp(r->in + at + 1, "None", 4) == 0;
        if (!some && !none) {
          r->pos = at + 1;
          sr_fail(r, HAMR_CODEC_ERR_TAG, "Some or None expected");
        } else if (some) {
          v[f->present_offset] = 1;
          sr_key(r, "value");
          if (f->offset == HAMR_DESC_NO_STORAGE) {
            const char *et = sr_tag(r, f->type);
            if (et != NULL) {
              sr_begin(r, et);
              sr_end(r);
            }
          } else {
            sr_value(r, f->type, v + f->offset);
          }
        } else {
          v[f->present_offset] = 0;
          if (f->offset != HAMR_DESC_NO_STORAGE) memset(v + f->offset, 0, f->type->size);
        }
        sr_end(r);
      }
    } else {
      sr_value(r, f->type, v + f->offset);
    }
    sr_pop(r, saved);
  }
  sr_end(r);
}

static void sr_value(sr *r, const hamr_desc *d, uint8_t *v) {
  if (!sr_ok(r)) return;
  switch (d->kind) {
    case HAMR_K_BOOL:
      sr_ws(r);
      if (sr_word(r, "true")) v[0] = 1;
      else if (sr_word(r, "false")) v[0] = 0;
      else sr_fail(r, HAMR_CODEC_ERR_SYNTAX, "true or false expected");
      return;
    case HAMR_K_CHAR: sr_char(r, v); return;
    case HAMR_K_S8: sr_signed(r, INT8_MIN, INT8_MAX, v, 1); return;
    case HAMR_K_S16: sr_signed(r, INT16_MIN, INT16_MAX, v, 2); return;
    case HAMR_K_S32: sr_signed(r, INT32_MIN, INT32_MAX, v, 4); return;
    case HAMR_K_S64: sr_signed(r, INT64_MIN, INT64_MAX, v, 8); return;
    case HAMR_K_U8: sr_unsigned(r, UINT8_MAX, v, 1); return;
    case HAMR_K_U16: sr_unsigned(r, UINT16_MAX, v, 2); return;
    case HAMR_K_U32: sr_unsigned(r, UINT32_MAX, v, 4); return;
    case HAMR_K_U64: sr_unsigned(r, UINT64_MAX, v, 8); return;
    case HAMR_K_F32:
    case HAMR_K_F64: sr_float(r, d, v); return;
    case HAMR_K_STRING: sr_string(r, d, v); return;
    case HAMR_K_ENUM: {
      const char *tag = sr_tag(r, d);
      if (tag == NULL) return;
      sr_begin(r, tag);
      sr_key(r, "value");
      if (!sr_ok(r)) return;
      long e = sr_enum_name(r, d->names, d->n_names);
      if (e >= 0) {
        uint32_t x = (uint32_t) e;
        memcpy(v, &x, 4);
      }
      sr_end(r);
      return;
    }
    case HAMR_K_EMPTY: {
      const char *tag = sr_tag(r, d);
      if (tag == NULL) return;
      sr_begin(r, tag);
      sr_end(r);
      return;
    }
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER: sr_fields(r, d, v); return;
    case HAMR_K_ARRAY: {
      const char *tag = sr_tag(r, d);
      if (tag == NULL) return;
      sr_begin(r, tag);
      sr_key(r, "value");
      sr_expect(r, '[', HAMR_CODEC_ERR_SYNTAX, "\"[\" expected");
      for (uint32_t i = 0; i < d->length && sr_ok(r); i++) {
        if (i > 0) {
          sr_ws(r);
          if (sr_peek(r) == ']') {
            sr_fail(r, HAMR_CODEC_ERR_LENGTH, "an array shorter than its type");
            return;
          }
          sr_expect(r, ',', HAMR_CODEC_ERR_SYNTAX, "\",\" expected");
        } else {
          sr_ws(r);
          if (sr_peek(r) == ']') {
            sr_fail(r, HAMR_CODEC_ERR_LENGTH, "an array shorter than its type");
            return;
          }
        }
        size_t saved = sr_push_index(r, i);
        sr_value(r, d->elem, v + d->elems_offset + (size_t) i * d->elem->size);
        sr_pop(r, saved);
      }
      if (!sr_ok(r)) return;
      sr_ws(r);
      if (sr_peek(r) == ',') {
        sr_fail(r, HAMR_CODEC_ERR_LENGTH, "an array longer than its type");
        return;
      }
      sr_expect(r, ']', HAMR_CODEC_ERR_SYNTAX, "\"]\" expected");
      sr_end(r);
      return;
    }
    default:
      sr_fail(r, HAMR_CODEC_ERR_UNSUPPORTED, "an unknown descriptor kind");
      return;
  }
}

static hamr_codec_status sj_decode(const hamr_codec *c, const hamr_desc *d, const uint8_t *in, size_t len,
                                   bool allow_trailing, size_t *consumed, void *value, hamr_codec_error *err) {
  sr r;
  r.a = (const hamr_sergen_json_annotations *) c->annotations;
  r.in = in;
  r.len = len;
  r.pos = 0;
  r.err = err;
  r.status = HAMR_CODEC_OK;
  r.path[0] = '\0';
  r.path_len = 0;
  if (err != NULL) {
    err->kind = HAMR_CODEC_OK;
    err->offset = 0;
    err->path[0] = '\0';
    err->message = NULL;
  }
  int c0 = sr_peek(&r);
  if (c0 == ' ' || c0 == '\t' || c0 == '\r' || c0 == '\n') {
    sr_fail(&r, HAMR_CODEC_ERR_SYNTAX, "whitespace before the value");
  }
  sr_value(&r, d, (uint8_t *) value);
  if (sr_ok(&r)) {
    size_t end = r.pos;
    if (consumed != NULL) *consumed = end;
    if (!allow_trailing) {
      sr_ws(&r);
      if (r.pos != r.len) sr_fail(&r, HAMR_CODEC_ERR_TRAILING, "input after the value");
    }
  } else if (consumed != NULL) {
    *consumed = 0;
  }
  return r.status;
}

static size_t sj_max_size(const hamr_codec *c, const hamr_desc *d) {
  sj s;
  sj_init(&s, c, true, NULL, NULL);
  sj_value(&s, d, NULL, 0, true);
  return s.status == HAMR_CODEC_OK ? s.count : 0;
}

hamr_codec hamr_sergen_json_codec(const hamr_sergen_json_annotations *a, const hamr_sergen_json_options *o) {
  hamr_codec c;
  c.id = HAMR_SERGEN_JSON_ID;
  c.version = HAMR_SERGEN_JSON_VERSION;
  c.caps = HAMR_CAP_NO_ALLOC;
  c.wire = HAMR_WIRE_JSON;
  c.annotations = a;
  c.annotations_hashes = a != NULL ? a->root_hashes : NULL;
  c.n_annotations_hashes = a != NULL && a->root_hashes != NULL ? a->n : 0;
  c.options = o;
  c.encode = sj_encode;
  c.decode = sj_decode;
  c.max_size = sj_max_size;
  return c;
}
