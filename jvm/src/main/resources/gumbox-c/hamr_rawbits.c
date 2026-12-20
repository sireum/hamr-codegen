/* The rawBits sidecar (hamr_rawbits.h): collecting, reading, applying and naming entries, by walking the
 * descriptors. */
#include <string.h>

#include "hamr_rawbits.h"

static void rb_clear(hamr_codec_error *err) {
  if (err != NULL) {
    err->kind = HAMR_CODEC_OK;
    err->offset = 0;
    err->path[0] = '\0';
    err->message = NULL;
  }
}

static hamr_codec_status rb_fail(hamr_codec_error *err, hamr_codec_status kind, const char *path, size_t path_len,
                                 const char *message) {
  if (err != NULL) {
    if (path_len > HAMR_CODEC_PATH_MAX - 1) {
      path_len = HAMR_CODEC_PATH_MAX - 1;
    }
    err->kind = kind;
    err->offset = 0;
    if (path_len > 0) {
      memcpy(err->path, path, path_len);
    }
    err->path[path_len] = '\0';
    err->message = message;
  }
  return kind;
}

static bool rb_leaf(uint32_t kind) {
  return kind == HAMR_K_F32 || kind == HAMR_K_F64 || kind == HAMR_K_CHAR;
}

/* the F32, F64 and Character values of d, saturated at UINT32_MAX (a value of at most UINT32_MAX bytes
 * has fewer than 2^30) */
static uint64_t rb_count(const hamr_desc *d) {
  uint64_t n = 0;
  switch (d->kind) {
    case HAMR_K_F32:
    case HAMR_K_F64:
    case HAMR_K_CHAR:
      return 1;
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      for (uint32_t i = 0; i < d->n_fields; i++) {
        if (d->fields[i].offset != HAMR_DESC_NO_STORAGE) {
          n += rb_count(d->fields[i].type);
          if (n > UINT32_MAX) {
            return UINT32_MAX;
          }
        }
      }
      return n;
    case HAMR_K_ARRAY:
      n = rb_count(d->elem) * (uint64_t) d->length;
      return n > UINT32_MAX ? UINT32_MAX : n;
    default:
      return 0;
  }
}

void hamr_rawbits_init(hamr_rawbits *s, hamr_rawbits_entry *storage, size_t cap) {
  s->entries = storage;
  s->cap = cap;
  s->n = 0;
}

uint32_t hamr_rawbits_max(const hamr_desc *d) {
  return (uint32_t) rb_count(d);
}

bool hamr_rawbits_needed(uint32_t caps, uint32_t kind, uint64_t bits) {
  switch (kind) {
    case HAMR_K_F32: {
      uint32_t b = (uint32_t) bits;
      return (caps & HAMR_CAP_NAN_BITS) == 0 && (b & 0x7fffffffu) > 0x7f800000u && b != HAMR_RAWBITS_F32_NAN;
    }
    case HAMR_K_F64:
      return (caps & HAMR_CAP_NAN_BITS) == 0 && (bits & 0x7fffffffffffffffu) > 0x7ff0000000000000u &&
             bits != HAMR_RAWBITS_F64_NAN;
    case HAMR_K_CHAR:
      return (caps & HAMR_CAP_ANY_CHAR) == 0 && (uint32_t) bits > 0x10FFFFu;
    default:
      return false;
  }
}

static uint64_t rb_read(uint32_t kind, const uint8_t *v) {
  if (kind == HAMR_K_F64) {
    uint64_t b;
    memcpy(&b, v, 8);
    return b;
  }
  uint32_t b;
  memcpy(&b, v, 4);
  return b;
}

static uint64_t rb_placeholder(uint32_t kind) {
  return kind == HAMR_K_F32 ? HAMR_RAWBITS_F32_NAN : kind == HAMR_K_F64 ? HAMR_RAWBITS_F64_NAN : HAMR_RAWBITS_CHAR_PLACEHOLDER;
}

/* --- collect --- */

typedef struct rb_collector {
  uint32_t caps;
  const uint8_t *value;
  hamr_rawbits *s;
  uint32_t ordinal;
  bool full;
  hamr_rawbits_entry overflow; /* the first entry that did not fit */
} rb_collector;

static void rb_collect(rb_collector *c, const hamr_desc *d, uint32_t off) {
  switch (d->kind) {
    case HAMR_K_F32:
    case HAMR_K_F64:
    case HAMR_K_CHAR: {
      uint64_t bits = rb_read(d->kind, c->value + off);
      if (hamr_rawbits_needed(c->caps, d->kind, bits)) {
        hamr_rawbits_entry e;
        e.ordinal = c->ordinal;
        e.offset = off;
        e.kind = d->kind;
        e.bits = bits;
        if (c->s->n < c->s->cap) {
          c->s->entries[c->s->n++] = e;
        } else if (!c->full) {
          c->full = true;
          c->overflow = e;
        }
      }
      c->ordinal++;
      return;
    }
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      for (uint32_t i = 0; i < d->n_fields; i++) {
        const hamr_field *f = &d->fields[i];
        if (f->offset == HAMR_DESC_NO_STORAGE) {
          continue;
        }
        if (f->present_offset != HAMR_DESC_NO_STORAGE && c->value[off + f->present_offset] == 0) {
          c->ordinal += (uint32_t) rb_count(f->type); /* an absent value: never read */
          continue;
        }
        rb_collect(c, f->type, off + f->offset);
      }
      return;
    case HAMR_K_ARRAY: {
      if (rb_count(d->elem) == 0) {
        return;
      }
      for (uint32_t i = 0; i < d->length; i++) {
        rb_collect(c, d->elem, off + d->elems_offset + i * d->elem->size);
      }
      return;
    }
    default:
      return;
  }
}

hamr_codec_status hamr_rawbits_collect(uint32_t caps, const hamr_desc *d, const void *value, hamr_rawbits *s,
                                       hamr_codec_error *err) {
  rb_clear(err);
  rb_collector c;
  c.caps = caps;
  c.value = (const uint8_t *) value;
  c.s = s;
  c.ordinal = 0;
  c.full = false;
  s->n = 0;
  rb_collect(&c, d, 0);
  if (c.full) {
    char p[HAMR_CODEC_PATH_MAX];
    size_t n = 0;
    if (!hamr_rawbits_path(d, &c.overflow, p, sizeof p, &n)) {
      n = strlen(p); /* the path's beginning, as other errors truncate */
    }
    return rb_fail(err, HAMR_CODEC_ERR_FULL, p, n, "the sidecar is full");
  }
  return HAMR_CODEC_OK;
}

/* --- paths --- */

typedef struct rb_buf {
  char *buf;
  size_t cap;
  size_t len;
  bool ok;
} rb_buf;

/* appends t[0..n), or what fits of it (the path then does not fit: ok is false, buf its beginning) */
static void rb_put(rb_buf *b, const char *t, size_t n) {
  if (!b->ok) {
    return;
  }
  if (n > b->cap - 1 - b->len) {
    n = b->cap - 1 - b->len;
    b->ok = false;
  }
  memcpy(b->buf + b->len, t, n);
  b->len += n;
  b->buf[b->len] = '\0';
}

static void rb_put_index(rb_buf *b, uint32_t i) {
  char digits[12];
  size_t k = sizeof digits;
  digits[--k] = ']';
  do {
    digits[--k] = (char) ('0' + i % 10u);
    i /= 10u;
  } while (i > 0);
  digits[--k] = '[';
  rb_put(b, digits + k, sizeof digits - k);
}

bool hamr_rawbits_path(const hamr_desc *d, const hamr_rawbits_entry *e, char *buf, size_t cap, size_t *len) {
  if (cap == 0) {
    return false;
  }
  rb_buf b;
  b.buf = buf;
  b.cap = cap;
  b.len = 0;
  b.ok = true;
  buf[0] = '\0';
  uint32_t base = 0;
  uint32_t t = e->offset;
  for (;;) {
    switch (d->kind) {
      case HAMR_K_F32:
      case HAMR_K_F64:
      case HAMR_K_CHAR:
        if (t != base || d->kind != e->kind || !b.ok) {
          return false;
        }
        *len = b.len;
        return true;
      case HAMR_K_RECORD:
      case HAMR_K_CONTAINER: {
        const hamr_field *f = NULL;
        for (uint32_t i = 0; i < d->n_fields && f == NULL; i++) {
          const hamr_field *g = &d->fields[i];
          if (g->offset != HAMR_DESC_NO_STORAGE && t >= base + g->offset && t - (base + g->offset) < g->type->size) {
            f = g;
          }
        }
        if (f == NULL || f->name[0] == '\0' || strpbrk(f->name, ".[") != NULL) {
          return false;
        }
        if (b.len > 0) {
          rb_put(&b, ".", 1);
        }
        rb_put(&b, f->name, strlen(f->name));
        base += f->offset;
        d = f->type;
        break;
      }
      case HAMR_K_ARRAY: {
        if (t < base + d->elems_offset || d->elem->size == 0) {
          return false;
        }
        uint32_t i = (t - base - d->elems_offset) / d->elem->size;
        if (i >= d->length) {
          return false;
        }
        rb_put_index(&b, i);
        base += d->elems_offset + i * d->elem->size;
        d = d->elem;
        break;
      }
      default:
        return false;
    }
  }
}

/* --- text sizes --- */

static size_t rb_sat_add(size_t a, size_t b) {
  return a > SIZE_MAX - b ? SIZE_MAX : a + b;
}

static size_t rb_sat_mul(size_t a, size_t b) {
  return (b != 0 && a > SIZE_MAX / b) ? SIZE_MAX : a * b;
}

static size_t rb_digits(uint32_t i) {
  size_t n = 1;
  while (i >= 10u) {
    i /= 10u;
    n++;
  }
  return n;
}

/* the longest path of a leaf of d (top: d is the root, so a field has no leading '.') */
static size_t rb_path_max(const hamr_desc *d, bool top) {
  size_t m = 0;
  switch (d->kind) {
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      for (uint32_t i = 0; i < d->n_fields; i++) {
        const hamr_field *f = &d->fields[i];
        if (f->offset == HAMR_DESC_NO_STORAGE || rb_count(f->type) == 0) {
          continue;
        }
        size_t n = rb_sat_add(rb_sat_add(strlen(f->name), top ? 0u : 1u), rb_path_max(f->type, false));
        if (n > m) {
          m = n;
        }
      }
      return m;
    case HAMR_K_ARRAY:
      if (rb_count(d->elem) == 0 || d->length == 0) {
        return 0;
      }
      return rb_sat_add(rb_digits(d->length - 1u) + 2u, rb_path_max(d->elem, false));
    default:
      return 0;
  }
}

/* the sum of the paths of d's leaves */
static size_t rb_paths_size(const hamr_desc *d, bool top) {
  size_t s = 0;
  switch (d->kind) {
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      for (uint32_t i = 0; i < d->n_fields; i++) {
        const hamr_field *f = &d->fields[i];
        size_t c = f->offset == HAMR_DESC_NO_STORAGE ? 0u : (size_t) rb_count(f->type);
        if (c == 0) {
          continue;
        }
        size_t own = rb_sat_mul(c, rb_sat_add(strlen(f->name), top ? 0u : 1u));
        s = rb_sat_add(s, rb_sat_add(own, rb_paths_size(f->type, false)));
      }
      return s;
    case HAMR_K_ARRAY: {
      size_t c = (size_t) rb_count(d->elem);
      if (c == 0) {
        return 0;
      }
      /* the indices' text, [0] to [length-1]: digits summed by decade */
      size_t idx = 0;
      uint64_t lo = 0;
      size_t w = 1;
      while (lo < d->length) {
        uint64_t hi = lo == 0 ? 10u : lo * 10u;
        uint64_t n = (hi < d->length ? hi : d->length) - lo;
        idx = rb_sat_add(idx, rb_sat_mul((size_t) n, w + 2u));
        lo = hi;
        w++;
      }
      return rb_sat_add(rb_sat_mul(c, idx), rb_sat_mul(d->length, rb_paths_size(d->elem, false)));
    }
    default:
      return 0;
  }
}

size_t hamr_rawbits_path_max(const hamr_desc *d) {
  return rb_path_max(d, true);
}

size_t hamr_rawbits_paths_size(const hamr_desc *d) {
  return rb_paths_size(d, true);
}

size_t hamr_rawbits_hex(const hamr_rawbits_entry *e, char *buf) {
  static const char hex[] = "0123456789abcdef";
  size_t digits = e->kind == HAMR_K_F64 ? 16 : 8;
  buf[0] = '0';
  buf[1] = 'x';
  for (size_t i = 0; i < digits; i++) {
    buf[2 + i] = hex[(e->bits >> (4 * (digits - 1 - i))) & 0xFu];
  }
  buf[2 + digits] = '\0';
  return 2 + digits;
}

/* --- add --- */

/* resolves a path in the value of d to an F32, F64 or Character value: its offset, kind and ordinal;
 * NULL, or the reason it does not */
static const char *rb_resolve(const hamr_desc *d, const uint8_t *value, const char *p, size_t len, hamr_rawbits_entry *e) {
  size_t i = 0;
  uint32_t base = 0;
  uint64_t ordinal = 0;
  bool first = true;
  for (;;) {
    switch (d->kind) {
      case HAMR_K_F32:
      case HAMR_K_F64:
      case HAMR_K_CHAR:
        if (i != len) {
          return "the path continues past a float or Character";
        }
        e->offset = base;
        e->kind = d->kind;
        e->ordinal = (uint32_t) ordinal;
        return NULL;
      case HAMR_K_RECORD:
      case HAMR_K_CONTAINER: {
        if (i == len) {
          return "the path names no float or Character";
        }
        if (!first) {
          if (p[i] != '.') {
            return "a malformed path";
          }
          i++;
        }
        size_t start = i;
        while (i < len && p[i] != '.' && p[i] != '[') {
          i++;
        }
        if (i == start) {
          return "a malformed path";
        }
        const hamr_field *f = NULL;
        for (uint32_t k = 0; k < d->n_fields && f == NULL; k++) {
          const hamr_field *g = &d->fields[k];
          if (strlen(g->name) == i - start && memcmp(g->name, p + start, i - start) == 0) {
            f = g;
          } else if (g->offset != HAMR_DESC_NO_STORAGE) {
            ordinal += rb_count(g->type);
          }
        }
        if (f == NULL) {
          return "the path names no field";
        }
        if (f->offset == HAMR_DESC_NO_STORAGE) {
          return "the path names a pure event";
        }
        if (f->present_offset != HAMR_DESC_NO_STORAGE && value[base + f->present_offset] == 0) {
          return "the path names an absent option's value";
        }
        base += f->offset;
        d = f->type;
        break;
      }
      case HAMR_K_ARRAY: {
        if (i == len) {
          return "the path names no float or Character";
        }
        if (p[i] != '[') {
          return "a malformed path";
        }
        i++;
        size_t start = i;
        uint64_t n = 0;
        while (i < len && p[i] >= '0' && p[i] <= '9') {
          if (n <= UINT32_MAX) {
            n = n * 10u + (uint64_t) (p[i] - '0');
          }
          i++;
        }
        if (i == start || i == len || p[i] != ']' || (p[start] == '0' && i - start > 1)) {
          return "a malformed path";
        }
        i++;
        if (n >= d->length) {
          return "an index out of range";
        }
        ordinal += n * rb_count(d->elem);
        base += d->elems_offset + (uint32_t) n * d->elem->size;
        d = d->elem;
        break;
      }
      default:
        return "the path names no float or Character";
    }
    first = false;
  }
}

static bool rb_hex(const char *h, size_t len, size_t digits, uint64_t *bits) {
  if (len != 2 + digits || h[0] != '0' || h[1] != 'x') {
    return false;
  }
  uint64_t b = 0;
  for (size_t i = 2; i < len; i++) {
    char c = h[i];
    uint64_t v;
    if (c >= '0' && c <= '9') {
      v = (uint64_t) (c - '0');
    } else if (c >= 'a' && c <= 'f') {
      v = (uint64_t) (c - 'a' + 10);
    } else {
      return false;
    }
    b = (b << 4) | v;
  }
  *bits = b;
  return true;
}

hamr_codec_status hamr_rawbits_add(uint32_t caps, const hamr_desc *d, const void *value, const char *path,
                                   size_t path_len, const char *hex, size_t hex_len, hamr_rawbits *s,
                                   hamr_codec_error *err) {
  rb_clear(err);
  const uint8_t *v = (const uint8_t *) value;
  hamr_rawbits_entry e;
  const char *why = rb_resolve(d, v, path, path_len, &e);
  if (why != NULL) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, why);
  }
  if (s->n > 0 && e.ordinal <= s->entries[s->n - 1].ordinal) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "an entry out of walk order, or a duplicate");
  }
  if (!rb_hex(hex, hex_len, e.kind == HAMR_K_F64 ? 16 : 8, &e.bits)) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "malformed bits, or bits of the wrong width");
  }
  if (e.kind != HAMR_K_CHAR && (caps & HAMR_CAP_NAN_BITS) != 0) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "the codec keeps every NaN's bits itself");
  }
  if (e.kind == HAMR_K_CHAR && (caps & HAMR_CAP_ANY_CHAR) != 0) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "the codec keeps every Character itself");
  }
  if (!hamr_rawbits_needed(caps, e.kind, e.bits)) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "bits the codec holds itself");
  }
  if (rb_read(e.kind, v + e.offset) != rb_placeholder(e.kind)) {
    return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, path, path_len, "the decoded value is not the placeholder");
  }
  if (s->n >= s->cap) {
    return rb_fail(err, HAMR_CODEC_ERR_FULL, path, path_len, "the sidecar is full");
  }
  s->entries[s->n++] = e;
  return HAMR_CODEC_OK;
}

/* --- apply --- */

hamr_codec_status hamr_rawbits_apply(const hamr_desc *d, void *value, const hamr_rawbits *s, hamr_codec_error *err) {
  rb_clear(err);
  uint8_t *v = (uint8_t *) value;
  for (size_t i = 0; i < s->n; i++) {
    const hamr_rawbits_entry *e = &s->entries[i];
    uint32_t width = e->kind == HAMR_K_F64 ? 8u : 4u;
    if (!rb_leaf(e->kind) || e->offset > d->size || d->size - e->offset < width) {
      return rb_fail(err, HAMR_CODEC_ERR_RAWBITS, NULL, 0, "an entry outside the value");
    }
    if (width == 8) {
      memcpy(v + e->offset, &e->bits, 8);
    } else {
      uint32_t b = (uint32_t) e->bits;
      memcpy(v + e->offset, &b, 4);
    }
  }
  return HAMR_CODEC_OK;
}
