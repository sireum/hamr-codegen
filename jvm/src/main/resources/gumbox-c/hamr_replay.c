/* The replay envelope (hamr_replay.h): writer, size bound and strict reader. */
#include <string.h>

#include "hamr_replay.h"

const char *hamr_replay_predicate_name(uint32_t predicate) {
  switch (predicate) {
    case HAMR_PRED_CEP_PRE: return "CEP-Pre";
    case HAMR_PRED_CEP_POST: return "CEP-Post";
    case HAMR_PRED_IEP_POST: return "IEP-Post";
    default: return NULL;
  }
}

bool hamr_replay_needs_pre(uint32_t predicate) {
  return predicate == HAMR_PRED_CEP_PRE || predicate == HAMR_PRED_CEP_POST;
}

bool hamr_replay_needs_post(uint32_t predicate) {
  return predicate == HAMR_PRED_CEP_POST || predicate == HAMR_PRED_IEP_POST;
}

static void ev_clear(hamr_codec_error *err) {
  if (err != NULL) {
    err->kind = HAMR_CODEC_OK;
    err->offset = 0;
    err->path[0] = '\0';
    err->message = NULL;
  }
}

static hamr_codec_status ev_fail(hamr_codec_error *err, hamr_codec_status kind, size_t offset, const char *message) {
  if (err != NULL) {
    err->kind = kind;
    err->offset = offset;
    err->path[0] = '\0';
    err->message = message;
  }
  return kind;
}

/* prefixes err->path with pre: or post: (truncating at the end) */
static void ev_prefix(hamr_codec_error *err, const char *prefix) {
  if (err == NULL) {
    return;
  }
  size_t p = strlen(prefix);
  size_t n = 0;
  while (n < HAMR_CODEC_PATH_MAX - 1 && err->path[n] != '\0') {
    n++;
  }
  if (n + p > HAMR_CODEC_PATH_MAX - 1) {
    n = HAMR_CODEC_PATH_MAX - 1 - p;
  }
  memmove(err->path + p, err->path, n);
  memcpy(err->path, prefix, p);
  err->path[n + p] = '\0';
}

/* a header string: printable ASCII without '"' or '\' (written and read without escapes) */
static bool ev_plain(const char *s, size_t n) {
  for (size_t i = 0; i < n; i++) {
    unsigned char c = (unsigned char) s[i];
    if (c < 0x20u || c > 0x7Eu || c == '"' || c == '\\') {
      return false;
    }
  }
  return true;
}

/* the roots' consistency with a predicate: each container the predicate needs, of its role, of one
 * thread with a root hash, none other; NULL or the reason */
static const char *ev_roots(uint32_t predicate, const hamr_replay_roots *r) {
  if (hamr_replay_predicate_name(predicate) == NULL) {
    return "an unknown predicate";
  }
  if (hamr_replay_needs_pre(predicate) != (r->pre_desc != NULL) || hamr_replay_needs_post(predicate) != (r->post_desc != NULL)) {
    return "the containers do not fit the predicate";
  }
  if ((r->pre_desc != NULL && (r->pre == NULL || r->pre_desc->kind != HAMR_K_CONTAINER || r->pre_desc->role != HAMR_ROLE_PRE)) ||
      (r->post_desc != NULL && (r->post == NULL || r->post_desc->kind != HAMR_K_CONTAINER || r->post_desc->role != HAMR_ROLE_POST))) {
    return "a container missing or not of its role";
  }
  const hamr_desc *a = r->pre_desc != NULL ? r->pre_desc : r->post_desc;
  if (a->thread == NULL || a->schema == NULL || (r->pre_desc != NULL && r->post_desc != NULL &&
      (r->post_desc->thread == NULL || r->post_desc->schema == NULL || strcmp(r->pre_desc->thread, r->post_desc->thread) != 0))) {
    return "containers of two threads, or without a thread or root hash";
  }
  return NULL;
}

/* the codec's annotation hash of a descriptor, or NULL (none, or an id past its table) */
static const char *ev_ann(const hamr_codec *c, const hamr_desc *d) {
  return c->annotations_hashes != NULL && d->id < c->n_annotations_hashes ? c->annotations_hashes[d->id] : NULL;
}

/* --- writer --- */

typedef struct ew {
  hamr_writer *out;
  bool measure;  /* count the longest text instead of writing */
  size_t count;
  hamr_codec_status st;
} ew;

static void ew_put(ew *w, const char *s, size_t n) {
  if (w->measure) {
    w->count = n > SIZE_MAX - w->count ? SIZE_MAX : w->count + n;
    return;
  }
  if (w->st == HAMR_CODEC_OK && n > 0 && !w->out->write(w->out->ctx, (const uint8_t *) s, n)) {
    w->st = HAMR_CODEC_ERR_FULL;
  }
}

static void ew_str(ew *w, const char *s) {
  ew_put(w, s, strlen(s));
}

static void ew_uint(ew *w, uint64_t u) {
  char d[24];
  size_t k = sizeof d;
  do {
    d[--k] = (char) ('0' + u % 10u);
    u /= 10u;
  } while (u > 0);
  ew_put(w, d + k, sizeof d - k);
}

static void ew_quoted(ew *w, const char *s) {
  ew_put(w, "\"", 1);
  ew_str(w, s);
  ew_put(w, "\"", 1);
}

/* a payload as a JSON string, escaped (HAMR_WIRE_TEXT) */
typedef struct ew_escaper {
  hamr_writer *out;
} ew_escaper;

static bool ew_escape_write(void *ctx, const uint8_t *b, size_t n) {
  ew_escaper *e = (ew_escaper *) ctx;
  static const char hex[] = "0123456789abcdef";
  for (size_t i = 0; i < n; i++) {
    uint8_t c = b[i];
    char t[6];
    size_t k;
    if (c == '"' || c == '\\') {
      t[0] = '\\';
      t[1] = (char) c;
      k = 2;
    } else if (c < 0x20u || c == 0x7Fu) {
      t[0] = '\\'; t[1] = 'u'; t[2] = '0'; t[3] = '0'; t[4] = hex[c >> 4]; t[5] = hex[c & 0xFu];
      k = 6;
    } else {
      t[0] = (char) c;
      k = 1;
    }
    if (!e->out->write(e->out->ctx, (const uint8_t *) t, k)) {
      return false;
    }
  }
  return true;
}

/* a payload as base64 (HAMR_WIRE_BINARY, RFC 4648, padded) */
typedef struct ew_base64 {
  hamr_writer *out;
  uint8_t carry[3];
  size_t n;
} ew_base64;

static const char ev_b64[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

static bool ew_b64_write(void *ctx, const uint8_t *b, size_t n) {
  ew_base64 *e = (ew_base64 *) ctx;
  for (size_t i = 0; i < n; i++) {
    e->carry[e->n++] = b[i];
    if (e->n == 3) {
      char t[4] = {ev_b64[e->carry[0] >> 2], ev_b64[((e->carry[0] & 3u) << 4) | (e->carry[1] >> 4)],
                   ev_b64[((e->carry[1] & 15u) << 2) | (e->carry[2] >> 6)], ev_b64[e->carry[2] & 63u]};
      e->n = 0;
      if (!e->out->write(e->out->ctx, (const uint8_t *) t, 4)) {
        return false;
      }
    }
  }
  return true;
}

static bool ew_b64_finish(ew_base64 *e) {
  if (e->n == 0) {
    return true;
  }
  uint8_t c1 = e->n > 1 ? e->carry[1] : 0;
  char t[4] = {ev_b64[e->carry[0] >> 2], ev_b64[((e->carry[0] & 3u) << 4) | (c1 >> 4)],
               e->n > 1 ? ev_b64[(c1 & 15u) << 2] : '=', '='};
  e->n = 0;
  return e->out->write(e->out->ctx, (const uint8_t *) t, 4);
}

/* the payload's longest text: JSON as is, TEXT escaped (at most 6 bytes a byte) and quoted, BINARY base64 and quoted */
static size_t ew_wire_max(uint32_t wire, size_t m) {
  if (m == 0) {
    return SIZE_MAX;
  }
  switch (wire) {
    case HAMR_WIRE_JSON: return m;
    case HAMR_WIRE_TEXT: return m > (SIZE_MAX - 2) / 6 ? SIZE_MAX : 6 * m + 2;
    case HAMR_WIRE_BINARY: return m / 3 + 1 > (SIZE_MAX - 2) / 4 ? SIZE_MAX : 4 * ((m + 2) / 3) + 2;
    default: return SIZE_MAX;
  }
}

static hamr_codec_status ew_payload(ew *w, const hamr_codec *c, const hamr_desc *d, const void *v, hamr_codec_error *err) {
  if (w->measure) {
    size_t m = ew_wire_max(c->wire, hamr_codec_max_size(c, d));
    w->count = m > SIZE_MAX - w->count ? SIZE_MAX : w->count + m;
    return HAMR_CODEC_OK;
  }
  if (w->st != HAMR_CODEC_OK) {
    return w->st;
  }
  hamr_codec_status s;
  switch (c->wire) {
    case HAMR_WIRE_JSON:
      return hamr_codec_encode(c, d, v, w->out, err);
    case HAMR_WIRE_TEXT: {
      ew_escaper e = {w->out};
      hamr_writer ww = {ew_escape_write, &e};
      ew_put(w, "\"", 1);
      s = w->st != HAMR_CODEC_OK ? w->st : hamr_codec_encode(c, d, v, &ww, err);
      ew_put(w, "\"", 1);
      return s != HAMR_CODEC_OK ? s : w->st;
    }
    case HAMR_WIRE_BINARY: {
      ew_base64 e;
      e.out = w->out;
      e.n = 0;
      hamr_writer ww = {ew_b64_write, &e};
      ew_put(w, "\"", 1);
      s = w->st != HAMR_CODEC_OK ? w->st : hamr_codec_encode(c, d, v, &ww, err);
      if (s == HAMR_CODEC_OK && !ew_b64_finish(&e)) {
        s = HAMR_CODEC_ERR_FULL;
      }
      ew_put(w, "\"", 1);
      return s != HAMR_CODEC_OK ? s : w->st;
    }
    default:
      return HAMR_CODEC_ERR_UNSUPPORTED;
  }
}

/* one root's sidecar entries ("pre:path" : "0x..."), each after a separator once any was written */
static hamr_codec_status ew_sidecar(ew *w, const hamr_codec *c, const char *prefix, const hamr_desc *d, const void *v,
                                    hamr_rawbits_entry *entries, size_t cap, bool *any, hamr_codec_error *err) {
  if (w->measure) {
    /* every leaf: ", \"" prefix path "\" : \"" at most 18 hex "\"" */
    size_t n = hamr_rawbits_max(d);
    size_t per = 3 + strlen(prefix) + 5 + 18 + 1;
    size_t p = hamr_rawbits_paths_size(d);
    size_t add = (n != 0 && per > SIZE_MAX / n) ? SIZE_MAX : n * per;
    add = p > SIZE_MAX - add ? SIZE_MAX : add + p;
    w->count = add > SIZE_MAX - w->count ? SIZE_MAX : w->count + add;
    return HAMR_CODEC_OK;
  }
  hamr_rawbits s;
  hamr_rawbits_init(&s, entries, cap);
  hamr_codec_status st = hamr_rawbits_collect(c->caps, d, v, &s, err);
  if (st != HAMR_CODEC_OK) {
    ev_prefix(err, prefix);
    return st;
  }
  for (size_t i = 0; i < s.n; i++) {
    char p[HAMR_CODEC_PATH_MAX];
    char h[HAMR_RAWBITS_HEX_BUF];
    size_t pn = 0;
    if (!hamr_rawbits_path(d, &s.entries[i], p, sizeof p, &pn) || !ev_plain(p, pn)) { /* keys are written raw */
      st = ev_fail(err, HAMR_CODEC_ERR_UNSUPPORTED, 0, "a value path that is too long, or would not read back");
      if (err != NULL) {
        memcpy(err->path, p, strlen(p) + 1);
        ev_prefix(err, prefix);
      }
      return st;
    }
    size_t hn = hamr_rawbits_hex(&s.entries[i], h);
    ew_put(w, *any ? ", \"" : " \"", *any ? 3 : 2);
    ew_str(w, prefix);
    ew_put(w, p, pn);
    ew_put(w, "\" : \"", 5);
    ew_put(w, h, hn);
    ew_put(w, "\"", 1);
    *any = true;
  }
  return w->st;
}

/* the envelope, written or measured */
static hamr_codec_status ew_envelope(ew *w, const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *r,
                                     hamr_rawbits_entry *entries, size_t cap, hamr_codec_error *err) {
  const hamr_desc *ds[2] = {r->pre_desc, r->post_desc};
  const void *vs[2] = {r->pre, r->post};
  static const char *const names[2] = {"pre", "post"};
  static const char *const prefixes[2] = {"pre:", "post:"};
  const hamr_desc *any = ds[0] != NULL ? ds[0] : ds[1];
  ew_str(w, "{\n  \"envelope\" : ");
  ew_uint(w, HAMR_ENVELOPE_VERSION);
  ew_str(w, ",\n  \"codec\" : { \"id\" : ");
  ew_quoted(w, c->id);
  ew_str(w, ", \"version\" : ");
  ew_uint(w, c->version);
  ew_str(w, ", \"annotations\" : ");
  if (c->annotations_hashes == NULL) {
    ew_str(w, "null");
  } else {
    ew_str(w, "{ ");
    bool first = true;
    for (int k = 0; k < 2; k++) {
      if (ds[k] == NULL) {
        continue;
      }
      ew_str(w, first ? "\"" : ", \"");
      ew_str(w, names[k]);
      ew_str(w, "\" : ");
      ew_quoted(w, ev_ann(c, ds[k]));
      first = false;
    }
    ew_str(w, " }");
  }
  ew_str(w, " },\n  \"thread\" : ");
  ew_quoted(w, any->thread);
  ew_str(w, ",\n  \"predicate\" : ");
  ew_quoted(w, hamr_replay_predicate_name(predicate));
  ew_str(w, ",\n  \"schema\" : { ");
  bool first = true;
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    ew_str(w, first ? "\"" : ", \"");
    ew_str(w, names[k]);
    ew_str(w, "\" : ");
    ew_quoted(w, ds[k]->schema);
    first = false;
  }
  ew_str(w, " }");
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    ew_str(w, ",\n  \"");
    ew_str(w, names[k]);
    ew_str(w, "\" : ");
    hamr_codec_status s = ew_payload(w, c, ds[k], vs[k], err);
    if (s != HAMR_CODEC_OK) {
      if (s != HAMR_CODEC_ERR_FULL) {
        ev_prefix(err, prefixes[k]);
      } else {
        ev_fail(err, s, 0, "the writer is full");
      }
      return s;
    }
  }
  ew_str(w, ",\n  \"rawBits\" : {");
  bool some = false;
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    hamr_codec_status s = ew_sidecar(w, c, prefixes[k], ds[k], vs[k], entries, cap, &some, err);
    if (s != HAMR_CODEC_OK) {
      return s == HAMR_CODEC_ERR_FULL && err != NULL && err->kind != HAMR_CODEC_ERR_FULL ? ev_fail(err, s, 0, "the writer is full") : s;
    }
  }
  ew_str(w, some || w->measure ? " }\n}\n" : "}\n}\n");
  if (w->st != HAMR_CODEC_OK) {
    return ev_fail(err, w->st, 0, "the writer is full");
  }
  return HAMR_CODEC_OK;
}

/* the header strings, plain ASCII, and the annotation hashes the codec needs */
static const char *ew_check(const hamr_codec *c, const hamr_replay_roots *r) {
  const hamr_desc *ds[2] = {r->pre_desc, r->post_desc};
  if (c->wire != HAMR_WIRE_JSON && c->wire != HAMR_WIRE_TEXT && c->wire != HAMR_WIRE_BINARY) {
    return "an unknown wire kind";
  }
  if (!ev_plain(c->id, strlen(c->id))) {
    return "a codec id that needs escapes";
  }
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    if (!ev_plain(ds[k]->thread, strlen(ds[k]->thread)) || !ev_plain(ds[k]->schema, strlen(ds[k]->schema))) {
      return "a thread or root hash that needs escapes";
    }
    if (c->annotations_hashes != NULL) {
      const char *h = ev_ann(c, ds[k]);
      if (h == NULL || !ev_plain(h, strlen(h))) {
        return "a container without an annotation hash";
      }
    }
  }
  return NULL;
}

hamr_codec_status hamr_envelope_write(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots,
                                      hamr_rawbits_entry *entries, size_t cap, hamr_writer *out, hamr_codec_error *err) {
  ev_clear(err);
  const char *why = ev_roots(predicate, roots);
  if (why == NULL) {
    why = ew_check(c, roots);
  }
  if (why != NULL) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, 0, why);
  }
  ew w;
  w.out = out;
  w.measure = false;
  w.count = 0;
  w.st = HAMR_CODEC_OK;
  return ew_envelope(&w, c, predicate, roots, entries, cap, err);
}

size_t hamr_envelope_max_size(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots) {
  if (ev_roots(predicate, roots) != NULL || ew_check(c, roots) != NULL) {
    return 0;
  }
  ew w;
  w.out = NULL;
  w.measure = true;
  w.count = 0;
  w.st = HAMR_CODEC_OK;
  ew_envelope(&w, c, predicate, roots, NULL, 0, NULL);
  return w.count == SIZE_MAX ? 0 : w.count;
}

/* --- reader --- */

typedef struct er {
  const uint8_t *in;
  size_t len;
  size_t pos;
  hamr_codec_error *err;
  hamr_codec_status st;
} er;

static bool er_fail(er *r, size_t at, const char *message) {
  if (r->st == HAMR_CODEC_OK) {
    r->st = ev_fail(r->err, HAMR_CODEC_ERR_ENVELOPE, at, message);
  }
  return false;
}

/* the caller's scratch space is too small: a resource error, not the record's */
static bool er_full(er *r, size_t at) {
  if (r->st == HAMR_CODEC_OK) {
    r->st = ev_fail(r->err, HAMR_CODEC_ERR_FULL, at, "the scratch space is too small");
  }
  return false;
}

static void er_ws(er *r) {
  while (r->pos < r->len && (r->in[r->pos] == ' ' || r->in[r->pos] == '\t' || r->in[r->pos] == '\n' || r->in[r->pos] == '\r')) {
    r->pos++;
  }
}

static bool er_char(er *r, char c) {
  er_ws(r);
  if (r->pos >= r->len || r->in[r->pos] != (uint8_t) c) {
    return er_fail(r, r->pos, c == '}' ? "a missing '}', or an extra key" :
                              c == ',' && r->pos < r->len && r->in[r->pos] == '}' ? "a missing key" : "malformed envelope");
  }
  r->pos++;
  return true;
}

/* a header string: its span (no escapes, printable ASCII) */
static bool er_str(er *r, const char **s, size_t *n) {
  er_ws(r);
  size_t at = r->pos;
  if (r->pos >= r->len || r->in[r->pos] != '"') {
    return er_fail(r, at, "a string expected");
  }
  size_t i = ++r->pos;
  while (i < r->len && r->in[i] != '"') {
    if (r->in[i] < 0x20u || r->in[i] > 0x7Eu || r->in[i] == '\\') {
      return er_fail(r, i, "a header string with an escape or a character outside printable ASCII");
    }
    i++;
  }
  if (i >= r->len) {
    return er_fail(r, at, "an unterminated string");
  }
  *s = (const char *) r->in + r->pos;
  *n = i - r->pos;
  r->pos = i + 1;
  return true;
}

static bool er_is(const char *s, size_t n, const char *t) {
  return strlen(t) == n && memcmp(s, t, n) == 0;
}

/* "key" : */
static bool er_key(er *r, const char *key) {
  const char *s;
  size_t n;
  size_t at;
  er_ws(r);
  at = r->pos;
  if (!er_str(r, &s, &n)) {
    return false;
  }
  if (!er_is(s, n, key)) {
    return er_fail(r, at, "a missing, extra or out-of-order key");
  }
  return er_char(r, ':');
}

/* an unsigned decimal without leading zeros */
static bool er_uint(er *r, uint64_t *u) {
  er_ws(r);
  size_t at = r->pos;
  uint64_t x = 0;
  size_t i = r->pos;
  while (i < r->len && r->in[i] >= '0' && r->in[i] <= '9') {
    uint64_t dgt = (uint64_t) (r->in[i] - '0');
    if (x > (UINT64_MAX - dgt) / 10u) {
      return er_fail(r, at, "a number out of range");
    }
    x = x * 10u + dgt;
    i++;
  }
  if (i == at || (r->in[at] == '0' && i - at > 1)) {
    return er_fail(r, at, "a number expected");
  }
  r->pos = i;
  *u = x;
  return true;
}

static bool er_literal(er *r, const char *t) {
  size_t n = strlen(t);
  if (r->len - r->pos < n || memcmp(r->in + r->pos, t, n) != 0) {
    return false;
  }
  r->pos += n;
  return true;
}

/* a string's value checked against an expected one */
static bool er_expect_str(er *r, const char *want, const char *message) {
  const char *s;
  size_t n;
  er_ws(r);
  size_t at = r->pos;
  if (!er_str(r, &s, &n)) {
    return false;
  }
  if (want == NULL || !er_is(s, n, want)) {
    return er_fail(r, at, message);
  }
  return true;
}

/* a TEXT payload's JSON string, unescaped into out[0..cap) */
static bool er_text(er *r, uint8_t *out, size_t cap, size_t *n) {
  er_ws(r);
  size_t at = r->pos;
  if (r->pos >= r->len || r->in[r->pos] != '"') {
    return er_fail(r, at, "a string expected");
  }
  r->pos++;
  size_t k = 0;
  for (;;) {
    if (r->pos >= r->len) {
      return er_fail(r, at, "an unterminated string");
    }
    uint8_t c = r->in[r->pos];
    uint32_t cp;
    if (c == '"') {
      r->pos++;
      break;
    }
    if (c < 0x20u) {
      return er_fail(r, r->pos, "a control character in a string");
    }
    if (c != '\\') {
      if (k >= cap) {
        return er_full(r, at);
      }
      out[k++] = c;
      r->pos++;
      continue;
    }
    if (r->len - r->pos < 2) {
      return er_fail(r, r->pos, "a bad escape");
    }
    uint8_t e = r->in[r->pos + 1];
    r->pos += 2;
    switch (e) {
      case '"': cp = '"'; break;
      case '\\': cp = '\\'; break;
      case '/': cp = '/'; break;
      case 'b': cp = 8; break;
      case 'f': cp = 12; break;
      case 'n': cp = 10; break;
      case 'r': cp = 13; break;
      case 't': cp = 9; break;
      case 'u': {
        uint32_t u[2] = {0, 0};
        int units = 1;
        for (int q = 0; q < units; q++) {
          if (q == 1 && (r->len - r->pos < 2 || r->in[r->pos] != '\\' || r->in[r->pos + 1] != 'u')) {
            return er_fail(r, r->pos, "a lone surrogate");
          }
          if (q == 1) {
            r->pos += 2;
          }
          if (r->len - r->pos < 4) {
            return er_fail(r, r->pos, "a bad escape");
          }
          for (int j = 0; j < 4; j++) {
            uint8_t h = r->in[r->pos + (size_t) j];
            uint32_t v = h >= '0' && h <= '9' ? (uint32_t) (h - '0') : h >= 'a' && h <= 'f' ? (uint32_t) (h - 'a' + 10) :
                         h >= 'A' && h <= 'F' ? (uint32_t) (h - 'A' + 10) : 16u;
            if (v == 16u) {
              return er_fail(r, r->pos, "a bad escape");
            }
            u[q] = (u[q] << 4) | v;
          }
          r->pos += 4;
          if (q == 0 && u[0] >= 0xD800u && u[0] <= 0xDBFFu) {
            units = 2;
          }
        }
        if (units == 2) {
          if (u[1] < 0xDC00u || u[1] > 0xDFFFu) {
            return er_fail(r, r->pos, "a lone surrogate");
          }
          cp = 0x10000u + ((u[0] - 0xD800u) << 10) + (u[1] - 0xDC00u);
        } else if (u[0] >= 0xDC00u && u[0] <= 0xDFFFu) {
          return er_fail(r, r->pos, "a lone surrogate");
        } else {
          cp = u[0];
        }
        break;
      }
      default:
        return er_fail(r, r->pos - 2, "a bad escape");
    }
    uint8_t b[4];
    size_t m;
    if (cp < 0x80u) {
      b[0] = (uint8_t) cp; m = 1;
    } else if (cp < 0x800u) {
      b[0] = (uint8_t) (0xC0u | (cp >> 6)); b[1] = (uint8_t) (0x80u | (cp & 0x3Fu)); m = 2;
    } else if (cp < 0x10000u) {
      b[0] = (uint8_t) (0xE0u | (cp >> 12)); b[1] = (uint8_t) (0x80u | ((cp >> 6) & 0x3Fu)); b[2] = (uint8_t) (0x80u | (cp & 0x3Fu)); m = 3;
    } else {
      b[0] = (uint8_t) (0xF0u | (cp >> 18)); b[1] = (uint8_t) (0x80u | ((cp >> 12) & 0x3Fu));
      b[2] = (uint8_t) (0x80u | ((cp >> 6) & 0x3Fu)); b[3] = (uint8_t) (0x80u | (cp & 0x3Fu)); m = 4;
    }
    if (cap - k < m) {
      return er_full(r, at);
    }
    memcpy(out + k, b, m);
    k += m;
  }
  *n = k;
  return true;
}

static int er_b64_value(uint8_t c) {
  if (c >= 'A' && c <= 'Z') return c - 'A';
  if (c >= 'a' && c <= 'z') return c - 'a' + 26;
  if (c >= '0' && c <= '9') return c - '0' + 52;
  if (c == '+') return 62;
  if (c == '/') return 63;
  return -1;
}

/* a BINARY payload's base64 string (padded, canonical: unused bits zero), decoded into out[0..cap) */
static bool er_base64(er *r, uint8_t *out, size_t cap, size_t *n) {
  const char *s;
  size_t len;
  er_ws(r);
  size_t at = r->pos;
  if (!er_str(r, &s, &len)) {
    return false;
  }
  if (len % 4 != 0) {
    return er_fail(r, at, "malformed base64");
  }
  size_t k = 0;
  for (size_t i = 0; i < len; i += 4) {
    int v[4];
    int pad = 0;
    for (int j = 0; j < 4; j++) {
      uint8_t c = (uint8_t) s[i + (size_t) j];
      if (c == '=' && i + 4 == len && j >= 2) {
        v[j] = 0;
        pad++;
      } else {
        v[j] = pad > 0 ? -1 : er_b64_value(c);
        if (v[j] < 0) {
          return er_fail(r, at + 1 + i + (size_t) j, "malformed base64");
        }
      }
    }
    uint32_t w = ((uint32_t) v[0] << 18) | ((uint32_t) v[1] << 12) | ((uint32_t) v[2] << 6) | (uint32_t) v[3];
    if ((pad == 1 && (w & 0xFFu) != 0) || (pad == 2 && (w & 0xFFFFu) != 0)) {
      return er_fail(r, at, "malformed base64 (bits after the end)");
    }
    size_t m = (size_t) (3 - pad);
    if (cap - k < m) {
      return er_full(r, at);
    }
    out[k++] = (uint8_t) (w >> 16);
    if (m > 1) out[k++] = (uint8_t) (w >> 8);
    if (m > 2) out[k++] = (uint8_t) w;
  }
  *n = k;
  return true;
}

static bool er_payload(er *r, const hamr_codec *c, const hamr_desc *d, void *v, const char *prefix, uint8_t *scratch, size_t scratch_cap) {
  er_ws(r);
  size_t at = r->pos;
  hamr_codec_status s;
  size_t consumed = 0;
  size_t n = 0;
  switch (c->wire) {
    case HAMR_WIRE_JSON:
      s = hamr_codec_decode(c, d, r->in + r->pos, r->len - r->pos, true, &consumed, v, r->err);
      if (s == HAMR_CODEC_OK) {
        r->pos += consumed;
        return true;
      }
      if (r->err != NULL) {
        r->err->offset += at;
      }
      break;
    case HAMR_WIRE_TEXT:
      if (!er_text(r, scratch, scratch_cap, &n)) {
        return false;
      }
      s = hamr_codec_decode(c, d, scratch, n, false, NULL, v, r->err);
      if (r->err != NULL && s != HAMR_CODEC_OK) {
        r->err->offset = at;
      }
      break;
    case HAMR_WIRE_BINARY:
      if (!er_base64(r, scratch, scratch_cap, &n)) {
        return false;
      }
      s = hamr_codec_decode(c, d, scratch, n, false, NULL, v, r->err);
      if (r->err != NULL && s != HAMR_CODEC_OK) {
        r->err->offset = at;
      }
      break;
    default:
      return er_fail(r, at, "an unknown wire kind");
  }
  if (s != HAMR_CODEC_OK) {
    ev_prefix(r->err, prefix);
    r->st = s;
    return false;
  }
  return true;
}

hamr_codec_status hamr_envelope_read(const hamr_codec *c, uint32_t predicate, const hamr_replay_roots *roots, const uint8_t *in,
                                     size_t len, uint8_t *scratch, size_t scratch_cap, hamr_rawbits_entry *entries, size_t cap,
                                     uint32_t *predicate_out, size_t *n_raw_bits, hamr_codec_error *err) {
  ev_clear(err);
  er r;
  r.in = in;
  r.len = len;
  r.pos = 0;
  r.err = err;
  r.st = HAMR_CODEC_OK;
  static const char *const names[2] = {"pre", "post"};
  static const char *const prefixes[2] = {"pre:", "post:"};
  const char *s;
  size_t n;
  uint64_t u;
  /* the header */
  if (!er_char(&r, '{') || !er_key(&r, "envelope")) {
    return r.st;
  }
  er_ws(&r);
  size_t vat = r.pos;
  if (!er_uint(&r, &u)) {
    return r.st;
  }
  if (u != HAMR_ENVELOPE_VERSION) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, vat, "an unknown envelope version");
  }
  if (!er_char(&r, ',') || !er_key(&r, "codec") || !er_char(&r, '{') || !er_key(&r, "id") ||
      !er_expect_str(&r, c->id, "another codec") || !er_char(&r, ',') || !er_key(&r, "version")) {
    return r.st;
  }
  er_ws(&r);
  vat = r.pos;
  if (!er_uint(&r, &u)) {
    return r.st;
  }
  if (u != c->version) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, vat, "another codec version");
  }
  if (!er_char(&r, ',') || !er_key(&r, "annotations")) {
    return r.st;
  }
  /* the annotations: read now, checked once the predicate says which containers there are */
  er_ws(&r);
  const char *ann[2] = {NULL, NULL};
  size_t ann_n[2] = {0, 0};
  size_t ann_at[2] = {0, 0};
  bool ann_null = er_literal(&r, "null");
  if (!ann_null) {
    if (!er_char(&r, '{')) {
      return r.st;
    }
    er_ws(&r);
    /* "pre" : h, then "post" : h, either absent; after a ',' another entry must follow */
    bool entry = r.pos < r.len && r.in[r.pos] == '"';
    int last = -1;
    while (entry) {
      er_ws(&r);
      size_t at = r.pos;
      if (!er_str(&r, &s, &n)) {
        return r.st;
      }
      int which = er_is(s, n, "pre") ? 0 : er_is(s, n, "post") ? 1 : -1;
      if (which <= last) {
        return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, at, "a missing, extra or out-of-order key");
      }
      last = which;
      er_ws(&r);
      ann_at[which] = r.pos;
      if (!er_char(&r, ':') || !er_str(&r, &ann[which], &ann_n[which])) {
        return r.st;
      }
      er_ws(&r);
      entry = r.pos < r.len && r.in[r.pos] == ',';
      if (entry) {
        r.pos++;
      }
    }
    if (!er_char(&r, '}')) {
      return r.st;
    }
  }
  if (!er_char(&r, '}') || !er_char(&r, ',') || !er_key(&r, "thread")) {
    return r.st;
  }
  const hamr_desc *any = roots->pre_desc != NULL ? roots->pre_desc : roots->post_desc;
  if (any == NULL || !er_expect_str(&r, any->thread, "another thread")) {
    return r.st != HAMR_CODEC_OK ? r.st : ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, r.pos, "no containers to replay into");
  }
  if (!er_char(&r, ',') || !er_key(&r, "predicate")) {
    return r.st;
  }
  er_ws(&r);
  size_t pat = r.pos;
  if (!er_str(&r, &s, &n)) {
    return r.st;
  }
  uint32_t pred = er_is(s, n, "CEP-Pre") ? HAMR_PRED_CEP_PRE : er_is(s, n, "CEP-Post") ? HAMR_PRED_CEP_POST :
                  er_is(s, n, "IEP-Post") ? HAMR_PRED_IEP_POST : 0u;
  if (pred == 0) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, pat, "an unknown predicate");
  }
  if (predicate != 0 && pred != predicate) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, pat, "another predicate");
  }
  const char *why = ev_roots(pred, roots);
  if (why != NULL) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, pat, why);
  }
  const hamr_desc *ds[2] = {roots->pre_desc, roots->post_desc};
  void *vs[2] = {roots->pre, roots->post};
  /* the annotations against the codec's, for exactly the predicate's containers */
  if (c->annotations_hashes == NULL ? !ann_null : ann_null) {
    return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, pat, ann_null ? "no annotation hashes" : "annotation hashes for a codec without any");
  }
  if (!ann_null) {
    for (int k = 0; k < 2; k++) {
      if ((ds[k] == NULL) != (ann[k] == NULL)) {
        return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, pat, "annotation hashes of other containers than the predicate's");
      }
      if (ds[k] != NULL) {
        const char *h = ev_ann(c, ds[k]);
        if (h == NULL || !er_is(ann[k], ann_n[k], h)) {
          return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, ann_at[k], "another annotation hash");
        }
      }
    }
  }
  /* the schema: exactly the predicate's containers' root hashes */
  if (!er_char(&r, ',') || !er_key(&r, "schema") || !er_char(&r, '{')) {
    return r.st;
  }
  bool first = true;
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    if ((!first && !er_char(&r, ',')) || !er_key(&r, names[k]) || !er_expect_str(&r, ds[k]->schema, "another root hash")) {
      return r.st;
    }
    first = false;
  }
  if (!er_char(&r, '}')) {
    return r.st;
  }
  /* the payloads */
  for (int k = 0; k < 2; k++) {
    if (ds[k] == NULL) {
      continue;
    }
    if (!er_char(&r, ',') || !er_key(&r, names[k]) || !er_payload(&r, c, ds[k], vs[k], prefixes[k], scratch, scratch_cap)) {
      return r.st;
    }
  }
  /* the sidecar: pre's entries, then post's, each in walk order */
  if (!er_char(&r, ',') || !er_key(&r, "rawBits") || !er_char(&r, '{')) {
    return r.st;
  }
  hamr_rawbits sc[2];
  hamr_rawbits_init(&sc[0], entries, cap);
  hamr_rawbits_init(&sc[1], entries, 0);
  int at_root = 0;
  er_ws(&r);
  bool more = r.pos < r.len && r.in[r.pos] == '"';
  while (more) {
    size_t kat = r.pos;
    if (!er_str(&r, &s, &n)) {
      return r.st;
    }
    int which = n >= 4 && memcmp(s, "pre:", 4) == 0 ? 0 : n >= 5 && memcmp(s, "post:", 5) == 0 ? 1 : -1;
    if (which < 0 || ds[which] == NULL) {
      return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, kat, "a sidecar key of no container the record holds");
    }
    if (which < at_root) {
      return ev_fail(err, HAMR_CODEC_ERR_ENVELOPE, kat, "a pre: entry after a post: one");
    }
    if (which > at_root) {
      /* post's entries take the storage pre's left */
      hamr_rawbits_init(&sc[1], entries + sc[0].n, cap - sc[0].n);
      at_root = which;
    }
    const char *h;
    size_t hn;
    if (!er_char(&r, ':') || !er_str(&r, &h, &hn)) {
      return r.st;
    }
    size_t p = strlen(prefixes[which]);
    hamr_codec_status st = hamr_rawbits_add(c->caps, ds[which], vs[which], s + p, n - p, h, hn, &sc[which], err);
    if (st != HAMR_CODEC_OK) {
      ev_prefix(err, prefixes[which]);
      if (err != NULL) {
        err->offset = kat;
      }
      return st;
    }
    er_ws(&r);
    more = r.pos < r.len && r.in[r.pos] == ',';
    if (more) {
      r.pos++;
      er_ws(&r);
    }
  }
  if (!er_char(&r, '}') || !er_char(&r, '}')) {
    return r.st;
  }
  er_ws(&r);
  if (r.pos != r.len) {
    return ev_fail(err, HAMR_CODEC_ERR_TRAILING, r.pos, "input after the envelope");
  }
  /* exact values */
  for (int k = 0; k < 2; k++) {
    if (ds[k] != NULL) {
      hamr_codec_status st = hamr_rawbits_apply(ds[k], vs[k], &sc[k], err);
      if (st != HAMR_CODEC_OK) {
        return st;
      }
    }
  }
  if (predicate_out != NULL) {
    *predicate_out = pred;
  }
  if (n_raw_bits != NULL) {
    *n_raw_bits = sc[0].n + sc[1].n;
  }
  return HAMR_CODEC_OK;
}
