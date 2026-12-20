/* HAMR's codec interface (hamr_codec.h): the buffer writer and the float seam (formatting, parsing). */
/* glibc declares strtod_l and newlocale under _GNU_SOURCE (before any include) */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <locale.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(__APPLE__)
#include <xlocale.h>
#endif

#include "hamr_codec.h"

static bool hamr_buffer_writer_write(void *ctx, const uint8_t *bytes, size_t n) {
  hamr_buffer_writer *b = (hamr_buffer_writer *) ctx;
  if (n > b->cap - b->len) {
    return false;
  }
  if (n > 0) {
    memcpy(b->buf + b->len, bytes, n);
  }
  b->len += n;
  return true;
}

hamr_writer hamr_buffer_writer_init(hamr_buffer_writer *b, uint8_t *buf, size_t cap) {
  b->buf = buf;
  b->cap = cap;
  b->len = 0;
  hamr_writer w;
  w.write = hamr_buffer_writer_write;
  w.ctx = b;
  return w;
}

/* --- the float seam: finite floats as text --- */

/* snprintf's text with any run of characters outside [0-9eE+-] (the locale's decimal point) made "." */
static size_t hamr_fmt_fix(char *b, int n) {
  size_t w = 0;
  bool inRun = false;
  for (int i = 0; i < n; i++) {
    char c = b[i];
    bool keep = (c >= '0' && c <= '9') || c == 'e' || c == 'E' || c == '+' || c == '-';
    if (keep) {
      b[w++] = c;
      inRun = false;
    } else if (!inRun) {
      b[w++] = '.';
      inRun = true;
    }
  }
  b[w] = '\0';
  return w;
}

size_t hamr_fmt_f32(float x, char *buf) {
  /* 9 significant digits: every float reads back exactly */
  int n = snprintf(buf, HAMR_FMT_BUF, "%.9g", (double) x);
  return n <= 0 || n >= HAMR_FMT_BUF ? 0 : hamr_fmt_fix(buf, n);
}

size_t hamr_fmt_f64(double x, char *buf) {
  /* 17 significant digits: every double reads back exactly */
  int n = snprintf(buf, HAMR_FMT_BUF, "%.17g", x);
  return n <= 0 || n >= HAMR_FMT_BUF ? 0 : hamr_fmt_fix(buf, n);
}

/* --- the float seam's parser ---
 * A token of the finite grammar (already lexed: libc sees no hex, inf, nan, sign or space), read in
 * the C locale's syntax whatever the process's locale. Where the C library reads under a given
 * locale (strtof_l/strtod_l on macOS and glibc, _strtof_l/_strtod_l on Windows) it reads under a
 * C locale made exactly once, thread-safely (hamr_codec_init, or the first float read);
 * elsewhere, or with HAMR_CODEC_NO_STRTOD_L, the locale's decimal point string replaces "." first
 * (not thread-safe if another thread changes the locale meanwhile). ERANGE is not an error: the
 * result is the correctly rounded value (0, a subnormal, or an infinity); errno is left as it was. */
#if !defined(HAMR_CODEC_NO_STRTOD_L) && (defined(__APPLE__) || (defined(__GLIBC__) && defined(_GNU_SOURCE)))
#define HAMR_CODEC_STRTOD_L_POSIX 1
#include <pthread.h>
/* made exactly once (pthread_once orders it before every use, in every thread) */
static locale_t hamr_c_locale_v = (locale_t) 0;
static pthread_once_t hamr_c_locale_once = PTHREAD_ONCE_INIT;
static void hamr_c_locale_make(void) {
  hamr_c_locale_v = newlocale(LC_NUMERIC_MASK, "C", (locale_t) 0);
}
static locale_t hamr_c_locale(void) {
  pthread_once(&hamr_c_locale_once, hamr_c_locale_make);
  return hamr_c_locale_v;
}
#elif !defined(HAMR_CODEC_NO_STRTOD_L) && defined(_WIN32)
#define HAMR_CODEC_STRTOD_L_WINDOWS 1
#include <windows.h>
static _locale_t hamr_c_locale_v = NULL;
static INIT_ONCE hamr_c_locale_once = INIT_ONCE_STATIC_INIT;
static BOOL CALLBACK hamr_c_locale_make(PINIT_ONCE once, PVOID param, PVOID *context) {
  (void) once;
  (void) param;
  (void) context;
  hamr_c_locale_v = _create_locale(LC_NUMERIC, "C");
  return TRUE;
}
static _locale_t hamr_c_locale(void) {
  InitOnceExecuteOnce(&hamr_c_locale_once, hamr_c_locale_make, NULL, NULL);
  return hamr_c_locale_v;
}
#endif

void hamr_codec_init(void) {
#if defined(HAMR_CODEC_STRTOD_L_POSIX) || defined(HAMR_CODEC_STRTOD_L_WINDOWS)
  (void) hamr_c_locale();
#endif
}

/* the token with the locale's decimal point string for "." (at most one "." in a token) */
static bool hamr_parse_localize(const char *tok, char *buf, size_t cap) {
  const char *point = localeconv()->decimal_point;
  if (point == NULL || point[0] == '\0') {
    point = ".";
  }
  size_t pn = strlen(point);
  size_t w = 0;
  for (size_t i = 0; tok[i] != '\0'; i++) {
    if (tok[i] == '.') {
      if (w + pn >= cap) return false;
      memcpy(buf + w, point, pn);
      w += pn;
    } else {
      if (w + 1 >= cap) return false;
      buf[w++] = tok[i];
    }
  }
  buf[w] = '\0';
  return true;
}

/* the token's length is checked: at most HAMR_PARSE_BUF - 1 characters */
static bool hamr_parse_token_ok(const char *tok) {
  size_t n = 0;
  while (n < HAMR_PARSE_BUF && tok[n] != '\0') n++;
  return n > 0 && n < HAMR_PARSE_BUF;
}

bool hamr_parse_f32(const char *tok, float *x) {
  if (!hamr_parse_token_ok(tok)) return false;
  int saved = errno;
  char *end;
  bool ok;
#if defined(HAMR_CODEC_STRTOD_L_POSIX) || defined(HAMR_CODEC_STRTOD_L_WINDOWS)
  if (hamr_c_locale() != 0) {
#if defined(HAMR_CODEC_STRTOD_L_POSIX)
    *x = strtof_l(tok, &end, hamr_c_locale());
#else
    *x = _strtof_l(tok, &end, hamr_c_locale());
#endif
    ok = *end == '\0';
    errno = saved;
    return ok;
  }
#endif
  char buf[HAMR_PARSE_BUF + 16];
  if (!hamr_parse_localize(tok, buf, sizeof buf)) return false;
  *x = strtof(buf, &end);
  ok = *end == '\0';
  errno = saved;
  return ok;
}

bool hamr_parse_f64(const char *tok, double *x) {
  if (!hamr_parse_token_ok(tok)) return false;
  int saved = errno;
  char *end;
  bool ok;
#if defined(HAMR_CODEC_STRTOD_L_POSIX) || defined(HAMR_CODEC_STRTOD_L_WINDOWS)
  if (hamr_c_locale() != 0) {
#if defined(HAMR_CODEC_STRTOD_L_POSIX)
    *x = strtod_l(tok, &end, hamr_c_locale());
#else
    *x = _strtod_l(tok, &end, hamr_c_locale());
#endif
    ok = *end == '\0';
    errno = saved;
    return ok;
  }
#endif
  char buf[HAMR_PARSE_BUF + 16];
  if (!hamr_parse_localize(tok, buf, sizeof buf)) return false;
  *x = strtod(buf, &end);
  ok = *end == '\0';
  errno = saved;
  return ok;
}
