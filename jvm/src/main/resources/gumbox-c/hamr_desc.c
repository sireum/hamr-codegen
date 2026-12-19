/* HAMR's value descriptors (hamr_desc.h): equality over a described value. */
#include <string.h>

#include "hamr_desc.h"

static bool hamr_desc_flag(const void *base, uint32_t offset) {
  uint8_t b;
  memcpy(&b, (const uint8_t *) base + offset, 1);
  return b != 0;
}

static uint32_t hamr_desc_u32(const void *base, uint32_t offset) {
  uint32_t v;
  memcpy(&v, (const uint8_t *) base + offset, sizeof v);
  return v;
}

bool hamr_desc_equal(const hamr_desc *d, const void *a, const void *b) {
  const uint8_t *x = (const uint8_t *) a;
  const uint8_t *y = (const uint8_t *) b;
  switch (d->kind) {
    case HAMR_K_BOOL:
      /* by truth: a stored bool is read as a byte, never as a bool */
      return hamr_desc_flag(x, 0) == hamr_desc_flag(y, 0);
    case HAMR_K_CHAR:
    case HAMR_K_S8: case HAMR_K_S16: case HAMR_K_S32: case HAMR_K_S64:
    case HAMR_K_U8: case HAMR_K_U16: case HAMR_K_U32: case HAMR_K_U64:
    case HAMR_K_ENUM:
    case HAMR_K_F32: case HAMR_K_F64:
      /* floats by bits, as Slang's == */
      return memcmp(x, y, d->size) == 0;
    case HAMR_K_STRING: {
      uint32_t la = hamr_desc_u32(x, 0);
      uint32_t lb = hamr_desc_u32(y, 0);
      if (la != lb || la > d->capacity) {
        return false;
      }
      return memcmp(x + d->bytes_offset, y + d->bytes_offset, la) == 0;
    }
    case HAMR_K_EMPTY:
      return true;
    case HAMR_K_RECORD:
    case HAMR_K_CONTAINER:
      for (uint32_t i = 0; i < d->n_fields; i++) {
        const hamr_field *f = &d->fields[i];
        if (f->present_offset != HAMR_DESC_NO_STORAGE) {
          bool pa = hamr_desc_flag(x, f->present_offset);
          if (pa != hamr_desc_flag(y, f->present_offset)) {
            return false;
          }
          if (!pa) {
            continue; /* absent: the value's storage may hold anything */
          }
        }
        if (f->offset != HAMR_DESC_NO_STORAGE && !hamr_desc_equal(f->type, x + f->offset, y + f->offset)) {
          return false;
        }
      }
      return true;
    case HAMR_K_ARRAY:
      for (uint32_t i = 0; i < d->length; i++) {
        uint32_t o = d->elems_offset + i * d->elem->size;
        if (!hamr_desc_equal(d->elem, x + o, y + o)) {
          return false;
        }
      }
      return true;
    default:
      return false;
  }
}
