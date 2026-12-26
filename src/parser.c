#define R_NO_REMAP

#include <R.h>
#include <Rinternals.h>
#include <limits.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

static inline int hex_val(unsigned char c) {
  if (c >= '0' && c <= '9')
    return (int)(c - '0');
  if (c >= 'A' && c <= 'F')
    return (int)(c - 'A' + 10);
  if (c >= 'a' && c <= 'f')
    return (int)(c - 'a' + 10);
  return -1;
}

static inline unsigned char ascii_tolower(unsigned char c) {
  return (c >= 'A' && c <= 'Z') ? (unsigned char)(c + 32) : c;
}

static int ascii_ncaseeq(const unsigned char *a, const char *b, size_t n) {
  for (size_t i = 0; i < n; i++) {
    if (ascii_tolower(a[i]) != ascii_tolower((unsigned char)b[i])) {
      return 0;
    }
  }
  return 1;
}

static inline int is_lws(unsigned char c) { return c == ' ' || c == '\t'; }

static void trim_ws(const unsigned char *p, size_t len,
                    const unsigned char **out_p, size_t *out_len) {
  while (len > 0 && is_lws(*p)) {
    p++;
    len--;
  }
  while (len > 0 && is_lws(p[len - 1])) {
    len--;
  }
  *out_p = p;
  *out_len = len;
}

/* Portable byte-sequence search (avoids GNU-only memmem on Windows). */
static const unsigned char *find_bytes(const unsigned char *haystack,
                                       size_t hlen, const unsigned char *needle,
                                       size_t nlen) {
  if (nlen == 0)
    return haystack;
  if (nlen > hlen)
    return NULL;
  if (nlen == 1) {
    return (const unsigned char *)memchr(haystack, needle[0], hlen);
  }

  const unsigned char first = needle[0];
  const unsigned char *cur = haystack;
  const unsigned char *last = haystack + (hlen - nlen);

  while (cur <= last) {
    const unsigned char *hit =
        (const unsigned char *)memchr(cur, first, (size_t)(last - cur) + 1);
    if (hit == NULL)
      return NULL;
    if (memcmp(hit + 1, needle + 1, nlen - 1) == 0) {
      return hit;
    }
    cur = hit + 1;
  }
  return NULL;
}

static SEXP mk_utf8_char(const unsigned char *p, size_t len) {
  if (len > (size_t)INT_MAX) {
    Rf_error("String exceeds maximum R length");
  }
  return Rf_mkCharLenCE((const char *)p, (int)len, CE_UTF8);
}

static SEXP mk_utf8_string(const unsigned char *p, size_t len) {
  SEXP ch = PROTECT(mk_utf8_char(p, len));
  SEXP str = Rf_ScalarString(ch);
  UNPROTECT(1);
  return str;
}

/*
 * Percent-decode `src[0..slen)` (and optionally `+` -> space).
 * Returns `src` directly when no decoding is required (zero copy).
 * Otherwise writes into `stack_buf` (if `slen <= stack_cap`) or `R_alloc()`.
 */
static const unsigned char *decode_percent(const unsigned char *src,
                                           size_t slen, int plus_as_space,
                                           unsigned char *stack_buf,
                                           size_t stack_cap, size_t *out_len) {
  if (slen == 0) {
    *out_len = 0;
    return src;
  }

  const int has_pct = memchr(src, '%', slen) != NULL;
  const int has_plus = plus_as_space && memchr(src, '+', slen) != NULL;
  if (!has_pct && !has_plus) {
    *out_len = slen;
    return src;
  }

  unsigned char *dst =
      (slen <= stack_cap) ? stack_buf : (unsigned char *)R_alloc(slen, 1);
  size_t j = 0;

  for (size_t i = 0; i < slen; i++) {
    unsigned char c = src[i];
    if (plus_as_space && c == '+') {
      dst[j++] = ' ';
    } else if (c == '%' && i + 2 < slen) {
      int hi = hex_val(src[i + 1]);
      int lo = hex_val(src[i + 2]);
      if (hi >= 0 && lo >= 0) {
        unsigned char decoded = (unsigned char)((hi << 4) | lo);
        if (decoded == 0) {
          Rf_error("Embedded NUL byte in URL-encoded data");
        }
        dst[j++] = decoded;
        i += 2;
      } else {
        dst[j++] = '%';
      }
    } else {
      dst[j++] = c;
    }
  }

  *out_len = j;
  return dst;
}

/*
 * Parse a URL query string or `application/x-www-form-urlencoded` body.
 * Accepts a character string (length 1) or raw vector.
 */
SEXP c_parse_query(SEXP query, SEXP strip_q) {
  if (query == R_NilValue || Rf_xlength(query) == 0) {
    return Rf_allocVector(VECSXP, 0);
  }

  const unsigned char *buf = NULL;
  size_t len = 0;

  if (TYPEOF(query) == RAWSXP) {
    buf = (const unsigned char *)RAW(query);
    len = (size_t)XLENGTH(query);
    if (len > 0 && memchr(buf, 0, len) != NULL) {
      Rf_error("Embedded NUL byte in URL-encoded data");
    }
  } else if (TYPEOF(query) == STRSXP) {
    if (Rf_xlength(query) != 1) {
      Rf_error("`query` must be a scalar character string or raw vector");
    }
    SEXP elt = STRING_ELT(query, 0);
    if (elt == NA_STRING) {
      return Rf_allocVector(VECSXP, 0);
    }
    buf = (const unsigned char *)CHAR(elt);
    len = (size_t)Rf_xlength(elt);
  } else {
    Rf_error("`query` must be a character string or raw vector");
  }

  if (len == 0) {
    return Rf_allocVector(VECSXP, 0);
  }

  if (Rf_asLogical(strip_q) == TRUE && buf[0] == '?') {
    buf++;
    len--;
    if (len == 0) {
      return Rf_allocVector(VECSXP, 0);
    }
  }

  /* Pass 1: count non-empty `&`-delimited segments. */
  R_xlen_t n_pairs = 0;
  size_t pos = 0;
  for (;;) {
    const unsigned char *amp =
        (const unsigned char *)memchr(buf + pos, '&', len - pos);
    size_t seg_end = amp ? (size_t)(amp - buf) : len;
    if (seg_end > pos) {
      n_pairs++;
    }
    if (amp == NULL)
      break;
    pos = seg_end + 1;
    if (pos >= len)
      break;
  }

  if (n_pairs == 0) {
    return Rf_allocVector(VECSXP, 0);
  }

  SEXP out = PROTECT(Rf_allocVector(VECSXP, n_pairs));
  SEXP nms = PROTECT(Rf_allocVector(STRSXP, n_pairs));

  unsigned char stack_buf[4096];
  const void *vmax = vmaxget();
  R_xlen_t idx = 0;
  pos = 0;

  /* Pass 2: split each pair on first `=`, decode key and value. */
  for (;;) {
    const unsigned char *amp =
        (const unsigned char *)memchr(buf + pos, '&', len - pos);
    size_t seg_end = amp ? (size_t)(amp - buf) : len;

    if (seg_end > pos) {
      const unsigned char *seg = buf + pos;
      size_t seg_len = seg_end - pos;
      const unsigned char *eq =
          (const unsigned char *)memchr(seg, '=', seg_len);

      const unsigned char *k_src = seg;
      size_t k_len = eq ? (size_t)(eq - seg) : seg_len;
      const unsigned char *v_src = eq ? (eq + 1) : seg;
      size_t v_len = eq ? (seg_len - k_len - 1) : 0;

      size_t dk_len = 0;
      const unsigned char *dk = decode_percent(k_src, k_len, 1, stack_buf,
                                               sizeof(stack_buf), &dk_len);
      SET_STRING_ELT(nms, idx, mk_utf8_char(dk, dk_len));
      if (dk != k_src && dk != stack_buf) {
        vmaxset(vmax);
      }

      size_t dv_len = 0;
      const unsigned char *dv = decode_percent(v_src, v_len, 1, stack_buf,
                                               sizeof(stack_buf), &dv_len);
      SET_VECTOR_ELT(out, idx, mk_utf8_string(dv, dv_len));
      if (dv != v_src && dv != stack_buf) {
        vmaxset(vmax);
      }
      idx++;
    }

    if (amp == NULL)
      break;
    pos = seg_end + 1;
    if (pos >= len)
      break;
  }

  Rf_setAttrib(out, R_NamesSymbol, nms);
  UNPROTECT(2);
  return out;
}

/* --- Multipart parser helpers --- */

typedef struct {
  const unsigned char *ptr;
  size_t len;
  int found;
} byte_slice;

typedef struct {
  byte_slice type;
  byte_slice boundary;
  byte_slice name;
  byte_slice filename;
  byte_slice filename_star;
} header_params;

/*
 * Parse semicolon-delimited HTTP header value (`type; k1=v1; k2="v2"`),
 * capturing the specific parameters needed for `Content-Type` and
 * `Content-Disposition`. Handles quoted strings and `\"` / `\\` escapes.
 */
static void parse_header_params_c(const unsigned char *hdr, size_t len,
                                  header_params *out) {
  memset(out, 0, sizeof(*out));

  const unsigned char *semi = (const unsigned char *)memchr(hdr, ';', len);
  size_t type_raw_len = semi ? (size_t)(semi - hdr) : len;
  trim_ws(hdr, type_raw_len, &out->type.ptr, &out->type.len);
  out->type.found = 1;

  if (semi == NULL)
    return;

  size_t pos = (size_t)(semi - hdr) + 1;
  while (pos < len) {
    while (pos < len && (is_lws(hdr[pos]) || hdr[pos] == ';')) {
      pos++;
    }
    if (pos >= len)
      break;

    size_t name_start = pos;
    while (pos < len && hdr[pos] != '=' && hdr[pos] != ';') {
      pos++;
    }
    if (pos >= len || hdr[pos] != '=') {
      continue;
    }

    const unsigned char *k_ptr = NULL;
    size_t k_len = 0;
    trim_ws(hdr + name_start, pos - name_start, &k_ptr, &k_len);

    pos++; /* skip '=' */
    while (pos < len && is_lws(hdr[pos])) {
      pos++;
    }

    const unsigned char *v_ptr = NULL;
    size_t v_len = 0;

    if (pos < len && hdr[pos] == '"') {
      pos++; /* skip opening '"' */
      size_t val_start = pos;
      int has_escape = 0;
      while (pos < len) {
        if (hdr[pos] == '\\' && pos + 1 < len) {
          has_escape = 1;
          pos += 2;
        } else if (hdr[pos] == '"') {
          break;
        } else {
          pos++;
        }
      }
      size_t val_end = pos;
      if (pos < len && hdr[pos] == '"') {
        pos++;
      }
      while (pos < len && hdr[pos] != ';') {
        pos++;
      }

      if (!has_escape) {
        v_ptr = hdr + val_start;
        v_len = val_end - val_start;
      } else {
        size_t raw_len = val_end - val_start;
        unsigned char *unesc = (unsigned char *)R_alloc(raw_len, 1);
        size_t j = 0;
        for (size_t i = val_start; i < val_end; i++) {
          if (hdr[i] == '\\' && i + 1 < val_end) {
            i++;
          }
          unesc[j++] = hdr[i];
        }
        v_ptr = unesc;
        v_len = j;
      }
    } else {
      size_t val_start = pos;
      while (pos < len && hdr[pos] != ';') {
        pos++;
      }
      trim_ws(hdr + val_start, pos - val_start, &v_ptr, &v_len);
    }

    if (k_len == 8 && ascii_ncaseeq(k_ptr, "boundary", 8)) {
      out->boundary.ptr = v_ptr;
      out->boundary.len = v_len;
      out->boundary.found = 1;
    } else if (k_len == 4 && ascii_ncaseeq(k_ptr, "name", 4)) {
      out->name.ptr = v_ptr;
      out->name.len = v_len;
      out->name.found = 1;
    } else if (k_len == 8 && ascii_ncaseeq(k_ptr, "filename", 8)) {
      out->filename.ptr = v_ptr;
      out->filename.len = v_len;
      out->filename.found = 1;
    } else if (k_len == 9 && ascii_ncaseeq(k_ptr, "filename*", 9)) {
      out->filename_star.ptr = v_ptr;
      out->filename_star.len = v_len;
      out->filename_star.found = 1;
    }
  }
}

/* Decode RFC 5987 `charset'lang'percent-encoded`. Returns 1 on success. */
static int decode_rfc5987_c(const unsigned char *val, size_t len,
                            unsigned char *stack_buf, size_t stack_cap,
                            const unsigned char **out_ptr, size_t *out_len) {
  const unsigned char *q1 = (const unsigned char *)memchr(val, '\'', len);
  if (q1 == NULL)
    return 0;
  size_t rem1 = len - (size_t)(q1 - val) - 1;
  const unsigned char *q2 = (const unsigned char *)memchr(q1 + 1, '\'', rem1);
  if (q2 == NULL)
    return 0;

  const unsigned char *enc = q2 + 1;
  size_t enc_len = len - (size_t)(enc - val);
  *out_ptr = decode_percent(enc, enc_len, 0, stack_buf, stack_cap, out_len);
  return 1;
}

#define MAX_MULTIPART_BOUNDARY_LEN 254

static int next_boundary_delim(const unsigned char *body, size_t n,
                               size_t search_from, const unsigned char *delim,
                               size_t delim_len, size_t *out_pos,
                               size_t *out_body_start, int *out_is_closing) {
  size_t cursor = search_from;
  while (cursor <= n && delim_len <= n - cursor) {
    const unsigned char *hit =
        find_bytes(body + cursor, n - cursor, delim, delim_len);
    if (hit == NULL)
      return 0;

    size_t pos = (size_t)(hit - body);
    if (pos > 0 && body[pos - 1] != '\n') {
      cursor = pos + 1;
      continue;
    }

    size_t after = pos + delim_len;
    if (after + 2 <= n && body[after] == '-' && body[after + 1] == '-') {
      size_t p = after + 2;
      while (p < n && is_lws(body[p]))
        p++;
      if (p == n || body[p] == '\n' ||
          (p + 1 < n && body[p] == '\r' && body[p + 1] == '\n')) {
        *out_pos = pos;
        *out_body_start = 0;
        *out_is_closing = 1;
        return 1;
      }
      cursor = pos + 1;
      continue;
    }

    size_t p = after;
    while (p < n && is_lws(body[p]))
      p++;
    if (p + 1 < n && body[p] == '\r' && body[p + 1] == '\n') {
      *out_pos = pos;
      *out_body_start = p + 2;
      *out_is_closing = 0;
      return 1;
    }
    if (p < n && body[p] == '\n') {
      *out_pos = pos;
      *out_body_start = p + 1;
      *out_is_closing = 0;
      return 1;
    }

    cursor = pos + 1;
  }
  return 0;
}

typedef struct {
  size_t start;
  size_t end;
} part_span;

SEXP c_parse_multipart(SEXP body_sexp, SEXP content_type_sexp) {
  const unsigned char *body = NULL;
  size_t n = 0;

  if (TYPEOF(body_sexp) == RAWSXP) {
    body = (const unsigned char *)RAW(body_sexp);
    n = (size_t)XLENGTH(body_sexp);
  } else if (TYPEOF(body_sexp) == STRSXP && Rf_xlength(body_sexp) == 1) {
    SEXP elt = STRING_ELT(body_sexp, 0);
    if (elt == NA_STRING) {
      Rf_error("`body` must be a raw vector");
    }
    body = (const unsigned char *)CHAR(elt);
    n = (size_t)Rf_xlength(elt);
  } else {
    Rf_error("`body` must be a raw vector");
  }

  if (TYPEOF(content_type_sexp) != STRSXP ||
      Rf_xlength(content_type_sexp) != 1 ||
      STRING_ELT(content_type_sexp, 0) == NA_STRING) {
    Rf_error("Missing `Content-Type` header for multipart body");
  }

  SEXP ct_elt = STRING_ELT(content_type_sexp, 0);
  const unsigned char *ct_ptr = (const unsigned char *)CHAR(ct_elt);
  size_t ct_len = (size_t)Rf_xlength(ct_elt);
  if (ct_len == 0) {
    Rf_error("Missing `Content-Type` header for multipart body");
  }

  header_params ct_params;
  parse_header_params_c(ct_ptr, ct_len, &ct_params);

  if (ct_params.type.len < 10 ||
      !ascii_ncaseeq(ct_params.type.ptr, "multipart/", 10)) {
    Rf_error("Expected multipart Content-Type, got '%.*s'",
             (int)(ct_params.type.len > 128 ? 128 : ct_params.type.len),
             (const char *)ct_params.type.ptr);
  }

  if (!ct_params.boundary.found || ct_params.boundary.len == 0) {
    Rf_error("Missing boundary in `Content-Type` header");
  }

  if (ct_params.boundary.len > MAX_MULTIPART_BOUNDARY_LEN) {
    Rf_error("Multipart boundary exceeds maximum length (%d bytes)",
             MAX_MULTIPART_BOUNDARY_LEN);
  }

  size_t delim_len = ct_params.boundary.len + 2;
  unsigned char delim[MAX_MULTIPART_BOUNDARY_LEN + 2];
  delim[0] = '-';
  delim[1] = '-';
  memcpy(delim + 2, ct_params.boundary.ptr, ct_params.boundary.len);

  /* Single pass over `body` to collect all part spans. */
  size_t first_pos = 0;
  size_t cur_body_start = 0;
  int is_closing = 0;

  if (!next_boundary_delim(body, n, 0, delim, delim_len, &first_pos,
                           &cur_body_start, &is_closing)) {
    Rf_error("Multipart boundary not found in request body");
  }

  if (is_closing) {
    return Rf_allocVector(VECSXP, 0);
  }

  part_span spans_stack[64];
  part_span *spans = spans_stack;
  size_t cap = sizeof(spans_stack) / sizeof(spans_stack[0]);
  size_t n_parts = 0;

  for (;;) {
    size_t next_pos = 0;
    size_t next_body_start = 0;
    int next_closing = 0;

    if (!next_boundary_delim(body, n, cur_body_start, delim, delim_len,
                             &next_pos, &next_body_start, &next_closing)) {
      Rf_error("Malformed multipart body: missing closing boundary");
    }

    size_t part_end = next_pos;
    if (next_pos >= 2 && body[next_pos - 2] == '\r' &&
        body[next_pos - 1] == '\n') {
      part_end = next_pos - 2;
    } else if (next_pos >= 1 && body[next_pos - 1] == '\n') {
      part_end = next_pos - 1;
    }

    if (n_parts == cap) {
      size_t new_cap = cap * 2;
      part_span *new_spans =
          (part_span *)R_alloc(new_cap, (int)sizeof(part_span));
      memcpy(new_spans, spans, n_parts * sizeof(part_span));
      spans = new_spans;
      cap = new_cap;
    }

    spans[n_parts].start = cur_body_start;
    spans[n_parts].end = part_end;
    n_parts++;

    if (next_closing)
      break;
    cur_body_start = next_body_start;
  }

  static const unsigned char crlf_sep[4] = {'\r', '\n', '\r', '\n'};
  static const unsigned char lf_sep[2] = {'\n', '\n'};
  static const char *file_names_4[] = {"name", "value", "content_disposition",
                                       "filename", ""};
  static const char *file_names_5[] = {
      "name", "value", "content_disposition", "filename", "content_type", ""};

  SEXP out = PROTECT(Rf_allocVector(VECSXP, (R_xlen_t)n_parts));
  SEXP nms = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)n_parts));
  unsigned char stack_buf[1024];
  const void *vmax = vmaxget();

  for (size_t i = 0; i < n_parts; i++) {
    size_t p_start = spans[i].start;
    size_t p_end = spans[i].end;
    if (p_start >= p_end) {
      Rf_error("Malformed multipart part: missing headers");
    }

    const unsigned char *part = body + p_start;
    size_t part_len = p_end - p_start;
    const unsigned char *first_lf =
        (const unsigned char *)memchr(part, '\n', part_len);
    if (first_lf == NULL) {
      Rf_error("Malformed multipart part: missing headers");
    }

    int use_crlf = (first_lf > part && first_lf[-1] == '\r');
    const unsigned char *sep = use_crlf ? crlf_sep : lf_sep;
    size_t sep_len = use_crlf ? 4 : 2;
    const unsigned char *sep_hit = find_bytes(part, part_len, sep, sep_len);
    if (sep_hit == NULL) {
      Rf_error("Malformed multipart part: missing header separator");
    }

    const unsigned char *hdr_ptr = part;
    size_t hdr_len = (size_t)(sep_hit - part);
    const unsigned char *val_ptr = sep_hit + sep_len;
    size_t val_len = part_len - hdr_len - sep_len;

    if (hdr_len > 0 && memchr(hdr_ptr, 0, hdr_len) != NULL) {
      Rf_error("Embedded NUL byte in multipart headers");
    }

    /* Scan part header lines for Content-Disposition and Content-Type. */
    byte_slice cd_hdr = {NULL, 0, 0};
    byte_slice part_ct_hdr = {NULL, 0, 0};

    size_t hpos = 0;
    while (hpos < hdr_len) {
      const unsigned char *nl =
          (const unsigned char *)memchr(hdr_ptr + hpos, '\n', hdr_len - hpos);
      size_t line_end = nl ? (size_t)(nl - hdr_ptr) : hdr_len;
      size_t eff_end = line_end;
      if (eff_end > hpos && hdr_ptr[eff_end - 1] == '\r') {
        eff_end--;
      }

      if (eff_end > hpos) {
        const unsigned char *line = hdr_ptr + hpos;
        size_t line_len = eff_end - hpos;
        const unsigned char *colon =
            (const unsigned char *)memchr(line, ':', line_len);
        if (colon != NULL && colon > line) {
          const unsigned char *hk = NULL;
          size_t hk_len = 0;
          trim_ws(line, (size_t)(colon - line), &hk, &hk_len);

          const unsigned char *hv = NULL;
          size_t hv_len = 0;
          trim_ws(colon + 1, line_len - (size_t)(colon - line) - 1, &hv,
                  &hv_len);

          if (hk_len == 19 && ascii_ncaseeq(hk, "content-disposition", 19)) {
            cd_hdr.ptr = hv;
            cd_hdr.len = hv_len;
            cd_hdr.found = 1;
          } else if (hk_len == 12 && ascii_ncaseeq(hk, "content-type", 12)) {
            part_ct_hdr.ptr = hv;
            part_ct_hdr.len = hv_len;
            part_ct_hdr.found = 1;
          }
        }
      }

      if (nl == NULL)
        break;
      hpos = line_end + 1;
    }

    if (!cd_hdr.found) {
      Rf_error("Malformed multipart part: missing Content-Disposition header");
    }

    header_params disp;
    parse_header_params_c(cd_hdr.ptr, cd_hdr.len, &disp);

    if (!disp.name.found) {
      Rf_error("Malformed multipart part: missing field name");
    }

    SET_STRING_ELT(nms, (R_xlen_t)i,
                   mk_utf8_char(disp.name.ptr, disp.name.len));

    const unsigned char *fname_ptr = NULL;
    size_t fname_len = 0;
    int has_filename = 0;

    if (disp.filename_star.found &&
        decode_rfc5987_c(disp.filename_star.ptr, disp.filename_star.len,
                         stack_buf, sizeof(stack_buf), &fname_ptr,
                         &fname_len)) {
      has_filename = 1;
    } else if (disp.filename.found) {
      fname_ptr = disp.filename.ptr;
      fname_len = disp.filename.len;
      has_filename = 1;
    }

    if (has_filename) {
      SEXP item = PROTECT(
          Rf_mkNamed(VECSXP, part_ct_hdr.found ? file_names_5 : file_names_4));
      SET_VECTOR_ELT(item, 0, mk_utf8_string(disp.name.ptr, disp.name.len));

      SEXP raw_val = Rf_allocVector(RAWSXP, (R_xlen_t)val_len);
      SET_VECTOR_ELT(item, 1, raw_val);
      if (val_len > 0) {
        memcpy(RAW(raw_val), val_ptr, val_len);
      }

      SET_VECTOR_ELT(item, 2, mk_utf8_string(disp.type.ptr, disp.type.len));
      SET_VECTOR_ELT(item, 3, mk_utf8_string(fname_ptr, fname_len));
      if (part_ct_hdr.found) {
        SET_VECTOR_ELT(item, 4,
                       mk_utf8_string(part_ct_hdr.ptr, part_ct_hdr.len));
      }

      SET_VECTOR_ELT(out, (R_xlen_t)i, item);
      UNPROTECT(1);
    } else {
      if (val_len > 0 && memchr(val_ptr, 0, val_len) != NULL) {
        Rf_error("Embedded NUL byte in multipart field '%.*s'",
                 (int)(disp.name.len > 128 ? 128 : disp.name.len),
                 (const char *)disp.name.ptr);
      }
      SET_VECTOR_ELT(out, (R_xlen_t)i, mk_utf8_string(val_ptr, val_len));
    }

    if (vmaxget() != vmax) {
      vmaxset(vmax);
    }
  }

  Rf_setAttrib(out, R_NamesSymbol, nms);
  UNPROTECT(2);
  return out;
}
