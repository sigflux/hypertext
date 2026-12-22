#include "hypertext.h"

#include <limits.h>
#include <string.h>

/* ------------------------------------------------------------------------- */
/* Leak-proof growable byte buffer: 4 KB stack fast path, RAWSXP on growth   */
/* ------------------------------------------------------------------------- */

#define HT_STACK_BUF_SIZE 4096

typedef struct {
  char *data;
  size_t len;
  size_t cap;
  SEXP raw;
  PROTECT_INDEX pidx;
  char stack[HT_STACK_BUF_SIZE];
} ht_buf_t;

static inline void buf_init(ht_buf_t *b) {
  b->data = b->stack;
  b->len = 0;
  b->cap = HT_STACK_BUF_SIZE;
  b->raw = R_NilValue;
  PROTECT_WITH_INDEX(b->raw, &b->pidx);
}

static void buf_grow(ht_buf_t *b, size_t extra) {
  if (extra > (size_t)INT_MAX - b->len) {
    Rf_error("rendered HTML exceeds maximum R string length");
  }
  size_t needed = b->len + extra;
  size_t new_cap = b->cap;
  while (new_cap < needed) {
    if (new_cap > (size_t)INT_MAX / 2) {
      new_cap = (size_t)INT_MAX;
      break;
    }
    new_cap *= 2;
  }
  SEXP new_raw = PROTECT(Rf_allocVector(RAWSXP, (R_xlen_t)new_cap));
  char *dst = (char *)RAW(new_raw);
  if (b->len > 0) {
    memcpy(dst, b->data, b->len);
  }
  REPROTECT(b->raw = new_raw, b->pidx);
  UNPROTECT(1);
  b->data = dst;
  b->cap = new_cap;
}

static inline void buf_append(ht_buf_t *b, const char *s, size_t n) {
  if (n == 0)
    return;
  if (b->len + n > b->cap) {
    buf_grow(b, n);
  }
  memcpy(b->data + b->len, s, n);
  b->len += n;
}

static inline void buf_append_char(ht_buf_t *b, char c) {
  if (b->len + 1 > b->cap) {
    buf_grow(b, 1);
  }
  b->data[b->len++] = c;
}

static void buf_append_escaped(ht_buf_t *b, const char *s, size_t n) {
  size_t start = 0;
  for (size_t i = 0; i < n; i++) {
    const char *ent;
    size_t ent_len;
    switch (s[i]) {
    case '&':
      ent = "&amp;";
      ent_len = 5;
      break;
    case '<':
      ent = "&lt;";
      ent_len = 4;
      break;
    case '>':
      ent = "&gt;";
      ent_len = 4;
      break;
    case '"':
      ent = "&quot;";
      ent_len = 6;
      break;
    case '\'':
      ent = "&#39;";
      ent_len = 5;
      break;
    default:
      continue;
    }
    if (i > start) {
      buf_append(b, s + start, i - start);
    }
    buf_append(b, ent, ent_len);
    start = i + 1;
  }
  if (start < n) {
    buf_append(b, s + start, n - start);
  }
}

static inline void buf_append_charsxp(ht_buf_t *b, SEXP s, int escape) {
  if (s == NA_STRING) {
    buf_append(b, "NA", 2);
    return;
  }
  if (Rf_getCharCE(s) == CE_UTF8) {
    const char *p = CHAR(s);
    size_t n = (size_t)LENGTH(s);
    if (escape) {
      buf_append_escaped(b, p, n);
    } else {
      buf_append(b, p, n);
    }
  } else {
    const void *vmax = vmaxget();
    const char *p = Rf_translateCharUTF8(s);
    size_t n = strlen(p);
    if (escape) {
      buf_append_escaped(b, p, n);
    } else {
      buf_append(b, p, n);
    }
    vmaxset(vmax);
  }
}

static inline SEXP buf_finish(ht_buf_t *b) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, 1));
  SET_STRING_ELT(out, 0, Rf_mkCharLenCE(b->data, (int)b->len, CE_UTF8));
  UNPROTECT(2); /* out + b->raw */
  return out;
}

/* ------------------------------------------------------------------------- */
/* Fast class check using interned CHARSXP pointer equality                  */
/* ------------------------------------------------------------------------- */

static inline int has_class(SEXP x, SEXP str_cls, const char *c_cls) {
  if (!Rf_isObject(x))
    return 0;
  SEXP cls = Rf_getAttrib(x, R_ClassSymbol);
  if (TYPEOF(cls) == STRSXP && LENGTH(cls) == 1) {
    return STRING_ELT(cls, 0) == str_cls;
  }
  return Rf_inherits(x, c_cls);
}

/* ------------------------------------------------------------------------- */
/* Attribute writer (shared by C_render_flat and C_render_attrs)             */
/* ------------------------------------------------------------------------- */

static int is_scalar_na(SEXP val) {
  if (Rf_xlength(val) != 1)
    return 0;
  switch (TYPEOF(val)) {
  case LGLSXP:
    return LOGICAL(val)[0] == NA_LOGICAL;
  case INTSXP:
    return INTEGER(val)[0] == NA_INTEGER;
  case REALSXP:
    return ISNA(REAL(val)[0]);
  case STRSXP:
    return STRING_ELT(val, 0) == NA_STRING;
  case CPLXSXP: {
    Rcomplex z = COMPLEX(val)[0];
    return ISNA(z.r) || ISNA(z.i);
  }
  default:
    return 0;
  }
}

static SEXP coerce_to_character(SEXP val) {
  if (!Rf_isObject(val)) {
    return Rf_coerceVector(val, STRSXP);
  }
  SEXP call = PROTECT(Rf_lang2(ht_sym_as_character, val));
  SEXP res = Rf_eval(call, R_BaseEnv);
  UNPROTECT(1);
  return res;
}

static void buf_write_attrs(ht_buf_t *b, SEXP attrs) {
  if (TYPEOF(attrs) != VECSXP)
    return;
  R_xlen_t n = Rf_xlength(attrs);
  if (n == 0)
    return;

  SEXP nms = Rf_getAttrib(attrs, R_NamesSymbol);
  if (TYPEOF(nms) != STRSXP || Rf_xlength(nms) != n)
    return;

  for (R_xlen_t i = 0; i < n; i++) {
    SEXP val = VECTOR_ELT(attrs, i);
    SEXP nm = STRING_ELT(nms, i);

    /* Hot path: scalar plain character string */
    if (TYPEOF(val) == STRSXP && !Rf_isObject(val) && Rf_xlength(val) == 1) {
      SEXP sv = STRING_ELT(val, 0);
      if (sv == NA_STRING) {
        buf_append_char(b, ' ');
        buf_append_charsxp(b, nm, 0);
      } else {
        buf_append_char(b, ' ');
        buf_append_charsxp(b, nm, 0);
        buf_append(b, "=\"", 2);
        buf_append_charsxp(b, sv, 1);
        buf_append_char(b, '"');
      }
      continue;
    }

    if (val == R_NilValue) {
      continue;
    }

    if (TYPEOF(val) == LGLSXP && Rf_xlength(val) == 1) {
      int lv = LOGICAL(val)[0];
      if (lv == 0) {
        continue;
      }
      buf_append_char(b, ' ');
      buf_append_charsxp(b, nm, 0);
      continue;
    }

    if (is_scalar_na(val)) {
      buf_append_char(b, ' ');
      buf_append_charsxp(b, nm, 0);
      continue;
    }

    SEXP svec = PROTECT(coerce_to_character(val));
    if (TYPEOF(svec) != STRSXP) {
      Rf_error("attribute value did not coerce to character");
    }
    buf_append_char(b, ' ');
    buf_append_charsxp(b, nm, 0);
    buf_append(b, "=\"", 2);
    R_xlen_t m = Rf_xlength(svec);
    for (R_xlen_t j = 0; j < m; j++) {
      if (j > 0)
        buf_append_char(b, ' ');
      buf_append_charsxp(b, STRING_ELT(svec, j), 1);
    }
    buf_append_char(b, '"');
    UNPROTECT(1);
  }
}

/* ------------------------------------------------------------------------- */
/* Recursive single-pass node tree walker                                    */
/* ------------------------------------------------------------------------- */

static void write_node(ht_buf_t *b, SEXP x, int in_container) {
  if (x == R_NilValue) {
    return;
  }

  R_CheckStack();

  /* 1. hypertext.tag */
  if (TYPEOF(x) == VECSXP &&
      has_class(x, ht_str_hypertext_tag, "hypertext.tag")) {
    if (Rf_xlength(x) < 4) {
      Rf_error("malformed `hypertext.tag` object");
    }
    SEXP tag = VECTOR_ELT(x, 0);
    SEXP attrs = VECTOR_ELT(x, 1);
    SEXP children = VECTOR_ELT(x, 2);
    SEXP tag_type = VECTOR_ELT(x, 3);
    if (TYPEOF(tag) != STRSXP || Rf_xlength(tag) != 1 ||
        TYPEOF(tag_type) != STRSXP || Rf_xlength(tag_type) != 1 ||
        TYPEOF(children) != VECSXP) {
      Rf_error("malformed `hypertext.tag` object");
    }
    SEXP tag_s = STRING_ELT(tag, 0);

    buf_append_char(b, '<');
    buf_append_charsxp(b, tag_s, 0);
    if (Rf_xlength(attrs) > 0) {
      buf_write_attrs(b, attrs);
    }

    if (STRING_ELT(tag_type, 0) == ht_str_void) {
      buf_append(b, " />", 3);
      return;
    }

    buf_append_char(b, '>');
    R_xlen_t n_ch = Rf_xlength(children);
    for (R_xlen_t i = 0; i < n_ch; i++) {
      write_node(b, VECTOR_ELT(children, i), 1);
    }
    buf_append(b, "</", 2);
    buf_append_charsxp(b, tag_s, 0);
    buf_append_char(b, '>');
    return;
  }

  /* 2. Plain character string */
  if (TYPEOF(x) == STRSXP && !Rf_isObject(x)) {
    R_xlen_t n = Rf_xlength(x);
    if (n != 1) {
      if (!in_container && n == 0) {
        return;
      }
      Rf_error("text children must be length 1, got length %lld", (long long)n);
    }
    buf_append_charsxp(b, STRING_ELT(x, 0), 1);
    return;
  }

  /* 3. hypertext.raw */
  if (has_class(x, ht_str_hypertext_raw, "hypertext.raw")) {
    if (TYPEOF(x) == STRSXP) {
      R_xlen_t n = Rf_xlength(x);
      for (R_xlen_t i = 0; i < n; i++) {
        buf_append_charsxp(b, STRING_ELT(x, i), 0);
      }
    } else {
      SEXP s = PROTECT(coerce_to_character(x));
      R_xlen_t n = Rf_xlength(s);
      for (R_xlen_t i = 0; i < n; i++) {
        buf_append_charsxp(b, STRING_ELT(s, i), 0);
      }
      UNPROTECT(1);
    }
    return;
  }

  /* 4. hypertext.tag.list or plain list (or S3 list subclass) */
  if (TYPEOF(x) == VECSXP &&
      (!Rf_isObject(x) ||
       has_class(x, ht_str_hypertext_tag_list, "hypertext.tag.list") ||
       Rf_inherits(x, "list"))) {
    R_xlen_t n = Rf_xlength(x);
    for (R_xlen_t i = 0; i < n; i++) {
      write_node(b, VECTOR_ELT(x, i), 1);
    }
    return;
  }

  /* 5. Plain atomic (numeric, integer, logical, etc.) */
  if (Rf_isVectorAtomic(x) && !Rf_isObject(x)) {
    R_xlen_t n = Rf_xlength(x);
    if (n != 1) {
      Rf_error("text children must be length 1, got length %lld", (long long)n);
    }
    SEXP s = PROTECT(Rf_coerceVector(x, STRSXP));
    buf_append_charsxp(b, STRING_ELT(s, 0), 1);
    UNPROTECT(1);
    return;
  }

  /* 6. Other S3 scalar objects (e.g., Date, factor, POSIXct, I()) */
  SEXP s = PROTECT(coerce_to_character(x));
  if (TYPEOF(s) != STRSXP || Rf_xlength(s) != 1) {
    Rf_error("rendered child must be a length-1 character vector, got %s of "
             "length %lld",
             Rf_type2char(TYPEOF(s)), (long long)Rf_xlength(s));
  }
  buf_append_charsxp(b, STRING_ELT(s, 0), 1);
  UNPROTECT(1);
}

/* ------------------------------------------------------------------------- */
/* Pretty-printing node tree walker (shared buffer, escaping, and validation)*/
/* ------------------------------------------------------------------------- */

static inline void buf_append_indent(ht_buf_t *b, int level, int indent) {
  if (level <= 0 || indent <= 0) {
    return;
  }
  size_t n = (size_t)level * (size_t)indent;
  if (b->len + n > b->cap) {
    buf_grow(b, n);
  }
  memset(b->data + b->len, ' ', n);
  b->len += n;
}

static inline int is_container_or_tag(SEXP el) {
  if (TYPEOF(el) != VECSXP) {
    return 0;
  }
  if (!Rf_isObject(el)) {
    return 1;
  }
  return has_class(el, ht_str_hypertext_tag, "hypertext.tag") ||
         has_class(el, ht_str_hypertext_tag_list, "hypertext.tag.list") ||
         Rf_inherits(el, "list");
}

static void format_node(ht_buf_t *b, SEXP x, int level, int indent,
                        int in_container, int *need_nl) {
  if (x == R_NilValue) {
    return;
  }

  R_CheckStack();

  /* 1. hypertext.tag */
  if (TYPEOF(x) == VECSXP &&
      has_class(x, ht_str_hypertext_tag, "hypertext.tag")) {
    if (Rf_xlength(x) < 4) {
      Rf_error("malformed `hypertext.tag` object");
    }
    SEXP tag = VECTOR_ELT(x, 0);
    SEXP attrs = VECTOR_ELT(x, 1);
    SEXP children = VECTOR_ELT(x, 2);
    SEXP tag_type = VECTOR_ELT(x, 3);
    if (TYPEOF(tag) != STRSXP || Rf_xlength(tag) != 1 ||
        TYPEOF(tag_type) != STRSXP || Rf_xlength(tag_type) != 1 ||
        TYPEOF(children) != VECSXP) {
      Rf_error("malformed `hypertext.tag` object");
    }
    SEXP tag_s = STRING_ELT(tag, 0);

    if (*need_nl) {
      buf_append_char(b, '\n');
    }
    buf_append_indent(b, level, indent);
    buf_append_char(b, '<');
    buf_append_charsxp(b, tag_s, 0);
    if (Rf_xlength(attrs) > 0) {
      buf_write_attrs(b, attrs);
    }

    if (STRING_ELT(tag_type, 0) == ht_str_void) {
      buf_append(b, " />", 3);
      *need_nl = 1;
      return;
    }

    buf_append_char(b, '>');

    R_xlen_t n_ch = Rf_xlength(children);
    if (n_ch == 0) {
      buf_append(b, "</", 2);
      buf_append_charsxp(b, tag_s, 0);
      buf_append_char(b, '>');
      *need_nl = 1;
      return;
    }

    int has_nested = 0;
    for (R_xlen_t i = 0; i < n_ch; i++) {
      if (is_container_or_tag(VECTOR_ELT(children, i))) {
        has_nested = 1;
        break;
      }
    }

    if (!has_nested) {
      for (R_xlen_t i = 0; i < n_ch; i++) {
        write_node(b, VECTOR_ELT(children, i), 1);
      }
      buf_append(b, "</", 2);
      buf_append_charsxp(b, tag_s, 0);
      buf_append_char(b, '>');
      *need_nl = 1;
      return;
    }

    int child_nl = 1;
    for (R_xlen_t i = 0; i < n_ch; i++) {
      format_node(b, VECTOR_ELT(children, i), level + 1, indent, 1, &child_nl);
    }
    buf_append_char(b, '\n');
    buf_append_indent(b, level, indent);
    buf_append(b, "</", 2);
    buf_append_charsxp(b, tag_s, 0);
    buf_append_char(b, '>');
    *need_nl = 1;
    return;
  }

  /* 2. hypertext.raw */
  if (has_class(x, ht_str_hypertext_raw, "hypertext.raw")) {
    if (*need_nl) {
      buf_append_char(b, '\n');
    }
    buf_append_indent(b, level, indent);
    if (TYPEOF(x) == STRSXP) {
      R_xlen_t n = Rf_xlength(x);
      for (R_xlen_t i = 0; i < n; i++) {
        buf_append_charsxp(b, STRING_ELT(x, i), 0);
      }
    } else {
      SEXP s = PROTECT(coerce_to_character(x));
      R_xlen_t n = Rf_xlength(s);
      for (R_xlen_t i = 0; i < n; i++) {
        buf_append_charsxp(b, STRING_ELT(s, i), 0);
      }
      UNPROTECT(1);
    }
    *need_nl = 1;
    return;
  }

  /* 3. hypertext.tag.list or plain list (or S3 list subclass) */
  if (TYPEOF(x) == VECSXP &&
      (!Rf_isObject(x) ||
       has_class(x, ht_str_hypertext_tag_list, "hypertext.tag.list") ||
       Rf_inherits(x, "list"))) {
    R_xlen_t n = Rf_xlength(x);
    for (R_xlen_t i = 0; i < n; i++) {
      format_node(b, VECTOR_ELT(x, i), level, indent, 1, need_nl);
    }
    return;
  }

  /* 4. Plain character string */
  if (TYPEOF(x) == STRSXP && !Rf_isObject(x)) {
    R_xlen_t n = Rf_xlength(x);
    if (n != 1) {
      if (!in_container && n == 0) {
        return;
      }
      Rf_error("text children must be length 1, got length %lld", (long long)n);
    }
    if (*need_nl) {
      buf_append_char(b, '\n');
    }
    buf_append_indent(b, level, indent);
    buf_append_charsxp(b, STRING_ELT(x, 0), 1);
    *need_nl = 1;
    return;
  }

  /* 5. Plain atomic (numeric, integer, logical, etc.) */
  if (Rf_isVectorAtomic(x) && !Rf_isObject(x)) {
    R_xlen_t n = Rf_xlength(x);
    if (n != 1) {
      Rf_error("text children must be length 1, got length %lld", (long long)n);
    }
    SEXP s = PROTECT(Rf_coerceVector(x, STRSXP));
    if (*need_nl) {
      buf_append_char(b, '\n');
    }
    buf_append_indent(b, level, indent);
    buf_append_charsxp(b, STRING_ELT(s, 0), 1);
    UNPROTECT(1);
    *need_nl = 1;
    return;
  }

  /* 6. Other S3 scalar objects (e.g., Date, factor, POSIXct, I()) */
  SEXP s = PROTECT(coerce_to_character(x));
  if (TYPEOF(s) != STRSXP || Rf_xlength(s) != 1) {
    Rf_error("rendered child must be a length-1 character vector, got %s of "
             "length %lld",
             Rf_type2char(TYPEOF(s)), (long long)Rf_xlength(s));
  }
  if (*need_nl) {
    buf_append_char(b, '\n');
  }
  buf_append_indent(b, level, indent);
  buf_append_charsxp(b, STRING_ELT(s, 0), 1);
  UNPROTECT(1);
  *need_nl = 1;
}

/* ------------------------------------------------------------------------- */
/* Exported .Call() entry points                                             */
/* ------------------------------------------------------------------------- */

SEXP C_render_flat(SEXP x) {
  ht_buf_t buf;
  buf_init(&buf);
  write_node(&buf, x, 0);
  return buf_finish(&buf);
}

SEXP C_format_html(SEXP x, SEXP level_sexp, SEXP indent_sexp) {
  int level = Rf_asInteger(level_sexp);
  if (level == NA_INTEGER || level < 0) {
    level = 0;
  }
  int indent = Rf_asInteger(indent_sexp);
  if (indent == NA_INTEGER || indent < 0) {
    indent = 2;
  }
  ht_buf_t buf;
  buf_init(&buf);
  int need_nl = 0;
  format_node(&buf, x, level, indent, 0, &need_nl);
  return buf_finish(&buf);
}

SEXP C_render_attrs(SEXP attrs) {
  ht_buf_t buf;
  buf_init(&buf);
  buf_write_attrs(&buf, attrs);
  return buf_finish(&buf);
}

static int needs_html_escape(const char *s, size_t n) {
  for (size_t i = 0; i < n; i++) {
    switch (s[i]) {
    case '&':
    case '<':
    case '>':
    case '"':
    case '\'':
      return 1;
    default:
      break;
    }
  }
  return 0;
}

SEXP C_escape_html(SEXP x) {
  if (TYPEOF(x) != STRSXP) {
    x = PROTECT(coerce_to_character(x));
  } else {
    PROTECT(x);
  }

  R_xlen_t n = Rf_xlength(x);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  ht_buf_t buf;
  buf_init(&buf);

  for (R_xlen_t i = 0; i < n; i++) {
    SEXP s = STRING_ELT(x, i);
    if (s == NA_STRING) {
      SET_STRING_ELT(out, i, NA_STRING);
      continue;
    }

    cetype_t ce = Rf_getCharCE(s);
    if (ce == CE_UTF8) {
      const char *p = CHAR(s);
      size_t len = (size_t)LENGTH(s);
      if (!needs_html_escape(p, len)) {
        SET_STRING_ELT(out, i, s);
      } else {
        buf.len = 0;
        buf_append_escaped(&buf, p, len);
        SET_STRING_ELT(out, i, Rf_mkCharLenCE(buf.data, (int)buf.len, CE_UTF8));
      }
    } else {
      const void *vmax = vmaxget();
      const char *p = Rf_translateCharUTF8(s);
      size_t len = strlen(p);
      if (!needs_html_escape(p, len)) {
        SET_STRING_ELT(out, i, s);
      } else {
        buf.len = 0;
        buf_append_escaped(&buf, p, len);
        SET_STRING_ELT(out, i, Rf_mkCharLenCE(buf.data, (int)buf.len, CE_UTF8));
      }
      vmaxset(vmax);
    }
  }

  UNPROTECT(3); /* buf.raw, out, x */
  return out;
}
