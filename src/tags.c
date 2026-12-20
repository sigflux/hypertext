#include "hypertext.h"

static inline int is_plain_list(SEXP el) {
  return TYPEOF(el) == VECSXP && !Rf_isObject(el);
}

static inline int is_named_pair(SEXP p) {
  SEXP tag = TAG(p);
  return tag != R_NilValue && LENGTH(PRINTNAME(tag)) > 0;
}

static R_xlen_t count_flat(SEXP x) {
  R_CheckStack();
  R_xlen_t n = Rf_xlength(x);
  R_xlen_t total = 0;
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP el = VECTOR_ELT(x, i);
    if (el == R_NilValue) {
      continue;
    }
    if (is_plain_list(el)) {
      total += count_flat(el);
    } else {
      total += 1;
    }
  }
  return total;
}

static void fill_flat(SEXP x, SEXP out, R_xlen_t *pos) {
  R_CheckStack();
  R_xlen_t n = Rf_xlength(x);
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP el = VECTOR_ELT(x, i);
    if (el == R_NilValue) {
      continue;
    }
    if (is_plain_list(el)) {
      fill_flat(el, out, pos);
    } else {
      SET_VECTOR_ELT(out, (*pos)++, el);
    }
  }
}

static SEXP make_tag_sexp(SEXP tag_name, SEXP attrs, SEXP children,
                          SEXP tag_type) {
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(out, 0, tag_name);
  SET_VECTOR_ELT(out, 1, attrs);
  SET_VECTOR_ELT(out, 2, children);
  SET_VECTOR_ELT(out, 3, tag_type);
  Rf_setAttrib(out, R_NamesSymbol, ht_tag_field_names);
  Rf_setAttrib(out, R_ClassSymbol, ht_cls_hypertext_tag);
  UNPROTECT(1);
  return out;
}

SEXP C_flatten_children(SEXP x) {
  if (TYPEOF(x) != VECSXP) {
    Rf_error("`.flatten_children()` expects a list");
  }

  R_xlen_t n = Rf_xlength(x);
  if (n == 0) {
    return Rf_allocVector(VECSXP, 0);
  }

  /* Fast path: check if already flat (no NULLs, no plain lists) */
  int needs_flatten = 0;
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP el = VECTOR_ELT(x, i);
    if (el == R_NilValue || is_plain_list(el)) {
      needs_flatten = 1;
      break;
    }
  }

  if (!needs_flatten) {
    if (Rf_getAttrib(x, R_NamesSymbol) == R_NilValue) {
      return x;
    }
    SEXP out = PROTECT(Rf_allocVector(VECSXP, n));
    for (R_xlen_t i = 0; i < n; i++) {
      SET_VECTOR_ELT(out, i, VECTOR_ELT(x, i));
    }
    UNPROTECT(1);
    return out;
  }

  R_xlen_t total = count_flat(x);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, total));
  R_xlen_t pos = 0;
  fill_flat(x, out, &pos);
  UNPROTECT(1);
  return out;
}

/* .External(C_ext_tag, tag_name, tag_type, ...) */
SEXP C_ext_tag(SEXP args) {
  args = CDR(args);
  SEXP tag_name = CAR(args);
  args = CDR(args);
  SEXP tag_type = CAR(args);
  args = CDR(args);

  if (TYPEOF(tag_name) != STRSXP || Rf_xlength(tag_name) != 1) {
    Rf_error("`tag_name` must be a single string");
  }
  if (TYPEOF(tag_type) != STRSXP || Rf_xlength(tag_type) != 1) {
    Rf_error("`tag_type` must be a single string");
  }

  int is_normal = (STRING_ELT(tag_type, 0) == ht_str_normal);

  /* Pass 1: count attributes and flattened children directly from pairlist */
  R_xlen_t n_attrs = 0;
  R_xlen_t n_ch = 0;
  for (SEXP p = args; p != R_NilValue; p = CDR(p)) {
    if (is_named_pair(p)) {
      n_attrs++;
    } else if (is_normal) {
      SEXP el = CAR(p);
      if (el != R_NilValue) {
        n_ch += is_plain_list(el) ? count_flat(el) : 1;
      }
    }
  }

  SEXP attrs = PROTECT(Rf_allocVector(VECSXP, n_attrs));
  SEXP attr_nms = R_NilValue;
  if (n_attrs > 0) {
    attr_nms = PROTECT(Rf_allocVector(STRSXP, n_attrs));
  }
  SEXP children = PROTECT(Rf_allocVector(VECSXP, n_ch));

  /* Pass 2: populate attrs and children in one walk */
  R_xlen_t ai = 0;
  R_xlen_t ci = 0;
  for (SEXP p = args; p != R_NilValue; p = CDR(p)) {
    if (is_named_pair(p)) {
      SET_VECTOR_ELT(attrs, ai, CAR(p));
      SET_STRING_ELT(attr_nms, ai, PRINTNAME(TAG(p)));
      ai++;
    } else if (is_normal) {
      SEXP el = CAR(p);
      if (el == R_NilValue)
        continue;
      if (is_plain_list(el)) {
        fill_flat(el, children, &ci);
      } else {
        SET_VECTOR_ELT(children, ci++, el);
      }
    }
  }

  if (n_attrs > 0) {
    Rf_setAttrib(attrs, R_NamesSymbol, attr_nms);
  }

  SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
  UNPROTECT(n_attrs > 0 ? 3 : 2);
  return out;
}

/* .External(C_ext_tag_list, ...) */
SEXP C_ext_tag_list(SEXP args) {
  args = CDR(args);

  R_xlen_t n = 0;
  int has_names = 0;
  for (SEXP p = args; p != R_NilValue; p = CDR(p)) {
    if (CAR(p) != R_NilValue) {
      n++;
      if (is_named_pair(p))
        has_names = 1;
    }
  }

  SEXP out = PROTECT(Rf_allocVector(VECSXP, n));
  if (has_names) {
    SEXP nms = PROTECT(Rf_allocVector(STRSXP, n));
    R_xlen_t i = 0;
    for (SEXP p = args; p != R_NilValue; p = CDR(p)) {
      SEXP el = CAR(p);
      if (el == R_NilValue)
        continue;
      SET_VECTOR_ELT(out, i, el);
      SEXP tag = TAG(p);
      SET_STRING_ELT(nms, i,
                     tag != R_NilValue ? PRINTNAME(tag) : R_BlankString);
      i++;
    }
    Rf_setAttrib(out, R_NamesSymbol, nms);
    UNPROTECT(1);
  } else {
    R_xlen_t i = 0;
    for (SEXP p = args; p != R_NilValue; p = CDR(p)) {
      SEXP el = CAR(p);
      if (el == R_NilValue)
        continue;
      SET_VECTOR_ELT(out, i++, el);
    }
  }

  Rf_setAttrib(out, R_ClassSymbol, ht_cls_hypertext_tag_list);
  UNPROTECT(1);
  return out;
}
