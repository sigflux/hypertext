#include "hypertext.h"
#include <Rversion.h>

#define HT_DOTS_STACK_SIZE 32

static inline int is_plain_list(SEXP el) {
  return TYPEOF(el) == VECSXP && !Rf_isObject(el);
}

static inline int is_named_sym(SEXP tag) {
  return tag != R_NilValue && LENGTH(PRINTNAME(tag)) > 0;
}

static inline SEXP get_dots(SEXP env) {
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 5, 0)
  return R_getVar(R_DotsSymbol, env, FALSE);
#else
  return Rf_findVarInFrame(env, R_DotsSymbol);
#endif
}

static inline SEXP eval_dot_elt(SEXP el, SEXP env) {
  return (TYPEOF(el) == PROMSXP) ? Rf_eval(el, env) : el;
}

static inline int get_n_dots(SEXP x) {
  if (TYPEOF(x) == INTSXP && Rf_xlength(x) == 1) {
    return INTEGER(x)[0];
  }
  return Rf_asInteger(x);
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

static inline SEXP make_tag_sexp(SEXP tag_name, SEXP attrs, SEXP children,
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

/* .External2(C_ext_tag, meta, ...length()) */
SEXP C_ext_tag(SEXP call, SEXP op, SEXP args, SEXP rho) {
  (void)call;
  (void)op;

  args = CDR(args);
  SEXP meta = CAR(args);
  args = CDR(args);
  int n_dots = get_n_dots(CAR(args));

  if (TYPEOF(meta) != VECSXP || Rf_xlength(meta) != 2) {
    Rf_error("internal error: invalid tag metadata");
  }
  SEXP tag_name = VECTOR_ELT(meta, 0);
  SEXP tag_type = VECTOR_ELT(meta, 1);

  if (TYPEOF(tag_name) != STRSXP || Rf_xlength(tag_name) != 1) {
    Rf_error("`tag_name` must be a single string");
  }
  if (TYPEOF(tag_type) != STRSXP || Rf_xlength(tag_type) != 1) {
    Rf_error("`tag_type` must be a single string");
  }

  if (n_dots <= 0) {
    SEXP attrs = PROTECT(Rf_allocVector(VECSXP, 0));
    SEXP children = PROTECT(Rf_allocVector(VECSXP, 0));
    SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
    UNPROTECT(2);
    return out;
  }

  SEXP dots = get_dots(rho);
  int is_normal = (STRING_ELT(tag_type, 0) == ht_str_normal);

  /* Fast path: single argument in `...` (covers most leaf tags) */
  if (n_dots == 1) {
    SEXP el = CAR(dots);
    SEXP tg = TAG(dots);
    if (el == R_MissingArg) {
      if (tg == R_NilValue) {
        SEXP attrs = PROTECT(Rf_allocVector(VECSXP, 0));
        SEXP children = PROTECT(Rf_allocVector(VECSXP, 0));
        SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
        UNPROTECT(2);
        return out;
      }
      Rf_error("argument is missing, with no default");
    }

    SEXP val = PROTECT(eval_dot_elt(el, rho));
    if (is_named_sym(tg)) {
      SEXP attrs = PROTECT(Rf_allocVector(VECSXP, 1));
      SEXP attr_nms = PROTECT(Rf_allocVector(STRSXP, 1));
      SET_VECTOR_ELT(attrs, 0, val);
      SET_STRING_ELT(attr_nms, 0, PRINTNAME(tg));
      Rf_setAttrib(attrs, R_NamesSymbol, attr_nms);
      SEXP children = PROTECT(Rf_allocVector(VECSXP, 0));
      SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
      UNPROTECT(4);
      return out;
    }

    SEXP attrs = PROTECT(Rf_allocVector(VECSXP, 0));
    SEXP children;
    if (!is_normal || val == R_NilValue) {
      children = PROTECT(Rf_allocVector(VECSXP, 0));
    } else if (is_plain_list(val)) {
      R_xlen_t total = count_flat(val);
      children = PROTECT(Rf_allocVector(VECSXP, total));
      R_xlen_t ci = 0;
      fill_flat(val, children, &ci);
    } else {
      children = PROTECT(Rf_allocVector(VECSXP, 1));
      SET_VECTOR_ELT(children, 0, val);
    }
    SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
    UNPROTECT(3);
    return out;
  }

  /* General path: evaluate promises into stack buffer (heap fallback > 32) */
  SEXP vals_stack[HT_DOTS_STACK_SIZE];
  SEXP tags_stack[HT_DOTS_STACK_SIZE];
  SEXP vals_vec = R_NilValue;
  SEXP tags_vec = R_NilValue;
  int use_stack = (n_dots <= HT_DOTS_STACK_SIZE);
  int n_prot = 0;

  if (!use_stack) {
    vals_vec = PROTECT(Rf_allocVector(VECSXP, n_dots));
    tags_vec = PROTECT(Rf_allocVector(VECSXP, n_dots));
    n_prot += 2;
  }

  R_xlen_t k = 0;
  R_xlen_t n_attrs = 0;
  R_xlen_t n_ch = 0;

  for (SEXP p = dots; p != R_NilValue; p = CDR(p)) {
    SEXP el = CAR(p);
    SEXP tg = TAG(p);
    if (el == R_MissingArg) {
      if (CDR(p) == R_NilValue && tg == R_NilValue) {
        break; /* ignore single trailing comma */
      }
      if (n_prot > 0) {
        UNPROTECT(n_prot);
      }
      Rf_error("argument is missing, with no default");
    }

    SEXP val = eval_dot_elt(el, rho);
    if (use_stack) {
      PROTECT(val);
      n_prot++;
      vals_stack[k] = val;
      tags_stack[k] = tg;
    } else {
      SET_VECTOR_ELT(vals_vec, k, val);
      SET_VECTOR_ELT(tags_vec, k, tg);
    }

    if (is_named_sym(tg)) {
      n_attrs++;
    } else if (is_normal && val != R_NilValue) {
      n_ch += is_plain_list(val) ? count_flat(val) : 1;
    }
    k++;
  }

  SEXP attrs = PROTECT(Rf_allocVector(VECSXP, n_attrs));
  n_prot++;
  SEXP attr_nms = R_NilValue;
  if (n_attrs > 0) {
    attr_nms = PROTECT(Rf_allocVector(STRSXP, n_attrs));
    n_prot++;
  }
  SEXP children = PROTECT(Rf_allocVector(VECSXP, n_ch));
  n_prot++;

  R_xlen_t ai = 0;
  R_xlen_t ci = 0;
  for (R_xlen_t i = 0; i < k; i++) {
    SEXP val = use_stack ? vals_stack[i] : VECTOR_ELT(vals_vec, i);
    SEXP tg = use_stack ? tags_stack[i] : VECTOR_ELT(tags_vec, i);
    if (is_named_sym(tg)) {
      SET_VECTOR_ELT(attrs, ai, val);
      SET_STRING_ELT(attr_nms, ai, PRINTNAME(tg));
      ai++;
    } else if (is_normal && val != R_NilValue) {
      if (is_plain_list(val)) {
        fill_flat(val, children, &ci);
      } else {
        SET_VECTOR_ELT(children, ci++, val);
      }
    }
  }

  if (n_attrs > 0) {
    Rf_setAttrib(attrs, R_NamesSymbol, attr_nms);
  }

  SEXP out = make_tag_sexp(tag_name, attrs, children, tag_type);
  UNPROTECT(n_prot);
  return out;
}

/* .External2(C_ext_tag_list, ...length()) */
SEXP C_ext_tag_list(SEXP call, SEXP op, SEXP args, SEXP rho) {
  (void)call;
  (void)op;

  args = CDR(args);
  int n_dots = get_n_dots(CAR(args));

  if (n_dots <= 0) {
    SEXP out = PROTECT(Rf_allocVector(VECSXP, 0));
    Rf_setAttrib(out, R_ClassSymbol, ht_cls_hypertext_tag_list);
    UNPROTECT(1);
    return out;
  }

  SEXP dots = get_dots(rho);

  SEXP vals_stack[HT_DOTS_STACK_SIZE];
  SEXP tags_stack[HT_DOTS_STACK_SIZE];
  SEXP vals_vec = R_NilValue;
  SEXP tags_vec = R_NilValue;
  int use_stack = (n_dots <= HT_DOTS_STACK_SIZE);
  int n_prot = 0;

  if (!use_stack) {
    vals_vec = PROTECT(Rf_allocVector(VECSXP, n_dots));
    tags_vec = PROTECT(Rf_allocVector(VECSXP, n_dots));
    n_prot += 2;
  }

  R_xlen_t k = 0;
  int has_names = 0;

  for (SEXP p = dots; p != R_NilValue; p = CDR(p)) {
    SEXP el = CAR(p);
    SEXP tg = TAG(p);
    if (el == R_MissingArg) {
      if (CDR(p) == R_NilValue && tg == R_NilValue) {
        break; /* ignore single trailing comma */
      }
      if (n_prot > 0) {
        UNPROTECT(n_prot);
      }
      Rf_error("argument is missing, with no default");
    }

    SEXP val = eval_dot_elt(el, rho);
    if (val == R_NilValue) {
      continue;
    }

    if (use_stack) {
      PROTECT(val);
      n_prot++;
      vals_stack[k] = val;
      tags_stack[k] = tg;
    } else {
      SET_VECTOR_ELT(vals_vec, k, val);
      SET_VECTOR_ELT(tags_vec, k, tg);
    }

    if (is_named_sym(tg)) {
      has_names = 1;
    }
    k++;
  }

  SEXP out = PROTECT(Rf_allocVector(VECSXP, k));
  n_prot++;

  if (has_names) {
    SEXP nms = PROTECT(Rf_allocVector(STRSXP, k));
    n_prot++;
    for (R_xlen_t i = 0; i < k; i++) {
      SEXP val = use_stack ? vals_stack[i] : VECTOR_ELT(vals_vec, i);
      SEXP tg = use_stack ? tags_stack[i] : VECTOR_ELT(tags_vec, i);
      SET_VECTOR_ELT(out, i, val);
      SET_STRING_ELT(nms, i, tg != R_NilValue ? PRINTNAME(tg) : R_BlankString);
    }
    Rf_setAttrib(out, R_NamesSymbol, nms);
  } else {
    for (R_xlen_t i = 0; i < k; i++) {
      SEXP val = use_stack ? vals_stack[i] : VECTOR_ELT(vals_vec, i);
      SET_VECTOR_ELT(out, i, val);
    }
  }

  Rf_setAttrib(out, R_ClassSymbol, ht_cls_hypertext_tag_list);
  UNPROTECT(n_prot);
  return out;
}
