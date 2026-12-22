#ifndef HYPERTEXT_H
#define HYPERTEXT_H

#define R_NO_REMAP
#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>

/* Cached CHARSXP / SEXP objects initialized once in R_init_hypertext() */
extern SEXP ht_sym_as_character;
extern SEXP ht_str_hypertext_tag;
extern SEXP ht_str_hypertext_tag_list;
extern SEXP ht_str_hypertext_raw;
extern SEXP ht_str_normal;
extern SEXP ht_str_void;
extern SEXP ht_cls_hypertext_tag;
extern SEXP ht_cls_hypertext_tag_list;
extern SEXP ht_tag_field_names;

/* C entry points registered via .Call() */
SEXP C_render_flat(SEXP x);
SEXP C_format_html(SEXP x, SEXP level, SEXP indent);
SEXP C_render_attrs(SEXP attrs);
SEXP C_escape_html(SEXP x);
SEXP C_flatten_children(SEXP x);

/* C entry points registered via .External2() */
SEXP C_ext_tag(SEXP call, SEXP op, SEXP args, SEXP rho);
SEXP C_ext_tag_list(SEXP call, SEXP op, SEXP args, SEXP rho);

#endif /* HYPERTEXT_H */
