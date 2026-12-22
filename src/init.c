#include "hypertext.h"

SEXP ht_sym_as_character = NULL;
SEXP ht_str_hypertext_tag = NULL;
SEXP ht_str_hypertext_tag_list = NULL;
SEXP ht_str_hypertext_raw = NULL;
SEXP ht_str_normal = NULL;
SEXP ht_str_void = NULL;
SEXP ht_cls_hypertext_tag = NULL;
SEXP ht_cls_hypertext_tag_list = NULL;
SEXP ht_tag_field_names = NULL;

static const R_CallMethodDef CallEntries[] = {
    {"C_render_flat", (DL_FUNC)&C_render_flat, 1},
    {"C_format_html", (DL_FUNC)&C_format_html, 3},
    {"C_render_attrs", (DL_FUNC)&C_render_attrs, 1},
    {"C_escape_html", (DL_FUNC)&C_escape_html, 1},
    {"C_flatten_children", (DL_FUNC)&C_flatten_children, 1},
    {NULL, NULL, 0}};

static const R_ExternalMethodDef ExternalEntries[] = {
    {"C_ext_tag", (DL_FUNC)&C_ext_tag, -1},
    {"C_ext_tag_list", (DL_FUNC)&C_ext_tag_list, -1},
    {NULL, NULL, 0}};

void R_init_hypertext(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, ExternalEntries);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);

  ht_sym_as_character = Rf_install("as.character");

  ht_str_hypertext_tag = Rf_mkChar("hypertext.tag");
  R_PreserveObject(ht_str_hypertext_tag);

  ht_str_hypertext_tag_list = Rf_mkChar("hypertext.tag.list");
  R_PreserveObject(ht_str_hypertext_tag_list);

  ht_str_hypertext_raw = Rf_mkChar("hypertext.raw");
  R_PreserveObject(ht_str_hypertext_raw);

  ht_str_normal = Rf_mkChar("normal");
  R_PreserveObject(ht_str_normal);

  ht_str_void = Rf_mkChar("void");
  R_PreserveObject(ht_str_void);

  ht_cls_hypertext_tag = PROTECT(Rf_mkString("hypertext.tag"));
  R_PreserveObject(ht_cls_hypertext_tag);

  ht_cls_hypertext_tag_list = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(ht_cls_hypertext_tag_list, 0, ht_str_hypertext_tag_list);
  SET_STRING_ELT(ht_cls_hypertext_tag_list, 1, Rf_mkChar("list"));
  R_PreserveObject(ht_cls_hypertext_tag_list);

  ht_tag_field_names = PROTECT(Rf_allocVector(STRSXP, 4));
  SET_STRING_ELT(ht_tag_field_names, 0, Rf_mkChar("tag"));
  SET_STRING_ELT(ht_tag_field_names, 1, Rf_mkChar("attrs"));
  SET_STRING_ELT(ht_tag_field_names, 2, Rf_mkChar("children"));
  SET_STRING_ELT(ht_tag_field_names, 3, Rf_mkChar("tag_type"));
  R_PreserveObject(ht_tag_field_names);

  UNPROTECT(3);
}

void R_unload_hypertext(DllInfo *dll) {
  (void)dll;
  R_ReleaseObject(ht_str_hypertext_tag);
  R_ReleaseObject(ht_str_hypertext_tag_list);
  R_ReleaseObject(ht_str_hypertext_raw);
  R_ReleaseObject(ht_str_normal);
  R_ReleaseObject(ht_str_void);
  R_ReleaseObject(ht_cls_hypertext_tag);
  R_ReleaseObject(ht_cls_hypertext_tag_list);
  R_ReleaseObject(ht_tag_field_names);
}
