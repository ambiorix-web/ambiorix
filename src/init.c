#define R_NO_REMAP

#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>

extern SEXP c_parse_query(SEXP query, SEXP strip_q);
extern SEXP c_parse_multipart(SEXP body_sexp, SEXP content_type_sexp);

static const R_CallMethodDef CallEntries[] = {
    {"c_parse_query", (DL_FUNC)&c_parse_query, 2},
    {"c_parse_multipart", (DL_FUNC)&c_parse_multipart, 2},
    {NULL, NULL, 0}};

void R_init_ambiorix(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
