/* Audit-only ALTREP fixture; never part of the installed package. */
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Altrep.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>
#include <math.h>
static R_altrep_class_t fixture;
static R_altrep_class_t string_fixture;
static R_xlen_t fixture_length(SEXP x) { return (R_xlen_t)REAL(R_altrep_data1(x))[0]; }
static int fixture_elt(SEXP x,R_xlen_t i) {
  return i < (R_xlen_t)REAL(R_altrep_data1(x))[1] ? 1 : 2;
}
static R_xlen_t fixture_region(SEXP x,R_xlen_t start,R_xlen_t n,int *out) {
  R_xlen_t len=fixture_length(x), split=(R_xlen_t)REAL(R_altrep_data1(x))[1];
  if (start>=len) return 0;
  if (n>len-start) n=len-start;
  for (R_xlen_t i=0;i<n;i++) out[i]=start+i<split ? 1 : 2;
  return n;
}
static const void *fixture_null(SEXP x) { return NULL; }
static SEXP fixture_string_elt(SEXP x,R_xlen_t i) {
  return STRING_ELT(R_altrep_data2(x),i<(R_xlen_t)REAL(R_altrep_data1(x))[1] ? 0 : 1);
}
static void *fixture_ptr(SEXP x,Rboolean writeable) { error("Audit ALTREP fixture must not be materialized"); return NULL; }
static SEXP make_fixture(SEXP n,SEXP split) {
  double nn=asReal(n), ss=asReal(split);
  if (!R_FINITE(nn)||!R_FINITE(ss)||nn<0||nn>R_XLEN_T_MAX||ss<0||ss>nn||floor(nn)!=nn||floor(ss)!=ss)
    error("Invalid fixture length or split");
  SEXP data=PROTECT(allocVector(REALSXP,2)); REAL(data)[0]=nn; REAL(data)[1]=ss;
  SEXP ans=R_new_altrep(fixture,data,R_NilValue); UNPROTECT(1); return ans;
}
static SEXP make_string_fixture(SEXP n,SEXP split) {
  SEXP base=PROTECT(make_fixture(n,split));
  SEXP labels=PROTECT(allocVector(STRSXP,2));
  SET_STRING_ELT(labels,0,mkChar("100M")); SET_STRING_ELT(labels,1,mkChar("99M1S"));
  SEXP ans=R_new_altrep(string_fixture,R_altrep_data1(base),labels);
  UNPROTECT(2);return ans;
}
void attribute_visible R_init_boundary_fixture(DllInfo *info) {
  fixture=R_make_altinteger_class("long_boundary_fixture","boundary_fixture",info);
  R_set_altrep_Length_method(fixture,fixture_length);
  R_set_altinteger_Elt_method(fixture,fixture_elt);
  R_set_altinteger_Get_region_method(fixture,fixture_region);
  R_set_altvec_Dataptr_or_null_method(fixture,fixture_null);
  R_set_altvec_Dataptr_method(fixture,fixture_ptr);
  string_fixture=R_make_altstring_class("long_string_fixture","boundary_fixture",info);
  R_set_altrep_Length_method(string_fixture,fixture_length);
  R_set_altstring_Elt_method(string_fixture,fixture_string_elt);
  R_set_altvec_Dataptr_or_null_method(string_fixture,fixture_null);
  R_set_altvec_Dataptr_method(string_fixture,fixture_ptr);
  static const R_CallMethodDef calls[]={{"make_fixture",(DL_FUNC)&make_fixture,2},
    {"make_string_fixture",(DL_FUNC)&make_string_fixture,2},{NULL,NULL,0}};
  R_registerRoutines(info,NULL,calls,NULL,NULL); R_useDynamicSymbols(info,FALSE);
}
