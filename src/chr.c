/*
 * A character vector kept as whole numbers into its distinct strings, for the text
 * columns of a recorded run: a `.group` of millions of rows holds a few words, but a
 * plain character vector is written string by string and walked by R's garbage
 * collector ever after. The strings are laid out when something first asks for the
 * data itself; from then on it is an ordinary character vector behind this object.
 *
 * data1: the places (from 1), data2: the distinct strings; once laid out data1 is
 * NULL and data2 the character vector. Saved and sent as a plain character vector (no
 * `Serialized_state` method), so a file never needs this package.
 */
#include <Rinternals.h>
#include <R_ext/Altrep.h>

static R_altrep_class_t chr_class;

static SEXP laid_out(SEXP x) {
  SEXP at = R_altrep_data1(x), s = R_altrep_data2(x);
  if (at == R_NilValue) return s;
  R_xlen_t n = XLENGTH(at);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  const int *p = INTEGER_RO(at);
  for (R_xlen_t i = 0; i < n; i++) SET_STRING_ELT(out, i, STRING_ELT(s, p[i] - 1));
  R_set_altrep_data2(x, out);
  R_set_altrep_data1(x, R_NilValue);
  UNPROTECT(1);
  return out;
}

static R_xlen_t chr_length(SEXP x) {
  SEXP at = R_altrep_data1(x);
  return XLENGTH(at == R_NilValue ? R_altrep_data2(x) : at);
}

static SEXP chr_elt(SEXP x, R_xlen_t i) {
  SEXP at = R_altrep_data1(x), s = R_altrep_data2(x);
  return STRING_ELT(s, at == R_NilValue ? i : INTEGER_RO(at)[i] - 1);
}

static void chr_set_elt(SEXP x, R_xlen_t i, SEXP v) {
  PROTECT(v);
  SET_STRING_ELT(laid_out(x), i, v);
  UNPROTECT(1);
}

static void *chr_dataptr(SEXP x, Rboolean writable) {
  return (void *) DATAPTR_RO(laid_out(x));
}

static const void *chr_dataptr_or_null(SEXP x) {
  return R_altrep_data1(x) == R_NilValue ? DATAPTR_RO(R_altrep_data2(x)) : NULL;
}

void tidyabm_chr_init(DllInfo *dll) {
  chr_class = R_make_altstring_class("abm_chr", "tidyABM", dll);
  R_set_altrep_Length_method(chr_class, chr_length);
  R_set_altvec_Dataptr_method(chr_class, chr_dataptr);
  R_set_altvec_Dataptr_or_null_method(chr_class, chr_dataptr_or_null);
  R_set_altstring_Elt_method(chr_class, chr_elt);
  R_set_altstring_Set_elt_method(chr_class, chr_set_elt);
}

/* `s[at]`, every place in 1..length(s); the arguments must not be changed afterwards */
SEXP tidyabm_chr_new(SEXP at, SEXP s) {
  MARK_NOT_MUTABLE(at);
  MARK_NOT_MUTABLE(s);
  return R_new_altrep(chr_class, at, s);
}

/* list(places, distinct strings) of a vector not laid out yet, else NULL */
SEXP tidyabm_chr_parts(SEXP x) {
  if (TYPEOF(x) != STRSXP || !ALTREP(x) || !R_altrep_inherits(x, chr_class) ||
      R_altrep_data1(x) == R_NilValue) return R_NilValue;
  SEXP out = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(out, 0, R_altrep_data1(x));
  SET_VECTOR_ELT(out, 1, R_altrep_data2(x));
  UNPROTECT(1);
  return out;
}
