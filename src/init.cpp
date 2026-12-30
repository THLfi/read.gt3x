#include <Rcpp.h>

// Rcpp::compileAttributes() generates R_init_read_gt3x() in RcppExports.cpp,
// which registers the .Call routines and calls R_useDynamicSymbols(dll, FALSE)
// but not R_forceSymbols(dll, TRUE).  Rcpp calls every [[Rcpp::init]] function
// from the generated R_init_ routine, so this forces all entry points to be
// found by registered symbol only (requires useDynLib(.registration = TRUE)).

// [[Rcpp::init]]
void read_gt3x_force_symbols(DllInfo *dll) {
  R_forceSymbols(dll, TRUE);
}
