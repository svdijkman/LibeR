#ifndef LIBERATION_NATIVE_OPTIMIZER_API_HPP
#define LIBERATION_NATIVE_OPTIMIZER_API_HPP

#include <Rcpp.h>
#include "native_optimizer_core.h"

#include <functional>

namespace liberation {

Rcpp::List native_optimizer_core(
    const NativeValueFunction& objective,
    const NativeGradientFunction& gradient,
    const Rcpp::NumericVector& start,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    int maxit, double tolerance, int trace);

}  // namespace liberation

#endif
