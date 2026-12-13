// [[Rcpp::depends(LibeRtAD)]]
// [[Rcpp::plugins(cpp17)]]

#include <Rcpp.h>
#include <LibeRtAD/eigen_r.hpp>
#include "native_optimizer_api.h"

#include <algorithm>
#include <cmath>
#include <string>
#include <vector>

namespace liberation {

Rcpp::List native_optimizer_core(
    const NativeValueFunction& objective, const NativeGradientFunction& gradient,
    const Rcpp::NumericVector& start, const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper, int maxit, double tolerance, int trace) {
  NativeOptimizerObserver observer;
  observer.iteration = [](int iteration, double value, double norm) {
    Rcpp::Rcout << "[LibeRation/native] ITERATION " << iteration
                << " OFV " << value << " PROJECTED_GRADIENT " << norm << "\n";
  };
  observer.interrupt = []() { Rcpp::checkUserInterrupt(); };
  const NativeOptimizerResult native = optimize_native(
    objective, gradient, Eigen::Map<const Eigen::VectorXd>(start.begin(), start.size()),
    Eigen::Map<const Eigen::VectorXd>(lower.begin(), lower.size()),
    Eigen::Map<const Eigen::VectorXd>(upper.begin(), upper.size()),
    maxit, tolerance, trace, observer);
  Rcpp::NumericVector par(native.par.data(), native.par.data() + native.par.size());
  Rcpp::NumericVector final_gradient(
    native.gradient.data(), native.gradient.data() + native.gradient.size());
  Rcpp::IntegerVector counts = Rcpp::IntegerVector::create(
    Rcpp::Named("function") = native.function_evaluations,
    Rcpp::Named("gradient") = native.gradient_evaluations);
  return Rcpp::List::create(
    Rcpp::Named("par") = par,
    Rcpp::Named("value") = native.value,
    Rcpp::Named("convergence") = native.convergence,
    Rcpp::Named("message") = native.message,
    Rcpp::Named("counts") = counts,
    Rcpp::Named("iterations") = native.iterations,
    Rcpp::Named("objective_evaluations") = native.function_evaluations,
    Rcpp::Named("gradient_evaluations") = native.gradient_evaluations,
    Rcpp::Named("gradient") = final_gradient,
    Rcpp::Named("telemetry") = Rcpp::DataFrame::create(
      Rcpp::Named("iteration") = native.trace_iteration,
      Rcpp::Named("objective") = native.trace_value,
      Rcpp::Named("projected_gradient") = native.trace_gradient,
      Rcpp::Named("step") = native.trace_step));
}

}  // namespace liberation

// A compatibility adapter for arbitrary R objectives. The optimized
// PopulationObjective path below bypasses these callbacks entirely.
// [[Rcpp::export(name = ".liberation_native_optimizer")]]
Rcpp::List liberation_native_optimizer(
    const Rcpp::Function& objective, const Rcpp::Function& gradient,
    const Rcpp::NumericVector& start, const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper, int maxit = 200,
    double tolerance = 1e-6, int trace = 0) {
  liberation::NativeValueFunction value = [&objective](const Eigen::VectorXd& point) {
    Rcpp::NumericVector input(point.size());
    for (Eigen::Index index = 0; index < point.size(); ++index) input[index] = point[index];
    Rcpp::NumericVector output = objective(input);
    return output.size() == 1 ? output[0] : 1e100;
  };
  liberation::NativeGradientFunction derivative = [&gradient](
      const Eigen::VectorXd& point) {
    Rcpp::NumericVector input(point.size());
    for (Eigen::Index index = 0; index < point.size(); ++index) input[index] = point[index];
    Rcpp::NumericVector output = gradient(input);
    Eigen::VectorXd result(output.size());
    for (R_xlen_t index = 0; index < output.size(); ++index) result[index] = output[index];
    return result;
  };
  return liberation::native_optimizer_core(
    value, derivative, start, lower, upper, maxit, tolerance, trace);
}
