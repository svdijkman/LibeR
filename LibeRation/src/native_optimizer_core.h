#ifndef LIBERATION_NATIVE_OPTIMIZER_CORE_H
#define LIBERATION_NATIVE_OPTIMIZER_CORE_H
// Double-only optimization does not require CppAD or the R console shim.
#ifndef EIGEN_MPL2_ONLY
#define EIGEN_MPL2_ONLY
#endif
#include <Eigen/Dense>
#include <functional>
#include <string>
#include <vector>
namespace liberation {
using NativeValueFunction = std::function<double(const Eigen::VectorXd&)>;
using NativeGradientFunction = std::function<Eigen::VectorXd(const Eigen::VectorXd&)>;
struct NativeOptimizerObserver {
  std::function<void(int, double, double)> iteration;
  std::function<void()> interrupt;
};
struct NativeOptimizerResult {
  Eigen::VectorXd par;
  double value;
  int convergence;
  std::string message;
  int function_evaluations, gradient_evaluations, iterations;
  Eigen::VectorXd gradient;
  std::vector<int> trace_iteration;
  std::vector<double> trace_value, trace_gradient, trace_step;
};
// Pure numerical BFGS/line-search contract. Observation hooks run only at the
// original trace/cancellation points; objective/gradient callbacks stay native.
NativeOptimizerResult optimize_native(
    const NativeValueFunction& objective, const NativeGradientFunction& gradient,
    const Eigen::Ref<const Eigen::VectorXd>& start,
    const Eigen::Ref<const Eigen::VectorXd>& lower,
    const Eigen::Ref<const Eigen::VectorXd>& upper,
    int maxit, double tolerance, int trace,
    const NativeOptimizerObserver& observer = {});
}  // namespace liberation
#endif
