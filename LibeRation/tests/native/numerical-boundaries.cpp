// Compile with src/native_optimizer_core.cpp and the LibeRtAD include directory.
// Neither R nor Rcpp headers/libraries are part of this acceptance test.
#pragma push_macro("NDEBUG")
#ifndef NDEBUG
#define NDEBUG
#endif
#include <LibeRtAD/tape_native.hpp>
#pragma pop_macro("NDEBUG")
#include "native_event_column.h"
#include "native_numeric_view.h"
#include "native_optimizer_core.h"
#include <cmath>
#include <atomic>
#include <condition_variable>
#include <functional>
#include <mutex>
#include <numeric>
#include <thread>
#include <type_traits>
#include <unordered_map>

namespace liberation {
using Matrix = Eigen::MatrixXd;
using Vector = Eigen::VectorXd;
#include "pk_engine_support.h"
#include "pk_engine_model_engine.h"
#include "pk_engine_tape_state.h"
#include "pk_engine_eta_optimizer.h"
#include "pk_engine_population_contract.h"
#include "pk_engine_stochastic_support.h"
#include "pk_engine_subject_pool.h"
#include "pk_engine_weighted_support.h"
#include "pk_engine_nonparametric.h"
}

#if defined(Rcpp_hpp) || defined(R_R_H) || defined(R_INTERNALS_H_)
#error "Native numerical contracts must not depend on R/Rcpp."
#endif

static void require(bool condition, const char* message) {
  if (!condition) throw std::runtime_error(message);
}

struct SupportProbe : liberation::WeightedEtaSupport {
  SupportProbe() : WeightedEtaSupport(2, 1) {}
  std::vector<bool> changes;
  void support_changed(bool shape) override { changes.push_back(shape); }
};

int main() {
  static_assert(!std::is_default_constructible<liberation::ModelEngine>::value,
                "Compiled model configuration requires the validating adapter.");
  using Column = liberation::NativeEventColumn;
  const double real[] = {10.0, 20.0, 30.0};
  const int missing = std::numeric_limits<int>::min();
  const int integers[] = {1, missing, 3};
  const double nan = std::numeric_limits<double>::quiet_NaN();
  Column values(Column::Storage::real, real, nullptr, 1, 2, false,
                nan, missing, nan, "DV");
  require(values.size() == 2 && values[0] == 20.0 && values[1] == 30.0,
          "Column offset changed.");
  Column integer(Column::Storage::integer, nullptr, integers, 1, 2, false,
                 nan, missing, nan, "WT");
  require(std::isnan(integer[0]) && integer[1] == 3.0,
          "Integer missing-value mapping changed.");
  Column ids(Column::Storage::integer, nullptr, integers, 1, 2, true,
             nan, missing, nan, ".ID_INDEX");
  require(ids[0] == 1.0 && ids[1] == 1.0, "Subject ID remapping changed.");
  Column fallback(Column::Storage::missing, nullptr, nullptr, 0, 2, false,
                  7.0, missing, nan, "ABSENT");
  require(fallback[1] == 7.0, "Missing-column fallback changed.");
  bool bounds = false;
  try { (void)values[2]; } catch (const std::out_of_range&) { bounds = true; }
  require(bounds, "Column range was not enforced.");
  const double theta_input[] = {2.0, 20.0}, eta_input[] = {0.0, 0.0};
  const double sigma_input[] = {0.2}, omega_input[] = {0.09};
  bool invalid_shape = false, invalid_sigma = false;
  try {
    liberation::validate_stochastic_parameters_native(
      liberation::ConstVectorView<double>(theta_input, 1),
      liberation::ConstMatrixView(eta_input, 2, 1),
      liberation::ConstVectorView<double>(sigma_input, 1),
      liberation::ConstVectorView<double>(omega_input, 1), 2, 1, 1, 1, 2);
  } catch (const std::invalid_argument&) { invalid_shape = true; }
  try {
    liberation::validate_stochastic_parameters_native(
      liberation::ConstVectorView<double>(theta_input, 2),
      liberation::ConstMatrixView(eta_input, 2, 1),
      liberation::ConstVectorView<double>(&nan, 1),
      liberation::ConstVectorView<double>(omega_input, 1), 2, 1, 1, 1, 2);
  } catch (const std::invalid_argument&) { invalid_sigma = true; }
  require(invalid_shape && invalid_sigma,
          "Native proposal callers bypassed parameter validation.");

  SupportProbe support;
  const double grid1[] = {1.0, 3.0}, grid2[] = {2.0, 4.0};
  const double weights[] = {0.25, 0.75};
  support.set_grids_native(
    {liberation::ConstMatrixView(grid1, 2, 1),
     liberation::ConstMatrixView(grid2, 2, 1)},
    {liberation::ConstVectorView<double>(weights, 2),
     liberation::ConstVectorView<double>(weights, 2)});
  require(support.mean_native()(0, 0) == 2.5 &&
          support.mean_native()(1, 0) == 3.5,
          "Weighted means changed.");
  const double next[] = {5.0, 6.0};
  support.update_common_native(liberation::ConstMatrixView(next, 2, 1), 0.5);
  require(support.mean_native()(0, 0) == 3.75 &&
          support.mean_native()(1, 0) == 4.75,
          "Stochastic weighted-support update changed.");
  const int coordinate[] = {1};
  const auto omega = support.omega_sufficient_native(1, 0,
    liberation::ConstVectorView<int>(coordinate, 1),
    liberation::ConstVectorView<int>(coordinate, 1));
  require(omega[0] == 20.25 + 1e-8, "Weighted second moment changed.");
  const double adjustment[] = {1.0, -1.0};
  support.recenter_native(liberation::ConstMatrixView(adjustment, 2, 1));
  require(support.mean_native()(0, 0) == 4.75 &&
          support.mean_native()(1, 0) == 3.75 &&
          support.changes == std::vector<bool>({true, true, false}),
          "Support-change invalidation order changed.");

  liberation::ObjectiveTape eta_tape;
  std::vector<CppAD::AD<double>> eta_x(1), eta_y(1);
  eta_x[0] = 3.0;
  CppAD::Independent(eta_x);
  const CppAD::AD<double> delta = eta_x[0] - 2.0;
  eta_y[0] = delta * delta;
  eta_tape.fun.Dependent(eta_x, eta_y);
  eta_tape.domain_names = {"ETA_1"};
  const double eta_start[] = {3.0};
  const auto mode = liberation::objective_eta_mode_native(
    eta_tape, {3.0}, {0}, liberation::ConstVectorView<double>(eta_start, 1),
    100, 1e-9, true, nullptr, true);
  require(mode.convergence == 0 && mode.par[0] == 2.0 &&
          mode.value == 0.0 && mode.hessian(0, 0) == 2.0 &&
          eta_tape.eta_optimizer_state_updates == 1U,
          "Native ETA mode/curvature/state contract changed.");

  const double loglik[] = {0.0, 0.0, 0.0, 0.0};
  const auto mixture = liberation::np_weights_native(
    liberation::ConstMatrixView(loglik, 2, 2),
    liberation::ConstVectorView<double>(weights, 2), 10, 1e-8);
  require(std::abs(mixture.weights[0] - 0.25) < 1e-14 &&
          std::abs(mixture.weights[1] - 0.75) < 1e-14 &&
          mixture.responsibilities.rows() == 2,
          "Native nonparametric support ordering changed.");

  Eigen::VectorXd start(1), lower(1), upper(1);
  start[0] = 2.0; lower[0] = -10.0; upper[0] = 10.0;
  const auto objective = [](const Eigen::VectorXd& x) {
    const double delta = x[0] - 1.0;
    return delta * delta;
  };
  const auto gradient = [](const Eigen::VectorXd& x) {
    Eigen::VectorXd result(1); result[0] = 2.0 * (x[0] - 1.0); return result;
  };
  const auto result = liberation::optimize_native(
    objective, gradient, start, lower, upper, 100, 1e-9, 0);
  require(result.convergence == 0 && std::abs(result.par[0] - 1.0) < 1e-8,
          "Standalone native optimizer did not recover the quadratic minimum.");
  require(result.function_evaluations > 0 && result.gradient_evaluations > 0,
          "Optimizer work accounting was lost.");

  // Independent mutable tapes may run concurrently, but never the same tape.
  // Also verify exception propagation and that the pool is reusable afterwards.
  {
    liberation::NativeSubjectPool pool(2);
    std::vector<int> visited(4, 0);
    pool.run(visited.size(), [&](std::size_t subject) {
      visited[subject] = static_cast<int>(subject + 1U);
    });
    require(visited == std::vector<int>({1, 2, 3, 4}),
            "Subject pool lost its deterministic index partition.");
    liberation::configure_cppad_subject_parallelism();
    std::vector<CppAD::ADFun<double>> tapes(visited.size());
    for (auto& tape : tapes) {
      std::vector<CppAD::AD<double>> x(1), y(1);
      x[0] = 1.0;
      CppAD::Independent(x);
      y[0] = x[0] * x[0];
      tape.Dependent(x, y);
    }
    std::vector<double> values(visited.size()), gradients(visited.size());
    std::vector<std::size_t> identities(visited.size());
    pool.run_cppad(tapes.size(), [&](std::size_t subject) {
      require(liberation::cppad_subject_in_parallel(),
              "CppAD callback did not reflect the active dispatch.");
      identities[subject] = liberation::cppad_subject_thread_num();
      const double value = static_cast<double>(subject + 1U);
      values[subject] = tapes[subject].Forward(0, std::vector<double>{value})[0];
      gradients[subject] = tapes[subject].Reverse(1, std::vector<double>{1.0})[0];
    });
    require(values == std::vector<double>({1.0, 4.0, 9.0, 16.0}) &&
            gradients == std::vector<double>({2.0, 4.0, 6.0, 8.0}) &&
            identities == std::vector<std::size_t>({1U, 1U, 2U, 2U}),
            "Independent subject tapes or allocator identities changed.");
    bool caught = false;
    try {
      pool.run_cppad(4U, [](std::size_t subject) {
        if (subject == 1U) throw std::runtime_error("subject probe");
      });
    } catch (const std::runtime_error& error) {
      caught = std::string(error.what()) == "subject probe";
    }
    require(caught && !liberation::cppad_subject_in_parallel() &&
            liberation::cppad_subject_thread_num() == 0U,
            "Subject exception left the allocator in parallel mode.");
    pool.run_cppad(4U, [&](std::size_t subject) { visited[subject] += 1; });
    require(visited == std::vector<int>({2, 3, 4, 5}) &&
            pool.dispatches() == 4 && pool.cppad_dispatches() == 3,
            "Subject pool was not reusable after an exception.");
  }
  require(!liberation::cppad_subject_in_parallel(),
          "Pool destruction did not leave dispatch mode inactive.");
  return 0;
}
