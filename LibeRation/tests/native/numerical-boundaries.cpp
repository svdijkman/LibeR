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
#include <Eigen/Cholesky>
#include <Eigen/LU>
#include <cmath>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <functional>
#include <future>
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

static std::unique_ptr<liberation::ObjectiveTape> retaping_quadratic(
    double at, bool comparison, bool moving_optimum = false) {
  using AD = CppAD::AD<double>;
  std::vector<AD> x{at}, y(1);
  CppAD::Independent(x);
  libertad::RecordingGuard<double> recording;
  const double target = moving_optimum ? 2.0 : 0.1;
  const double scale = moving_optimum ? 1.0 : 100.0;
  y[0] = scale * (x[0] - target) * (x[0] - target);
  if (comparison && x[0] > 1.0 && moving_optimum) {
    y[0] += 0.2 * (x[0] - 1.0) * (x[0] - 1.0);
  }
  auto tape = std::make_unique<liberation::ObjectiveTape>();
  tape->fun.Dependent(x, y);
  recording.release();
  tape->fun.optimize();
  tape->domain_names = {"ETA_1"};
  return tape;
}

static void check_rejected_eta_trial_hessian() {
  // Smooth, strictly convex f(x) = 2^-75 (z^4 + z^2 - z), z = 2^53 x.
  // At zero the descent direction is 2^-22. Even after 31 halvings
  // z = 1, so every trial has f(x) > f(0). No branch change or retape.
  using AD = CppAD::AD<double>;
  const double start = 0.0;
  liberation::ObjectiveTape tape;
  std::vector<AD> x{start}, y(1);
  CppAD::Independent(x);
  libertad::RecordingGuard<double> recording;
  const AD z = 0x1p53 * x[0];
  const AD square = z * z;
  y[0] = 0x1p-75 * (square * square + square - z);
  tape.fun.Dependent(x, y);
  recording.release();
  tape.domain_names = {"ETA_1"};

  // The relaxed gradient check can promote a failed line search to
  // convergence. Both outcomes must report curvature at the returned ETA.
  for (const double tolerance : {1e-8, 1e-7}) {
    const auto mode = liberation::objective_eta_mode_native(
      tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, tolerance, true);
    require(mode.convergence == (tolerance == 1e-8 ? 52 : 0) &&
            mode.par[0] == start && mode.value == 0.0 &&
            mode.gradient[0] == -0x1p-22 && mode.evaluations > 1,
            "Expected a rejected ETA line search with the initial point retained.");
    // f''(x) = 2^31 (12 z^2 + 2), so f''(2^-53) = 7 f''(0).
    require(mode.hessian(0, 0) == 0x1p32,
            "Exact ETA Hessian must describe the returned ETA after a rejected trial.");
    const auto no_curvature = liberation::objective_eta_mode_native(
      tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, tolerance, false);
    require(no_curvature.hessian.size() == 0 &&
            no_curvature.value == mode.value && no_curvature.par[0] == mode.par[0] &&
            no_curvature.convergence == mode.convergence &&
            no_curvature.evaluations + 1 == mode.evaluations &&
            no_curvature.gradient_evaluations == mode.gradient_evaluations,
            "Only the exact Hessian needs a recovery sweep on a fixed tape.");
  }
}

static void check_nonfinite_eta_trial_gradient() {
  // f(x) = 2 sqrt(1 - x) + x^2. The first trial at x = 1 satisfies
  // Armijo, but its gradient is singular and the optimizer keeps x = 0.
  using AD = CppAD::AD<double>;
  const double start = 0.0;
  liberation::ObjectiveTape tape;
  std::vector<AD> x{start}, y(1);
  CppAD::Independent(x);
  libertad::RecordingGuard<double> recording;
  y[0] = 2.0 * CppAD::sqrt(1.0 - x[0]) + x[0] * x[0];
  tape.fun.Dependent(x, y);
  recording.release();
  tape.domain_names = {"ETA_1"};
  const auto mode = liberation::objective_eta_mode_native(
    tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
    50, 1e-7, true);
  require(mode.convergence == 52 && mode.iterations == 0 &&
          mode.evaluations == 3 && mode.gradient_evaluations == 2 &&
          mode.par[0] == start && mode.value == 2.0 &&
          mode.gradient[0] == -1.0 && mode.hessian(0, 0) == 1.5,
          "Singular trial gradient left curvature at the discarded trial.");
}

static void check_eta_retaping_recovery() {
  const double start = 0.0;
  {
    // An overflow at the starting point cannot supply a gradient or Hessian.
    using AD = CppAD::AD<double>;
    liberation::ObjectiveTape tape;
    std::vector<AD> x{start}, y(1);
    CppAD::Independent(x);
    libertad::RecordingGuard<double> recording;
    y[0] = CppAD::exp(x[0]);
    tape.fun.Dependent(x, y);
    recording.release();
    tape.domain_names = {"ETA_1"};
    const double bad_start = 1000.0;
    const auto failed = liberation::objective_eta_mode_native(
      tape, {bad_start}, {0}, liberation::ConstVectorView<double>(&bad_start, 1),
      50, 1e-7, true);
    require(failed.convergence == 52 && !std::isfinite(failed.value) &&
            failed.gradient.size() == 1 && !failed.gradient.allFinite() &&
            failed.hessian.size() == 1 && !failed.hessian.allFinite(),
            "Invalid ETA start returned usable derivatives.");
  }
  {
    // Every descent trial crosses a jump and is rejected. The returned
    // curvature must be that of the accepted left branch, even after replacing
    // the original tape during the first trial.
    auto record = [](double at) {
      using AD = CppAD::AD<double>;
      auto tape = std::make_unique<liberation::ObjectiveTape>();
      std::vector<AD> x{at}, y(1);
      CppAD::Independent(x);
      libertad::RecordingGuard<double> recording;
      y[0] = x[0] > 0.0 ? 1.0 + 3.0 * x[0] * x[0] : x[0] * x[0] - x[0];
      tape->fun.Dependent(x, y);
      recording.release();
      tape->domain_names = {"ETA_1"};
      return tape;
    };
    auto tape = record(start);
    int replacements = 0;
    const auto failed = liberation::objective_eta_mode_native(
      *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, 1e-7, true, nullptr, false, {},
      [&](const std::vector<double>& trial, const std::vector<double>&) {
        ++replacements;
        tape = record(trial[0]);
        return tape.get();
      });
    require(replacements == 2 && failed.convergence == 52 &&
            failed.par[0] == start && failed.value == 0.0 &&
            failed.gradient[0] == -1.0 && failed.hessian(0, 0) == 2.0,
            "Rejected ETA trials left derivatives on the wrong branch.");
  }
  auto control_tape = retaping_quadratic(start, false);
  const auto control = liberation::objective_eta_mode_native(
    *control_tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
    50, 1e-7, false);
  require(control.convergence == 0 && std::abs(control.par[0] - 0.1) < 1e-12,
          "Smooth quadratic control failed.");
  {
    int calls = 0;
    auto unchanged_tape = retaping_quadratic(start, false);
    const auto unchanged = liberation::objective_eta_mode_native(
      *unchanged_tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, 1e-7, false, nullptr, false, {},
      [&](const std::vector<double>&, const std::vector<double>&)
          -> liberation::ObjectiveTape* { ++calls; return nullptr; });
    require(calls == 0 && unchanged.par == control.par &&
            unchanged.value == control.value && unchanged.gradient == control.gradient &&
            unchanged.convergence == control.convergence &&
            unchanged.iterations == control.iterations &&
            unchanged.evaluations == control.evaluations &&
            unchanged.gradient_evaluations == control.gradient_evaluations &&
            unchanged.optimizer_state_reused == control.optimizer_state_reused,
            "An unused retaping callback changed legacy optimizer output.");
  }
  for (bool moving_optimum : {false, true}) {
    auto tape = retaping_quadratic(start, true, moving_optimum);
    bool path_guard = false;
    try {
      (void)liberation::objective_eta_mode_native(
        *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
        50, 1e-7, false);
    } catch (const liberation::TapePathChange&) { path_guard = true; }
    require(path_guard, "Conditional ETA path guard was bypassed.");
    int retapes = 0, rejected_anchors = 0;
    liberation::EtaRetapeRecovery recovery = [&](
        const std::vector<double>& trial,
        const std::vector<double>& accepted) -> liberation::ObjectiveTape* {
      if (std::abs(trial[0] - accepted[0]) > 2.0) {
        ++rejected_anchors;
        return nullptr;
      }
      tape = retaping_quadratic(trial[0], true, moving_optimum);
      ++retapes;
      return tape.get();
    };
    const auto recovered = liberation::objective_eta_mode_native(
      *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, 1e-7, true, nullptr, false, {}, recovery);
    const double optimum = moving_optimum ? 11.0 / 6.0 : 0.1;
    require(recovered.convergence == 0 &&
            std::abs(recovered.par[0] - optimum) < 1e-9 && retapes > 0,
            "Retaping did not preserve the line search across tape replacement.");
    require(std::abs(recovered.gradient[0]) < 1e-7 &&
            std::abs(recovered.hessian(0, 0) - (moving_optimum ? 2.4 : 200.0)) < 1e-10,
            "Recovered mode differentiated a stale comparison path.");
    if (!moving_optimum) {
      require(rejected_anchors > 0 && recovered.par[0] == control.par[0] &&
              recovered.value == control.value,
              "Extreme trial rejection changed the smooth quadratic optimum.");
    }
  }
  {
    auto tape = retaping_quadratic(start, true);
    int rejected_recordings = 0;
    const auto recovered = liberation::objective_eta_mode_native(
      *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
      50, 1e-7, false, nullptr, false, {},
      [&](const std::vector<double>&, const std::vector<double>&)
          -> liberation::ObjectiveTape* {
        ++rejected_recordings;
        throw std::domain_error("Synthetic provisional recording failure");
      });
    require(rejected_recordings > 0 && recovered.convergence == 0 &&
            std::abs(recovered.par[0] - 0.1) < 1e-12,
            "A failed provisional recording did not backtrack safely.");
  }
  {
    auto tape = retaping_quadratic(start, true);
    int replacements = 0;
    bool guarded = false;
    try {
      (void)liberation::objective_eta_mode_native(
        *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
        50, 1e-7, false, nullptr, false, {},
        [&](const std::vector<double>&, const std::vector<double>&)
            -> liberation::ObjectiveTape* {
          ++replacements;
          // Deliberately return a fresh tape on the wrong branch. Recovery
          // must stop at its bound, never accept derivatives from that tape.
          tape = retaping_quadratic(start, true);
          return tape.get();
        });
    } catch (const liberation::TapePathChange&) { guarded = true; }
    require(guarded && replacements == 2,
            "Repeatedly invalid replacement tapes did not fail closed.");
  }
  for (bool recording_error : {false, true}) {
    auto tape = retaping_quadratic(2.0, true);
    int calls = 0;
    bool guarded = false;
    try {
      (void)liberation::objective_eta_mode_native(
        *tape, {start}, {0}, liberation::ConstVectorView<double>(&start, 1),
        50, 1e-7, false, nullptr, false, {},
        [&](const std::vector<double>&, const std::vector<double>&)
            -> liberation::ObjectiveTape* {
          ++calls;
          if (recording_error) throw std::domain_error("Synthetic initial recording failure");
          return nullptr;
        });
    } catch (const liberation::TapePathChange&) { guarded = !recording_error; }
      catch (const std::domain_error&) { guarded = recording_error; }
    require(guarded && calls == 1,
            "Invalid initial-point retaping was silently accepted.");
  }
}

int main() {
  check_rejected_eta_trial_hessian();
  check_nonfinite_eta_trial_gradient();
  check_eta_retaping_recovery();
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
  double buffer[] = {-1., 0., 0., 0., 0., -2.};
  const liberation::MatrixOutputView output(buffer + 1, 4, 2, 2);
  const auto mixture = liberation::np_weights_native(
    liberation::ConstMatrixView(loglik, 2, 2),
    liberation::ConstVectorView<double>(weights, 2), output, 10, 1e-8);
  require(std::abs(mixture.weights[0] - 0.25) < 1e-14 &&
          std::abs(mixture.weights[1] - 0.75) < 1e-14 &&
          buffer[0] == -1. && buffer[5] == -2. &&
          std::abs(buffer[1] - 0.25) < 1e-14 && std::abs(buffer[2] - 0.25) < 1e-14 &&
          std::abs(buffer[3] - 0.75) < 1e-14 && std::abs(buffer[4] - 0.75) < 1e-14,
          "Native nonparametric support ordering changed.");
  bool rejected = false;
  try {
    liberation::MatrixOutputView invalid(buffer, 3, 2, 2);
  } catch (const std::invalid_argument&) { rejected = true; }
  require(rejected, "Short caller-owned output accepted.");
  rejected = false;
  try {
    liberation::np_responsibilities_native(
      liberation::ConstMatrixView(loglik, 2, 2),
      liberation::ConstVectorView<double>(weights, 2),
      liberation::MatrixOutputView(buffer, 4, 1, 4));
  } catch (const std::invalid_argument&) { rejected = true; }
  require(rejected && buffer[0] == -1., "Output written before checking dimensions.");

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
    // One worker reports a path failure while its peer still needs the old
    // tape. Main-thread recovery may replace it as soon as run_cppad throws.
    std::promise<void> peer_ready, failure_requested;
    auto ready = peer_ready.get_future();
    auto failure = failure_requested.get_future();
    std::atomic<bool> peer_finished{false};
    bool caught = false;
    try {
      pool.run_cppad(2U, [&](std::size_t subject) {
        if (subject == 0U) {
          require(ready.wait_for(std::chrono::seconds(5)) == std::future_status::ready,
                  "Peer did not start its tape evaluation.");
          failure_requested.set_value();
          throw liberation::TapePathChange("subject probe");
        }
        peer_ready.set_value();
        require(failure.wait_for(std::chrono::seconds(5)) == std::future_status::ready,
                "Peer did not request a replacement.");
        const auto value = tapes[subject].Forward(0, std::vector<double>{3.0});
        const auto score = tapes[subject].Reverse(1, std::vector<double>{1.0});
        peer_finished = value[0] == 9.0 && score[0] == 6.0;
      });
    } catch (const liberation::TapePathChange&) {
      caught = true;
    }
    require(caught && peer_finished && !liberation::cppad_subject_in_parallel() &&
            liberation::cppad_subject_thread_num() == 0U,
            "Subject exception escaped before every worker finished.");
    pool.run_cppad(4U, [&](std::size_t subject) { visited[subject] += 1; });
    require(visited == std::vector<int>({2, 3, 4, 5}) &&
            pool.dispatches() == 4 && pool.cppad_dispatches() == 3,
            "Subject pool was not reusable after an exception.");
  }
  require(!liberation::cppad_subject_in_parallel(),
          "Pool destruction did not leave dispatch mode inactive.");
  return 0;
}
