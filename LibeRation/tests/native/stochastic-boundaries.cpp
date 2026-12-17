// Exercise the production sampler, proposals and quadrature without an R runtime.
#pragma push_macro("NDEBUG")
#ifndef NDEBUG
#define NDEBUG
#endif
#include <LibeRtAD/tape_native.hpp>
#pragma pop_macro("NDEBUG")
#include <LibeRtAD/eigen_solver_native.hpp>
#include "native_event_column.h"
#include "native_numeric_view.h"
#include <atomic>
#include <condition_variable>
#include <functional>
#include <memory>
#include <mutex>
#include <numeric>
#include <thread>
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
#include "pk_engine_stochastic_context_native.h"
#include "pk_engine_stochastic_transitions.h"
#include "pk_engine_laplace_proposal.h"
#include "pk_engine_bayes_coordinator.h"
#include "pk_engine_quadrature_kernel.h"
}

#if defined(Rcpp_hpp) || defined(R_R_H) || defined(R_INTERNALS_H_)
#error "Native stochastic contracts must not depend on R/Rcpp."
#endif

using namespace liberation;

static void require(bool ok, const char* message) {
  if (!ok) throw std::runtime_error(message);
}

static std::unique_ptr<ObjectiveTape> quadratic(double at) {
  using AD = CppAD::AD<double>;
  std::vector<AD> x{at, 1.0}, y(1);
  CppAD::Independent(x);
  libertad::RecordingGuard<double> recording;
  y[0] = x[0] * x[0];
  auto tape = std::make_unique<ObjectiveTape>();
  tape->fun.Dependent(x, y);
  recording.release();
  tape->domain_names = {"ETA", "OMEGA"};
  return tape;
}

struct FixedMap : StochasticBayesMapConfig {
  FixedMap() {
    omega_base_ = {1.0};
    omega_rows_ = omega_cols_ = {0};
    n_eta_base_ = 1;
  }
};

// A worker's copy of a dispatch closure may allocate before it starts running.
// Ensure a failure crosses the completion barrier and no closure is retained.
struct FailingCopy {
  std::thread::id owner = std::this_thread::get_id();
  std::shared_ptr<int> lease = std::make_shared<int>(0);
  FailingCopy() = default;
  FailingCopy(const FailingCopy& source) : owner(source.owner), lease(source.lease) {
    if (owner != std::this_thread::get_id()) throw std::bad_alloc();
  }
  void operator()(std::size_t) const {}
};

static void check_pool_recovery() {
  NativeSubjectPool pool(2);
  FailingCopy task;
  bool failed = false;
  try { pool.run(2, task); } catch (const std::bad_alloc&) { failed = true; }
  require(failed && task.lease.use_count() == 1, "Failed dispatch retained a task.");
  std::atomic<int> completed{0};
  pool.run(2, [&](std::size_t) { ++completed; });
  require(completed == 2, "Worker pool could not resume after failed dispatch.");
}

static void exercise(bool direct, int threads) {
  auto seed = quadratic(0.0);
  StochasticBayesParameters p;
  p.omega = {1.0};
  const auto owner = std::this_thread::get_id();
  std::atomic<int> active{0}, worker_visits{0};
  auto serial = [&]() {
    require(owner == std::this_thread::get_id() && !active,
            "Serial callback overlapped a worker or changed thread.");
  };
  bool fail = true;
  int released = 0, expansions = 0;
  StochasticSubjectOperations ops;
  ops.record = [&](std::size_t, const auto&, const Vector& eta) {
    serial();
    if (fail) throw std::domain_error("Injected recording failure.");
    return quadratic(eta[0]);
  };
  ops.release_borrowed = [&](std::size_t subject) {
    serial();
    require(subject == static_cast<std::size_t>(released), "Unexpected tape release.");
    if (++released == 2) seed.reset();
  };
  ops.expand_covariance = [&](std::size_t, const Matrix& base) {
    serial();
    ++expansions;
    return base;
  };
  if (direct) {
    ops.direct_value = [&](std::size_t subject, const auto&, const Vector& eta) {
      ++active;
      if (owner != std::this_thread::get_id()) ++worker_visits;
      const double value = eta[0] * eta[0];
      --active;
      if (fail && !subject) throw std::domain_error("Injected direct evaluation failure.");
      return value;
    };
  }
  NativeStochasticContext ctx({seed.get(), seed.get()}, p, 1, !direct,
                              0.5, threads, std::move(ops));
  double starts[] = {1.0, 0.0}, values[2];
  const ConstMatrixView eta(starts, 2, 1);
  auto evaluate = [&]() {
    ctx.evaluate(p, eta, MatrixOutputView(values, 2, 2, 1), {});
  };
  bool refused = false;
  std::thread wrong_thread([&]() {
    try { evaluate(); } catch (const std::logic_error&) { refused = true; }
  });
  wrong_thread.join();
  require(refused && !worker_visits, "Non-owner dispatch reached a callback.");
  bool failed = false;
  try { evaluate(); } catch (const std::domain_error&) { failed = true; }
  require(failed && !active && !released && !ctx.owned_tapes(),
          "Failed evaluation lost the original tape or left active workers.");
  fail = false;
  evaluate();
  evaluate();
  require(seed && values[0] == 1.0 && values[1] == 0.0 &&
          released == (direct ? 0 : 1), "Shared tape was released too early.");
  starts[1] = -1.0;
  evaluate();
  require(values[1] == 1.0 && (direct || (!seed && ctx.owned_tapes() == 2)),
          "Retape did not release the last borrowed slot.");

  auto laplace = ctx.laplace_proposal_native(p, eta, 50, 1e-8, {});
  require(laplace.modes.norm() < 1e-12 &&
          std::abs(laplace.roots[0](0, 0) - 1.0) < 1e-12 &&
          std::abs(laplace.precisions[1](0, 0) - 1.0) < 1e-12,
          "Laplace curvature changed.");
  const auto grid = ctx.quadrature(
    p, Matrix::Zero(1, 1), Vector::Zero(1), Vector::Ones(1),
    Matrix::Constant(2, 1, 0.25), laplace.roots, true, {});
  const double expected = 2.0 * (0.0625 - std::log(2.0 * std::acos(-1.0)));
  require(grid.valid && std::abs(grid.value - expected) < 1e-12 &&
          grid.native_gradient[0] == 1.0 && grid.native_gradient[1] == 0.0,
          "Quadrature value or derivative changed.");

  const double one = 1.0, zero[] = {0.0, 0.0}, z[] = {1.0, -1.0}, u[] = {-10.0, -10.0};
  const ConstVectorView<double> empty(nullptr, 0);
  const auto step = ctx.metropolis_native(
    p, ConstMatrixView(zero, 2, 1), std::vector<ConstMatrixView>(2, ConstMatrixView(&one, 1, 1)),
    ConstMatrixView(nullptr, 0, 0), {}, ConstMatrixView(z, 2, 1), ConstVectorView<double>(u, 2),
    1, 0.25, false, empty, false, std::numeric_limits<double>::infinity(), empty, {});
  require(step.accepted == 2 && step.eta(0, 0) == 0.25 && step.eta(1, 0) == -0.25,
          "Fixed-draw Metropolis transition changed.");

  std::vector<double> chain;
  std::string trace;
  int draws = 0;
  StochasticRuntime runtime;
  runtime.normal = [&]() { serial(); trace += 'N'; return z[draws++ % 2]; };
  runtime.uniform = [&]() { serial(); trace += 'U'; return 0.125; };
  runtime.interrupt = [&]() { serial(); trace += 'I'; };
  runtime.chain_output = [&](int rows, int columns) {
    serial();
    trace += 'O';
    chain.resize(static_cast<std::size_t>(rows) * columns);
    return MatrixOutputView(chain.data(), chain.size(), rows, columns);
  };
  auto sample = [&](int n) {
    return ctx.bayes_sample_native(
      StochasticBayesMap(FixedMap{}), StochasticMuConfig{}, 0, n, 1, 0.1, 0.25,
      false, "isotropic", 2, 1, 0.25, 0.0, "random_walk", 1, 50, 1e-8,
      5.0, 0.0, 1.0, 0.0, false, runtime);
  };
  const auto result = sample(2);
  require(result.accepted_eta == 4 && trace == "ONNUUNNUU" && expansions == 2 &&
          chain == std::vector<double>({1.0, 1.0, 0.25, 0.5, -0.25, -0.5, -0.0625, -0.25}),
          "BAYES output, covariance caching or RNG order changed.");
  runtime.interrupt = [&]() { serial(); throw std::domain_error("Interrupted."); };
  bool interrupted = false;
  try { sample(50); } catch (const std::domain_error&) { interrupted = true; }
  require(interrupted && draws == 104 && !active, "Interrupt did not follow iteration 50.");
  evaluate();
  require((worker_visits > 0) == (direct && threads > 1) && !active,
          "Only direct-double evaluation may run on workers.");
}

int main() {
  check_pool_recovery();
  exercise(false, 2);
  exercise(true, 1);
  exercise(true, 2);
}
