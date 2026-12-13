#ifndef LIBERTAD_TAPE_NATIVE_HPP
#define LIBERTAD_TAPE_NATIVE_HPP

// Native tape ownership, recording and derivative execution. R conversion and
// result naming stay in program_r.hpp/ad_engine.cpp; no R API is used here.
#include <LibeRtAD/program_native.hpp>
#include <LibeRtAD/sparse_hessian.hpp>
#include <algorithm>
#include <memory>
#include <sstream>
#include <stdexcept>
#include <string>
#include <unordered_set>
#include <utility>
#include <vector>

namespace libertad {

// CppAD keeps the active recorder in thread-local state.  If any operation
// between Independent() and Dependent() throws, that recorder must be aborted
// before another tape can be created on the same thread.  Keeping this in a
// small scope guard makes every recording path exception-safe, including
// failures raised by expression evaluation or checkpoint construction.
template <class Base>
class RecordingGuard {
 public:
  RecordingGuard() : active_(true) {}
  RecordingGuard(const RecordingGuard&) = delete;
  RecordingGuard& operator=(const RecordingGuard&) = delete;
  ~RecordingGuard() {
    if (active_) CppAD::AD<Base>::abort_recording();
  }
  void release() noexcept { active_ = false; }

 private:
  bool active_;
};

template <class ProgramType>
struct BasicTapeHandle {
  BasicTapeHandle(std::shared_ptr<const ProgramType> program_in,
             CppAD::ADFun<double>&& fun_in,
             std::vector<std::string> domain_in,
             std::vector<std::string> dynamic_in,
             std::vector<double> dynamic_values_in,
             std::vector<std::string> range_in)
      : program(std::move(program_in)), fun(std::move(fun_in)),
        domain(std::move(domain_in)), dynamic(std::move(dynamic_in)),
        dynamic_values(std::move(dynamic_values_in)), range(std::move(range_in)) {}

  std::shared_ptr<const ProgramType> program;
  CppAD::ADFun<double> fun;
  std::vector<std::string> domain;
  std::vector<std::string> dynamic;
  std::vector<double> dynamic_values;
  std::vector<std::string> range;
  std::string derivative_strategy = "not-evaluated";
  std::size_t jacobian_nonzeros = 0;
  SparseHessianCache hessian_cache;
};

using NativeTape = BasicTapeHandle<NativeProgram>;

template <class ProgramType>
std::vector<double> tape_forward_zero(BasicTapeHandle<ProgramType>& tape,
                                      const std::vector<double>& point) {
  std::ostringstream messages;
  return tape.fun.Forward(0, point, messages);
}

template <class ProgramType>
void tape_new_dynamic(BasicTapeHandle<ProgramType>& tape, const std::vector<double>& values) {
  if (values.size() != tape.dynamic.size()) {
    throw std::invalid_argument("Dynamic parameter vector has length " +
      std::to_string(values.size()) + "; expected " +
      std::to_string(tape.dynamic.size()) + ".");
  }
  tape.fun.new_dynamic(values);
  tape.dynamic_values = values;
}

template <class ProgramType>
std::vector<double> tape_jacobian(BasicTapeHandle<ProgramType>& tape,
                                  const std::vector<double>& point) {
  const std::size_t n = tape.domain.size();
  const std::size_t m = tape.range.size();
  std::vector<double> jacobian(m * n, 0.0);
  if (m * n >= 4096U && m >= 32U) {
    CppAD::vectorBool select_domain(n), select_range(m);
    for (std::size_t j = 0; j < n; ++j) select_domain[j] = true;
    for (std::size_t i = 0; i < m; ++i) select_range[i] = true;
    using SizeVector = CppAD::vector<std::size_t>;
    using BaseVector = CppAD::vector<double>;
    CppAD::sparse_rcv<SizeVector, BaseVector> sparse;
    BaseVector x(point.size());
    for (std::size_t j = 0; j < point.size(); ++j) x[j] = point[j];
    tape.fun.subgraph_jac_rev(select_domain, select_range, x, sparse);
    for (std::size_t k = 0; k < sparse.nnz(); ++k) {
      jacobian[sparse.row()[k] * n + sparse.col()[k]] = sparse.val()[k];
    }
    tape.derivative_strategy = "subgraph-reverse";
    tape.jacobian_nonzeros = sparse.nnz();
    return jacobian;
  }
  tape_forward_zero(tape, point);
  if (n <= m) {
    constexpr std::size_t block_max = 16U;
    for (std::size_t first = 0; first < n; first += block_max) {
      const std::size_t directions = std::min(block_max, n - first);
      std::vector<double> seed(n * directions, 0.0);
      for (std::size_t direction = 0; direction < directions; ++direction) {
        seed[(first + direction) * directions + direction] = 1.0;
      }
      const std::vector<double> derivative = directions == 1U ?
        tape.fun.Forward(1, seed) :
        tape.fun.Forward(1, directions, seed);
      for (std::size_t i = 0; i < m; ++i) {
        for (std::size_t direction = 0; direction < directions; ++direction) {
          jacobian[i * n + first + direction] =
            derivative[i * directions + direction];
        }
      }
    }
    tape.derivative_strategy = n == 1U ? "forward" : "multi-forward";
  } else {
    std::vector<double> weight(m, 0.0);
    for (std::size_t i = 0; i < m; ++i) {
      weight[i] = 1.0;
      std::vector<double> derivative = tape.fun.Reverse(1, weight);
      weight[i] = 0.0;
      for (std::size_t j = 0; j < n; ++j) jacobian[i * n + j] = derivative[j];
    }
    tape.derivative_strategy = "reverse";
  }
  tape.jacobian_nonzeros = static_cast<std::size_t>(std::count_if(
    jacobian.begin(), jacobian.end(), [](double value) { return value != 0.0; }));
  return jacobian;
}

template <class ProgramType>
std::vector<double> tape_hessian(BasicTapeHandle<ProgramType>& tape,
                                 const std::vector<double>& point) {
  const std::size_t n = tape.domain.size();
  libertad::analyse_hessian_sparsity(tape.fun, tape.hessian_cache);
  if (tape.hessian_cache.use_sparse) {
    return libertad::sparse_hessian(tape.fun, point, tape.hessian_cache);
  }
  tape_forward_zero(tape, point);
  std::vector<double> hessian(n * n, 0.0);
  std::vector<double> direction(n, 0.0);
  std::vector<double> weight(1, 1.0);
  std::ostringstream messages;
  for (std::size_t j = 0; j < n; ++j) {
    direction[j] = 1.0;
    tape.fun.Forward(1, direction, messages);
    direction[j] = 0.0;
    std::vector<double> reverse = tape.fun.Reverse(2, weight);
    for (std::size_t k = 0; k < n; ++k) hessian[k * n + j] = reverse[k * 2 + 1];
  }
  return hessian;
}


template <class ProgramType>
std::unique_ptr<BasicTapeHandle<ProgramType>> record_program_tape(
    std::shared_ptr<const ProgramType> program_owner,
    const std::vector<double>& at, const std::vector<std::string>& domain,
    const std::vector<std::string>& range, bool optimize) {
  if (!program_owner) throw std::invalid_argument("A tape requires a program owner.");
  if (domain.empty()) throw std::invalid_argument("A tape requires at least one differentiation input.");
  if (range.empty()) throw std::invalid_argument("A tape requires at least one output.");
  const auto unique_names = [](const std::vector<std::string>& names, const char* what) {
    std::unordered_set<std::string> seen;
    for (const std::string& name : names) {
      if (!seen.insert(name).second) {
        throw std::invalid_argument(std::string("Duplicate ") + what + " name: " + name);
      }
    }
  };
  unique_names(domain, "tape input");
  unique_names(range, "tape output");
  const ProgramType& program = *program_owner;
  if (at.size() != program.input_names.size()) {
    throw std::invalid_argument("Recording point has the wrong length.");
  }
  std::vector<int> wrt_positions;
  wrt_positions.reserve(domain.size());
  for (const std::string& name : domain) {
    auto it = program.input_positions.find(name);
    if (it == program.input_positions.end()) {
      throw std::invalid_argument("Unknown tape input: " + name);
    }
    wrt_positions.push_back(static_cast<int>(it->second));
  }
  std::unordered_set<int> active_positions(wrt_positions.begin(), wrt_positions.end());
  std::vector<std::string> dynamic_names;
  std::vector<int> dynamic_positions;
  std::vector<double> dynamic_values;
  dynamic_names.reserve(program.input_names.size() - domain.size());
  dynamic_positions.reserve(program.input_names.size() - domain.size());
  dynamic_values.reserve(program.input_names.size() - domain.size());
  for (std::size_t i = 0; i < program.input_names.size(); ++i) {
    if (active_positions.count(static_cast<int>(i)) == 0U) {
      dynamic_names.push_back(program.input_names[i]);
      dynamic_positions.push_back(static_cast<int>(i));
      dynamic_values.push_back(at[i]);
    }
  }
  std::vector<std::size_t> selected = program.select_outputs(range);

  using AD = CppAD::AD<double>;
  std::vector<AD> independent(domain.size());
  std::vector<AD> dynamic(dynamic_names.size());
  for (std::size_t i = 0; i < domain.size(); ++i) {
    independent[i] = at[wrt_positions[i]];
  }
  for (std::size_t i = 0; i < dynamic.size(); ++i) {
    dynamic[i] = dynamic_values[i];
  }
  CppAD::Independent(independent, dynamic);
  RecordingGuard<double> recording;

  std::vector<AD> full_inputs(program.input_names.size());
  for (std::size_t i = 0; i < domain.size(); ++i) {
    full_inputs[static_cast<std::size_t>(wrt_positions[i])] = independent[i];
  }
  for (std::size_t i = 0; i < dynamic.size(); ++i) {
    full_inputs[static_cast<std::size_t>(dynamic_positions[i])] = dynamic[i];
  }
  std::vector<AD> dependent = program.eval_outputs(full_inputs, selected);
  CppAD::ADFun<double> fun;
  fun.Dependent(independent, dependent);
  recording.release();
  if (optimize) fun.optimize();

  return std::make_unique<BasicTapeHandle<ProgramType>>(
    std::move(program_owner), std::move(fun), domain, dynamic_names,
    dynamic_values, range);
}

}  // namespace libertad
#endif  // LIBERTAD_TAPE_NATIVE_HPP
