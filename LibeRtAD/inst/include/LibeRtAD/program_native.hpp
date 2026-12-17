#ifndef LIBERTAD_PROGRAM_NATIVE_HPP
#define LIBERTAD_PROGRAM_NATIVE_HPP

// R-independent validated program and scalar-generic evaluator. Construct from
// ProgramIR; R parsing and object ownership belong to program_r.hpp.
// R extension translation units must include program_r.hpp (or the historical
// program.hpp facade) first, so CppAD retains the R-safe console/error adapter.
#include <cppad/cppad.hpp>
#include <LibeRtAD/program_ir.hpp>

#include <algorithm>
#include <cmath>
#include <memory>
#include <stdexcept>
#include <type_traits>
#include <unordered_map>
#include <utility>
#include <vector>

namespace libertad {

template <class Scalar>
inline Scalar scalar_exp(const Scalar& x) {
  using std::exp;
  return exp(x);
}

template <class Scalar>
inline Scalar scalar_log(const Scalar& x) {
  using std::log;
  return log(x);
}

template <class Scalar>
inline Scalar scalar_log1p(const Scalar& x) {
  using std::log1p;
  return log1p(x);
}

template <class Scalar>
inline Scalar scalar_sqrt(const Scalar& x) {
  using std::sqrt;
  return sqrt(x);
}

template <class Scalar>
inline Scalar scalar_sin(const Scalar& x) {
  using std::sin;
  return sin(x);
}

template <class Scalar>
inline Scalar scalar_cos(const Scalar& x) {
  using std::cos;
  return cos(x);
}

template <class Scalar>
inline Scalar scalar_tan(const Scalar& x) {
  using std::tan;
  return tan(x);
}

template <class Scalar>
inline Scalar scalar_tanh(const Scalar& x) {
  using std::tanh;
  return tanh(x);
}

template <class Scalar>
inline Scalar scalar_abs(const Scalar& x) {
  using std::abs;
  return abs(x);
}

template <class Scalar>
inline Scalar scalar_pow(const Scalar& x, const Scalar& y) {
  using std::pow;
  return pow(x, y);
}

template <class Scalar>
inline Scalar choose_lt(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpLt(left, right, yes, no);
}
inline CppAD::AD<double> choose_lt(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) < CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpLt(left, right, yes, no);
}
inline double choose_lt(double left, double right, double yes, double no) {
  return left < right ? yes : no;
}

template <class Scalar>
inline Scalar scalar_expm1(const Scalar& x) {
  // CppAD differentiates expm1 via 1 + expm1(x), which rounds to zero
  // deep in the negative tail. Below -1 subtraction is well conditioned
  // and retains exp(x) on the tape. Select the same formula on replay.
  using std::expm1;
  return choose_lt(x, Scalar(-1.0), scalar_exp(x) - Scalar(1.0), expm1(x));
}

template <class Scalar>
inline Scalar choose_le(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpLe(left, right, yes, no);
}
inline CppAD::AD<double> choose_le(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) <= CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpLe(left, right, yes, no);
}
inline double choose_le(double left, double right, double yes, double no) {
  return left <= right ? yes : no;
}

template <class Scalar>
inline Scalar choose_gt(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpGt(left, right, yes, no);
}
inline CppAD::AD<double> choose_gt(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) > CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpGt(left, right, yes, no);
}
inline double choose_gt(double left, double right, double yes, double no) {
  return left > right ? yes : no;
}

template <class Scalar>
inline Scalar choose_ge(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpGe(left, right, yes, no);
}
inline CppAD::AD<double> choose_ge(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) >= CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpGe(left, right, yes, no);
}
inline double choose_ge(double left, double right, double yes, double no) {
  return left >= right ? yes : no;
}

template <class Scalar>
inline Scalar choose_eq(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpEq(left, right, yes, no);
}
inline CppAD::AD<double> choose_eq(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) == CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpEq(left, right, yes, no);
}
inline double choose_eq(double left, double right, double yes, double no) {
  return left == right ? yes : no;
}

template <class Scalar>
inline Scalar choose_ne(const Scalar& left, const Scalar& right,
                        const Scalar& yes, const Scalar& no) {
  return CppAD::CondExpEq(left, right, no, yes);
}
inline CppAD::AD<double> choose_ne(
    const CppAD::AD<double>& left, const CppAD::AD<double>& right,
    const CppAD::AD<double>& yes, const CppAD::AD<double>& no) {
  if (CppAD::Parameter(left) && !CppAD::Dynamic(left) &&
      CppAD::Parameter(right) && !CppAD::Dynamic(right)) {
    return CppAD::Value(left) != CppAD::Value(right) ? yes : no;
  }
  return CppAD::CondExpEq(left, right, no, yes);
}
inline double choose_ne(double left, double right, double yes, double no) {
  return left != right ? yes : no;
}

class NativeProgram {
 public:
  int version = 1;
  std::vector<std::string> input_names;
  std::vector<Node> nodes;
  std::vector<std::string> output_names;
  std::vector<int> output_nodes;
  std::unordered_map<std::string, std::size_t> input_positions;
  std::unordered_map<std::string, std::size_t> output_positions;

  explicit NativeProgram(ProgramIR ir)
      : version(ir.version), input_names(std::move(ir.input_names)),
        nodes(std::move(ir.nodes)), output_names(std::move(ir.output_names)),
        output_nodes(std::move(ir.output_nodes)) {
    for (std::size_t index = 0; index < nodes.size(); ++index) {
      validate_node(nodes[index], static_cast<int>(index));
    }
    if (output_names.size() != output_nodes.size()) {
      throw std::invalid_argument("IR output names/nodes have different lengths.");
    }
    for (std::size_t i = 0; i < input_names.size(); ++i) {
      if (!input_positions.emplace(input_names[i], i).second) {
        throw std::invalid_argument("Duplicate IR input name: " + input_names[i]);
      }
    }
    for (std::size_t i = 0; i < output_names.size(); ++i) {
      if (output_nodes[i] < 0 || output_nodes[i] >= static_cast<int>(nodes.size())) {
        throw std::invalid_argument("IR output node is out of range.");
      }
      if (!output_positions.emplace(output_names[i], i).second) {
        throw std::invalid_argument("Duplicate IR output name: " + output_names[i]);
      }
    }
  }

  template <class Scalar>
  std::vector<Scalar> eval_all(const std::vector<Scalar>& inputs) const {
    if (inputs.size() != input_names.size()) {
      throw std::invalid_argument("Program input vector has the wrong length.");
    }
    std::vector<Scalar> values(nodes.size(), Scalar(0.0));
    for (std::size_t i = 0; i < nodes.size(); ++i) {
      const Node& n = nodes[i];
      switch (n.op) {
        case Op::input: values[i] = inputs.at(static_cast<std::size_t>(n.a)); break;
        case Op::constant: values[i] = Scalar(n.value); break;
        case Op::add: values[i] = values[n.a] + values[n.b]; break;
        case Op::sub: values[i] = values[n.a] - values[n.b]; break;
        case Op::mul: values[i] = values[n.a] * values[n.b]; break;
        case Op::div: values[i] = values[n.a] / values[n.b]; break;
        case Op::pow: values[i] = scalar_pow(values[n.a], values[n.b]); break;
        case Op::neg: values[i] = -values[n.a]; break;
        case Op::exp: values[i] = scalar_exp(values[n.a]); break;
        case Op::log: values[i] = scalar_log(values[n.a]); break;
        case Op::sqrt: values[i] = scalar_sqrt(values[n.a]); break;
        case Op::sin: values[i] = scalar_sin(values[n.a]); break;
        case Op::cos: values[i] = scalar_cos(values[n.a]); break;
        case Op::tan: values[i] = scalar_tan(values[n.a]); break;
        case Op::tanh: values[i] = scalar_tanh(values[n.a]); break;
        case Op::abs: values[i] = scalar_abs(values[n.a]); break;
        case Op::expm1: values[i] = scalar_expm1(values[n.a]); break;
        case Op::log1p: values[i] = scalar_log1p(values[n.a]); break;
        case Op::min: values[i] = choose_lt(values[n.a], values[n.b], values[n.a], values[n.b]); break;
        case Op::max: values[i] = choose_gt(values[n.a], values[n.b], values[n.a], values[n.b]); break;
        case Op::cond_lt: values[i] = choose_lt(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        case Op::cond_le: values[i] = choose_le(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        case Op::cond_gt: values[i] = choose_gt(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        case Op::cond_ge: values[i] = choose_ge(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        case Op::cond_eq: values[i] = choose_eq(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        case Op::cond_ne: values[i] = choose_ne(values[n.a], values[n.b], values[n.c], values[n.d]); break;
        default: throw std::runtime_error("Unknown expression IR opcode.");
      }
    }
    return values;
  }

  template <class Scalar>
  std::vector<Scalar> eval_outputs(const std::vector<Scalar>& inputs,
                                   const std::vector<std::size_t>& selected) const {
    std::vector<Scalar> values = eval_all(inputs);
    std::vector<Scalar> result;
    result.reserve(selected.size());
    for (std::size_t output : selected) {
      result.push_back(values.at(static_cast<std::size_t>(output_nodes.at(output))));
    }
    return result;
  }

  std::vector<std::size_t> select_outputs(const std::vector<std::string>& names) const {
    std::vector<std::size_t> selected;
    selected.reserve(names.size());
    for (const std::string& name : names) {
      auto it = output_positions.find(name);
      if (it == output_positions.end()) {
        throw std::invalid_argument("Unknown program output: " + name);
      }
      selected.push_back(it->second);
    }
    return selected;
  }

 private:
  static int arity(Op op) {
    if (op == Op::input || op == Op::constant) return 0;
    if (op == Op::neg || (op >= Op::exp && op <= Op::log1p)) return 1;
    if (op >= Op::cond_lt) return 4;
    return 2;
  }

  void validate_node(const Node& node, int position) const {
    const int op_value = static_cast<int>(node.op);
    if (op_value < static_cast<int>(Op::input) || op_value > static_cast<int>(Op::cond_ne)) {
      throw std::invalid_argument("IR contains an invalid opcode.");
    }
    if (node.op == Op::input) {
      if (node.a < 0 || node.a >= static_cast<int>(input_names.size())) {
        throw std::invalid_argument("IR input index is out of range.");
      }
      return;
    }
    const int n_args = arity(node.op);
    const int refs[4] = {node.a, node.b, node.c, node.d};
    for (int i = 0; i < n_args; ++i) {
      if (refs[i] < 0 || refs[i] >= position) {
        throw std::invalid_argument("IR node refers to a missing or future node.");
      }
    }
  }
};

}  // namespace libertad

#endif
