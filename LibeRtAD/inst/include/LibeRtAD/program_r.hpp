#ifndef LIBERTAD_PROGRAM_R_HPP
#define LIBERTAD_PROGRAM_R_HPP

// R interoperability boundary for programs and persistent tape handles.
// Include the console/exception shim before any direct CppAD dependency.
#include <LibeRtAD/cppad_r_output.hpp>
#include <LibeRtAD/program_native.hpp>
#include <LibeRtAD/tape_native.hpp>

#include <memory>
#include <string>
#include <utility>
#include <vector>

namespace libertad {

inline int normalize_ir_reference(Op op, int value, bool first) {
  if (op == Op::input && first) return value - 1;
  if (value <= 0) return -1;
  return value - 1;
}

inline ProgramIR program_ir_from_r(const Rcpp::List& ir) {
  ProgramIR result;
  result.version = Rcpp::as<int>(ir["version"]);
  result.input_names = Rcpp::as<std::vector<std::string>>(ir["input_names"]);
  result.output_names = Rcpp::as<std::vector<std::string>>(ir["output_names"]);
  Rcpp::IntegerVector output = ir["output_nodes"];
  result.output_nodes.reserve(static_cast<std::size_t>(output.size()));
  for (int value : output) result.output_nodes.push_back(value - 1);
  Rcpp::List source = ir["nodes"];
  result.nodes.reserve(static_cast<std::size_t>(source.size()));
  for (R_xlen_t index = 0; index < source.size(); ++index) {
    Rcpp::List item = source[index];
    Node node;
    node.op = static_cast<Op>(Rcpp::as<int>(item["op"]));
    node.a = normalize_ir_reference(node.op, Rcpp::as<int>(item["a"]), true);
    node.b = normalize_ir_reference(node.op, Rcpp::as<int>(item["b"]), false);
    node.c = normalize_ir_reference(node.op, Rcpp::as<int>(item["c"]), false);
    node.d = normalize_ir_reference(node.op, Rcpp::as<int>(item["d"]), false);
    node.value = Rcpp::as<double>(item["value"]);
    node.label = Rcpp::as<std::string>(item["label"]);
    result.nodes.push_back(std::move(node));
  }
  return result;
}

// Source-compatible adapter: all validation and evaluation are inherited from
// the single native implementation. No virtual dispatch or extra state is added.
class Program : public NativeProgram {
 public:
  using NativeProgram::NativeProgram;
  explicit Program(const Rcpp::List& ir) : NativeProgram(program_ir_from_r(ir)) {}
};

struct ProgramHandle {
  explicit ProgramHandle(const Rcpp::List& ir)
      : program(std::make_shared<const Program>(ir)) {}
  std::shared_ptr<const Program> program;
};

// Compatibility alias retains the established Program-typed owning handle.
using TapeHandle = BasicTapeHandle<Program>;

}  // namespace libertad

#endif
