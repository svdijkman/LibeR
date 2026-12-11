// Compile as a standalone executable with only LibeRtAD's installed include
// directory. No R or Rcpp headers/libraries are supplied to this test.
// Match the release-mode CppAD configuration used by cppad_r_output.hpp.
// Debug CppAD's NaN-file diagnostics require its optional cppad_lib; this test
// exercises the header-only release path, not that optional debug facility.
#pragma push_macro("NDEBUG")
#ifndef NDEBUG
#define NDEBUG
#endif
#include <LibeRtAD/program_native.hpp>
#pragma pop_macro("NDEBUG")

#include <cstring>
#include <stdexcept>
#include <type_traits>

#if defined(Rcpp_hpp) || defined(R_R_H) || defined(R_INTERNALS_H_)
#error "The native program boundary must not import R or Rcpp."
#endif

static void require(bool condition, const char* message) {
  if (!condition) throw std::runtime_error(message);
}

static libertad::Node node(libertad::Op op, int a = -1, int b = -1,
                           int c = -1, int d = -1, double value = 0) {
  libertad::Node result;
  result.op = op;
  result.a = a; result.b = b; result.c = c; result.d = d;
  result.value = value;
  return result;
}

int main() {
  using libertad::Op;
  libertad::ProgramIR ir;
  ir.input_names = {"X", "Z"};
  ir.nodes = {
    node(Op::input, 0), node(Op::input, 1),
    node(Op::exp, 0), node(Op::mul, 2, 1),
    node(Op::constant, -1, -1, -1, -1, 0),
    node(Op::neg, 0), node(Op::cond_le, 0, 4, 5, 3)
  };
  ir.output_names = {"PRODUCT", "SELECTED"};
  ir.output_nodes = {3, 6};
  const libertad::NativeProgram program(ir);
  static_assert(!std::is_polymorphic<libertad::NativeProgram>::value,
                "Native program evaluation must not add virtual dispatch.");
  const auto selected = program.select_outputs({"PRODUCT", "SELECTED"});
  const auto positive = program.eval_outputs(std::vector<double>{1.25, 2}, selected);
  const double expected = std::exp(1.25) * 2.0;
  require(std::memcmp(&positive[0], &expected, sizeof(double)) == 0,
          "Native product changed its numeric representation.");
  require(std::memcmp(&positive[1], &expected, sizeof(double)) == 0,
          "Native positive branch changed its numeric representation.");
  const auto negative = program.eval_outputs(std::vector<double>{-1.25, 2}, selected);
  require(negative[1] == 1.25, "Native negative branch is incorrect.");
  require(program.input_positions.at("Z") == 1, "Native input lookup is incorrect.");
  require(program.output_positions.at("SELECTED") == 1, "Native output lookup is incorrect.");

  // Exercise the same scalar-generic evaluator on an independently recorded
  // native CppAD tape. Y = X*X + X has exact value/derivatives at X = 2.
  libertad::ProgramIR quadratic_ir;
  quadratic_ir.input_names = {"X"};
  quadratic_ir.nodes = {
    node(Op::input, 0), node(Op::mul, 0, 0), node(Op::add, 1, 0)
  };
  quadratic_ir.output_names = {"Y"};
  quadratic_ir.output_nodes = {2};
  const libertad::NativeProgram quadratic(quadratic_ir);
  std::vector<CppAD::AD<double>> ad_input(1);
  ad_input[0] = 2.0;
  CppAD::Independent(ad_input);
  const auto ad_output = quadratic.eval_outputs(
    ad_input, quadratic.select_outputs({"Y"}));
  CppAD::ADFun<double> function;
  function.Dependent(ad_input, ad_output);
  const std::vector<double> point{2.0};
  const auto value = function.Forward(0, point);
  const auto gradient = function.Jacobian(point);
  const auto hessian = function.Hessian(point, 0);
  require(value.size() == 1 && value[0] == 6.0, "Native AD value is incorrect.");
  require(gradient.size() == 1 && gradient[0] == 5.0, "Native AD gradient is incorrect.");
  require(hessian.size() == 1 && hessian[0] == 2.0, "Native AD Hessian is incorrect.");

  bool wrong_inputs = false, missing_output = false, invalid_reference = false;
  try { program.eval_all(std::vector<double>{1}); }
  catch (const std::invalid_argument&) { wrong_inputs = true; }
  try { program.select_outputs({"MISSING"}); }
  catch (const std::invalid_argument&) { missing_output = true; }
  ir.nodes[3].a = 3;
  try { const libertad::NativeProgram invalid(ir); }
  catch (const std::invalid_argument&) { invalid_reference = true; }
  require(wrong_inputs && missing_output && invalid_reference,
          "Native program validation did not reject invalid input.");
  return 0;
}
