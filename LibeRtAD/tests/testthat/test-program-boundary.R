test_that("program interoperability is separate from the native evaluator", {
  include <- system.file("include", "LibeRtAD", package = "LibeRtAD")
  native <- readLines(file.path(include, "program_native.hpp"), warn = FALSE)
  adapter <- readLines(file.path(include, "program_r.hpp"), warn = FALSE)
  facade <- readLines(file.path(include, "program.hpp"), warn = FALSE)

  # These checks guard the explicit dependency rule; the companion standalone
  # C++ test proves native compilation without R/Rcpp include or library flags.
  expect_false(any(grepl("#include.*(Rcpp|program_r|cppad_r_output|R_ext)", native)))
  expect_false(any(grepl("Rcpp::|SEXP|R_PreserveObject|R_ReleaseObject", native)))
  expect_true(any(grepl("class NativeProgram", native, fixed = TRUE)))
  expect_true(any(grepl("class Program : public NativeProgram", adapter, fixed = TRUE)))
  expect_lt(which(grepl("#include.*cppad_r_output", adapter)),
            which(grepl("#include.*program_native", adapter)))
  expect_true(any(grepl("#include <LibeRtAD/program_r.hpp>", facade, fixed = TRUE)))
  expect_false(any(grepl("eval_all|switch \\(n[.]op\\)", facade)))
})

test_that("tape recording and derivative execution are native services", {
  include <- system.file("include", "LibeRtAD", package = "LibeRtAD")
  native <- readLines(file.path(include, "tape_native.hpp"), warn = FALSE)
  expect_false(any(grepl("#include.*(Rcpp|program_r|cppad_r_output|R_ext)", native)))
  expect_false(any(grepl("Rcpp::|SEXP|R_PreserveObject|R_ReleaseObject", native)))
  expect_true(any(grepl("struct BasicTapeHandle", native, fixed = TRUE)))
  expect_true(any(grepl("record_program_tape", native, fixed = TRUE)))
})
