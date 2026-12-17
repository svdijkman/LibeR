// Nonparametric R input/result boundary, included inside namespace liberation.
// Numerical weight solvers/reductions are defined in pk_engine_nonparametric.h.

MatrixOutputView np_output_view(Rcpp::NumericMatrix& matrix) {
  return MatrixOutputView(matrix.begin(), matrix.size(), matrix.nrow(), matrix.ncol());
}

Rcpp::List r_api_liberation_np_weights(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit = 1000,
    double tolerance = 1e-8) {
  Rcpp::NumericMatrix responsibilities(loglik.nrow(), loglik.ncol());
  const NonparametricResult result = np_weights_native(
    ConstMatrixView(loglik.begin(), loglik.nrow(), loglik.ncol()),
    ConstVectorView<double>(initial.begin(), initial.size()),
    np_output_view(responsibilities), maxit, tolerance);
  return Rcpp::List::create(
    Rcpp::Named("weights") = result.weights,
    Rcpp::Named("responsibilities") = responsibilities,
    Rcpp::Named("log_likelihood") = result.log_likelihood,
    Rcpp::Named("iterations") = result.iterations,
    Rcpp::Named("history") = result.history);
}

Rcpp::List r_api_liberation_np_weights_interior(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit = 1000,
    double tolerance = 1e-8) {
  const ConstMatrixView inputs(loglik.begin(), loglik.nrow(), loglik.ncol());
  const auto fit = np_weights_interior_native(
    inputs, ConstVectorView<double>(initial.begin(), initial.size()),
    maxit, tolerance, [] { Rcpp::checkUserInterrupt(); });
  Rcpp::NumericMatrix responsibilities(loglik.nrow(), loglik.ncol());
  const auto result = np_responsibilities_native(
    inputs, ConstVectorView<double>(fit.weights.data(), fit.weights.size()),
    np_output_view(responsibilities));
  return Rcpp::List::create(
    Rcpp::Named("weights") = fit.weights,
    Rcpp::Named("responsibilities") = responsibilities,
    Rcpp::Named("log_likelihood") = result.log_likelihood,
    Rcpp::Named("iterations") = fit.iterations,
    Rcpp::Named("history") = fit.history,
    Rcpp::Named("solver") = "primal-dual-barrier-newton",
    Rcpp::Named("backend") = "native-cpp");
}

Rcpp::List r_api_liberation_np_responsibilities(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& weights) {
  Rcpp::NumericMatrix responsibilities(loglik.nrow(), loglik.ncol());
  const NonparametricResult result = np_responsibilities_native(
    ConstMatrixView(loglik.begin(), loglik.nrow(), loglik.ncol()),
    ConstVectorView<double>(weights.begin(), weights.size()), np_output_view(responsibilities));
  return Rcpp::List::create(
    Rcpp::Named("responsibilities") = responsibilities,
    Rcpp::Named("log_likelihood") = result.log_likelihood);
}

Rcpp::NumericVector r_api_liberation_np_gradient_reduce(
    const Rcpp::NumericVector& gradient,
    const Rcpp::NumericMatrix& responsibilities) {
  Rcpp::IntegerVector dimensions = gradient.attr("dim");
  if (dimensions.size() != 3 ||
      dimensions[0] != responsibilities.nrow() ||
      dimensions[1] != responsibilities.ncol()) {
    Rcpp::stop("Nonparametric gradient array dimensions are invalid.");
  }
  return Rcpp::wrap(np_gradient_reduce_native(
    ConstVectorView<double>(gradient.begin(), gradient.size()),
    ConstMatrixView(responsibilities.begin(), responsibilities.nrow(), responsibilities.ncol()),
    ConstVectorView<int>(dimensions.begin(), dimensions.size())));
}
