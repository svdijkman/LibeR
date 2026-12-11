// Conditional-mode R compatibility adapter; numerical work lives in
// pk_engine_eta_optimizer.h. Included inside namespace liberation.
Rcpp::List objective_eta_mode(
    ObjectiveTape& tape, std::vector<double> point,
    const std::vector<std::size_t>& positions,
    const Rcpp::NumericVector& start, int maxit, double tolerance,
    bool exact_hessian,
    const EtaPriorAdjustment* prior_adjustment = nullptr,
    bool reuse_optimizer_state = false) {
  const EtaModeResult result = objective_eta_mode_native(
    tape, std::move(point), positions,
    ConstVectorView<double>(start.begin(), start.size()), maxit, tolerance,
    exact_hessian, prior_adjustment, reuse_optimizer_state,
    [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(
    Rcpp::Named("par") = libertad::eigen_vector_to_r(result.par),
    Rcpp::Named("value") = result.value,
    Rcpp::Named("convergence") = result.convergence,
    Rcpp::Named("hessian") = libertad::eigen_matrix_to_r(result.hessian),
    Rcpp::Named("gradient") = libertad::eigen_vector_to_r(result.gradient),
    Rcpp::Named("iterations") = result.iterations,
    Rcpp::Named("evaluations") = result.evaluations,
    Rcpp::Named("gradient_evaluations") = result.gradient_evaluations,
    Rcpp::Named("optimizer_state_reused") = result.optimizer_state_reused
  );
}
