// R adapter implementation fragment included inside namespace liberation by
// pk_engine.cpp after native services. No include guard/namespace by design.
// simulation input conversion, validation and result projection. Exported wrappers
// stay thin and stable; numerical kernels retain their existing operation order.

SEXP r_api_liberation_engine_create(const Rcpp::List& specification) {
  Rcpp::XPtr<liberation::ModelEngine> pointer(
    new liberation::ModelEngine(liberation::model_engine_from_r(specification)), true
  );
  pointer.attr("class") = Rcpp::CharacterVector::create("liberation_engine_ptr", "externalptr");
  return pointer;
}

Rcpp::List r_api_liberation_engine_simulate(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  return liberation::simulate(*engine, data, theta, eta, sigma);
}

Rcpp::List r_api_liberation_engine_simulate_batch(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::List& eta_values,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  Rcpp::List result(eta_values.size());
  for (R_xlen_t replicate = 0; replicate < eta_values.size(); ++replicate) {
    Rcpp::NumericMatrix eta(eta_values[replicate]);
    result[replicate] = liberation::simulate(*engine, data, theta, eta, sigma);
    if ((replicate + 1) % 32 == 0) Rcpp::checkUserInterrupt();
  }
  return result;
}

Rcpp::List r_api_liberation_engine_hmm_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  return liberation::hmm_filter(*engine, data, theta, eta, sigma);
}

Rcpp::List r_api_liberation_engine_kalman_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  return liberation::kalman_filter(*engine, data, theta, eta, sigma);
}

Rcpp::NumericVector r_api_liberation_engine_kalman_simulate(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericMatrix& process_normals,
    const Rcpp::NumericVector& observation_normals) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  return liberation::kalman_simulate(
    *engine, data, theta, eta, sigma, process_normals, observation_normals);
}

Rcpp::NumericVector r_api_liberation_engine_derivative(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    int row,
    int subject,
    double time,
    const Rcpp::NumericVector& state,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  if (row < 1 || row > data.nrows()) Rcpp::stop("Derivative row is outside the dataset.");
  if (subject < 1 || subject > eta.nrow()) Rcpp::stop("Derivative subject is outside the ETA matrix.");
  if (state.size() != engine->n_state) Rcpp::stop("Derivative state has the wrong length.");
  liberation::Parameters parameters = liberation::evaluate_parameters(
    *engine, data, row - 1, subject - 1, theta, eta, sigma
  );
  const auto mapped = libertad::r_vector_map(state);
  return libertad::eigen_vector_to_r(liberation::evaluate_derivatives(
    *engine, data, row - 1, subject - 1, time, mapped, parameters, theta, eta, sigma
  ));
}

Rcpp::NumericMatrix r_api_liberation_matrix_exp(const Rcpp::NumericMatrix& matrix,
                                           double dt = 1.0) {
  const auto mapped = libertad::r_matrix_map(matrix);
  return libertad::eigen_matrix_to_r(liberation::matrix_exp(mapped * dt));
}

Rcpp::List r_api_liberation_advan_matrix(int advan, const Rcpp::List& parameters) {
  liberation::Parameters p;
  Rcpp::CharacterVector names = parameters.names();
  for (R_xlen_t i = 0; i < parameters.size(); ++i) {
    p[Rcpp::as<std::string>(names[i])] = Rcpp::as<double>(parameters[i]);
  }
  liberation::Topology topology = liberation::build_topology(advan, p);
  return Rcpp::List::create(
    Rcpp::Named("K") = libertad::eigen_matrix_to_r(topology.k),
    Rcpp::Named("states") = topology.state_names
  );
}

Rcpp::NumericMatrix r_api_liberation_matrix_exp_pade(const Rcpp::NumericMatrix& matrix,
                                                double dt = 1.0) {
  const auto mapped = libertad::r_matrix_map(matrix);
  return libertad::eigen_matrix_to_r(
    liberation::matrix_exp_pade(Eigen::MatrixXd(mapped * dt)));
}
