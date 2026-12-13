// Population objective lifetime, R formatting and optimizer adapters.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// State-space decoders do not own this population-estimation interface.

SEXP population_objective_create_api(
    SEXP engine_pointer, const Rcpp::List& subject_data,
    const Rcpp::List& primary_tape_pointers,
    const Rcpp::List& curvature_tape_pointers,
    const Rcpp::List& config) {
  Rcpp::XPtr<PopulationObjective> pointer(
    new PopulationObjective(
      engine_pointer, subject_data, primary_tape_pointers,
      curvature_tape_pointers, config),
    true
  );
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_population_objective_ptr", "externalptr");
  pointer.attr("keepers") = Rcpp::List::create(
    engine_pointer, subject_data, primary_tape_pointers,
    curvature_tape_pointers);
  return pointer;
}

double population_objective_value_api(
    SEXP pointer, const Rcpp::NumericVector& encoded) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  return objective->value(encoded);
}

Rcpp::NumericVector population_objective_gradient_api(
    SEXP pointer, const Rcpp::NumericVector& encoded) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  return objective->gradient(encoded);
}

Rcpp::NumericMatrix population_objective_hessian_api(
    SEXP pointer, const Rcpp::NumericVector& encoded) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  return objective->hessian(encoded);
}

Rcpp::List population_objective_state_api(
    SEXP pointer, const Rcpp::NumericVector& encoded) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  return objective->state(encoded);
}

Rcpp::List population_objective_telemetry_api(SEXP pointer) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  return objective->telemetry();
}

Rcpp::List population_objective_native_optimizer_api(
    SEXP pointer, const Rcpp::NumericVector& start,
    const Rcpp::NumericVector& lower, const Rcpp::NumericVector& upper,
    int maxit, double tolerance, int trace) {
  Rcpp::XPtr<PopulationObjective> objective(pointer);
  PopulationObjective* native_objective = objective.get();
  NativeValueFunction value = [native_objective](const Eigen::VectorXd& point) {
    return native_objective->value_native(
      std::vector<double>(point.data(), point.data() + point.size()));
  };
  NativeGradientFunction gradient = [native_objective](const Eigen::VectorXd& point) {
    const std::vector<double> native = native_objective->gradient_native(
      std::vector<double>(point.data(), point.data() + point.size()));
    Eigen::VectorXd result(static_cast<Eigen::Index>(native.size()));
    for (std::size_t index = 0; index < native.size(); ++index) {
      result[static_cast<Eigen::Index>(index)] = native[index];
    }
    return result;
  };
  return native_optimizer_core(
    value, gradient, start, lower, upper, maxit, tolerance, trace);
}
