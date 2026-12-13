// R adapter implementation fragment included inside namespace liberation by
// pk_engine.cpp after native services. No include guard/namespace by design.
// objective input conversion, validation and result projection. Exported wrappers
// stay thin and stable; numerical kernels retain their existing operation order.

SEXP r_api_liberation_prediction_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  std::unique_ptr<liberation::PredictionTape> tape = liberation::record_prediction_tape(
    *engine, data, theta, eta, sigma);
  Rcpp::XPtr<liberation::PredictionTape> pointer(tape.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_prediction_tape_ptr", "externalptr");
  pointer.attr("domain") = Rcpp::wrap(pointer->domain_names);
  pointer.attr("dynamic_columns") = Rcpp::wrap(pointer->dynamic_columns);
  pointer.attr("dynamic_parameters") =
    static_cast<double>(pointer->fun.size_dyn_ind());
  pointer.attr("propagation_kernel") = pointer->propagation_kernel;
  pointer.attr("operation_count") = static_cast<double>(pointer->operation_count);
  pointer.attr("variable_count") = static_cast<double>(pointer->variable_count);
  return pointer;
}

Rcpp::List r_api_liberation_prediction_tape_info(SEXP tape_pointer) {
  Rcpp::XPtr<liberation::PredictionTape> tape(tape_pointer);
  const std::size_t taylor_bytes =
    tape->fun.size_var() * tape->fun.size_order() *
    std::max<std::size_t>(tape->fun.size_direction(), 1U) * sizeof(double);
  const std::size_t resident_proxy = tape->fun.size_op_seq() +
    tape->fun.size_random() + tape->fun.size_forward_bool() +
    tape->fun.size_forward_set() + taylor_bytes;
  return Rcpp::List::create(
    Rcpp::Named("operations") = static_cast<double>(tape->fun.size_op()),
    Rcpp::Named("operator_arguments") =
      static_cast<double>(tape->fun.size_op_arg()),
    Rcpp::Named("variables") = static_cast<double>(tape->fun.size_var()),
    Rcpp::Named("parameters") = static_cast<double>(tape->fun.size_par()),
    Rcpp::Named("dynamic_independent") =
      static_cast<double>(tape->fun.size_dyn_ind()),
    Rcpp::Named("dynamic_parameters") =
      static_cast<double>(tape->fun.size_dyn_par()),
    Rcpp::Named("dynamic_arguments") =
      static_cast<double>(tape->fun.size_dyn_arg()),
    Rcpp::Named("taylor_orders") =
      static_cast<double>(tape->fun.size_order()),
    Rcpp::Named("taylor_directions") =
      static_cast<double>(tape->fun.size_direction()),
    Rcpp::Named("operation_sequence_bytes") =
      static_cast<double>(tape->fun.size_op_seq()),
    Rcpp::Named("random_access_bytes") =
      static_cast<double>(tape->fun.size_random()),
    Rcpp::Named("forward_sparsity_bytes") = static_cast<double>(
      tape->fun.size_forward_bool() + tape->fun.size_forward_set()),
    Rcpp::Named("taylor_bytes_proxy") = static_cast<double>(taylor_bytes),
    Rcpp::Named("resident_bytes_proxy") =
      static_cast<double>(resident_proxy),
    Rcpp::Named("propagation_kernel") = tape->propagation_kernel,
    Rcpp::Named("derivative_strategy") = tape->derivative_strategy,
    Rcpp::Named("jacobian_nonzeros") =
      static_cast<double>(tape->jacobian_nonzeros)
  );
}

Rcpp::NumericVector r_api_liberation_prediction_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::PredictionTape> tape(tape_pointer);
  std::vector<double> values = liberation::prediction_dynamic_values(
    tape->dynamic_columns, data, tape->n_rows);
  tape->fun.new_dynamic(values);
  tape->dynamic_values = values;
  Rcpp::NumericVector result(values.begin(), values.end());
  result.attr("columns") = Rcpp::wrap(tape->dynamic_columns);
  return result;
}

void r_api_liberation_prediction_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values) {
  Rcpp::XPtr<liberation::PredictionTape> tape(tape_pointer);
  liberation::set_tape_dynamic_values(
    *tape, Rcpp::as<std::vector<double>>(values), "Prediction tape");
}

Rcpp::NumericVector r_api_liberation_fo_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  liberation::set_fo_dynamic(*tape, data);
  return Rcpp::wrap(tape->dynamic_values);
}

Rcpp::List r_api_liberation_prediction_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point, bool jacobian = true) {
  Rcpp::XPtr<liberation::PredictionTape> tape(tape_pointer);
  std::vector<double> x = liberation::prediction_point(*tape, point);
  std::ostringstream messages;
  std::vector<double> value = tape->fun.Forward(0, x, messages);
  liberation::require_unchanged_path(tape->fun, "prediction evaluation");
  Rcpp::List result = Rcpp::List::create(Rcpp::Named("value") = Rcpp::wrap(value));
  result.attr("domain") = Rcpp::wrap(tape->domain_names);
  if (jacobian) {
    const std::size_t n = tape->domain_names.size();
    const std::size_t m = static_cast<std::size_t>(tape->n_rows);
    Rcpp::NumericMatrix derivative(m, n);
    std::size_t nonzeros = 0U;
    if (m * n >= 4096U && m >= 32U) {
      CppAD::vectorBool select_domain(n), select_range(m);
      for (std::size_t column = 0; column < n; ++column) select_domain[column] = true;
      for (std::size_t row = 0; row < m; ++row) select_range[row] = true;
      using SizeVector = CppAD::vector<std::size_t>;
      using BaseVector = CppAD::vector<double>;
      CppAD::sparse_rcv<SizeVector, BaseVector> sparse;
      BaseVector sparse_point(x.size());
      for (std::size_t index = 0; index < x.size(); ++index) sparse_point[index] = x[index];
      tape->fun.subgraph_jac_rev(
        select_domain, select_range, sparse_point, sparse);
      liberation::require_unchanged_path(
        tape->fun, "sparse prediction evaluation");
      for (std::size_t index = 0; index < sparse.nnz(); ++index) {
        derivative(sparse.row()[index], sparse.col()[index]) = sparse.val()[index];
      }
      nonzeros = sparse.nnz();
      tape->derivative_strategy = "subgraph-reverse";
    } else {
      constexpr std::size_t block_max = 16U;
      for (std::size_t first = 0; first < n; first += block_max) {
        const std::size_t directions = std::min(block_max, n - first);
        std::vector<double> seed(n * directions, 0.0);
        for (std::size_t direction = 0; direction < directions; ++direction) {
          seed[(first + direction) * directions + direction] = 1.0;
        }
        const std::vector<double> forward = directions == 1U ?
          tape->fun.Forward(1, seed) :
          tape->fun.Forward(1, directions, seed);
        for (std::size_t row = 0; row < m; ++row) {
          for (std::size_t direction = 0; direction < directions; ++direction) {
            const double current = forward[row * directions + direction];
            derivative(row, first + direction) = current;
            if (current != 0.0) ++nonzeros;
          }
        }
      }
      tape->derivative_strategy = n == 1U ? "forward" : "multi-forward";
    }
    tape->jacobian_nonzeros = nonzeros;
    derivative.attr("dimnames") = Rcpp::List::create(R_NilValue, Rcpp::wrap(tape->domain_names));
    result["jacobian"] = derivative;
  }
  result.attr("derivative_strategy") = tape->derivative_strategy;
  result.attr("jacobian_nonzeros") = static_cast<double>(tape->jacobian_nonzeros);
  return result;
}

Rcpp::List r_api_liberation_prediction_tape_eval_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& columns) {
  Rcpp::XPtr<liberation::PredictionTape> tape(tape_pointer);
  std::vector<double> x = liberation::prediction_point(*tape, point);
  std::ostringstream messages;
  const std::vector<double> value = tape->fun.Forward(0, x, messages);
  liberation::require_unchanged_path(tape->fun, "prediction subset evaluation");
  const std::size_t domain = tape->domain_names.size();
  const std::size_t range = static_cast<std::size_t>(tape->n_rows);
  Rcpp::NumericMatrix derivative(range, columns.size());
  Rcpp::CharacterVector names(columns.size());
  std::vector<std::size_t> selected_columns(static_cast<std::size_t>(columns.size()));
  for (R_xlen_t selected = 0; selected < columns.size(); ++selected) {
    const int column = columns[selected] - 1;
    if (column < 0 || static_cast<std::size_t>(column) >= domain) {
      Rcpp::stop("Prediction derivative column is outside the tape domain.");
    }
    selected_columns[static_cast<std::size_t>(selected)] =
      static_cast<std::size_t>(column);
    names[selected] = tape->domain_names[static_cast<std::size_t>(column)];
  }
  constexpr std::size_t block_max = 16U;
  for (std::size_t first = 0; first < selected_columns.size(); first += block_max) {
    const std::size_t directions = std::min(block_max, selected_columns.size() - first);
    std::vector<double> seed(domain * directions, 0.0);
    for (std::size_t direction = 0; direction < directions; ++direction) {
      seed[selected_columns[first + direction] * directions + direction] = 1.0;
    }
    const std::vector<double> forward = directions == 1U ?
      tape->fun.Forward(1, seed) :
      tape->fun.Forward(1, directions, seed);
    for (std::size_t row = 0; row < range; ++row) {
      for (std::size_t direction = 0; direction < directions; ++direction) {
        derivative(static_cast<int>(row), static_cast<int>(first + direction)) =
          forward[row * directions + direction];
      }
    }
  }
  tape->derivative_strategy = selected_columns.size() <= 1U ?
    "forward-subset" : "multi-forward-subset";
  derivative.attr("dimnames") = Rcpp::List::create(R_NilValue, names);
  Rcpp::List result = Rcpp::List::create(
    Rcpp::Named("value") = Rcpp::wrap(value),
    Rcpp::Named("jacobian") = derivative
  );
  result.attr("domain") = names;
  return result;
}

SEXP r_api_liberation_fo_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool low_rank = false, double low_rank_tolerance = 1e-9,
    double low_rank_condition_tolerance = 1e-12) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  Rcpp::XPtr<liberation::PredictionTape> prediction_tape(prediction_tape_pointer);
  std::unique_ptr<liberation::ObjectiveTape> tape = liberation::record_fo_tape(
    *engine, *prediction_tape, data, theta, sigma, omega, low_rank,
    low_rank_tolerance, low_rank_condition_tolerance);
  Rcpp::XPtr<liberation::ObjectiveTape> pointer(tape.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_fo_tape_ptr", "liberation_objective_tape_ptr", "externalptr");
  pointer.attr("domain") = Rcpp::wrap(pointer->domain_names);
  return pointer;
}

SEXP r_api_liberation_curvature_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP objective_tape_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    const std::string& approximation) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  Rcpp::XPtr<liberation::PredictionTape> prediction_tape(prediction_tape_pointer);
  Rcpp::XPtr<liberation::ObjectiveTape> objective_tape(objective_tape_pointer);
  std::unique_ptr<liberation::ObjectiveTape> tape = liberation::record_curvature_tape(
    *engine, *prediction_tape, *objective_tape, data,
    theta, eta, sigma, omega, approximation);
  Rcpp::XPtr<liberation::ObjectiveTape> pointer(tape.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_curvature_tape_ptr", "liberation_objective_tape_ptr", "externalptr");
  pointer.attr("domain") = Rcpp::wrap(pointer->domain_names);
  return pointer;
}

SEXP r_api_liberation_objective_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool interaction = true) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  std::unique_ptr<liberation::ObjectiveTape> tape = liberation::record_objective_tape(
    *engine, data, theta, eta, sigma, omega, interaction);
  Rcpp::XPtr<liberation::ObjectiveTape> pointer(tape.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_objective_tape_ptr", "externalptr");
  pointer.attr("domain") = Rcpp::wrap(pointer->domain_names);
  return pointer;
}

SEXP r_api_liberation_shared_fo_objective_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  Rcpp::XPtr<liberation::PredictionTape> prediction(prediction_tape_pointer);
  std::unique_ptr<liberation::ObjectiveTape> tape =
    liberation::record_shared_fo_objective_tape(
      *engine, *prediction, data, theta, eta, sigma, omega);
  Rcpp::XPtr<liberation::ObjectiveTape> pointer(tape.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_objective_tape_ptr", "externalptr");
  pointer.attr("domain") = Rcpp::wrap(pointer->domain_names);
  return pointer;
}

Rcpp::NumericVector r_api_liberation_objective_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  liberation::set_shared_objective_dynamic(*tape, data);
  Rcpp::NumericVector result = Rcpp::wrap(tape->dynamic_values);
  result.attr("columns") = Rcpp::wrap(tape->dynamic_columns);
  return result;
}

void r_api_liberation_objective_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  liberation::set_tape_dynamic_values(
    *tape, Rcpp::as<std::vector<double>>(values), "Objective tape");
}

Rcpp::List r_api_liberation_objective_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    bool gradient = true, bool hessian = false) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  if (point.size() != static_cast<R_xlen_t>(tape->domain_names.size())) {
    Rcpp::stop("Objective tape point has the wrong length.");
  }
  std::vector<double> x = Rcpp::as<std::vector<double>>(point);
  std::ostringstream messages;
  std::vector<double> value = tape->fun.Forward(0, x, messages);
  liberation::require_unchanged_path(tape->fun, "objective evaluation");
  Rcpp::List result = Rcpp::List::create(Rcpp::Named("value") = value[0]);
  if (gradient || hessian) {
    std::vector<double> weight(1, 1.0);
    std::vector<double> derivative = tape->fun.Reverse(1, weight);
    Rcpp::NumericVector output(derivative.begin(), derivative.end());
    output.attr("names") = Rcpp::wrap(tape->domain_names);
    result["gradient"] = output;
  }
  if (hessian) {
    const std::size_t n = tape->domain_names.size();
    Rcpp::NumericMatrix output(n, n);
    libertad::analyse_hessian_sparsity(
      tape->fun, tape->hessian_cache);
    if (tape->hessian_cache.use_sparse) {
      const std::vector<double> values = libertad::sparse_hessian(
        tape->fun, x, tape->hessian_cache);
      liberation::require_unchanged_path(
        tape->fun, "sparse objective Hessian evaluation");
      for (std::size_t row = 0; row < n; ++row) {
        for (std::size_t column = 0; column < n; ++column) {
          output(row, column) = values[row * n + column];
        }
      }
    } else {
      std::vector<double> direction(n, 0.0);
      std::vector<double> weight(1, 1.0);
      for (std::size_t column = 0; column < n; ++column) {
        direction[column] = 1.0;
        tape->fun.Forward(1, direction, messages);
        direction[column] = 0.0;
        std::vector<double> reverse = tape->fun.Reverse(2, weight);
        for (std::size_t row = 0; row < n; ++row) {
          output(row, column) = reverse[row * 2 + 1];
        }
      }
    }
    output.attr("dimnames") = Rcpp::List::create(
      Rcpp::wrap(tape->domain_names), Rcpp::wrap(tape->domain_names));
    result["hessian"] = output;
  }
  result.attr("domain") = Rcpp::wrap(tape->domain_names);
  return result;
}

Rcpp::List r_api_liberation_objective_tape_info(SEXP tape_pointer) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  const std::size_t taylor_bytes =
    tape->fun.size_var() * tape->fun.size_order() *
    std::max<std::size_t>(tape->fun.size_direction(), 1U) * sizeof(double);
  return Rcpp::List::create(
    Rcpp::Named("operations") = static_cast<double>(tape->fun.size_op()),
    Rcpp::Named("operator_arguments") =
      static_cast<double>(tape->fun.size_op_arg()),
    Rcpp::Named("variables") = static_cast<double>(tape->fun.size_var()),
    Rcpp::Named("parameters") = static_cast<double>(tape->fun.size_par()),
    Rcpp::Named("dynamic_independent") =
      static_cast<double>(tape->fun.size_dyn_ind()),
    Rcpp::Named("dynamic_parameters") =
      static_cast<double>(tape->fun.size_dyn_par()),
    Rcpp::Named("operation_sequence_bytes") =
      static_cast<double>(tape->fun.size_op_seq()),
    Rcpp::Named("random_access_bytes") =
      static_cast<double>(tape->fun.size_random()),
    Rcpp::Named("forward_sparsity_bytes") = static_cast<double>(
      tape->fun.size_forward_bool() + tape->fun.size_forward_set()),
    Rcpp::Named("taylor_bytes_proxy") = static_cast<double>(taylor_bytes),
    Rcpp::Named("hessian_strategy") = tape->hessian_cache.strategy,
    Rcpp::Named("hessian_nonzeros") =
      static_cast<double>(tape->hessian_cache.nonzeros),
    Rcpp::Named("hessian_density") = tape->hessian_cache.density,
    Rcpp::Named("hessian_sweeps") =
      static_cast<double>(tape->hessian_cache.sweeps),
    Rcpp::Named("resident_bytes_proxy") = static_cast<double>(
      tape->fun.size_op_seq() + tape->fun.size_random() +
      tape->fun.size_forward_bool() + tape->fun.size_forward_set() +
      taylor_bytes)
  );
}

Rcpp::List r_api_liberation_hmc_target_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& q,
    const Rcpp::List& config) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  return liberation::native_hmc_target_eval(*tape, q, config);
}

Rcpp::List r_api_liberation_hmc_sample(
    SEXP tape_pointer, const Rcpp::List& config, const std::string& method,
    int n_warmup, int n_sample, int n_thin, int n_chains, double seed,
    double step_size, double target_acceptance, bool adapt_mass,
    int n_leapfrog, int max_depth, double divergence_threshold,
    int print_every) {
  if (!std::isfinite(seed) || seed < 0.0) {
    Rcpp::stop("Native HMC seed must be a non-negative finite number.");
  }
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  return liberation::native_hmc_sample(
    *tape, config, method, n_warmup, n_sample, n_thin, n_chains,
    static_cast<std::uint64_t>(seed), step_size, target_acceptance,
    adapt_mass, n_leapfrog, max_depth, divergence_threshold, print_every
  );
}

Rcpp::NumericVector r_api_liberation_objective_tape_eta_values(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  const std::size_t domain = tape->domain_names.size();
  if (point.size() != static_cast<R_xlen_t>(domain)) {
    Rcpp::stop("Objective tape point has the wrong length.");
  }
  if (eta.ncol() != eta_positions.size()) {
    Rcpp::stop("ETA samples have the wrong number of columns.");
  }
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(eta_positions.size()));
  for (int value : eta_positions) {
    if (value < 1 || static_cast<std::size_t>(value) > domain) {
      Rcpp::stop("ETA position is outside the objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }
  std::vector<double> x = Rcpp::as<std::vector<double>>(point);
  Rcpp::NumericVector values(eta.nrow());
  std::ostringstream messages;
  for (int sample = 0; sample < eta.nrow(); ++sample) {
    for (int column = 0; column < eta.ncol(); ++column) {
      x[positions[static_cast<std::size_t>(column)]] = eta(sample, column);
    }
    const std::vector<double> value = tape->fun.Forward(0, x, messages);
    liberation::require_unchanged_path(tape->fun, "objective ETA batch");
    values[sample] = value.empty() ? NA_REAL : value[0];
    if ((sample + 1) % 256 == 0) Rcpp::checkUserInterrupt();
  }
  return values;
}

Rcpp::NumericVector r_api_liberation_objective_tape_collection_values(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  if (points.nrow() != tape_pointers.size() ||
      subject_data.size() != tape_pointers.size()) {
    Rcpp::stop("Objective point rows must match the number of tapes.");
  }
  Rcpp::NumericVector values(points.nrow());
  for (int row = 0; row < points.nrow(); ++row) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[row]);
    liberation::set_objective_dynamic_input(*tape, subject_data[row]);
    if (points.ncol() != static_cast<int>(tape->domain_names.size())) {
      Rcpp::stop("An objective point has the wrong length.");
    }
    std::vector<double> point(static_cast<std::size_t>(points.ncol()));
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(row, column);
    }
    std::ostringstream messages;
    const std::vector<double> value = tape->fun.Forward(0, point, messages);
    liberation::require_unchanged_path(tape->fun, "objective collection");
    values[row] = value.empty() ? NA_REAL : value[0];
    if ((row + 1) % 256 == 0) Rcpp::checkUserInterrupt();
  }
  return values;
}

Rcpp::NumericMatrix r_api_liberation_objective_tape_collection_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  if (points.nrow() != tape_pointers.size() ||
      subject_data.size() != tape_pointers.size()) {
    Rcpp::stop("Objective point rows must match the number of tapes.");
  }
  if (!points.nrow()) return Rcpp::NumericMatrix(0, points.ncol());
  Rcpp::NumericMatrix gradients(points.nrow(), points.ncol());
  const std::vector<double> weight(1, 1.0);
  for (int row = 0; row < points.nrow(); ++row) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[row]);
    liberation::set_objective_dynamic_input(*tape, subject_data[row]);
    if (points.ncol() != static_cast<int>(tape->domain_names.size())) {
      Rcpp::stop("An objective point has the wrong length.");
    }
    std::vector<double> point(static_cast<std::size_t>(points.ncol()));
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(row, column);
    }
    std::ostringstream messages;
    tape->fun.Forward(0, point, messages);
    liberation::require_unchanged_path(tape->fun, "objective gradient collection");
    const std::vector<double> derivative = tape->fun.Reverse(1, weight);
    for (int column = 0; column < points.ncol(); ++column) {
      gradients(row, column) = derivative[static_cast<std::size_t>(column)];
    }
    if ((row + 1) % 256 == 0) Rcpp::checkUserInterrupt();
  }
  return gradients;
}

Rcpp::List r_api_liberation_objective_tape_collection_value_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  if (points.nrow() != tape_pointers.size() ||
      subject_data.size() != tape_pointers.size()) {
    Rcpp::stop("Objective point rows must match the number of tapes.");
  }
  Rcpp::NumericVector values(points.nrow());
  Rcpp::NumericMatrix gradients(points.nrow(), points.ncol());
  const std::vector<double> weight(1, 1.0);
  for (int row = 0; row < points.nrow(); ++row) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[row]);
    liberation::set_objective_dynamic_input(*tape, subject_data[row]);
    if (points.ncol() != static_cast<int>(tape->domain_names.size())) {
      Rcpp::stop("An objective point has the wrong length.");
    }
    std::vector<double> point(static_cast<std::size_t>(points.ncol()));
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(row, column);
    }
    std::ostringstream messages;
    const std::vector<double> value = tape->fun.Forward(0, point, messages);
    liberation::require_unchanged_path(
      tape->fun, "objective value-gradient collection");
    values[row] = value.empty() ? NA_REAL : value[0];
    const std::vector<double> derivative = tape->fun.Reverse(1, weight);
    liberation::require_unchanged_path(
      tape->fun, "objective value-gradient collection");
    for (int column = 0; column < points.ncol(); ++column) {
      gradients(row, column) = derivative[static_cast<std::size_t>(column)];
    }
    if ((row + 1) % 256 == 0) Rcpp::checkUserInterrupt();
  }
  return Rcpp::List::create(
    Rcpp::Named("value") = values,
    Rcpp::Named("gradient") = gradients
  );
}

Rcpp::NumericMatrix r_api_liberation_objective_tape_hessian_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& row_positions,
    const Rcpp::IntegerVector& column_positions) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  const std::size_t domain = tape->domain_names.size();
  if (point.size() != static_cast<R_xlen_t>(domain)) {
    Rcpp::stop("Objective tape point has the wrong length.");
  }
  auto positions = [domain](const Rcpp::IntegerVector& source) {
    std::vector<std::size_t> result;
    result.reserve(static_cast<std::size_t>(source.size()));
    for (int value : source) {
      if (value < 1 || static_cast<std::size_t>(value) > domain) {
        Rcpp::stop("Hessian position is outside the objective tape domain.");
      }
      result.push_back(static_cast<std::size_t>(value - 1));
    }
    return result;
  };
  const std::vector<std::size_t> rows = positions(row_positions);
  const std::vector<std::size_t> columns = positions(column_positions);
  Rcpp::NumericMatrix result(rows.size(), columns.size());
  std::vector<double> x = Rcpp::as<std::vector<double>>(point);
  std::ostringstream messages;
  tape->fun.Forward(0, x, messages);
  liberation::require_unchanged_path(tape->fun, "objective Hessian subset");
  const std::vector<double> weight(1, 1.0);
  std::vector<double> direction(domain, 0.0);
  for (std::size_t column = 0; column < columns.size(); ++column) {
    direction[columns[column]] = 1.0;
    tape->fun.Forward(1, direction, messages);
    direction[columns[column]] = 0.0;
    const std::vector<double> reverse = tape->fun.Reverse(2, weight);
    for (std::size_t row = 0; row < rows.size(); ++row) {
      result(static_cast<int>(row), static_cast<int>(column)) =
        reverse[rows[row] * 2U + 1U];
    }
  }
  return result;
}

Rcpp::List r_api_liberation_nested_population_gradient(
    const Rcpp::List& objective_tapes, const Rcpp::List& curvature_tapes,
    const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::IntegerVector& population_positions,
    const Rcpp::NumericMatrix& transform) {
  const int subjects = points.nrow();
  const int n_eta = eta_positions.size();
  const int n_population = population_positions.size();
  const int n_outer = transform.ncol();
  if (objective_tapes.size() != subjects || curvature_tapes.size() != subjects ||
      transform.nrow() != n_population) {
    Rcpp::stop("Nested-gradient batch dimensions are inconsistent.");
  }
  Rcpp::NumericMatrix subject_gradients(subjects, n_outer);
  Rcpp::NumericVector jitters(subjects);
  const std::vector<double> weight(1, 1.0);
  for (int subject = 0; subject < subjects; ++subject) {
    Rcpp::XPtr<liberation::ObjectiveTape> objective(objective_tapes[subject]);
    Rcpp::XPtr<liberation::ObjectiveTape> curvature(curvature_tapes[subject]);
    const std::size_t domain = objective->domain_names.size();
    if (points.ncol() != static_cast<int>(domain) ||
        curvature->domain_names.size() != domain) {
      Rcpp::stop("A nested-gradient objective point has the wrong length.");
    }
    std::vector<std::size_t> eta, population;
    for (int value : eta_positions) {
      if (value < 1 || static_cast<std::size_t>(value) > domain) {
        Rcpp::stop("ETA position is outside a nested-gradient tape domain.");
      }
      eta.push_back(static_cast<std::size_t>(value - 1));
    }
    for (int value : population_positions) {
      if (value < 1 || static_cast<std::size_t>(value) > domain) {
        Rcpp::stop("Population position is outside a nested-gradient tape domain.");
      }
      population.push_back(static_cast<std::size_t>(value - 1));
    }
    std::vector<double> point(domain);
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(subject, column);
    }
    std::ostringstream messages;
    objective->fun.Forward(0, point, messages);
    const std::vector<double> objective_derivative = objective->fun.Reverse(1, weight);
    Eigen::MatrixXd mixed(n_eta, n_eta + n_population);
    std::vector<double> direction(domain, 0.0);
    for (int column = 0; column < n_eta + n_population; ++column) {
      const std::size_t position = column < n_eta ?
        eta[static_cast<std::size_t>(column)] :
        population[static_cast<std::size_t>(column - n_eta)];
      direction[position] = 1.0;
      objective->fun.Forward(1, direction, messages);
      direction[position] = 0.0;
      const std::vector<double> reverse = objective->fun.Reverse(2, weight);
      for (int row = 0; row < n_eta; ++row) {
        mixed(row, column) = reverse[eta[static_cast<std::size_t>(row)] * 2U + 1U];
      }
    }
    Eigen::MatrixXd eta_hessian;
    if (n_eta) {
      eta_hessian = 0.5 *
        (mixed.leftCols(n_eta) + mixed.leftCols(n_eta).transpose()).eval();
    } else {
      eta_hessian = Eigen::MatrixXd::Zero(0, 0);
    }
    double jitter = 0.0;
    if (n_eta) {
      auto eigen = libertad::detail::self_adjoint_eigen(eta_hessian, false);
      if (eigen.info != Eigen::Success) {
        Rcpp::stop("Conditional ETA curvature eigen decomposition failed.");
      }
      const double largest = std::max(eigen.values.cwiseAbs().maxCoeff(), 1.0);
      jitter = std::max(0.0, largest * 1e-9 - eigen.values.minCoeff());
      if (jitter > largest * 1e-2) {
        Rcpp::stop("Conditional ETA curvature is not sufficiently positive definite.");
      }
      eta_hessian.diagonal().array() += jitter;
    }
    jitters[subject] = jitter;
    Eigen::MatrixXd mapped_transform(n_population, n_outer);
    for (int row = 0; row < n_population; ++row) {
      for (int column = 0; column < n_outer; ++column) {
        mapped_transform(row, column) = transform(row, column);
      }
    }
    Eigen::MatrixXd sensitivity;
    if (n_eta) {
      sensitivity = -eta_hessian.ldlt().solve(
        mixed.rightCols(n_population) * mapped_transform);
    } else {
      sensitivity = Eigen::MatrixXd::Zero(0, n_outer);
    }
    curvature->fun.Forward(0, point, messages);
    const std::vector<double> curvature_derivative = curvature->fun.Reverse(1, weight);
    for (int outer = 0; outer < n_outer; ++outer) {
      double derivative = 0.0;
      for (int native = 0; native < n_population; ++native) {
        const double chain = transform(native, outer);
        derivative += (objective_derivative[population[static_cast<std::size_t>(native)]] +
          curvature_derivative[population[static_cast<std::size_t>(native)]]) * chain;
      }
      for (int effect = 0; effect < n_eta; ++effect) {
        derivative += curvature_derivative[eta[static_cast<std::size_t>(effect)]] *
          sensitivity(effect, outer);
      }
      subject_gradients(subject, outer) = derivative;
    }
    if ((subject + 1) % 64 == 0) Rcpp::checkUserInterrupt();
  }
  Rcpp::NumericVector gradient(n_outer);
  for (int outer = 0; outer < n_outer; ++outer) {
    for (int subject = 0; subject < subjects; ++subject) {
      gradient[outer] += subject_gradients(subject, outer);
    }
  }
  return Rcpp::List::create(
    Rcpp::Named("gradient") = gradient,
    Rcpp::Named("subject_gradients") = subject_gradients,
    Rcpp::Named("eta_jitter") = jitters);
}

Rcpp::List r_api_liberation_objective_tape_eta_mode(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start, int maxit = 100,
    double tolerance = 1e-7, bool exact_hessian = true) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  if (point.size() != static_cast<R_xlen_t>(tape->domain_names.size())) {
    Rcpp::stop("Objective tape point has the wrong length.");
  }
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(eta_positions.size()));
  for (int value : eta_positions) {
    if (value < 1 || static_cast<std::size_t>(value) > tape->domain_names.size()) {
      Rcpp::stop("ETA position is outside the objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }
  return liberation::objective_eta_mode(
    *tape, Rcpp::as<std::vector<double>>(point), positions, start,
    maxit, tolerance, exact_hessian);
}

Rcpp::List r_api_liberation_objective_tape_eta_mode_prior(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start,
    const Rcpp::NumericVector& prior_mean,
    const Rcpp::NumericMatrix& base_precision_input,
    const Rcpp::NumericMatrix& prior_precision_input,
    int maxit = 100, double tolerance = 1e-7,
    bool exact_hessian = true) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(eta_positions.size()));
  for (int value : eta_positions) {
    if (value < 1 || value > static_cast<int>(tape->domain_names.size())) {
      Rcpp::stop("ETA position is outside the objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }
  const int dimension = eta_positions.size();
  if (prior_mean.size() != dimension ||
      base_precision_input.nrow() != dimension ||
      base_precision_input.ncol() != dimension ||
      prior_precision_input.nrow() != dimension ||
      prior_precision_input.ncol() != dimension) {
    Rcpp::stop("Custom ETA prior dimensions do not match the ETA vector.");
  }
  liberation::EtaPriorAdjustment adjustment;
  adjustment.mean = libertad::r_vector_map(prior_mean);
  adjustment.base_precision = libertad::r_matrix_map(base_precision_input);
  adjustment.prior_precision = libertad::r_matrix_map(prior_precision_input);
  if (!adjustment.mean.allFinite() || !adjustment.base_precision.allFinite() ||
      !adjustment.prior_precision.allFinite()) {
    Rcpp::stop("Custom ETA prior inputs must be finite.");
  }
  return liberation::objective_eta_mode(
    *tape, Rcpp::as<std::vector<double>>(point), positions, start,
    maxit, tolerance, exact_hessian, &adjustment);
}

Rcpp::List r_api_liberation_objective_tape_eta_modes(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& starts, int maxit = 100,
    double tolerance = 1e-7, bool exact_hessian = true,
    SEXP subject_data_input = R_NilValue,
    bool reuse_optimizer_state = false) {
  const Rcpp::List subject_data = Rf_isNull(subject_data_input) ?
    Rcpp::List() : Rcpp::as<Rcpp::List>(subject_data_input);
  if (points.nrow() != tape_pointers.size() || starts.nrow() != points.nrow() ||
      (subject_data.size() && subject_data.size() != tape_pointers.size())) {
    Rcpp::stop("ETA-mode rows must match the number of objective tapes.");
  }
  if (starts.ncol() != eta_positions.size()) {
    Rcpp::stop("ETA starting values have the wrong number of columns.");
  }
  Rcpp::List result(points.nrow());
  for (int row = 0; row < points.nrow(); ++row) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[row]);
    if (subject_data.size()) {
      liberation::set_objective_dynamic_input(*tape, subject_data[row]);
    }
    const std::size_t domain = tape->domain_names.size();
    if (points.ncol() != static_cast<int>(domain)) {
      Rcpp::stop("An ETA-mode objective point has the wrong length.");
    }
    std::vector<std::size_t> positions;
    positions.reserve(static_cast<std::size_t>(eta_positions.size()));
    for (int value : eta_positions) {
      if (value < 1 || static_cast<std::size_t>(value) > domain) {
        Rcpp::stop("ETA position is outside an objective tape domain.");
      }
      positions.push_back(static_cast<std::size_t>(value - 1));
    }
    Rcpp::NumericVector start(starts.ncol());
    std::vector<double> point(static_cast<std::size_t>(points.ncol()));
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(row, column);
    }
    for (int column = 0; column < starts.ncol(); ++column) {
      start[column] = starts(row, column);
    }
    result[row] = liberation::objective_eta_mode(
      *tape, std::move(point), positions, start, maxit, tolerance,
      exact_hessian, nullptr, reuse_optimizer_state);
    if ((row + 1) % 64 == 0) Rcpp::checkUserInterrupt();
  }
  return result;
}

Rcpp::List r_api_liberation_objective_tape_point_gradients(
    SEXP tape_pointer, const Rcpp::NumericMatrix& points) {
  Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointer);
  const std::size_t domain = tape->domain_names.size();
  if (points.ncol() != static_cast<int>(domain)) {
    Rcpp::stop("Objective sample points have the wrong number of columns.");
  }
  Rcpp::NumericVector values(points.nrow());
  Rcpp::NumericMatrix gradients(points.nrow(), points.ncol());
  const std::vector<double> weight(1, 1.0);
  std::ostringstream messages;
  for (int row = 0; row < points.nrow(); ++row) {
    std::vector<double> point(domain);
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(row, column);
    }
    const std::vector<double> value = tape->fun.Forward(0, point, messages);
    values[row] = value.empty() ? NA_REAL : value[0];
    const std::vector<double> derivative = tape->fun.Reverse(1, weight);
    for (int column = 0; column < points.ncol(); ++column) {
      gradients(row, column) = derivative[static_cast<std::size_t>(column)];
    }
    if ((row + 1) % 256 == 0) Rcpp::checkUserInterrupt();
  }
  gradients.attr("dimnames") = Rcpp::List::create(
    R_NilValue, Rcpp::wrap(tape->domain_names));
  return Rcpp::List::create(
    Rcpp::Named("value") = values,
    Rcpp::Named("gradient") = gradients);
}

Rcpp::List r_api_liberation_objective_tape_eta_metropolis(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& current_eta,
    const Rcpp::List& proposal_roots, const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale = 0.5,
    Rcpp::Nullable<Rcpp::NumericVector> current_values_input = R_NilValue) {
  const int subjects = points.nrow();
  const int dimension = eta_positions.size();
  if (subjects != tape_pointers.size() || current_eta.nrow() != subjects ||
      current_eta.ncol() != dimension || proposal_roots.size() != subjects ||
      mcmc_steps < 1 || normals.nrow() != subjects * mcmc_steps ||
      normals.ncol() != dimension || log_uniforms.size() != normals.nrow() ||
      !std::isfinite(step_scale) || step_scale <= 0.0) {
    Rcpp::stop("Batched ETA Metropolis inputs are inconsistent.");
  }
  const bool use_current_values = current_values_input.isNotNull();
  Rcpp::NumericVector supplied_values;
  if (use_current_values) {
    supplied_values = Rcpp::NumericVector(current_values_input);
    if (supplied_values.size() != subjects) {
      Rcpp::stop("Cached ETA objective values must contain one value per subject.");
    }
    for (double value : supplied_values) {
      if (!std::isfinite(value)) {
        Rcpp::stop("Cached ETA objective values must be finite.");
      }
    }
  }
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(dimension));
  for (int value : eta_positions) {
    if (value < 1 || value > points.ncol()) {
      Rcpp::stop("ETA position is outside a Metropolis objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }
  Rcpp::NumericMatrix eta = Rcpp::clone(current_eta);
  Rcpp::NumericVector values(subjects);
  int accepted = 0;
  int current_evaluations = 0;
  int current_cache_hits = 0;
  int candidate_evaluations = 0;
  std::ostringstream messages;
  for (int subject = 0; subject < subjects; ++subject) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[subject]);
    const std::size_t domain = tape->domain_names.size();
    if (points.ncol() != static_cast<int>(domain)) {
      Rcpp::stop("A batched Metropolis objective point has the wrong length.");
    }
    Rcpp::NumericMatrix root = proposal_roots[subject];
    if (root.nrow() != dimension || root.ncol() != dimension) {
      Rcpp::stop("A Metropolis proposal root has the wrong dimensions.");
    }
    std::vector<double> point(domain);
    for (int column = 0; column < points.ncol(); ++column) {
      point[static_cast<std::size_t>(column)] = points(subject, column);
    }
    for (int column = 0; column < dimension; ++column) {
      point[positions[static_cast<std::size_t>(column)]] = eta(subject, column);
    }
    liberation::EtaEvaluation current;
    if (use_current_values) {
      current.value = supplied_values[subject];
      current.finite = true;
      ++current_cache_hits;
    } else {
      current = liberation::objective_eta_evaluate(
        *tape, point, positions, false, &messages);
      ++current_evaluations;
    }
    if (!current.finite) Rcpp::stop("Current ETA objective is not finite.");
    std::vector<double> candidate_eta(static_cast<std::size_t>(dimension));
    for (int step = 0; step < mcmc_steps; ++step) {
      const int draw = subject * mcmc_steps + step;
      std::vector<double> candidate_point = point;
      for (int row = 0; row < dimension; ++row) {
        double increment = 0.0;
        for (int column = 0; column < dimension; ++column) {
          increment += root(row, column) * normals(draw, column);
        }
        candidate_eta[static_cast<std::size_t>(row)] =
          eta(subject, row) + step_scale * increment;
        candidate_point[positions[static_cast<std::size_t>(row)]] = candidate_eta[row];
      }
      liberation::EtaEvaluation candidate = liberation::objective_eta_evaluate(
        *tape, candidate_point, positions, false, &messages);
      ++candidate_evaluations;
      if (candidate.finite && log_uniforms[draw] <
          -0.5 * (candidate.value - current.value)) {
        for (int row = 0; row < dimension; ++row) {
          eta(subject, row) = candidate_eta[row];
        }
        point.swap(candidate_point);
        current = std::move(candidate);
        ++accepted;
      }
    }
    values[subject] = current.value;
    if ((subject + 1) % 64 == 0) Rcpp::checkUserInterrupt();
  }
  return Rcpp::List::create(
    Rcpp::Named("eta") = eta,
    Rcpp::Named("value") = values,
    Rcpp::Named("accepted") = accepted,
    Rcpp::Named("attempted") = subjects * mcmc_steps,
    Rcpp::Named("current_evaluations") = current_evaluations,
    Rcpp::Named("current_cache_hits") = current_cache_hits,
    Rcpp::Named("candidate_evaluations") = candidate_evaluations);
}

Rcpp::List r_api_liberation_objective_tape_importance_collection(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::List& eta_samples, const Rcpp::List& log_proposals,
    const Rcpp::List& log_measures, const Rcpp::List& measure_signs,
    bool gradient = true, SEXP subject_data_input = R_NilValue) {
  const int subjects = tape_pointers.size();
  const Rcpp::List subject_data = Rf_isNull(subject_data_input) ?
    Rcpp::List() : Rcpp::as<Rcpp::List>(subject_data_input);
  if (base_points.nrow() != subjects || eta_samples.size() != subjects ||
      log_proposals.size() != subjects || log_measures.size() != subjects ||
      measure_signs.size() != subjects ||
      (subject_data.size() && subject_data.size() != subjects)) {
    Rcpp::stop("Importance-collection inputs must have one entry per subject.");
  }
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(eta_positions.size()));
  for (int value : eta_positions) {
    if (value < 1 || value > base_points.ncol()) {
      Rcpp::stop("An ETA position is outside the objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }

  Rcpp::List states(subjects);
  Rcpp::NumericVector total_gradient(base_points.ncol());
  if (gradient && subjects > 0) {
    Rcpp::XPtr<liberation::ObjectiveTape> first_tape(tape_pointers[0]);
    total_gradient.attr("names") = Rcpp::wrap(first_tape->domain_names);
  }
  double total_value = 0.0;
  bool total_gradient_valid = gradient;
  const std::vector<double> reverse_weight(1U, 1.0);
  std::ostringstream messages;

  for (int subject = 0; subject < subjects; ++subject) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[subject]);
    if (subject_data.size()) {
      liberation::set_objective_dynamic_input(*tape, subject_data[subject]);
    }
    const std::size_t domain = tape->domain_names.size();
    if (base_points.ncol() != static_cast<int>(domain)) {
      Rcpp::stop("An importance base point has the wrong domain length.");
    }
    Rcpp::NumericMatrix samples(eta_samples[subject]);
    Rcpp::NumericVector log_proposal(log_proposals[subject]);
    Rcpp::NumericVector log_measure(log_measures[subject]);
    Rcpp::NumericVector signs(measure_signs[subject]);
    const int draws = samples.nrow();
    if (samples.ncol() != eta_positions.size() ||
        log_proposal.size() != draws || log_measure.size() != draws ||
        signs.size() != draws || draws < 1) {
      Rcpp::stop("Importance sample dimensions are inconsistent.");
    }
    std::vector<double> point(domain, 0.0);
    for (std::size_t column = 0; column < domain; ++column) {
      point[column] = base_points(subject, static_cast<int>(column));
    }
    std::vector<double> log_integrand(static_cast<std::size_t>(draws));
    std::vector<double> sample_gradient;
    if (gradient) sample_gradient.resize(
      static_cast<std::size_t>(draws) * domain, 0.0);
    double maximum = -std::numeric_limits<double>::infinity();
    for (int draw = 0; draw < draws; ++draw) {
      for (int effect = 0; effect < samples.ncol(); ++effect) {
        point[positions[static_cast<std::size_t>(effect)]] = samples(draw, effect);
      }
      const std::vector<double> value = tape->fun.Forward(0, point, messages);
      liberation::require_unchanged_path(
        tape->fun, "native importance objective");
      const double current = value.empty() ?
        std::numeric_limits<double>::infinity() : value[0];
      const double integrand = -0.5 * current - log_proposal[draw] +
        log_measure[draw];
      log_integrand[static_cast<std::size_t>(draw)] = integrand;
      if (std::isfinite(integrand) && std::isfinite(signs[draw]) &&
          signs[draw] != 0.0) {
        maximum = std::max(maximum, integrand);
      }
      if (gradient) {
        const std::vector<double> derivative =
          tape->fun.Reverse(1, reverse_weight);
        liberation::require_unchanged_path(
          tape->fun, "native importance gradient");
        for (std::size_t column = 0; column < domain; ++column) {
          sample_gradient[static_cast<std::size_t>(draw) * domain + column] =
            derivative[column];
        }
      }
    }

    double signed_total = 0.0;
    double absolute_total = 0.0;
    double squared_absolute = 0.0;
    std::vector<double> scaled(static_cast<std::size_t>(draws), 0.0);
    if (std::isfinite(maximum)) {
      for (int draw = 0; draw < draws; ++draw) {
        const double integrand = log_integrand[static_cast<std::size_t>(draw)];
        if (!std::isfinite(integrand) || !std::isfinite(signs[draw]) ||
            signs[draw] == 0.0) continue;
        const double current = signs[draw] * std::exp(integrand - maximum);
        scaled[static_cast<std::size_t>(draw)] = current;
        signed_total += current;
        absolute_total += std::abs(current);
      }
    }
    const bool valid = std::isfinite(signed_total) &&
      std::isfinite(absolute_total) && signed_total >
        std::numeric_limits<double>::epsilon() * std::max(1.0, absolute_total);
    if (!valid) {
      total_value = std::numeric_limits<double>::infinity();
      total_gradient_valid = false;
      states[subject] = Rcpp::List::create(
        Rcpp::Named("value") = R_PosInf,
        Rcpp::Named("native_gradient") = R_NilValue,
        Rcpp::Named("effective_sample_size") = 0.0,
        Rcpp::Named("cancellation_ratio") = 0.0,
        Rcpp::Named("quadrature_valid") = false);
      continue;
    }
    const double value = -2.0 * (maximum + std::log(signed_total));
    total_value += value;
    Rcpp::NumericVector native_gradient(domain);
    Rcpp::NumericVector posterior_weights(draws);
    for (int draw = 0; draw < draws; ++draw) {
      const double absolute_weight =
        std::abs(scaled[static_cast<std::size_t>(draw)]) / absolute_total;
      squared_absolute += absolute_weight * absolute_weight;
      if (!gradient) continue;
      const double normalized =
        scaled[static_cast<std::size_t>(draw)] / signed_total;
      posterior_weights[draw] = normalized;
      for (std::size_t column = 0; column < domain; ++column) {
        native_gradient[static_cast<R_xlen_t>(column)] += normalized *
          sample_gradient[static_cast<std::size_t>(draw) * domain + column];
      }
    }
    if (!gradient) {
      for (int draw = 0; draw < draws; ++draw) {
        posterior_weights[draw] =
          scaled[static_cast<std::size_t>(draw)] / signed_total;
      }
    }
    if (gradient) {
      for (std::size_t column = 0; column < domain; ++column) {
        total_gradient[static_cast<R_xlen_t>(column)] +=
          native_gradient[static_cast<R_xlen_t>(column)];
      }
      native_gradient.attr("names") = Rcpp::wrap(tape->domain_names);
    }
    states[subject] = Rcpp::List::create(
      Rcpp::Named("value") = value,
      Rcpp::Named("native_gradient") = gradient ?
        Rcpp::RObject(native_gradient) : Rcpp::RObject(R_NilValue),
      Rcpp::Named("weights") = posterior_weights,
      Rcpp::Named("effective_sample_size") =
        squared_absolute > 0.0 ? 1.0 / squared_absolute : 0.0,
      Rcpp::Named("cancellation_ratio") = signed_total / absolute_total,
      Rcpp::Named("quadrature_valid") = true);
    if ((subject + 1) % 32 == 0) Rcpp::checkUserInterrupt();
  }
  return Rcpp::List::create(
    Rcpp::Named("value") = total_value,
    Rcpp::Named("native_gradient") = total_gradient_valid ?
      Rcpp::RObject(total_gradient) : Rcpp::RObject(R_NilValue),
    Rcpp::Named("states") = states);
}

Rcpp::List r_api_liberation_objective_tape_eta_grid(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta_grid, bool gradient = false) {
  const int subjects = tape_pointers.size();
  const int supports = eta_grid.nrow();
  if (base_points.nrow() != subjects || supports < 1 ||
      eta_grid.ncol() != eta_positions.size()) {
    Rcpp::stop("ETA-grid dimensions are inconsistent.");
  }
  std::vector<std::size_t> positions;
  positions.reserve(static_cast<std::size_t>(eta_positions.size()));
  for (int value : eta_positions) {
    if (value < 1 || value > base_points.ncol()) {
      Rcpp::stop("An ETA position is outside the objective tape domain.");
    }
    positions.push_back(static_cast<std::size_t>(value - 1));
  }
  Rcpp::NumericMatrix values(subjects, supports);
  Rcpp::List gradients(gradient ? subjects : 0);
  const std::vector<double> reverse_weight(1U, 1.0);
  std::ostringstream messages;
  for (int subject = 0; subject < subjects; ++subject) {
    Rcpp::XPtr<liberation::ObjectiveTape> tape(tape_pointers[subject]);
    const std::size_t domain = tape->domain_names.size();
    if (base_points.ncol() != static_cast<int>(domain)) {
      Rcpp::stop("An ETA-grid base point has the wrong domain length.");
    }
    std::vector<double> point(domain, 0.0);
    for (std::size_t column = 0; column < domain; ++column) {
      point[column] = base_points(subject, static_cast<int>(column));
    }
    Rcpp::NumericMatrix subject_gradient;
    if (gradient) subject_gradient = Rcpp::NumericMatrix(supports, domain);
    for (int support = 0; support < supports; ++support) {
      for (int effect = 0; effect < eta_grid.ncol(); ++effect) {
        point[positions[static_cast<std::size_t>(effect)]] =
          eta_grid(support, effect);
      }
      const std::vector<double> value = tape->fun.Forward(0, point, messages);
      values(subject, support) = value.empty() ? R_PosInf : value[0];
      if (gradient) {
        const std::vector<double> derivative =
          tape->fun.Reverse(1, reverse_weight);
        for (std::size_t column = 0; column < domain; ++column) {
          subject_gradient(support, static_cast<int>(column)) =
            derivative[column];
        }
      }
    }
    if (gradient) {
      Rcpp::colnames(subject_gradient) = Rcpp::wrap(tape->domain_names);
      gradients[subject] = subject_gradient;
    }
    if ((subject + 1) % 32 == 0) Rcpp::checkUserInterrupt();
  }
  return Rcpp::List::create(
    Rcpp::Named("value") = values,
    Rcpp::Named("gradient") = gradient ?
      Rcpp::RObject(gradients) : Rcpp::RObject(R_NilValue));
}
