// R adapter implementation fragment included inside namespace liberation by
// pk_engine.cpp after native services. No include guard/namespace by design.
// data input conversion, validation and result projection. Exported wrappers
// stay thin and stable; numerical kernels retain their existing operation order.


void liberation_mu_fill_row(
    const liberation::NativeMuProgram& program,
    const liberation::EventDataView& data,
    const Rcpp::NumericVector& theta, Rcpp::NumericMatrix& result,
    int subject) {
  const std::vector<double> values =
    liberation::evaluate_mu_program(program, data, theta);
  for (std::size_t output = 0; output < values.size(); ++output) {
    const int eta = program.eta[output];
    if (eta < 0 || eta >= result.ncol()) {
      Rcpp::stop("A compiled MU ETA destination exceeds the expanded ETA dimension.");
    }
    result(subject, eta) = values[output];
  }
}

Rcpp::NumericMatrix liberation_mu_evaluate_source(
    const liberation::NativeMuProgram& program, SEXP subject_source,
    const Rcpp::NumericVector& theta, int n_eta) {
  if (n_eta < 0) Rcpp::stop("The MU ETA dimension cannot be negative.");
  if (Rf_inherits(subject_source, "liberation_subject_store_ptr")) {
    Rcpp::XPtr<liberation::NativeSubjectStore> store(subject_source);
    Rcpp::NumericMatrix result(
      static_cast<int>(store->starts.size()), n_eta);
    for (int subject = 0; subject < result.nrow(); ++subject) {
      liberation_mu_fill_row(
        program, store->view(subject), theta, result, subject);
    }
    return result;
  }
  if (TYPEOF(subject_source) != VECSXP) {
    Rcpp::stop("MU evaluation requires a native subject store or subject-data list.");
  }
  Rcpp::List subjects(subject_source);
  Rcpp::NumericMatrix result(subjects.size(), n_eta);
  for (R_xlen_t subject = 0; subject < subjects.size(); ++subject) {
    liberation_mu_fill_row(
      program, liberation::event_data_view(subjects[subject]), theta,
      result, static_cast<int>(subject));
  }
  return result;
}

double liberation_mu_inverse_link(double beta, const std::string& link) {
  if (link == "identity") return beta;
  if (link == "log") return std::exp(beta);
  Rcpp::stop("Unsupported native MU link: " + link + ".");
  return beta;
}


SEXP r_api_liberation_subject_store_create(
    const Rcpp::DataFrame& data, const Rcpp::IntegerVector& starts,
    const Rcpp::IntegerVector& lengths) {
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::NativeSubjectStore> pointer(
    new liberation::NativeSubjectStore(data, starts, lengths), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_subject_store_ptr", "externalptr");
  return pointer;
}

std::string r_api_liberation_subject_view_signature(
    SEXP data_input, const Rcpp::CharacterVector& ignored_columns,
    bool include_fo_layout = false) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  std::unordered_map<std::string, bool> ignored;
  for (R_xlen_t index = 0; index < ignored_columns.size(); ++index) {
    ignored[Rcpp::as<std::string>(ignored_columns[index])] = true;
  }
  return liberation::event_data_signature(data, ignored, include_fo_layout);
}

Rcpp::List r_api_liberation_subject_view_project(
    SEXP data_input, const Rcpp::CharacterVector& columns,
    bool observed_only = false, bool first_only = false) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  std::vector<int> rows;
  rows.reserve(static_cast<std::size_t>(data.nrows()));
  for (int row = 0; row < data.nrows(); ++row) {
    if (observed_only && !(
        liberation::data_value(data, "EVID", row) == 0.0 &&
        liberation::data_value(data, "MDV", row) == 0.0 &&
        std::isfinite(liberation::data_value(data, "DV", row)))) continue;
    rows.push_back(row);
    if (first_only) break;
  }
  Rcpp::List result(columns.size());
  Rcpp::CharacterVector names(columns.size());
  for (R_xlen_t column = 0; column < columns.size(); ++column) {
    const std::string name = Rcpp::as<std::string>(columns[column]);
    names[column] = name;
    if (!data.containsElementNamed(name.c_str())) {
      result[column] = R_NilValue;
      continue;
    }
    Rcpp::NumericVector values(rows.size());
    for (std::size_t row = 0; row < rows.size(); ++row) {
      values[static_cast<R_xlen_t>(row)] =
        liberation::data_value(data, name, rows[row]);
    }
    result[column] = values;
  }
  result.attr("names") = names;
  result.attr("rows") = Rcpp::wrap(rows);
  result.attr("source") = "native-subject-view-projection";
  return result;
}

Rcpp::NumericMatrix r_api_liberation_subject_effect_covariance(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& omega, int expanded_dimension) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  std::vector<double> values(omega.begin(), omega.end());
  const liberation::MatrixT<double> base =
    liberation::omega_matrix_t<double>(*engine, values);
  const liberation::MatrixT<double> expanded =
    liberation::expanded_omega_t<double>(
      *engine, data, base, expanded_dimension);
  return libertad::eigen_matrix_to_r(expanded);
}

int r_api_liberation_subject_observation_count(SEXP data_input) {
  const liberation::EventDataView data = liberation::event_data_view(data_input);
  int observations = 0;
  for (int row = 0; row < data.nrows(); ++row) {
    if (liberation::data_value(data, "EVID", row) == 0.0 &&
        liberation::data_value(data, "MDV", row) == 0.0 &&
        std::isfinite(liberation::data_value(data, "DV", row))) {
      ++observations;
    }
  }
  return observations;
}

Rcpp::IntegerVector r_api_liberation_subject_observation_counts(SEXP subject_source) {
  auto count_view = [](const liberation::EventDataView& data) {
    int observations = 0;
    for (int row = 0; row < data.nrows(); ++row) {
      if (liberation::data_value(data, "EVID", row) == 0.0 &&
          liberation::data_value(data, "MDV", row) == 0.0 &&
          std::isfinite(liberation::data_value(data, "DV", row))) {
        ++observations;
      }
    }
    return observations;
  };
  if (Rf_inherits(subject_source, "liberation_subject_store_ptr")) {
    Rcpp::XPtr<liberation::NativeSubjectStore> store(subject_source);
    Rcpp::IntegerVector result(store->starts.size());
    for (R_xlen_t subject = 0; subject < result.size(); ++subject) {
      result[subject] = count_view(store->view(static_cast<int>(subject)));
    }
    return result;
  }
  if (TYPEOF(subject_source) != VECSXP) {
    Rcpp::stop(
      "Observation counting requires a native subject store or subject-data list.");
  }
  Rcpp::List subjects(subject_source);
  Rcpp::IntegerVector result(subjects.size());
  for (R_xlen_t subject = 0; subject < subjects.size(); ++subject) {
    result[subject] = count_view(
      liberation::event_data_view(subjects[subject]));
  }
  return result;
}

Rcpp::NumericMatrix r_api_liberation_mvn_draws(
    const Rcpp::NumericVector& mean_input,
    const Rcpp::NumericMatrix& covariance_input, int draws) {
  if (draws < 1 || covariance_input.nrow() != mean_input.size() ||
      covariance_input.ncol() != mean_input.size()) {
    Rcpp::stop("Multivariate-normal draw dimensions are invalid.");
  }
  const Eigen::VectorXd mean = libertad::r_vector_map(mean_input);
  const Eigen::MatrixXd covariance_source =
    libertad::r_matrix_map(covariance_input);
  const Eigen::MatrixXd covariance = 0.5 * (
    covariance_source + covariance_source.transpose()).eval();
  Eigen::SelfAdjointEigenSolver<Eigen::MatrixXd> solver(covariance);
  if (solver.info() != Eigen::Success || !mean.allFinite() ||
      !covariance.allFinite()) {
    Rcpp::stop("ETA covariance eigendecomposition failed.");
  }
  Eigen::VectorXd values = solver.eigenvalues();
  const double scale = std::max(1.0, values.cwiseAbs().maxCoeff());
  if (values.minCoeff() < -std::sqrt(std::numeric_limits<double>::epsilon()) * scale) {
    Rcpp::stop("ETA covariance is not positive semidefinite.");
  }
  values = values.cwiseMax(0.0).cwiseSqrt();
  const Eigen::MatrixXd root = solver.eigenvectors() * values.asDiagonal();
  Rcpp::NumericMatrix output(draws, mean.size());
  Eigen::Map<Eigen::MatrixXd> result(output.begin(), draws, mean.size());
  for (int row = 0; row < draws; ++row) {
    Eigen::VectorXd normal(mean.size());
    for (Eigen::Index column = 0; column < mean.size(); ++column) {
      normal[column] = R::rnorm(0.0, 1.0);
    }
    result.row(row) = (mean + root * normal).transpose();
  }
  return output;
}

Rcpp::NumericMatrix r_api_liberation_eta_draw_pool(
    const Rcpp::NumericMatrix& root_input, int subjects, int replicates) {
  if (subjects < 1 || replicates < 1 ||
      root_input.nrow() != root_input.ncol()) {
    Rcpp::stop("ETA draw-pool dimensions are invalid.");
  }
  const Eigen::MatrixXd root = libertad::r_matrix_map(root_input);
  const int effects = root.rows();
  Rcpp::NumericMatrix output(subjects * replicates, effects);
  Eigen::Map<Eigen::MatrixXd> result(
    output.begin(), subjects * replicates, effects);
  Eigen::MatrixXd normal(subjects, effects);
  for (int replicate = 0; replicate < replicates; ++replicate) {
    for (int effect = 0; effect < effects; ++effect) {
      for (int subject = 0; subject < subjects; ++subject) {
        normal(subject, effect) = R::rnorm(0.0, 1.0);
      }
    }
    result.middleRows(replicate * subjects, subjects).noalias() =
      normal * root.transpose();
  }
  return output;
}

Rcpp::List r_api_liberation_expand_addl_layout(
    const Rcpp::NumericVector& time, const Rcpp::IntegerVector& evid,
    const Rcpp::NumericVector& amount, const Rcpp::NumericVector& interval,
    const Rcpp::IntegerVector& addl,
    const Rcpp::IntegerVector& source_row) {
  const R_xlen_t rows = time.size();
  if (evid.size() != rows || amount.size() != rows || interval.size() != rows ||
      addl.size() != rows || source_row.size() != rows) {
    Rcpp::stop("ADDL expansion columns have inconsistent lengths.");
  }
  std::size_t output_rows = static_cast<std::size_t>(rows);
  for (R_xlen_t row = 0; row < rows; ++row) {
    const int count = addl[row];
    if (count == NA_INTEGER || count < 0) {
      Rcpp::stop("ADDL must be a non-negative integer at row " +
        std::to_string(row + 1) + ".");
    }
    if (count && (!std::isfinite(interval[row]) || interval[row] <= 0.0)) {
      Rcpp::stop("ADDL > 0 requires II > 0 at row " +
        std::to_string(row + 1) + ".");
    }
    if (count && (!((evid[row] == 1) || (evid[row] == 4)) || amount[row] <= 0.0)) {
      Rcpp::stop("ADDL is only valid on positive dosing records at row " +
        std::to_string(row + 1) + ".");
    }
    output_rows += static_cast<std::size_t>(count);
  }
  Rcpp::IntegerVector source(output_rows), generated_source(output_rows),
    priority(output_rows);
  Rcpp::LogicalVector generated(output_rows);
  Rcpp::NumericVector expanded_time(output_rows);
  std::size_t position = 0;
  for (R_xlen_t row = 0; row < rows; ++row) {
    source[position] = row + 1;
    expanded_time[position] = time[row];
    generated[position] = false;
    generated_source[position] = source_row[row];
    priority[position] = 0;
    ++position;
    for (int repeat = 1; repeat <= addl[row]; ++repeat) {
      source[position] = row + 1;
      expanded_time[position] = time[row] + repeat * interval[row];
      generated[position] = true;
      generated_source[position] = source_row[row];
      priority[position] = -1;
      ++position;
    }
  }
  return Rcpp::List::create(
    Rcpp::Named("source") = source,
    Rcpp::Named("time") = expanded_time,
    Rcpp::Named("generated") = generated,
    Rcpp::Named("source_row") = generated_source,
    Rcpp::Named("sort_priority") = priority);
}

Rcpp::IntegerVector r_api_liberation_event_order(
    const Rcpp::IntegerVector& id, const Rcpp::NumericVector& time,
    const Rcpp::IntegerVector& priority,
    const Rcpp::IntegerVector& source_row) {
  const R_xlen_t rows = id.size();
  if (time.size() != rows || priority.size() != rows ||
      source_row.size() != rows) {
    Rcpp::stop("Event-order columns have inconsistent lengths.");
  }
  std::vector<int> order(static_cast<std::size_t>(rows));
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int left, int right) {
    if (id[left] != id[right]) return id[left] < id[right];
    if (time[left] != time[right]) return time[left] < time[right];
    if (priority[left] != priority[right]) return priority[left] < priority[right];
    return source_row[left] < source_row[right];
  });
  Rcpp::IntegerVector result(rows);
  for (R_xlen_t row = 0; row < rows; ++row) result[row] = order[row] + 1;
  return result;
}

SEXP r_api_liberation_mu_program_create(
    const Rcpp::List& ir, const Rcpp::IntegerVector& eta) {
  Rcpp::XPtr<liberation::NativeMuProgram> pointer(
    new liberation::NativeMuProgram(ir, eta), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_mu_program_ptr", "externalptr");
  return pointer;
}

Rcpp::NumericMatrix r_api_liberation_mu_program_eval(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta, int n_eta) {
  Rcpp::XPtr<liberation::NativeMuProgram> program(program_pointer);
  return liberation_mu_evaluate_source(*program, subject_source, theta, n_eta);
}

Rcpp::List r_api_liberation_mu_affine_design(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta,
    const Rcpp::IntegerVector& theta_indices,
    const Rcpp::CharacterVector& links, int n_eta) {
  if (theta_indices.size() != links.size()) {
    Rcpp::stop("MU THETA indices and links must have equal length.");
  }
  Rcpp::XPtr<liberation::NativeMuProgram> program(program_pointer);
  Rcpp::NumericVector baseline_theta = Rcpp::clone(theta);
  for (R_xlen_t column = 0; column < theta_indices.size(); ++column) {
    const int index = theta_indices[column] - 1;
    if (index < 0 || index >= baseline_theta.size()) {
      Rcpp::stop("A MU design THETA index exceeds supplied values.");
    }
    baseline_theta[index] = liberation_mu_inverse_link(
      0.0, Rcpp::as<std::string>(links[column]));
  }
  Rcpp::NumericMatrix offset = liberation_mu_evaluate_source(
    *program, subject_source, baseline_theta, n_eta);
  Rcpp::List design(theta_indices.size());
  for (R_xlen_t column = 0; column < theta_indices.size(); ++column) {
    Rcpp::NumericVector basis_theta = Rcpp::clone(baseline_theta);
    const int index = theta_indices[column] - 1;
    basis_theta[index] = liberation_mu_inverse_link(
      1.0, Rcpp::as<std::string>(links[column]));
    Rcpp::NumericMatrix basis = liberation_mu_evaluate_source(
      *program, subject_source, basis_theta, n_eta);
    Rcpp::NumericMatrix current(basis.nrow(), basis.ncol());
    for (R_xlen_t value = 0; value < basis.size(); ++value) {
      current[value] = basis[value] - offset[value];
    }
    design[column] = current;
  }
  return Rcpp::List::create(
    Rcpp::Named("offset") = offset,
    Rcpp::Named("design_columns") = design,
    Rcpp::Named("backend") = "cpp-native-row-view");
}
