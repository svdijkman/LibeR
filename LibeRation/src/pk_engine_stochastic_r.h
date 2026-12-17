// R adapter implementation fragment included inside namespace liberation by
// pk_engine.cpp after native services. No include guard/namespace by design.
// stochastic input conversion, validation and result projection. Exported wrappers
// stay thin and stable; numerical kernels retain their existing operation order.

SEXP r_api_liberation_stochastic_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data, int n_theta, int n_eta, int n_sigma,
    int n_omega, bool use_ode, const Rcpp::NumericVector& initial_theta,
    const Rcpp::NumericVector& initial_sigma,
    const Rcpp::NumericVector& initial_omega, double guard_radius,
    bool fused_values, int native_threads) {
  auto context = std::make_unique<liberation::StochasticEtaCollection>(
    engine_pointer, tape_pointers, subject_data, n_theta, n_eta, n_sigma,
    n_omega, use_ode, initial_theta, initial_sigma, initial_omega,
    guard_radius, fused_values, native_threads);
  Rcpp::XPtr<liberation::StochasticEtaCollection> pointer(
    context.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_stochastic_eta_context_ptr", "externalptr");
  return pointer;
}

Rcpp::NumericVector r_api_liberation_stochastic_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return context->evaluate(theta, eta, sigma, omega);
}

Rcpp::List r_api_liberation_stochastic_eta_context_laplace_proposal(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& starts, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, int maxit, double tolerance) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return context->laplace_proposal(
    theta, starts, sigma, omega, maxit, tolerance);
}

Rcpp::List r_api_liberation_stochastic_eta_context_random_walk(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, const Rcpp::List& proposal_roots,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale,
    Rcpp::Nullable<Rcpp::NumericVector> current_values = R_NilValue) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return context->random_walk(
    theta, eta, sigma, omega, proposal_roots, normals, log_uniforms,
    mcmc_steps, step_scale, current_values);
}

Rcpp::List r_api_liberation_stochastic_eta_context_independence(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::NumericMatrix& proposal_modes,
    const Rcpp::List& proposal_roots,
    const Rcpp::List& proposal_precisions,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    Rcpp::Nullable<Rcpp::NumericVector> current_values = R_NilValue,
    double proposal_df = 1e300,
    Rcpp::Nullable<Rcpp::NumericVector> proposal_scales = R_NilValue) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return context->laplace_independence(
    theta, eta, sigma, omega, proposal_modes, proposal_roots,
    proposal_precisions, normals, log_uniforms, mcmc_steps, current_values,
    proposal_df >= 1e250 ? R_PosInf : proposal_df, proposal_scales);
}

Rcpp::List r_api_liberation_stochastic_eta_context_bayes(
    SEXP context_pointer, const Rcpp::List& map_config,
    int n_burn, int n_sample, int n_thin, double step_scale,
    double eta_step, bool adapt, const std::string& outer_kernel,
    int adaptive_start, int adaptive_interval, double target_acceptance,
    double delayed_rejection_scale,
    const std::string& eta_kernel, int eta_refresh, int eta_maxit,
    double eta_tolerance, double eta_df, double eta_rescue_probability,
    double eta_parameter_refresh, double eta_low_acceptance,
    bool gibbs_omega) {
  Rcpp::RNGScope scope;
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return context->bayes_sample(
    map_config, n_burn, n_sample, n_thin, step_scale, eta_step, adapt,
    outer_kernel, adaptive_start, adaptive_interval, target_acceptance,
    delayed_rejection_scale,
    eta_kernel, eta_refresh, eta_maxit, eta_tolerance,
    eta_df, eta_rescue_probability, eta_parameter_refresh,
    eta_low_acceptance, gibbs_omega);
}

SEXP r_api_liberation_gq_context_create(
    SEXP stochastic_context_pointer, const Rcpp::List& map_config,
    const Rcpp::NumericMatrix& nodes,
    const Rcpp::NumericVector& log_measure,
    const Rcpp::NumericVector& measure_sign, bool adaptive,
    int eta_maxit, double tolerance) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> stochastic(
    stochastic_context_pointer);
  auto context = std::make_unique<liberation::NativeGqCoordinator>(
    stochastic.get(), stochastic_context_pointer, map_config, nodes,
    log_measure, measure_sign, adaptive, eta_maxit, tolerance);
  Rcpp::XPtr<liberation::NativeGqCoordinator> pointer(context.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_gq_context_ptr", "externalptr");
  return pointer;
}

Rcpp::List r_api_liberation_gq_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& encoded,
    bool gradient = true) {
  Rcpp::XPtr<liberation::NativeGqCoordinator> context(context_pointer);
  return context->evaluate(encoded, gradient);
}

Rcpp::List r_api_liberation_gq_context_optimize(
    SEXP context_pointer, int maxit, int trace = 0,
    bool exact_refinement = true) {
  Rcpp::XPtr<liberation::NativeGqCoordinator> context(context_pointer);
  return context->optimize(maxit, trace, exact_refinement);
}

// Opt-in diagnostic only. These CppAD counters cover this library's allocator,
// including other contexts. Read worker slots only between synchronous calls.
template <class Context>
Rcpp::List subject_execution_telemetry(const Context& context) {
  Rcpp::List result = context.telemetry();
  SEXP option = Rf_GetOption1(Rf_install("LibeRation.profile_tape_roots"));
  if (TYPEOF(option) != LGLSXP || Rf_xlength(option) != 1 ||
      LOGICAL_ELT(option, 0) != TRUE) return result;
  if (cppad_subject_in_parallel() || cppad_subject_thread_num() != 0U) {
    throw std::logic_error("Tape profiling requires an idle subject pool.");
  }
  Rcpp::List profile = context.tape_profile();
  std::size_t in_use = 0U, cached = 0U;
  for (std::size_t slot = 0; slot < CPPAD_MAX_NUM_THREADS; ++slot) {
    in_use += CppAD::thread_alloc::inuse(slot);
    cached += CppAD::thread_alloc::available(slot);
  }
  profile["cppad_inuse_bytes"] = static_cast<double>(in_use);
  profile["cppad_cached_bytes"] = static_cast<double>(cached);
  result["tape_profile"] = profile;
  return result;
}

Rcpp::List r_api_liberation_stochastic_eta_context_telemetry(SEXP context_pointer) {
  Rcpp::XPtr<liberation::StochasticEtaCollection> context(context_pointer);
  return subject_execution_telemetry(*context);
}

SEXP r_api_liberation_saem_fixed_eta_context_create(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    int n_theta, int n_sigma, int n_omega) {
  auto context = std::make_unique<liberation::SaemFixedEtaCollection>(
    tape_pointers, eta, n_theta, n_sigma, n_omega);
  Rcpp::XPtr<liberation::SaemFixedEtaCollection> pointer(
    context.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_saem_fixed_eta_context_ptr", "externalptr");
  return pointer;
}

Rcpp::List r_api_liberation_saem_fixed_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  Rcpp::XPtr<liberation::SaemFixedEtaCollection> context(context_pointer);
  return context->evaluate(theta, sigma, omega);
}

Rcpp::List r_api_liberation_saem_fixed_eta_context_eval_aggregate(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  Rcpp::XPtr<liberation::SaemFixedEtaCollection> context(context_pointer);
  return context->evaluate_aggregate(theta, sigma, omega);
}

SEXP r_api_liberation_weighted_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data,
    int n_theta, int n_eta, int n_sigma, int n_omega,
    bool use_ode = false, bool reduced_population_tape = false,
    int native_threads = 1, int ode_support_tape_limit = 4096) {
  auto context = std::make_unique<liberation::WeightedEtaCollection>(
    engine_pointer, tape_pointers, subject_data, n_theta, n_eta, n_sigma,
    n_omega, use_ode, reduced_population_tape, native_threads,
    ode_support_tape_limit);
  Rcpp::XPtr<liberation::WeightedEtaCollection> pointer(
    context.release(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(
    "liberation_weighted_eta_context_ptr", "externalptr");
  return pointer;
}

void r_api_liberation_weighted_eta_context_set(
    SEXP context_pointer, const Rcpp::List& eta,
    const Rcpp::List& weights) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  context->set_grids(eta, weights);
}

Rcpp::List r_api_liberation_weighted_eta_context_set_importance(
    SEXP context_pointer,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::List& eta,
    const Rcpp::List& log_proposal) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->set_importance(
    theta, sigma, omega, eta, log_proposal);
}

void r_api_liberation_weighted_eta_context_update(
    SEXP context_pointer, const Rcpp::NumericMatrix& eta, double gamma,
    int max_support = 0, double prune_tolerance = 0.0) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  context->update_common(eta, gamma, max_support, prune_tolerance);
}

Rcpp::List r_api_liberation_weighted_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->evaluate_aggregate(theta, sigma, omega);
}

Rcpp::NumericMatrix r_api_liberation_weighted_eta_context_mean(
    SEXP context_pointer) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->mean_eta();
}

Rcpp::NumericVector r_api_liberation_weighted_eta_context_weights(
    SEXP context_pointer) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->common_weights();
}

void r_api_liberation_weighted_eta_context_recenter(
    SEXP context_pointer, const Rcpp::NumericMatrix& adjustment) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  context->recenter(adjustment);
}

Rcpp::NumericVector r_api_liberation_weighted_eta_context_omega(
    SEXP context_pointer, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->omega_sufficient(
    n_eta_base, iov, omega_rows, omega_cols);
}

Rcpp::NumericVector r_api_liberation_weighted_eta_context_sigma(
    SEXP context_pointer, SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return context->sigma_expectation(engine_pointer, data, theta, sigma);
}

Rcpp::List r_api_liberation_weighted_eta_context_telemetry(SEXP context_pointer) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> context(context_pointer);
  return subject_execution_telemetry(*context);
}

// Keep the external pointer rooted throughout optimization (including ODE
// recording) and result allocation. A raw SEXP alone cannot prevent R from
// finalizing the L-BFGS history while the native M-step still uses it.
static Rcpp::XPtr<SaemLbfgsState> saem_optimizer_state(SEXP existing) {
  constexpr const char* state_class = "liberation_saem_lbfgs_state_ptr";
  if (!Rf_isNull(existing)) {
    if (TYPEOF(existing) != EXTPTRSXP || !Rf_inherits(existing, state_class) ||
        !R_ExternalPtrAddr(existing)) {
      throw std::invalid_argument("Invalid or expired native SAEM optimizer state.");
    }
    return Rcpp::XPtr<SaemLbfgsState>(existing);
  }
  Rcpp::XPtr<SaemLbfgsState> pointer(new SaemLbfgsState(), true);
  pointer.attr("class") = Rcpp::CharacterVector::create(state_class, "externalptr");
  return pointer;
}

Rcpp::List r_api_liberation_saem_mstep(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit = 20, double tolerance = 1e-6, int trace = 0,
    SEXP optimizer_state = R_NilValue) {
  liberation::SaemFixedEtaObjective objective(
    tape_pointers, eta, theta, sigma, omega, theta_free, sigma_free,
    prior_config);
  auto state = saem_optimizer_state(optimizer_state);
  Rcpp::List result = liberation::optimize_saem_fixed_eta(
    objective, lower, upper, maxit, tolerance, trace, *state);
  result["optimizer_state"] = state;
  return result;
}

Rcpp::List r_api_liberation_saem_weighted_mstep(
    SEXP weighted_context,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit = 20, double tolerance = 1e-6, int trace = 0,
    SEXP optimizer_state = R_NilValue) {
  Rcpp::XPtr<liberation::WeightedEtaCollection> weighted(weighted_context);
  liberation::SaemFixedEtaObjective objective(
    *weighted, theta, sigma, omega, theta_free, sigma_free, prior_config);
  auto state = saem_optimizer_state(optimizer_state);
  Rcpp::List result = liberation::optimize_saem_fixed_eta(
    objective, lower, upper, maxit, tolerance, trace, *state);
  result["optimizer_state"] = state;
  result["backend"] = "native-cpp-weighted-eta-lbfgs";
  return result;
}

Rcpp::NumericVector r_api_liberation_saem_omega_sufficient(
    const Rcpp::NumericMatrix& eta, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols) {
  if (eta.nrow() < 1 || n_eta_base < 1 || iov < 0 || iov > n_eta_base ||
      omega_rows.size() != omega_cols.size()) {
    Rcpp::stop("Native SAEM OMEGA sufficient-statistic inputs are invalid.");
  }
  const int between = n_eta_base - iov;
  const int occasions = iov ? (eta.ncol() - between) / iov : 0;
  if ((!iov && eta.ncol() != n_eta_base) ||
      (iov && (eta.ncol() < between ||
               (eta.ncol() - between) % iov != 0 || occasions < 1))) {
    Rcpp::stop("Native SAEM ETA columns do not match the IOV layout.");
  }
  liberation::Matrix covariance = liberation::Matrix::Zero(
    n_eta_base, n_eta_base);
  if (!iov) {
    for (int subject = 0; subject < eta.nrow(); ++subject) {
      for (int row = 0; row < n_eta_base; ++row) {
        for (int column = 0; column < n_eta_base; ++column) {
          covariance(row, column) += eta(subject, row) * eta(subject, column);
        }
      }
    }
    covariance /= static_cast<double>(eta.nrow());
  } else {
    if (between) {
      for (int subject = 0; subject < eta.nrow(); ++subject) {
        for (int row = 0; row < between; ++row) {
          for (int column = 0; column < between; ++column) {
            covariance(row, column) += eta(subject, row) * eta(subject, column);
          }
        }
      }
      covariance.topLeftCorner(between, between) /=
        static_cast<double>(eta.nrow());
    }
    const double denominator = static_cast<double>(eta.nrow() * occasions);
    for (int subject = 0; subject < eta.nrow(); ++subject) {
      for (int occasion = 0; occasion < occasions; ++occasion) {
        const int offset = between + occasion * iov;
        for (int row = 0; row < iov; ++row) {
          for (int column = 0; column < iov; ++column) {
            covariance(between + row, between + column) +=
              eta(subject, offset + row) * eta(subject, offset + column);
          }
        }
      }
    }
    covariance.bottomRightCorner(iov, iov) /= denominator;
  }
  covariance.diagonal().array() += 1e-8;
  Rcpp::NumericVector result(omega_rows.size());
  for (R_xlen_t entry = 0; entry < omega_rows.size(); ++entry) {
    const int row = omega_rows[entry] - 1;
    const int column = omega_cols[entry] - 1;
    if (row < 0 || column < 0 || row >= n_eta_base || column >= n_eta_base) {
      Rcpp::stop("An OMEGA sufficient-statistic coordinate is invalid.");
    }
    result[entry] = covariance(row, column);
  }
  return result;
}

Rcpp::List r_api_liberation_its_gaussian_covariance(
    SEXP engine_pointer, const Rcpp::List& prediction_tapes,
    const Rcpp::List& subject_data, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& modes, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  const int subjects = prediction_tapes.size();
  const int n_eta = modes.ncol();
  if (subjects < 1 || subject_data.size() != subjects ||
      modes.nrow() != subjects || n_eta < 1 || sigma.size() < 1 ||
      omega.size() != static_cast<R_xlen_t>(engine->omega_rows.size())) {
    Rcpp::stop("Native ITS Gaussian covariance inputs are inconsistent.");
  }
  if (engine->error_type != "additive" &&
      engine->error_type != "proportional" &&
      engine->error_type != "combined" &&
      engine->error_type != "exponential" &&
      engine->error_type != "power") {
    Rcpp::stop("Native ITS covariance requires a Gaussian residual model.");
  }
  const std::vector<double> sigma_native =
    Rcpp::as<std::vector<double>>(sigma);
  const liberation::Matrix base_omega =
    liberation::omega_matrix_t<double>(
      *engine, Rcpp::as<std::vector<double>>(omega));
  Rcpp::List covariance(subjects);
  Rcpp::NumericVector jitters(subjects);
  std::ostringstream messages;
  for (int subject = 0; subject < subjects; ++subject) {
    const liberation::EventDataView data =
      liberation::event_data_view(subject_data[subject]);
    liberation::require_materialized_addl(data);
    Rcpp::XPtr<liberation::PredictionTape> tape(prediction_tapes[subject]);
    if (tape->n_rows != data.nrows() ||
        static_cast<int>(tape->domain_names.size()) !=
          theta.size() + n_eta + sigma.size()) {
      Rcpp::stop("An ITS prediction tape has an inconsistent domain.");
    }
    std::vector<double> dynamic = liberation::prediction_dynamic_values(
      tape->dynamic_columns, data, tape->n_rows);
    if (!dynamic.empty()) tape->fun.new_dynamic(dynamic);
    tape->dynamic_values = dynamic;
    std::vector<double> point(tape->domain_names.size(), 0.0);
    std::copy(theta.begin(), theta.end(), point.begin());
    for (int effect = 0; effect < n_eta; ++effect) {
      const double value = modes(subject, effect);
      if (!std::isfinite(value)) {
        Rcpp::stop("ITS conditional modes must be finite.");
      }
      point[static_cast<std::size_t>(theta.size() + effect)] = value;
    }
    std::copy(sigma.begin(), sigma.end(),
              point.begin() + theta.size() + n_eta);
    const std::vector<double> prediction = tape->fun.Forward(0, point, messages);
    liberation::require_unchanged_path(
      tape->fun, "native ITS prediction evaluation");
    const std::size_t domain = tape->domain_names.size();
    std::vector<double> seed(domain * static_cast<std::size_t>(n_eta), 0.0);
    for (int effect = 0; effect < n_eta; ++effect) {
      seed[(static_cast<std::size_t>(theta.size()) +
            static_cast<std::size_t>(effect)) *
             static_cast<std::size_t>(n_eta) +
           static_cast<std::size_t>(effect)] = 1.0;
    }
    const std::vector<double> forward = n_eta == 1 ?
      tape->fun.Forward(1, seed) : tape->fun.Forward(1, n_eta, seed);
    liberation::require_unchanged_path(
      tape->fun, "native ITS prediction derivatives");
    const std::vector<int> observed = liberation::fo_observed_rows(data);
    const std::vector<int> dvid = liberation::fo_dvid_values(data);
    liberation::Matrix curvature = liberation::Matrix::Zero(n_eta, n_eta);
    for (int row : observed) {
      const double current = prediction[static_cast<std::size_t>(row)];
      const double variance = liberation::residual_variance_t<double>(
        *engine, current, sigma_native, dvid[static_cast<std::size_t>(row)]);
      liberation::Vector derivative(n_eta);
      for (int effect = 0; effect < n_eta; ++effect) {
        derivative[effect] = forward[
          static_cast<std::size_t>(row) * static_cast<std::size_t>(n_eta) +
          static_cast<std::size_t>(effect)];
      }
      curvature.noalias() += (2.0 / variance) *
        derivative * derivative.transpose();
    }
    const liberation::Matrix expanded = liberation::expanded_omega_t<double>(
      *engine, data, base_omega, n_eta);
    Eigen::LDLT<liberation::Matrix> omega_factor(expanded);
    if (omega_factor.info() != Eigen::Success) {
      Rcpp::stop("ITS OMEGA factorization failed.");
    }
    curvature.noalias() += 2.0 * omega_factor.solve(
      liberation::Matrix::Identity(n_eta, n_eta));
    curvature = 0.5 * (curvature + curvature.transpose()).eval();
    const auto eigen = libertad::detail::self_adjoint_eigen(curvature, false);
    if (eigen.info != Eigen::Success || !eigen.values.allFinite()) {
      Rcpp::stop("ITS first-order curvature decomposition failed.");
    }
    const double largest = std::max(eigen.values.cwiseAbs().maxCoeff(), 1.0);
    const double jitter = std::max(0.0, largest * 1e-9 - eigen.values.minCoeff());
    if (jitter > largest * 1e-2) {
      Rcpp::stop("ITS first-order conditional curvature is not sufficiently positive definite.");
    }
    curvature.diagonal().array() += jitter;
    Eigen::LDLT<liberation::Matrix> factor(curvature);
    if (factor.info() != Eigen::Success) {
      Rcpp::stop("ITS first-order curvature factorization failed.");
    }
    liberation::Matrix current_covariance = 2.0 * factor.solve(
      liberation::Matrix::Identity(n_eta, n_eta));
    current_covariance = 0.5 *
      (current_covariance + current_covariance.transpose()).eval();
    covariance[subject] = libertad::eigen_matrix_to_r(current_covariance);
    jitters[subject] = jitter;
    if ((subject + 1) % 32 == 0) Rcpp::checkUserInterrupt();
  }
  return Rcpp::List::create(
    Rcpp::Named("covariance") = covariance,
    Rcpp::Named("jitter") = jitters,
    Rcpp::Named("backend") = "cpp-batched-first-order-gaussian");
}

Rcpp::NumericVector r_api_liberation_saem_sigma_sufficient(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  liberation::require_materialized_addl(data);
  if (engine->error_type != "additive" &&
      engine->error_type != "proportional" &&
      engine->error_type != "exponential") {
    Rcpp::stop("Native SAEM SIGMA updates require a simple residual model.");
  }
  const Rcpp::List simulation = liberation::simulate(
    *engine, data, theta, eta, sigma);
  const Rcpp::NumericVector prediction = simulation["ipred"];
  const Rcpp::IntegerVector evid = data["EVID"];
  const Rcpp::IntegerVector mdv = data["MDV"];
  const Rcpp::NumericVector dv = data["DV"];
  Rcpp::IntegerVector dvid(data.nrows(), 1);
  if (data.containsElementNamed("DVID")) dvid = data["DVID"];
  Rcpp::NumericVector result = Rcpp::clone(sigma);
  std::vector<double> sum_square(static_cast<std::size_t>(sigma.size()), 0.0);
  std::vector<int> count(static_cast<std::size_t>(sigma.size()), 0);
  for (int row = 0; row < data.nrows(); ++row) {
    if (evid[row] != 0 || mdv[row] != 0 ||
        !std::isfinite(dv[row]) || !std::isfinite(prediction[row])) continue;
    const int response = std::max(dvid[row], 1) - 1;
    if (response < 0 || response >= sigma.size()) continue;
    double residual = 0.0;
    if (engine->error_type == "additive") {
      residual = dv[row] - prediction[row];
    } else if (engine->error_type == "proportional") {
      residual = (dv[row] - prediction[row]) /
        std::max(std::abs(prediction[row]), 1e-12);
    } else {
      if (!(dv[row] > 0.0) || !(prediction[row] > 0.0)) continue;
      residual = std::log(dv[row]) - std::log(prediction[row]);
    }
    if (!std::isfinite(residual)) continue;
    sum_square[static_cast<std::size_t>(response)] += residual * residual;
    ++count[static_cast<std::size_t>(response)];
  }
  for (R_xlen_t response = 0; response < sigma.size(); ++response) {
    const int observations = count[static_cast<std::size_t>(response)];
    if (!observations) continue;
    const double variance =
      sum_square[static_cast<std::size_t>(response)] / observations;
    if (std::isfinite(variance) && variance > 0.0) {
      result[response] = engine->sigma_parameterization == "variance" ?
        variance : std::sqrt(variance);
    }
  }
  return result;
}
