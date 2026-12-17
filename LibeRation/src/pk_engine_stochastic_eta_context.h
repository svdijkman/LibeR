// Internal adapter included in namespace liberation by pk_engine.cpp.
// The lease is constructed first and destroyed last. All wrapping, dynamic
// input installation, seed checks and recording stay on the calling thread.
class StochasticEtaCollection {
 public:
  StochasticEtaCollection(
      SEXP engine_pointer, const Rcpp::List& tape_pointers,
      const Rcpp::List& subject_data, int n_theta, int n_eta, int n_sigma,
      int n_omega, bool use_ode, const Rcpp::NumericVector& initial_theta,
      const Rcpp::NumericVector& initial_sigma,
      const Rcpp::NumericVector& initial_omega, double guard_radius,
      bool fused_values, int native_threads)
      : subject_lease_(engine_pointer, tape_pointers, subject_data),
        n_theta_(n_theta), n_eta_(n_eta), n_sigma_(n_sigma),
        n_omega_(n_omega), use_ode_(use_ode), fused_requested_(fused_values) {
    if (tape_pointers.size() < 1 ||
        subject_data.size() != tape_pointers.size() ||
        n_theta < 0 || n_eta < 0 || n_sigma < 0 || n_omega < 0 ||
        initial_theta.size() != n_theta || initial_sigma.size() != n_sigma ||
        initial_omega.size() != n_omega || !std::isfinite(guard_radius) ||
        guard_radius <= 0.0 || native_threads < 1) {
      throw std::invalid_argument(
        "Persistent stochastic subject inputs are inconsistent.");
    }
    Rcpp::XPtr<ModelEngine> engine(subject_lease_.engine());
    engine_ = engine.get();
    const auto domain = static_cast<std::size_t>(
      n_theta_ + n_eta_ + n_sigma_ + n_omega_);
    std::vector<ObjectiveTape*> tapes;
    tapes.reserve(static_cast<std::size_t>(tape_pointers.size()));
    StochasticBayesParameters initial_parameters;
    initial_parameters.theta = Rcpp::as<std::vector<double>>(initial_theta);
    initial_parameters.sigma = Rcpp::as<std::vector<double>>(initial_sigma);
    initial_parameters.omega = Rcpp::as<std::vector<double>>(initial_omega);
    const bool fused_model = fused_requested_ && engine_ &&
      use_specialized_advan(*engine_) && !use_ode_;
    std::vector<std::shared_ptr<const OwnedEventTable>> tables;
    if (fused_model) tables.resize(static_cast<std::size_t>(tape_pointers.size()));
    for (int subject = 0; subject < tape_pointers.size(); ++subject) {
      Rcpp::XPtr<ObjectiveTape> tape(subject_lease_.tapes()[subject]);
      if (tape->domain_names.size() != domain) {
        throw std::invalid_argument(
          "A persistent stochastic tape has an inconsistent domain.");
      }
      set_objective_dynamic_input(*tape, subject_lease_.subjects()[subject]);
      tapes.push_back(tape.get());
      if (fused_model) {
        const Vector eta = Vector::Zero(n_eta_);
        try {
          const EventDataView source = event_data_view(
            subject_lease_.subjects()[subject]);
          tables[static_cast<std::size_t>(subject)] =
            std::make_shared<const OwnedEventTable>(
              source.parent(), source.start(), source.nrows());
          std::ostringstream messages;
          const auto agrees = [&](const StochasticBayesParameters& parameters,
                                  const Vector& current_eta) {
            const double direct = direct_value(
              *engine_, tables[static_cast<std::size_t>(subject)], parameters, current_eta);
            const auto point = NativeStochasticContext::native_point(parameters, current_eta);
            const std::vector<double> recorded = tape->fun.Forward(
              0, point, messages);
            require_unchanged_path(tape->fun, "fused ADVAN eligibility check");
            const double reference = recorded.empty() ?
              std::numeric_limits<double>::infinity() : recorded[0];
            const double scale = 1.0 +
              std::max(std::abs(direct), std::abs(reference));
            return std::isfinite(direct) && std::isfinite(reference) &&
              std::abs(direct - reference) <= 5e-12 * scale;
          };
          bool eligible = agrees(initial_parameters, eta);
          if (eligible && n_eta_ > 0) {
            Vector positive = eta;
            Vector negative = eta;
            for (int effect = 0; effect < n_eta_; ++effect) {
              positive[effect] = 0.05;
              negative[effect] = -0.05;
            }
            eligible = agrees(initial_parameters, positive) &&
              agrees(initial_parameters, negative);
          }
          if (eligible) {
            StochasticBayesParameters shifted = initial_parameters;
            for (double& value : shifted.theta) {
              value += 0.01 * std::max(std::abs(value), 1.0);
            }
            for (double& value : shifted.sigma) value *= 1.01;
            for (double& value : shifted.omega) value *= 1.01;
            eligible = agrees(shifted, eta);
          }
          if (!eligible) ++fused_guard_failures_;
        } catch (const std::exception& error) {
          ++fused_guard_failures_;
          if (fused_fallback_reason_.empty()) fused_fallback_reason_ = error.what();
          tables[static_cast<std::size_t>(subject)].reset();
        }
      }
    }
    const bool enabled = fused_model && fused_guard_failures_ == 0;
    if (fused_requested_ && !enabled && fused_fallback_reason_.empty()) {
      fused_fallback_reason_ = fused_model ?
        "direct and recorded objectives did not agree at the eligibility point" :
        "model is not an eligible specialised analytical ADVAN";
    }
    StochasticSubjectOperations operations;
    operations.record = [this](std::size_t subject,
                               const StochasticBayesParameters& parameters,
                               const Vector& eta) {
      return record_tape(subject, parameters, eta);
    };
    operations.release_borrowed = [this](std::size_t subject) {
      subject_lease_.release_tape(subject);
    };
    if (engine_) {
      operations.expand_covariance = [this](std::size_t subject, const Matrix& base) {
        const auto data = event_data_view(subject_lease_.subjects()[subject]);
        return expanded_omega_t<double>(*engine_, data, base, n_eta_);
      };
    }
    if (enabled) {
      // This is the only worker callable. Capture native inputs by value,
      // never the adapter or a view backed by an R data frame.
      operations.direct_value = [model = engine_, tables = std::move(tables)](
          std::size_t subject, const StochasticBayesParameters& parameters,
          const Vector& eta) {
        return direct_value(*model, tables[subject], parameters, eta);
      };
    }
    native_ = std::make_unique<NativeStochasticContext>(
      std::move(tapes), initial_parameters, n_eta_, use_ode_, guard_radius,
      native_threads, std::move(operations));
  }

  ~StochasticEtaCollection() { native_.reset(); }
  StochasticEtaCollection(const StochasticEtaCollection&) = delete;
  StochasticEtaCollection& operator=(const StochasticEtaCollection&) = delete;

  NativeStochasticContext& native() { return *native_; }
  int subjects() const { return native_->subjects(); }
  int eta_dimension() const { return n_eta_; }

  Rcpp::NumericVector evaluate(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
    validate_parameters(theta, eta, sigma, omega);
    StochasticBayesParameters parameters;
    parameters.theta = Rcpp::as<std::vector<double>>(theta);
    parameters.sigma = Rcpp::as<std::vector<double>>(sigma);
    parameters.omega = Rcpp::as<std::vector<double>>(omega);
    Rcpp::NumericVector values(subjects());
    native_->evaluate(
      parameters, ConstMatrixView(eta.begin(), eta.nrow(), eta.ncol()),
      MatrixOutputView(values.begin(), values.size(), subjects(), 1),
      [] { Rcpp::checkUserInterrupt(); });
    return values;
  }

  Rcpp::List laplace_proposal(
      const Rcpp::NumericVector& theta,
      const Rcpp::NumericMatrix& starts,
      const Rcpp::NumericVector& sigma,
      const Rcpp::NumericVector& omega,
      int maxit, double tolerance) {
    validate_parameters(theta, starts, sigma, omega);
    StochasticBayesParameters parameters;
    parameters.theta = Rcpp::as<std::vector<double>>(theta);
    parameters.sigma = Rcpp::as<std::vector<double>>(sigma);
    parameters.omega = Rcpp::as<std::vector<double>>(omega);
    const LaplaceProposalResult result = native_->laplace_proposal_native(
      parameters, ConstMatrixView(starts.begin(), starts.nrow(), starts.ncol()),
      maxit, tolerance, [] { Rcpp::checkUserInterrupt(); });
    Rcpp::List roots(result.roots.size()), precisions(result.precisions.size());
    for (std::size_t subject = 0; subject < result.roots.size(); ++subject) {
      roots[subject] = libertad::eigen_matrix_to_r(result.roots[subject]);
      precisions[subject] = libertad::eigen_matrix_to_r(result.precisions[subject]);
    }
    return Rcpp::List::create(
      Rcpp::Named("modes") = libertad::eigen_matrix_to_r(result.modes),
      Rcpp::Named("values") = result.values,
      Rcpp::Named("roots") = roots,
      Rcpp::Named("precisions") = precisions,
      Rcpp::Named("jitter") = result.jitters,
      Rcpp::Named("mode_iterations") = result.total_iterations,
      Rcpp::Named("mode_evaluations") = result.total_evaluations,
      Rcpp::Named("gradient_evaluations") = result.total_gradient_evaluations,
      Rcpp::Named("restarts") = result.restarts,
      Rcpp::Named("relative_convergence") = result.relative_convergence,
      Rcpp::Named("newton_convergence") = result.newton_convergence,
      Rcpp::Named("backend") = "persistent-cpp-laplace-proposal");
  }

  Rcpp::List random_walk(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta_input,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
      const Rcpp::List& proposal_roots, const Rcpp::NumericMatrix& normals,
      const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
      double step_scale,
      Rcpp::Nullable<Rcpp::NumericVector> current_values_input = R_NilValue) {
    validate_sampler(
      theta, eta_input, sigma, omega, proposal_roots, normals,
      log_uniforms, mcmc_steps);
    if (!std::isfinite(step_scale) || step_scale <= 0.0) {
      throw std::invalid_argument(
        "Persistent stochastic random-walk scale must be positive.");
    }
    return metropolis(
      theta, eta_input, sigma, omega, proposal_roots, R_NilValue,
      R_NilValue, normals, log_uniforms, mcmc_steps, step_scale,
      current_values_input, false, R_PosInf, R_NilValue);
  }

  Rcpp::List laplace_independence(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta_input,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
      const Rcpp::NumericMatrix& proposal_modes,
      const Rcpp::List& proposal_roots,
      const Rcpp::List& proposal_precisions,
      const Rcpp::NumericMatrix& normals,
      const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
      Rcpp::Nullable<Rcpp::NumericVector> current_values_input = R_NilValue,
      double proposal_df = R_PosInf,
      Rcpp::Nullable<Rcpp::NumericVector> proposal_scales_input = R_NilValue) {
    validate_sampler(
      theta, eta_input, sigma, omega, proposal_roots, normals,
      log_uniforms, mcmc_steps);
    if (proposal_modes.nrow() != subjects() ||
        proposal_modes.ncol() != n_eta_ ||
        proposal_precisions.size() != subjects()) {
      throw std::invalid_argument(
        "Laplace independence proposals must match subjects and ETAs.");
    }
    const bool student_t = std::isfinite(proposal_df);
    if (student_t && proposal_df <= 2.0) {
      throw std::invalid_argument(
        "Student-t Laplace proposals require degrees of freedom above two.");
    }
    return metropolis(
      theta, eta_input, sigma, omega, proposal_roots, proposal_modes,
      proposal_precisions, normals, log_uniforms, mcmc_steps, 1.0,
      current_values_input, true, proposal_df, proposal_scales_input);
  }

  Rcpp::List bayes_sample(
      const Rcpp::List& map_config, int n_burn, int n_sample, int n_thin,
      double step_scale, double eta_step, bool adapt,
      const std::string& outer_kernel, int adaptive_start,
      int adaptive_interval, double target_acceptance,
      double delayed_rejection_scale,
      const std::string& eta_kernel, int eta_refresh, int eta_maxit,
      double eta_tolerance, double eta_df, double eta_rescue_probability,
      double eta_parameter_refresh, double eta_low_acceptance,
      bool gibbs_omega) {
    StochasticBayesMap map(stochastic_map_config_from_r(map_config));
    const Rcpp::List mu_input = map_config.containsElementNamed("mu") ?
      Rcpp::List(map_config["mu"]) : Rcpp::List::create(
        Rcpp::Named("active") = false);
    const StochasticMuConfig mu = stochastic_mu_from_r(
      mu_input, subjects(), n_eta_);
    Rcpp::NumericMatrix chain;
    const StochasticRuntime runtime{
      [] { return R::rnorm(0.0, 1.0); },
      [] { return R::runif(0.0, 1.0); },
      [](double shape, double scale) { return R::rgamma(shape, scale); },
      [](double df) { return R::rchisq(df); },
      [] { Rcpp::checkUserInterrupt(); },
      [&chain](int rows, int cols) {
        chain = Rcpp::NumericMatrix(rows, cols);
        return MatrixOutputView(chain.begin(), chain.size(), rows, cols);
      }};
    const BayesSampleResult result = native_->bayes_sample_native(
      map, mu, n_burn, n_sample, n_thin, step_scale, eta_step, adapt, outer_kernel, adaptive_start, adaptive_interval, target_acceptance, delayed_rejection_scale, eta_kernel, eta_refresh, eta_maxit, eta_tolerance, eta_df, eta_rescue_probability, eta_parameter_refresh, eta_low_acceptance, gibbs_omega, runtime);
    return Rcpp::List::create(
      Rcpp::Named("chain") = chain,
      Rcpp::Named("final_theta") = result.final_theta,
      Rcpp::Named("final_sigma") = result.final_sigma,
      Rcpp::Named("final_omega") = result.final_omega,
      Rcpp::Named("final_eta") = libertad::eigen_matrix_to_r(result.final_eta),
      Rcpp::Named("final_log_posterior") = result.final_log_posterior,
      Rcpp::Named("outer_acceptance") = result.outer_acceptance,
      Rcpp::Named("eta_acceptance") = result.eta_acceptance,
      Rcpp::Named("accepted_outer") = result.accepted_outer,
      Rcpp::Named("attempted_outer") = result.attempted_outer,
      Rcpp::Named("accepted_delayed") = result.accepted_delayed,
      Rcpp::Named("attempted_delayed") = result.attempted_delayed,
      Rcpp::Named("delayed_rejection_scale") = result.delayed_rejection_scale,
      Rcpp::Named("accepted_eta") = result.accepted_eta,
      Rcpp::Named("attempted_eta") = result.attempted_eta,
      Rcpp::Named("accepted_mu") = result.accepted_mu,
      Rcpp::Named("attempted_mu") = result.attempted_mu,
      Rcpp::Named("mu_acceptance") = result.mu_acceptance,
      Rcpp::Named("gibbs_omega_parameters") = result.gibbs_omega_parameters,
      Rcpp::Named("gibbs_omega_updates") = result.gibbs_omega_updates,
      Rcpp::Named("gibbs_omega_draws") = result.gibbs_omega_draws,
      Rcpp::Named("final_step_scale") = result.final_step_scale,
      Rcpp::Named("covariance_updates") = result.covariance_updates,
      Rcpp::Named("covariance_regularizations") = result.covariance_regularizations,
      Rcpp::Named("covariance") = libertad::eigen_matrix_to_r(result.covariance),
      Rcpp::Named("multiplier") = result.multiplier,
      Rcpp::Named("omega_factorizations") = result.omega_factorizations,
      Rcpp::Named("omega_cache_hits") = result.omega_cache_hits,
      Rcpp::Named("eta_kernel") = result.eta_kernel,
      Rcpp::Named("eta_refreshes") = result.eta_refreshes,
      Rcpp::Named("eta_refresh_failures") = result.eta_refresh_failures,
      Rcpp::Named("eta_rescue_iterations") = result.eta_rescue_iterations,
      Rcpp::Named("eta_parameter_refreshes") = result.eta_parameter_refreshes,
      Rcpp::Named("eta_acceptance_refreshes") = result.eta_acceptance_refreshes,
      Rcpp::Named("eta_fallback_iterations") = result.eta_fallback_iterations,
      Rcpp::Named("eta_last_error") = result.eta_last_error,
      Rcpp::Named("backend") = result.backend);
  }

  Rcpp::List tape_profile() const {
    Rcpp::List result = subject_lease_.tape_profile();
    result["owned_tapes"] = static_cast<double>(native_->owned_tapes());
    return result;
  }

  Rcpp::List telemetry() const {
    const auto work = native_->work();
    return Rcpp::List::create(
      Rcpp::Named("subjects") = subjects(),
      Rcpp::Named("evaluations") = static_cast<double>(work.evaluations),
      Rcpp::Named("calls") = work.calls,
      Rcpp::Named("laplace_refreshes") = work.laplace_refreshes,
      Rcpp::Named("laplace_mode_evaluations") =
        static_cast<double>(work.laplace_mode_evaluations),
      Rcpp::Named("tape_records") = work.tape_records,
      Rcpp::Named("tape_retapes") = work.tape_retapes,
      Rcpp::Named("ode_owned_tapes") = use_ode_,
      Rcpp::Named("fused_advan_requested") = fused_requested_,
      Rcpp::Named("fused_advan_enabled") = work.fused_enabled,
      Rcpp::Named("fused_advan_evaluations") =
        static_cast<double>(work.fused_evaluations),
      Rcpp::Named("recorded_tape_evaluations") =
        static_cast<double>(work.recorded_evaluations),
      Rcpp::Named("fused_advan_guard_failures") = fused_guard_failures_,
      Rcpp::Named("fused_advan_fallback_reason") = fused_fallback_reason_,
      Rcpp::Named("native_subject_threads") = work.native_threads,
      Rcpp::Named("persistent_worker_pool") = work.persistent_pool,
      Rcpp::Named("worker_pool_dispatches") = static_cast<double>(work.dispatches));
  }

 private:
  RSubjectExecutionLease subject_lease_;
  ModelEngine* engine_ = nullptr;
  int n_theta_ = 0;
  int n_eta_ = 0;
  int n_sigma_ = 0;
  int n_omega_ = 0;
  bool use_ode_ = false;
  bool fused_requested_ = false;
  int fused_guard_failures_ = 0;
  std::string fused_fallback_reason_;
  std::unique_ptr<NativeStochasticContext> native_;

  static double direct_value(
      const ModelEngine& engine, const std::shared_ptr<const OwnedEventTable>& table,
      const StochasticBayesParameters& parameters, const Vector& eta) {
    const EventDataView data(table);
    std::vector<double> eta_values(static_cast<std::size_t>(eta.size()));
    for (Eigen::Index effect = 0; effect < eta.size(); ++effect) {
      eta_values[static_cast<std::size_t>(effect)] = eta[effect];
    }
    return population_joint_nll_t<double>(
      engine, data, parameters.theta, eta_values, parameters.sigma,
      parameters.omega, true);
  }

  std::unique_ptr<ObjectiveTape> record_tape(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta) const {
    if (!engine_) {
      throw std::runtime_error("A stochastic tape cannot be rebuilt without its model.");
    }
    const EventDataView data = event_data_view(subject_lease_.subjects()[subject]);
    Rcpp::NumericVector theta = Rcpp::wrap(parameters.theta);
    Rcpp::NumericVector sigma = Rcpp::wrap(parameters.sigma);
    Rcpp::NumericVector omega = Rcpp::wrap(parameters.omega);
    Rcpp::NumericMatrix eta_matrix(1, n_eta_);
    for (int effect = 0; effect < n_eta_; ++effect) {
      eta_matrix(0, effect) = eta[effect];
    }
    return record_objective_tape(
      *engine_, data, theta, eta_matrix, sigma, omega, true);
  }

  void validate_parameters(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
      const Rcpp::NumericVector& sigma,
      const Rcpp::NumericVector& omega) const {
    validate_stochastic_parameters_native(
      ConstVectorView<double>(theta.begin(), theta.size()),
      ConstMatrixView(eta.begin(), eta.nrow(), eta.ncol()),
      ConstVectorView<double>(sigma.begin(), sigma.size()),
      ConstVectorView<double>(omega.begin(), omega.size()),
      n_theta_, n_eta_, n_sigma_, n_omega_, subjects());
  }

  void validate_sampler(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
      const Rcpp::List& roots, const Rcpp::NumericMatrix& normals,
      const Rcpp::NumericVector& uniforms, int steps) const {
    validate_parameters(theta, eta, sigma, omega);
    if (roots.size() != subjects() || steps < 1 ||
        steps > std::numeric_limits<int>::max() / subjects() ||
        normals.nrow() != subjects() * steps ||
        normals.ncol() != n_eta_ || uniforms.size() != normals.nrow()) {
      throw std::invalid_argument(
        "Persistent stochastic Metropolis inputs are inconsistent.");
    }
  }

  Rcpp::List metropolis(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta_input,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
      const Rcpp::List& roots, SEXP modes_input, SEXP precisions_input,
      const Rcpp::NumericMatrix& normals,
      const Rcpp::NumericVector& log_uniforms, int steps, double scale,
      Rcpp::Nullable<Rcpp::NumericVector> current_values_input,
      bool independent, double proposal_df,
      Rcpp::Nullable<Rcpp::NumericVector> proposal_scales_input) {
    const bool use_current = current_values_input.isNotNull();
    Rcpp::NumericVector supplied;
    if (use_current) {
      supplied = Rcpp::NumericVector(current_values_input);
      if (supplied.size() != subjects()) {
        throw std::invalid_argument(
          "Cached stochastic values must match the number of subjects.");
      }
    }
    Rcpp::NumericMatrix modes;
    Rcpp::List precisions;
    const bool student_t = independent && std::isfinite(proposal_df);
    Rcpp::NumericVector proposal_scales;
    if (independent) {
      modes = Rcpp::NumericMatrix(modes_input);
      precisions = Rcpp::List(precisions_input);
      if (student_t) {
        if (proposal_df <= 2.0 || proposal_scales_input.isNull()) {
          throw std::invalid_argument(
            "Student-t Laplace proposals require degrees of freedom and scales.");
        }
        proposal_scales = Rcpp::NumericVector(proposal_scales_input);
        if (proposal_scales.size() !=
            subjects() * steps) {
          throw std::invalid_argument(
            "Student-t Laplace proposal scales have invalid dimensions.");
        }
      }
    }
    StochasticBayesParameters native_parameters;
    native_parameters.theta = Rcpp::as<std::vector<double>>(theta);
    native_parameters.sigma = Rcpp::as<std::vector<double>>(sigma);
    native_parameters.omega = Rcpp::as<std::vector<double>>(omega);
    std::vector<ConstMatrixView> root_views, precision_views;
    std::vector<Rcpp::NumericMatrix> root_owners, precision_owners;
    root_views.reserve(roots.size());
    root_owners.reserve(roots.size());
    for (int subject = 0; subject < roots.size(); ++subject) {
      root_owners.emplace_back(roots[subject]);
      const Rcpp::NumericMatrix& root = root_owners.back();
      root_views.emplace_back(root.begin(), root.nrow(), root.ncol());
    }
    if (independent) {
      precision_views.reserve(precisions.size());
      precision_owners.reserve(precisions.size());
      for (int subject = 0; subject < precisions.size(); ++subject) {
        precision_owners.emplace_back(precisions[subject]);
        const Rcpp::NumericMatrix& precision = precision_owners.back();
        precision_views.emplace_back(precision.begin(), precision.nrow(), precision.ncol());
      }
    }
    StochasticTransitionResult result = native_->metropolis_native(
      native_parameters, ConstMatrixView(eta_input.begin(), eta_input.nrow(), eta_input.ncol()),
      root_views, ConstMatrixView(modes.begin(), modes.nrow(), modes.ncol()),
      precision_views, ConstMatrixView(normals.begin(), normals.nrow(), normals.ncol()),
      ConstVectorView<double>(log_uniforms.begin(), log_uniforms.size()),
      steps, scale, use_current, ConstVectorView<double>(supplied.begin(), supplied.size()),
      independent, proposal_df,
      ConstVectorView<double>(proposal_scales.begin(), proposal_scales.size()),
      [] { Rcpp::checkUserInterrupt(); });
    Rcpp::NumericMatrix eta = Rcpp::clone(eta_input);
    for (int subject = 0; subject < eta.nrow(); ++subject)
      for (int effect = 0; effect < eta.ncol(); ++effect)
        eta(subject, effect) = result.eta(subject, effect);
    return Rcpp::List::create(
      Rcpp::Named("eta") = eta,
      Rcpp::Named("value") = result.values,
      Rcpp::Named("accepted") = result.accepted,
      Rcpp::Named("attempted") = result.attempted,
      Rcpp::Named("current_evaluations") = result.current_evaluations,
      Rcpp::Named("current_cache_hits") = result.current_cache_hits,
      Rcpp::Named("candidate_evaluations") = result.candidate_evaluations,
      Rcpp::Named("kernel") = result.kernel);
  }
};
