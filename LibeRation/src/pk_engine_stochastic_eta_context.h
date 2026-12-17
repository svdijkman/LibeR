// Internal implementation fragment included inside namespace liberation by
// pk_engine.cpp. It intentionally has no include guard or namespace declaration.
// Contains the persistent stochastic ETA context shared by native BAYES, f-SAEM, and Gaussian quadrature.

struct StochasticTransitionResult {
  Matrix eta;
  std::vector<double> values;
  int accepted;
  int attempted;
  int current_evaluations;
  int current_cache_hits;
  int candidate_evaluations;
  std::string kernel;
};

struct LaplaceProposalResult {
  Matrix modes;
  std::vector<double> values;
  std::vector<Matrix> roots, precisions;
  std::vector<double> jitters;
  int total_iterations, total_evaluations, total_gradient_evaluations;
  int restarts, relative_convergence, newton_convergence;
};

struct StochasticRuntime {
  std::function<double()> normal;
  std::function<double()> uniform;
  std::function<double(double, double)> gamma;
  std::function<double(double)> chisq;
  std::function<void()> interrupt;
  std::function<MatrixOutputView(int, int)> chain_output;
};

struct BayesSampleResult {
  std::vector<double> final_theta;
  std::vector<double> final_sigma;
  std::vector<double> final_omega;
  Matrix final_eta;
  double final_log_posterior;
  double outer_acceptance;
  double eta_acceptance;
  int accepted_outer;
  int attempted_outer;
  int accepted_delayed;
  int attempted_delayed;
  double delayed_rejection_scale;
  int accepted_eta;
  int attempted_eta;
  int accepted_mu;
  int attempted_mu;
  double mu_acceptance;
  int gibbs_omega_parameters;
  int gibbs_omega_updates;
  int gibbs_omega_draws;
  double final_step_scale;
  int covariance_updates;
  int covariance_regularizations;
  Matrix covariance;
  double multiplier;
  int omega_factorizations;
  int omega_cache_hits;
  std::string eta_kernel;
  int eta_refreshes;
  int eta_refresh_failures;
  int eta_rescue_iterations;
  int eta_parameter_refreshes;
  int eta_acceptance_refreshes;
  int eta_fallback_iterations;
  std::string eta_last_error;
  std::string backend;
};

class StochasticEtaCollection {
 public:
  LaplaceProposalResult laplace_proposal_native(
      const StochasticBayesParameters& native_parameters,
      const ConstMatrixView& starts, int maxit, double tolerance,
      const std::function<void()>& interrupt);

  StochasticEtaCollection(
      SEXP engine_pointer, const Rcpp::List& tape_pointers,
      const Rcpp::List& subject_data, int n_theta, int n_eta, int n_sigma,
      int n_omega, bool use_ode, const Rcpp::NumericVector& initial_theta,
      const Rcpp::NumericVector& initial_sigma,
      const Rcpp::NumericVector& initial_omega, double guard_radius,
      bool fused_values, int native_threads)
      : subject_lease_(engine_pointer, tape_pointers, subject_data),
        n_theta_(n_theta), n_eta_(n_eta), n_sigma_(n_sigma),
        n_omega_(n_omega), use_ode_(use_ode), guard_radius_(guard_radius),
        fused_requested_(fused_values),
        native_threads_(std::max(1, native_threads)) {
    if (tape_pointers.size() < 1 ||
        subject_data.size() != tape_pointers.size() ||
        n_theta < 0 || n_eta < 0 || n_sigma < 0 || n_omega < 0 ||
        initial_theta.size() != n_theta || initial_sigma.size() != n_sigma ||
        initial_omega.size() != n_omega || !std::isfinite(guard_radius_) ||
        guard_radius_ <= 0.0 || native_threads < 1) {
      throw std::invalid_argument(
        "Persistent stochastic subject inputs are inconsistent.");
    }
    Rcpp::XPtr<ModelEngine> engine(subject_lease_.engine());
    engine_ = engine.get();
    domain_ = static_cast<std::size_t>(
      n_theta_ + n_eta_ + n_sigma_ + n_omega_);
    tapes_.reserve(static_cast<std::size_t>(tape_pointers.size()));
    subject_data_.reserve(static_cast<std::size_t>(subject_data.size()));
    points_.resize(static_cast<std::size_t>(tape_pointers.size()));
    anchors_.resize(static_cast<std::size_t>(tape_pointers.size()));
    owned_tapes_.resize(static_cast<std::size_t>(tape_pointers.size()));
    owned_subject_data_.resize(static_cast<std::size_t>(tape_pointers.size()));
    fused_subject_.assign(static_cast<std::size_t>(tape_pointers.size()), false);
    eta_positions_.reserve(static_cast<std::size_t>(n_eta_));
    for (int effect = 0; effect < n_eta_; ++effect) {
      eta_positions_.push_back(static_cast<std::size_t>(n_theta_ + effect));
    }
    StochasticBayesParameters initial_parameters;
    initial_parameters.theta = Rcpp::as<std::vector<double>>(initial_theta);
    initial_parameters.sigma = Rcpp::as<std::vector<double>>(initial_sigma);
    initial_parameters.omega = Rcpp::as<std::vector<double>>(initial_omega);
    const bool fused_model = fused_requested_ && engine_ &&
      use_specialized_advan(*engine_) && !use_ode_;
    for (int subject = 0; subject < tape_pointers.size(); ++subject) {
      subject_data_.push_back(subject_lease_.subjects()[subject]);
      Rcpp::XPtr<ObjectiveTape> tape(subject_lease_.tapes()[subject]);
      if (tape->domain_names.size() != domain_) {
        throw std::invalid_argument(
          "A persistent stochastic tape has an inconsistent domain.");
      }
      set_objective_dynamic_input(*tape, subject_lease_.subjects()[subject]);
      tapes_.push_back(tape.get());
      points_[static_cast<std::size_t>(subject)].assign(domain_, 0.0);
      Vector eta = Vector::Zero(n_eta_);
      anchors_[static_cast<std::size_t>(subject)] =
        native_point(initial_parameters, eta);
      if (fused_model) {
        try {
          const EventDataView source = event_data_view(
            subject_lease_.subjects()[subject]);
          owned_subject_data_[static_cast<std::size_t>(subject)] =
            std::make_shared<const OwnedEventTable>(
              source.parent(), source.start(), source.nrows());
          std::ostringstream messages;
          const auto agrees = [&](const StochasticBayesParameters& parameters,
                                  const Vector& current_eta) {
            const double direct = direct_value_raw(
              static_cast<std::size_t>(subject), parameters, current_eta);
            const std::vector<double> point = native_point(parameters, current_eta);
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
          if (eligible) {
            fused_subject_[static_cast<std::size_t>(subject)] = true;
          } else {
            ++fused_guard_failures_;
          }
        } catch (const std::exception& error) {
          ++fused_guard_failures_;
          if (fused_fallback_reason_.empty()) fused_fallback_reason_ = error.what();
          owned_subject_data_[static_cast<std::size_t>(subject)].reset();
        }
      }
    }
    fused_enabled_ = !fused_subject_.empty() &&
      std::all_of(fused_subject_.begin(), fused_subject_.end(),
                  [](bool value) { return value; });
    if (fused_requested_ && !fused_enabled_ && fused_fallback_reason_.empty()) {
      fused_fallback_reason_ = fused_model ?
        "direct and recorded objectives did not agree at the eligibility point" :
        "model is not an eligible specialised analytical ADVAN";
    }
    if (!fused_enabled_) native_threads_ = 1;
    if (fused_enabled_ && native_threads_ > 1) {
      subject_pool_ = std::make_unique<NativeSubjectPool>(
        std::min(native_threads_, static_cast<int>(tapes_.size())));
    }
  }

  ~StochasticEtaCollection() {
    // Join native workers before releasing the engine and owned event tables
    // they may read during a dispatch. subject_lease_ releases borrowed R owners
    // last, including on exception unwinding during construction.
    subject_pool_.reset();
  }

  StochasticEtaCollection(const StochasticEtaCollection&) = delete;
  StochasticEtaCollection& operator=(const StochasticEtaCollection&) = delete;

  int subjects() const { return static_cast<int>(tapes_.size()); }
  int eta_dimension() const { return n_eta_; }

  Rcpp::NumericVector evaluate(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
    validate_parameters(theta, eta, sigma, omega);
    StochasticBayesParameters parameters;
    parameters.theta = Rcpp::as<std::vector<double>>(theta);
    parameters.sigma = Rcpp::as<std::vector<double>>(sigma);
    parameters.omega = Rcpp::as<std::vector<double>>(omega);
    Rcpp::NumericVector values(static_cast<R_xlen_t>(tapes_.size()));
    if (fused_enabled_) {
      Matrix eta_native(eta.nrow(), eta.ncol());
      for (int subject = 0; subject < eta.nrow(); ++subject) {
        for (int effect = 0; effect < eta.ncol(); ++effect) {
          eta_native(subject, effect) = eta(subject, effect);
        }
      }
      std::vector<double> native_values(tapes_.size());
      parallel_subjects(tapes_.size(), [&](std::size_t subject) {
        native_values[subject] = direct_value_raw(
          subject, parameters,
          eta_native.row(static_cast<Eigen::Index>(subject)).transpose());
      });
      for (std::size_t subject = 0; subject < native_values.size(); ++subject) {
        values[static_cast<R_xlen_t>(subject)] = native_values[subject];
      }
      evaluations_ += static_cast<long long>(native_values.size());
      fused_evaluations_ += static_cast<long long>(native_values.size());
      return values;
    }
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      fill_point(subject, theta, eta, sigma, omega);
      Vector subject_eta(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect) {
        subject_eta[effect] = eta(static_cast<int>(subject), effect);
      }
      const double value = guarded_value(
        subject, parameters, subject_eta, points_[subject],
        "persistent stochastic objective");
      values[static_cast<R_xlen_t>(subject)] = value;
      if ((subject + 1U) % 256U == 0U) Rcpp::checkUserInterrupt();
    }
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
    const LaplaceProposalResult result = laplace_proposal_native(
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

  // Evaluate a complete fixed or adaptive Gaussian-quadrature grid.  Proposal
  // modes and roots are supplied by the native coordinator; the signed
  // log-sum-exp reduction and normalized score derivative are kept here next
  // to the retained subject tapes so no per-node R objects or callbacks are
  // needed during outer optimization.
  NativeGqEvaluation quadrature(
      const StochasticBayesParameters& parameters, const Matrix& nodes,
      const Vector& log_measure, const Vector& measure_sign,
      const Matrix& modes, const std::vector<Matrix>& roots,
      bool gradient, const std::function<void()>& interrupt);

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
    if (proposal_modes.nrow() != static_cast<int>(tapes_.size()) ||
        proposal_modes.ncol() != n_eta_ ||
        proposal_precisions.size() != static_cast<int>(tapes_.size())) {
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
      mu_input, static_cast<int>(tapes_.size()), n_eta_);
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
    const BayesSampleResult result = bayes_sample_native(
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
    result["owned_tapes"] = static_cast<double>(std::count_if(
      owned_tapes_.begin(), owned_tapes_.end(),
      [](const auto& tape) { return static_cast<bool>(tape); }));
    return result;
  }

  Rcpp::List telemetry() const {
    return Rcpp::List::create(
      Rcpp::Named("subjects") = static_cast<int>(tapes_.size()),
      Rcpp::Named("evaluations") = static_cast<double>(evaluations_),
      Rcpp::Named("calls") = calls_,
      Rcpp::Named("laplace_refreshes") = laplace_refreshes_,
      Rcpp::Named("laplace_mode_evaluations") =
        static_cast<double>(laplace_mode_evaluations_),
      Rcpp::Named("tape_records") = tape_records_,
      Rcpp::Named("tape_retapes") = tape_retapes_,
      Rcpp::Named("ode_owned_tapes") = use_ode_,
      Rcpp::Named("fused_advan_requested") = fused_requested_,
      Rcpp::Named("fused_advan_enabled") = fused_enabled_,
      Rcpp::Named("fused_advan_evaluations") =
        static_cast<double>(fused_evaluations_),
      Rcpp::Named("recorded_tape_evaluations") =
        static_cast<double>(recorded_evaluations_),
      Rcpp::Named("fused_advan_guard_failures") = fused_guard_failures_,
      Rcpp::Named("fused_advan_fallback_reason") = fused_fallback_reason_,
      Rcpp::Named("native_subject_threads") = native_threads_,
      Rcpp::Named("persistent_worker_pool") = !is_null_pool(),
      Rcpp::Named("worker_pool_dispatches") = subject_pool_ ?
        static_cast<double>(subject_pool_->dispatches()) : 0.0);
  }

 private:
  BayesSampleResult bayes_sample_native(
      const StochasticBayesMap& map, const StochasticMuConfig& mu, int n_burn, int n_sample, int n_thin,
      double step_scale, double eta_step, bool adapt,
      const std::string& outer_kernel, int adaptive_start,
      int adaptive_interval, double target_acceptance,
      double delayed_rejection_scale,
      const std::string& eta_kernel, int eta_refresh, int eta_maxit,
      double eta_tolerance, double eta_df, double eta_rescue_probability,
      double eta_parameter_refresh, double eta_low_acceptance,
      bool gibbs_omega,
      const StochasticRuntime& runtime);

  StochasticTransitionResult metropolis_native(
      const StochasticBayesParameters& native_parameters,
      const ConstMatrixView& eta_input,
      const std::vector<ConstMatrixView>& roots,
      const ConstMatrixView& modes, const std::vector<ConstMatrixView>& precisions,
      const ConstMatrixView& normals, const ConstVectorView<double>& log_uniforms,
      int steps, double scale, bool use_current, const ConstVectorView<double>& supplied,
      bool independent, double proposal_df, const ConstVectorView<double>& proposal_scales,
      const std::function<void()>& interrupt);

  RSubjectExecutionLease subject_lease_;
  ModelEngine* engine_ = nullptr;
  int n_theta_ = 0;
  int n_eta_ = 0;
  int n_sigma_ = 0;
  int n_omega_ = 0;
  std::size_t domain_ = 0U;
  bool use_ode_ = false;
  double guard_radius_ = 0.5;
  std::vector<SEXP> subject_data_;
  std::vector<std::shared_ptr<const OwnedEventTable>> owned_subject_data_;
  std::vector<ObjectiveTape*> tapes_;
  std::vector<std::unique_ptr<ObjectiveTape>> owned_tapes_;
  std::vector<std::vector<double>> points_;
  std::vector<std::vector<double>> anchors_;
  std::vector<std::size_t> eta_positions_;
  long long evaluations_ = 0;
  int calls_ = 0;
  int laplace_refreshes_ = 0;
  long long laplace_mode_evaluations_ = 0;
  int tape_records_ = 0;
  int tape_retapes_ = 0;
  bool fused_requested_ = false;
  bool fused_enabled_ = false;
  int native_threads_ = 1;
  std::unique_ptr<NativeSubjectPool> subject_pool_;
  std::vector<bool> fused_subject_;
  long long fused_evaluations_ = 0;
  long long recorded_evaluations_ = 0;
  int fused_guard_failures_ = 0;
  std::string fused_fallback_reason_;

  bool is_null_pool() const { return subject_pool_ == nullptr; }

  template <class Function>
  void parallel_subjects(std::size_t count, Function function) const {
    const int workers = std::min(
      native_threads_, static_cast<int>(std::max<std::size_t>(count, 1U)));
    if (workers <= 1 || count < 2U) {
      for (std::size_t subject = 0; subject < count; ++subject) {
        function(subject);
      }
      return;
    }
    if (!subject_pool_) {
      throw std::logic_error("The native subject worker pool is unavailable.");
    }
    subject_pool_->run(count, std::move(function));
  }

  double direct_value_raw(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta) const {
    if (!fused_enabled_ &&
        (subject >= fused_subject_.size() || !fused_subject_[subject])) {
      // During construction fused_enabled_ is not final yet, so the per-subject
      // eligibility flag is intentionally not required until after the guard.
      if (subject >= owned_subject_data_.size() ||
          !owned_subject_data_[subject]) {
        throw std::logic_error("A fused ADVAN subject has no native event data.");
      }
    }
    if (!engine_ || subject >= owned_subject_data_.size() ||
        !owned_subject_data_[subject]) {
      throw std::logic_error("Fused ADVAN likelihood evaluation is unavailable.");
    }
    const EventDataView data(owned_subject_data_[subject]);
    std::vector<double> eta_values(static_cast<std::size_t>(eta.size()));
    for (Eigen::Index effect = 0; effect < eta.size(); ++effect) {
      eta_values[static_cast<std::size_t>(effect)] = eta[effect];
    }
    return population_joint_nll_t<double>(
      *engine_, data, parameters.theta, eta_values, parameters.sigma,
      parameters.omega, true);
  }

  std::vector<double> native_point(
      const StochasticBayesParameters& parameters, const Vector& eta) const {
    std::vector<double> point(domain_, 0.0);
    fill_point_native(point, parameters, eta);
    return point;
  }

  bool material_movement(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta) const {
    if (!use_ode_) return false;
    const std::vector<double> point = native_point(parameters, eta);
    const std::vector<double>& anchor = anchors_[subject];
    if (point.size() != anchor.size()) return true;
    double distance = 0.0;
    for (std::size_t index = 0; index < point.size(); ++index) {
      distance = std::max(
        distance, std::abs(point[index] - anchor[index]) /
          std::max(std::abs(anchor[index]), 1.0));
    }
    return !std::isfinite(distance) || distance > guard_radius_;
  }

  void record_subject_tape(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta, bool retape) {
    if (!engine_ || subject >= subject_data_.size()) {
      throw std::runtime_error(
        "A stochastic tape cannot be rebuilt without its model and data.");
    }
    const EventDataView data = event_data_view(subject_data_[subject]);
    Rcpp::NumericVector theta = Rcpp::wrap(parameters.theta);
    Rcpp::NumericVector sigma = Rcpp::wrap(parameters.sigma);
    Rcpp::NumericVector omega = Rcpp::wrap(parameters.omega);
    Rcpp::NumericMatrix eta_matrix(1, n_eta_);
    for (int effect = 0; effect < n_eta_; ++effect) {
      eta_matrix(0, effect) = eta[effect];
    }
    // All potentially throwing preparation precedes the commit. A failed
    // recording leaves the previous anchor, pointer and R root intact.
    auto anchor = native_point(parameters, eta);
    auto recorded = record_objective_tape(
      *engine_, data, theta, eta_matrix, sigma, omega, true);
    const bool borrowed = !owned_tapes_[subject];
    owned_tapes_[subject].swap(recorded);
    tapes_[subject] = owned_tapes_[subject].get();
    anchors_[subject].swap(anchor);
    // Taped evaluations, Laplace and quadrature run on the R thread. Only
    // direct-double evaluations dispatch here, and those never borrow tapes.
    if (borrowed) subject_lease_.release_tape(subject);
    ++tape_records_;
    if (retape) ++tape_retapes_;
  }

  double guarded_value(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta, std::vector<double>& point,
      const std::string& context) {
    if (fused_enabled_ && subject < fused_subject_.size() &&
        fused_subject_[subject]) {
      const double value = direct_value_raw(subject, parameters, eta);
      ++evaluations_;
      ++fused_evaluations_;
      return value;
    }
    if (material_movement(subject, parameters, eta)) {
      record_subject_tape(subject, parameters, eta, true);
    }
    for (int attempt = 0; attempt < 4; ++attempt) {
      try {
        std::ostringstream messages;
        const std::vector<double> value = tapes_[subject]->fun.Forward(
          0, point, messages);
        require_unchanged_path(tapes_[subject]->fun, context);
        ++evaluations_;
        ++recorded_evaluations_;
        return value.empty() ? std::numeric_limits<double>::infinity() :
          value[0];
      } catch (const TapePathChange&) {
        record_subject_tape(subject, parameters, eta, true);
      }
    }
    throw std::runtime_error(
      "A stochastic objective remained structurally unstable after retaping.");
  }

  Matrix subject_eta_covariance(
      const StochasticBayesMap& map,
      const StochasticBayesParameters& parameters,
      std::size_t subject) const {
    const Matrix base = map.omega_covariance(parameters);
    if (!engine_) {
      if (base.rows() != n_eta_) {
        throw std::invalid_argument(
          "Expanded random effects require a retained model engine.");
      }
      return base;
    }
    const EventDataView data = event_data_view(subject_data_[subject]);
    return expanded_omega_t<double>(*engine_, data, base, n_eta_);
  }

  static double gaussian_quadratic(
      const Vector& difference, const Matrix& root) {
    if (root.rows() != difference.size() || root.cols() != difference.size()) {
      return std::numeric_limits<double>::infinity();
    }
    const Vector standardized =
      root.triangularView<Eigen::Lower>().solve(difference);
    return standardized.allFinite() ? standardized.squaredNorm() :
      std::numeric_limits<double>::infinity();
  }

  static double log_one_minus_acceptance(double log_alpha) {
    if (log_alpha >= 0.0) {
      return -std::numeric_limits<double>::infinity();
    }
    if (!std::isfinite(log_alpha)) return 0.0;
    return log_alpha < -std::log(2.0) ?
      std::log1p(-std::exp(log_alpha)) : std::log(-std::expm1(log_alpha));
  }

  static double regularize_curvature(
      Matrix& matrix, const std::string& context) {
    matrix = 0.5 * (matrix + matrix.transpose()).eval();
    if (!matrix.allFinite()) {
      throw std::domain_error(context + " is not finite.");
    }
    const auto eigen = libertad::detail::self_adjoint_eigen(matrix, false);
    if (eigen.info != Eigen::Success || !eigen.values.allFinite()) {
      throw std::runtime_error(context + " decomposition failed.");
    }
    const double largest = std::max(
      eigen.values.cwiseAbs().maxCoeff(), 1.0);
    const double jitter = std::max(
      0.0, largest * 1e-9 - eigen.values.minCoeff());
    if (jitter > largest * 1e-2) {
      throw std::domain_error(
        context + " is not sufficiently positive definite.");
    }
    matrix.diagonal().array() += jitter;
    return jitter;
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
      n_theta_, n_eta_, n_sigma_, n_omega_, static_cast<int>(tapes_.size()));
  }

  void validate_sampler(
      const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
      const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
      const Rcpp::List& roots, const Rcpp::NumericMatrix& normals,
      const Rcpp::NumericVector& uniforms, int steps) const {
    validate_parameters(theta, eta, sigma, omega);
    if (roots.size() != static_cast<int>(tapes_.size()) || steps < 1 ||
        normals.nrow() != static_cast<int>(tapes_.size()) * steps ||
        normals.ncol() != n_eta_ || uniforms.size() != normals.nrow()) {
      throw std::invalid_argument(
        "Persistent stochastic Metropolis inputs are inconsistent.");
    }
  }

  void fill_point(
      std::size_t subject, const Rcpp::NumericVector& theta,
      const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
      const Rcpp::NumericVector& omega) {
    std::vector<double>& point = points_[subject];
    std::copy(theta.begin(), theta.end(), point.begin());
    for (int effect = 0; effect < n_eta_; ++effect) {
      point[static_cast<std::size_t>(n_theta_ + effect)] =
        eta(static_cast<int>(subject), effect);
    }
    std::copy(
      sigma.begin(), sigma.end(), point.begin() + n_theta_ + n_eta_);
    std::copy(
      omega.begin(), omega.end(),
      point.begin() + n_theta_ + n_eta_ + n_sigma_);
  }

  void fill_point_native(
      std::vector<double>& point,
      const StochasticBayesParameters& parameters,
      const Vector& eta) const {
    std::copy(parameters.theta.begin(), parameters.theta.end(), point.begin());
    for (int effect = 0; effect < n_eta_; ++effect) {
      point[static_cast<std::size_t>(n_theta_ + effect)] = eta[effect];
    }
    std::copy(
      parameters.sigma.begin(), parameters.sigma.end(),
      point.begin() + n_theta_ + n_eta_);
    std::copy(
      parameters.omega.begin(), parameters.omega.end(),
      point.begin() + n_theta_ + n_eta_ + n_sigma_);
  }

  double bayes_log_posterior(
      const StochasticBayesMap& map,
      const StochasticBayesParameters& parameters,
      const Matrix& eta, std::vector<double>& subject_values) {
    const double prior = map.log_prior(parameters);
    if (!std::isfinite(prior)) {
      return -std::numeric_limits<double>::infinity();
    }
    subject_values.assign(tapes_.size(), 0.0);
    if (fused_enabled_) {
      parallel_subjects(tapes_.size(), [&](std::size_t subject) {
        subject_values[subject] = direct_value_raw(
          subject, parameters,
          eta.row(static_cast<Eigen::Index>(subject)).transpose());
      });
      evaluations_ += static_cast<long long>(tapes_.size());
      fused_evaluations_ += static_cast<long long>(tapes_.size());
      double total = 0.0;
      for (double value : subject_values) {
        if (!std::isfinite(value)) {
          return -std::numeric_limits<double>::infinity();
        }
        total += value;
      }
      return -0.5 * total + prior + parameters.log_jacobian;
    }
    double total = 0.0;
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      Vector current_eta = eta.row(
        static_cast<Eigen::Index>(subject)).transpose();
      fill_point_native(points_[subject], parameters, current_eta);
      const double value = guarded_value(
        subject, parameters, current_eta, points_[subject],
        "native BAYES population objective");
      if (!std::isfinite(value)) {
        return -std::numeric_limits<double>::infinity();
      }
      subject_values[subject] = value;
      total += value;
    }
    return -0.5 * total + prior + parameters.log_jacobian;
  }

  struct MuSystem {
    Matrix hessian;
    Vector mean;
  };

  MuSystem bayes_mu_system(
      const StochasticMuConfig& mu, const StochasticBayesMap& map,
      const StochasticBayesParameters& parameters, const Matrix& eta) const {
    const int p = static_cast<int>(mu.theta.size());
    Matrix hessian = Matrix::Zero(p, p);
    Vector score = Vector::Zero(p);
    const Vector beta = mu.beta(parameters);
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      Matrix covariance = subject_eta_covariance(
        map, parameters, subject);
      regularize_curvature(covariance, "native BAYES MU covariance");
      Eigen::LLT<Matrix> factor(covariance);
      if (factor.info() != Eigen::Success) {
        throw std::runtime_error("Native BAYES MU covariance factorization failed.");
      }
      const Matrix precision = factor.solve(
        Matrix::Identity(n_eta_, n_eta_));
      Matrix design(n_eta_, p);
      for (int column = 0; column < p; ++column) {
        design.col(column) = mu.design_columns[static_cast<std::size_t>(column)]
          .row(static_cast<Eigen::Index>(subject)).transpose();
      }
      const Vector centered = eta.row(
        static_cast<Eigen::Index>(subject)).transpose() + design * beta;
      hessian.noalias() += design.transpose() * precision * design;
      score.noalias() += design.transpose() * precision * centered;
    }
    regularize_curvature(hessian, "native BAYES MU information");
    Eigen::LLT<Matrix> factor(hessian);
    if (factor.info() != Eigen::Success) {
      throw std::runtime_error("Native BAYES MU information factorization failed.");
    }
    return MuSystem{hessian, factor.solve(score)};
  }

  static double bayes_mu_log_proposal(
      const StochasticMuConfig& mu,
      const StochasticBayesParameters& parameters, const Vector& beta,
      const MuSystem& system) {
    const Vector difference = beta - system.mean;
    Eigen::LLT<Matrix> factor(system.hessian);
    if (factor.info() != Eigen::Success) {
      return -std::numeric_limits<double>::infinity();
    }
    const Matrix lower = Matrix(factor.matrixL());
    const double logdet = 2.0 * lower.diagonal().array().log().sum();
    return 0.5 * logdet -
      0.5 * static_cast<double>(beta.size()) *
        std::log(2.0 * std::acos(-1.0)) -
      0.5 * difference.dot(system.hessian * difference) +
      mu.log_native_jacobian(parameters);
  }

  bool bayes_mu_step(
      const StochasticMuConfig& mu, const StochasticBayesMap& map,
      Vector& outer, StochasticBayesParameters& parameters, Matrix& eta,
      std::vector<double>& subject_values, double& current,
      const StochasticRuntime& runtime) {
    if (!mu.active || mu.theta.empty()) return false;
    const MuSystem system = bayes_mu_system(mu, map, parameters, eta);
    Eigen::LLT<Matrix> factor(system.hessian);
    if (factor.info() != Eigen::Success) return false;
    Vector normal(system.mean.size());
    for (Eigen::Index index = 0; index < normal.size(); ++index) {
      normal[index] = runtime.normal();
    }
    const Matrix upper = Matrix(factor.matrixU());
    const Vector candidate_beta = system.mean +
      upper.triangularView<Eigen::Upper>().solve(normal);
    StochasticBayesParameters candidate_parameters = parameters;
    mu.set_beta(candidate_parameters, candidate_beta);
    Vector candidate_outer;
    try {
      candidate_outer = map.encode(candidate_parameters);
    } catch (const std::exception&) {
      return false;
    }
    const Vector current_beta = mu.beta(parameters);
    Matrix candidate_eta = mu.recenter(eta, current_beta, candidate_beta);
    std::vector<double> candidate_values;
    const double candidate_logp = bayes_log_posterior(
      map, candidate_parameters, candidate_eta, candidate_values);
    const double log_ratio = candidate_logp - current +
      bayes_mu_log_proposal(mu, parameters, current_beta, system) -
      bayes_mu_log_proposal(
        mu, candidate_parameters, candidate_beta, system);
    if (std::isfinite(candidate_logp) &&
        std::log(runtime.uniform()) < log_ratio) {
      outer.swap(candidate_outer);
      parameters = std::move(candidate_parameters);
      eta.swap(candidate_eta);
      subject_values.swap(candidate_values);
      current = candidate_logp;
      return true;
    }
    return false;
  }

  template <class Values, class Center, class Precision>
  static double quadratic(
      const Values& value, const Center& center, const Precision& precision) {
    const int dimension = value.size();
    double result = 0.0;
    for (int row = 0; row < dimension; ++row) {
      const double left = value[row] - center[row];
      for (int column = 0; column < dimension; ++column) {
        result += left * precision(row, column) *
          (value[column] - center[column]);
      }
    }
    return result;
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
      if (supplied.size() != static_cast<int>(tapes_.size())) {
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
            static_cast<int>(tapes_.size()) * steps) {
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
    StochasticTransitionResult result = metropolis_native(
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

// Persistent native coordinator for the LibeR-optimized Gaussian-quadrature
// estimator.  The NONMEM-compatible policy deliberately keeps its established
// R/L-BFGS-B coordinator; this class removes R callbacks from adaptive proposal
// construction, signed-grid evaluation, score search, and exact finite-grid
// refinement without changing the quadrature objective.
