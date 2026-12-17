// Internal native execution owner. Included in namespace liberation.
// The synchronous caller keeps borrowed tapes alive. Only direct_value may
// be called by a worker. Recording, covariance expansion and release are
// serial operations, as are all random draws and output allocation.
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

struct StochasticSubjectOperations {
  std::function<std::unique_ptr<ObjectiveTape>(
    std::size_t, const StochasticBayesParameters&, const Vector&)> record;
  std::function<void(std::size_t)> release_borrowed;
  std::function<Matrix(std::size_t, const Matrix&)> expand_covariance;
  std::function<double(std::size_t, const StochasticBayesParameters&,
                       const Vector&)> direct_value;
};

class NativeStochasticContext {
 public:
  NativeStochasticContext(
      std::vector<ObjectiveTape*> tapes, const StochasticBayesParameters& initial,
      int n_eta, bool use_ode, double guard_radius, int native_threads,
      StochasticSubjectOperations operations)
      : operations_(std::move(operations)),
        n_theta_(static_cast<int>(initial.theta.size())), n_eta_(n_eta),
        n_sigma_(static_cast<int>(initial.sigma.size())),
        n_omega_(static_cast<int>(initial.omega.size())),
        domain_(initial.theta.size() + n_eta + initial.sigma.size() + initial.omega.size()),
        use_ode_(use_ode), guard_radius_(guard_radius), tapes_(std::move(tapes)),
        owned_tapes_(tapes_.size()), fused_enabled_(static_cast<bool>(operations_.direct_value)),
        native_threads_(fused_enabled_ ? native_threads : 1) {
    if (tapes_.empty() || n_eta < 0 || native_threads < 1 ||
        !std::isfinite(guard_radius_) || guard_radius_ <= 0.0 ||
        (use_ode_ && fused_enabled_)) {
      throw std::invalid_argument("Invalid native stochastic execution inputs.");
    }
    for (const auto* tape : tapes_) {
      if (!tape || tape->domain_names.size() != domain_) {
        throw std::invalid_argument("A persistent stochastic tape has an inconsistent domain.");
      }
    }
    points_.assign(tapes_.size(), std::vector<double>(domain_, 0.0));
    anchors_.assign(tapes_.size(), native_point(initial, Vector::Zero(n_eta_)));
    eta_positions_.reserve(static_cast<std::size_t>(n_eta_));
    for (int effect = 0; effect < n_eta_; ++effect) {
      eta_positions_.push_back(static_cast<std::size_t>(n_theta_ + effect));
    }
    if (native_threads_ > 1) {
      subject_pool_ = std::make_unique<NativeSubjectPool>(
        std::min(native_threads_, subjects()));
    }
  }

  ~NativeStochasticContext() { subject_pool_.reset(); }
  NativeStochasticContext(const NativeStochasticContext&) = delete;
  NativeStochasticContext& operator=(const NativeStochasticContext&) = delete;

  int subjects() const { return static_cast<int>(tapes_.size()); }
  int eta_dimension() const { return n_eta_; }
  std::size_t owned_tapes() const {
    return static_cast<std::size_t>(std::count_if(
      owned_tapes_.begin(), owned_tapes_.end(),
      [](const auto& tape) { return static_cast<bool>(tape); }));
  }

  struct Work {
    long long evaluations, laplace_mode_evaluations, fused_evaluations,
      recorded_evaluations, dispatches;
    int calls, laplace_refreshes, tape_records, tape_retapes, native_threads;
    bool fused_enabled, persistent_pool;
  };

  Work work() const {
    return Work{evaluations_, laplace_mode_evaluations_, fused_evaluations_,
                recorded_evaluations_, subject_pool_ ? subject_pool_->dispatches() : 0,
                calls_, laplace_refreshes_, tape_records_, tape_retapes_, native_threads_,
                fused_enabled_, static_cast<bool>(subject_pool_)};
  }

  static std::vector<double> native_point(
      const StochasticBayesParameters& parameters, const Vector& eta) {
    std::vector<double> point(parameters.theta.size() + eta.size() +
                              parameters.sigma.size() + parameters.omega.size(), 0.0);
    fill_point_native(point, parameters, eta);
    return point;
  }

  void evaluate(const StochasticBayesParameters& parameters,
                const ConstMatrixView& eta, const MatrixOutputView& values,
                const std::function<void()>& interrupt) {
    require_owner();
    values.require_shape(subjects(), 1);
    validate_dimensions(parameters, eta);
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
        values(static_cast<int>(subject), 0) = native_values[subject];
      }
      evaluations_ += static_cast<long long>(native_values.size());
      fused_evaluations_ += static_cast<long long>(native_values.size());
      return;
    }
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      Vector subject_eta(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect) {
        subject_eta[effect] = eta(static_cast<int>(subject), effect);
      }
      fill_point_native(points_[subject], parameters, subject_eta);
      const double value = guarded_value(
        subject, parameters, subject_eta, points_[subject],
        "persistent stochastic objective");
      values(static_cast<int>(subject), 0) = value;
      if ((subject + 1U) % 256U == 0U && interrupt) interrupt();
    }
  }

  LaplaceProposalResult laplace_proposal_native(
      const StochasticBayesParameters& native_parameters,
      const ConstMatrixView& starts, int maxit, double tolerance,
      const std::function<void()>& interrupt);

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

 private:
  // Destroy the pool before any callback, captured worker input or mutable
  // tape. The caller's lease outlives the entire native owner.
  const std::thread::id owner_ = std::this_thread::get_id();
  StochasticSubjectOperations operations_;
  int n_theta_ = 0;
  int n_eta_ = 0;
  int n_sigma_ = 0;
  int n_omega_ = 0;
  std::size_t domain_ = 0U;
  bool use_ode_ = false;
  double guard_radius_ = 0.5;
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
  bool fused_enabled_ = false;
  int native_threads_ = 1;
  long long fused_evaluations_ = 0;
  long long recorded_evaluations_ = 0;
  std::unique_ptr<NativeSubjectPool> subject_pool_;

  void require_owner() const {
    if (std::this_thread::get_id() != owner_) {
      throw std::logic_error("Stochastic execution must start on the owner thread.");
    }
  }

  void validate_dimensions(const StochasticBayesParameters& parameters,
                           const ConstMatrixView& eta) const {
    if (parameters.theta.size() != static_cast<std::size_t>(n_theta_) ||
        parameters.sigma.size() != static_cast<std::size_t>(n_sigma_) ||
        parameters.omega.size() != static_cast<std::size_t>(n_omega_) ||
        eta.ncol() != n_eta_ || eta.nrow() != subjects()) {
      throw std::invalid_argument("Persistent stochastic parameter dimensions changed.");
    }
  }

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
    return operations_.direct_value(subject, parameters, eta);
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
    require_owner();
    if (!operations_.record || subject >= tapes_.size()) {
      throw std::runtime_error("A stochastic tape cannot be rebuilt without its model and data.");
    }
    // All potentially throwing preparation precedes the commit. A failed
    // recording leaves the previous anchor, pointer and R root intact.
    auto anchor = native_point(parameters, eta);
    auto recorded = operations_.record(subject, parameters, eta);
    if (!recorded || recorded->domain_names.size() != domain_) {
      throw std::runtime_error("Stochastic replacement has an inconsistent domain.");
    }
    const bool borrowed = !owned_tapes_[subject];
    owned_tapes_[subject].swap(recorded);
    tapes_[subject] = owned_tapes_[subject].get();
    anchors_[subject].swap(anchor);
    if (borrowed && operations_.release_borrowed) operations_.release_borrowed(subject);
    ++tape_records_;
    if (retape) ++tape_retapes_;
  }

  double guarded_value(
      std::size_t subject, const StochasticBayesParameters& parameters,
      const Vector& eta, std::vector<double>& point,
      const std::string& context) {
    if (fused_enabled_) {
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
    if (operations_.expand_covariance) return operations_.expand_covariance(subject, base);
    if (base.rows() != n_eta_) {
      throw std::invalid_argument("Expanded random effects require a retained model engine.");
    }
    return base;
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

  static void fill_point_native(
      std::vector<double>& point, const StochasticBayesParameters& parameters,
      const Vector& eta) {
    const std::size_t theta = parameters.theta.size();
    const std::size_t sigma = theta + static_cast<std::size_t>(eta.size());
    const std::size_t omega = sigma + parameters.sigma.size();
    if (omega + parameters.omega.size() != point.size()) {
      throw std::invalid_argument("Stochastic point dimensions changed.");
    }
    std::copy(parameters.theta.begin(), parameters.theta.end(), point.begin());
    for (Eigen::Index effect = 0; effect < eta.size(); ++effect) {
      point[theta + static_cast<std::size_t>(effect)] = eta[effect];
    }
    std::copy(parameters.sigma.begin(), parameters.sigma.end(), point.begin() + sigma);
    std::copy(parameters.omega.begin(), parameters.omega.end(), point.begin() + omega);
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
};
