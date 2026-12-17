// BAYES transition/adaptation schedule with an explicit RNG/interrupt port.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// The caller supplies the existing R RNG; draw order, distributions, proposal
// schedules, MU updates, OMEGA Gibbs steps and subject reductions are unchanged.
BayesSampleResult NativeStochasticContext::bayes_sample_native(
      const StochasticBayesMap& map, const StochasticMuConfig& mu, int n_burn, int n_sample, int n_thin,
      double step_scale, double eta_step, bool adapt,
      const std::string& outer_kernel, int adaptive_start,
      int adaptive_interval, double target_acceptance,
      double delayed_rejection_scale,
      const std::string& eta_kernel, int eta_refresh, int eta_maxit,
      double eta_tolerance, double eta_df, double eta_rescue_probability,
      double eta_parameter_refresh, double eta_low_acceptance,
      bool gibbs_omega,
      const StochasticRuntime& runtime) {
    require_owner();
    if (n_burn < 0 || n_sample < 1 || n_thin < 1 ||
        !std::isfinite(step_scale) || step_scale <= 0.0 ||
        !std::isfinite(eta_step) || eta_step <= 0.0 ||
        adaptive_start < 2 || adaptive_interval < 1 ||
        !std::isfinite(target_acceptance) || target_acceptance <= 0.0 ||
        target_acceptance >= 1.0 ||
        !std::isfinite(delayed_rejection_scale) ||
        delayed_rejection_scale < 0.0 || delayed_rejection_scale >= 1.0 ||
        (outer_kernel != "isotropic" &&
         outer_kernel != "adaptive_metropolis") ||
        (eta_kernel != "random_walk" && eta_kernel != "laplace" &&
         eta_kernel != "student_t") ||
        eta_refresh < 1 || eta_maxit < 1 || !std::isfinite(eta_tolerance) ||
        eta_tolerance <= 0.0 || !std::isfinite(eta_df) || eta_df <= 2.0 ||
        !std::isfinite(eta_rescue_probability) ||
        eta_rescue_probability < 0.0 || eta_rescue_probability >= 1.0 ||
        !std::isfinite(eta_parameter_refresh) || eta_parameter_refresh <= 0.0 ||
        !std::isfinite(eta_low_acceptance) || eta_low_acceptance < 0.0 ||
        eta_low_acceptance >= 1.0) {
      throw std::invalid_argument("Native BAYES controls are invalid.");
    }
    Vector outer(static_cast<Eigen::Index>(map.start().size()));
    for (std::size_t index = 0; index < map.start().size(); ++index) {
      outer[static_cast<Eigen::Index>(index)] = map.start()[index];
    }
    StochasticBayesParameters parameters = map.decode(outer);
    const auto columns = parameters.theta.size() + parameters.sigma.size() +
      parameters.omega.size() + tapes_.size() * static_cast<std::size_t>(n_eta_) + 1U;
    const int limit = std::numeric_limits<int>::max();
    if (!runtime.chain_output || columns > static_cast<std::size_t>(limit) ||
        n_sample > (limit - 1 - n_burn) / n_thin) {
      throw std::invalid_argument("Invalid native BAYES chain dimensions.");
    }
    Matrix eta = Matrix::Zero(
      static_cast<Eigen::Index>(tapes_.size()), n_eta_);
    std::vector<double> subject_values;
    double current = bayes_log_posterior(
      map, parameters, eta, subject_values);
    if (!std::isfinite(current)) {
      throw std::domain_error("Initial native BAYES posterior is not finite.");
    }

    const int total_iterations = n_burn + n_sample * n_thin;
    // Allocate once on the coordinator, with no active worker, after validating
    // controls and the starting posterior. Only this loop writes the chain.
    const int output_columns = static_cast<int>(columns);
    const auto chain = runtime.chain_output(n_sample, output_columns);
    chain.require_shape(n_sample, output_columns);
    std::vector<int> random_positions;
    random_positions.reserve(map.dimension());
    for (int position = 0; position < static_cast<int>(map.dimension()); ++position) {
      bool linked = false;
      if (mu.active) {
        for (int theta : mu.theta) {
          if (map.theta_outer_position(theta) == position) {
            linked = true;
            break;
          }
        }
      }
      if (!linked) random_positions.push_back(position);
    }
    struct GibbsOmega {
      int native_index;
      int outer_position;
      int effect;
      double shape;
      double rate;
    };
    std::vector<GibbsOmega> gibbs_omegas;
    if (gibbs_omega && n_eta_ == map.omega_covariance(parameters).rows()) {
      for (int native_index = 0;
           native_index < static_cast<int>(parameters.omega.size());
           ++native_index) {
        double shape = 0.0, rate = 0.0;
        const int outer_position = map.omega_outer_position(native_index);
        const int effect = map.omega_effect(native_index);
        if (outer_position >= 0 && effect >= 0 &&
            map.diagonal_omega_inverse_gamma(native_index, shape, rate)) {
          gibbs_omegas.push_back(GibbsOmega{
            native_index, outer_position, effect, shape, rate});
        }
      }
      for (const GibbsOmega& update : gibbs_omegas) {
        random_positions.erase(std::remove(
          random_positions.begin(), random_positions.end(),
          update.outer_position), random_positions.end());
      }
    }
    const int dimension = static_cast<int>(random_positions.size());
    Matrix proposal_root = Matrix::Identity(dimension, dimension) * step_scale;
    Matrix proposal_covariance = proposal_root * proposal_root.transpose();
    Vector adaptive_mean = Vector::Zero(dimension);
    Matrix adaptive_m2 = Matrix::Zero(dimension, dimension);
    double log_multiplier = 0.0;
    int adaptive_n = 0;
    int covariance_updates = 0;
    int covariance_regularizations = 0;
    int accepted_outer = 0, attempted_outer = 0;
    int accepted_delayed = 0, attempted_delayed = 0;
    int accepted_eta = 0, attempted_eta = 0;
    int accepted_mu = 0, attempted_mu = 0;
    int gibbs_omega_updates = 0, gibbs_omega_draws = 0;
    int keep = 0;
    int omega_factorizations = 0, omega_cache_hits = 0;
    std::vector<double> cached_omega;
    std::vector<Matrix> eta_roots(tapes_.size());
    Matrix eta_proposal_modes;
    std::vector<Matrix> eta_proposal_roots;
    std::vector<Matrix> eta_proposal_precisions;
    std::vector<double> eta_proposal_anchor;
    bool eta_force_refresh = false;
    int eta_refreshes = 0, eta_refresh_failures = 0;
    int eta_rescue_iterations = 0, eta_parameter_refreshes = 0;
    int eta_acceptance_refreshes = 0, eta_fallback_iterations = 0;
    std::string eta_last_error;

    for (int iteration = 1; iteration <= total_iterations; ++iteration) {
      bool accepted_outer_iteration = false;
      if (dimension > 0) {
        Vector normals(dimension);
        for (int index = 0; index < dimension; ++index) {
          normals[index] = runtime.normal();
        }
        Vector candidate_outer = outer;
        const Vector increment = proposal_root * normals;
        for (int index = 0; index < dimension; ++index) {
          candidate_outer[random_positions[static_cast<std::size_t>(index)]] +=
            increment[index];
        }
        double candidate_logp = -std::numeric_limits<double>::infinity();
        StochasticBayesParameters candidate_parameters;
        std::vector<double> candidate_values;
        if (map.in_bounds(candidate_outer)) {
          try {
            candidate_parameters = map.decode(candidate_outer);
            candidate_logp = bayes_log_posterior(
              map, candidate_parameters, eta, candidate_values);
          } catch (const std::exception&) {
            candidate_logp = -std::numeric_limits<double>::infinity();
          }
        }
        ++attempted_outer;
        const double first_log_alpha = std::min(0.0, candidate_logp - current);
        if (std::log(runtime.uniform()) < first_log_alpha) {
          outer.swap(candidate_outer);
          parameters = std::move(candidate_parameters);
          subject_values.swap(candidate_values);
          current = candidate_logp;
          ++accepted_outer;
          accepted_outer_iteration = true;
        } else if (delayed_rejection_scale > 0.0) {
          ++attempted_delayed;
          Vector second_normal(dimension);
          for (int index = 0; index < dimension; ++index) {
            second_normal[index] = runtime.normal();
          }
          Vector second_outer = outer;
          const Vector second_increment = delayed_rejection_scale *
            proposal_root * second_normal;
          for (int index = 0; index < dimension; ++index) {
            second_outer[random_positions[static_cast<std::size_t>(index)]] +=
              second_increment[index];
          }
          double second_logp = -std::numeric_limits<double>::infinity();
          StochasticBayesParameters second_parameters;
          std::vector<double> second_values;
          if (map.in_bounds(second_outer)) {
            try {
              second_parameters = map.decode(second_outer);
              second_logp = bayes_log_posterior(
                map, second_parameters, eta, second_values);
            } catch (const std::exception&) {
              second_logp = -std::numeric_limits<double>::infinity();
            }
          }
          ++attempted_outer;
          if (std::isfinite(second_logp)) {
            Vector first_from_current(dimension);
            Vector first_from_second(dimension);
            for (int index = 0; index < dimension; ++index) {
              const int position = random_positions[
                static_cast<std::size_t>(index)];
              first_from_current[index] = candidate_outer[position] - outer[position];
              first_from_second[index] = candidate_outer[position] -
                second_outer[position];
            }
            const double reverse_first_alpha = std::min(
              0.0, candidate_logp - second_logp);
            const double correction = second_logp - current -
              0.5 * gaussian_quadratic(first_from_second, proposal_root) +
              0.5 * gaussian_quadratic(first_from_current, proposal_root) +
              log_one_minus_acceptance(reverse_first_alpha) -
              log_one_minus_acceptance(first_log_alpha);
            if (std::log(runtime.uniform()) < std::min(0.0, correction)) {
              outer.swap(second_outer);
              parameters = std::move(second_parameters);
              subject_values.swap(second_values);
              current = second_logp;
              ++accepted_outer;
              ++accepted_delayed;
              accepted_outer_iteration = true;
            }
          }
        }
      }

      if (mu.active) {
        ++attempted_mu;
        if (bayes_mu_step(
              mu, map, outer, parameters, eta, subject_values, current, runtime)) {
          ++accepted_mu;
        }
      }

      for (const GibbsOmega& update : gibbs_omegas) {
        double sum_squares = 0.0;
        for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
          const double value = eta(
            static_cast<Eigen::Index>(subject), update.effect);
          sum_squares += value * value;
        }
        const double posterior_shape = update.shape +
          0.5 * static_cast<double>(tapes_.size());
        const double posterior_rate = update.rate + 0.5 * sum_squares;
        ++gibbs_omega_updates;
        bool updated = false;
        for (int attempt = 0; attempt < 10000 && !updated; ++attempt) {
          ++gibbs_omega_draws;
          const double precision = runtime.gamma(
            posterior_shape, 1.0 / posterior_rate);
          if (!(precision > 0.0) || !std::isfinite(precision)) continue;
          StochasticBayesParameters candidate_parameters = parameters;
          candidate_parameters.omega[static_cast<std::size_t>(
            update.native_index)] = 1.0 / precision;
          Vector candidate_outer;
          try {
            candidate_outer = map.encode(candidate_parameters);
          } catch (const std::exception&) {
            continue;
          }
          std::vector<double> candidate_values;
          const double candidate_logp = bayes_log_posterior(
            map, candidate_parameters, eta, candidate_values);
          if (!std::isfinite(candidate_logp)) continue;
          outer.swap(candidate_outer);
          parameters = std::move(candidate_parameters);
          subject_values.swap(candidate_values);
          current = candidate_logp;
          updated = true;
        }
        if (!updated) {
          throw std::runtime_error(
            "Conjugate OMEGA update could not draw inside parameter bounds.");
        }
      }

      bool eta_independence = false;
      if (n_eta_ > 0 && eta_kernel != "random_walk") {
        std::vector<double> anchor;
        anchor.reserve(parameters.theta.size() + parameters.sigma.size() +
                       parameters.omega.size());
        anchor.insert(anchor.end(), parameters.theta.begin(), parameters.theta.end());
        anchor.insert(anchor.end(), parameters.sigma.begin(), parameters.sigma.end());
        anchor.insert(anchor.end(), parameters.omega.begin(), parameters.omega.end());
        bool parameter_refresh = eta_proposal_anchor.size() != anchor.size();
        if (!parameter_refresh && !anchor.empty()) {
          double movement = 0.0;
          for (std::size_t index = 0; index < anchor.size(); ++index) {
            movement = std::max(
              movement, std::abs(anchor[index] - eta_proposal_anchor[index]) /
                (1.0 + std::abs(eta_proposal_anchor[index])));
          }
          parameter_refresh = movement > eta_parameter_refresh;
        }
        const bool scheduled = eta_proposal_anchor.empty() ||
          (iteration - 1) % eta_refresh == 0;
        if (scheduled || parameter_refresh || eta_force_refresh) {
          if (parameter_refresh && !eta_proposal_anchor.empty()) {
            ++eta_parameter_refreshes;
          }
          try {
            const LaplaceProposalResult proposal = laplace_proposal_native(
              parameters, ConstMatrixView(eta.data(), eta.rows(), eta.cols()),
              eta_maxit, eta_tolerance, runtime.interrupt);
            eta_proposal_modes = proposal.modes;
            eta_proposal_roots = proposal.roots;
            eta_proposal_precisions = proposal.precisions;
            eta_proposal_anchor = anchor;
            eta_force_refresh = false;
            ++eta_refreshes;
          } catch (const std::exception& error) {
            ++eta_refresh_failures;
            eta_last_error = error.what();
          }
        }
        eta_independence = eta_proposal_modes.rows() ==
          static_cast<int>(tapes_.size());
        if (!eta_independence) {
          ++eta_fallback_iterations;
        } else if (eta_rescue_probability > 0.0 &&
                   runtime.uniform() < eta_rescue_probability) {
          eta_independence = false;
          ++eta_rescue_iterations;
        }
      }

      if (n_eta_ > 0) {
        const int accepted_eta_before = accepted_eta;
        const int attempted_eta_before = attempted_eta;
        if (!eta_independence && cached_omega != parameters.omega) {
          std::vector<Matrix> covariance_groups;
          std::vector<Matrix> root_groups;
          for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
            Matrix covariance = subject_eta_covariance(
              map, parameters, subject);
            regularize_curvature(covariance, "native BAYES ETA covariance");
            std::size_t group = covariance_groups.size();
            for (std::size_t candidate = 0;
                 candidate < covariance_groups.size(); ++candidate) {
              const Matrix& established = covariance_groups[candidate];
              if (established.rows() == covariance.rows() &&
                  established.cols() == covariance.cols() &&
                  (established.array() == covariance.array()).all()) {
                group = candidate;
                break;
              }
            }
            if (group < root_groups.size()) {
              eta_roots[subject] = root_groups[group];
              continue;
            }
            Eigen::LLT<Matrix> factor(covariance);
            if (factor.info() != Eigen::Success) {
              throw std::runtime_error(
                "Native BAYES ETA covariance factorization failed.");
            }
            Matrix root(factor.matrixL());
            covariance_groups.push_back(covariance);
            root_groups.push_back(root);
            eta_roots[subject] = std::move(root);
          }
          cached_omega = parameters.omega;
          omega_factorizations += static_cast<int>(root_groups.size());
        } else if (!eta_independence) {
          ++omega_cache_hits;
        }
        Matrix eta_normals(
          static_cast<Eigen::Index>(tapes_.size()), n_eta_);
        // Match R's matrix(rnorm(), n_subjects, n_eta) column ordering.
        for (int effect = 0; effect < n_eta_; ++effect) {
          for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
            eta_normals(static_cast<Eigen::Index>(subject), effect) =
              runtime.normal();
          }
        }
        std::vector<double> eta_log_uniforms(tapes_.size());
        for (double& value : eta_log_uniforms) {
          value = std::log(runtime.uniform());
        }
        std::ostringstream messages;
        if (fused_enabled_ && native_threads_ > 1 && tapes_.size() > 1U) {
          struct EtaCandidate {
            Vector eta;
            std::vector<double> point;
            double current_quad = 0.0;
            double candidate_quad = 0.0;
            double value = std::numeric_limits<double>::infinity();
          };
          std::vector<EtaCandidate> candidates(tapes_.size());
          for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
            EtaCandidate& candidate = candidates[subject];
            candidate.eta.resize(n_eta_);
            if (eta_independence) {
              Vector proposal_mode(n_eta_);
              for (int effect = 0; effect < n_eta_; ++effect) {
                proposal_mode[effect] = eta_proposal_modes(
                  static_cast<int>(subject), effect);
              }
              const Matrix& root = eta_proposal_roots[
                static_cast<int>(subject)];
              const Matrix& proposal_precision =
                eta_proposal_precisions[static_cast<int>(subject)];
              Vector current_eta(n_eta_);
              const double proposal_scale = eta_kernel == "student_t" ?
                std::sqrt(eta_df / runtime.chisq(eta_df)) : 1.0;
              for (int row = 0; row < n_eta_; ++row) {
                current_eta[row] = eta(
                  static_cast<Eigen::Index>(subject), row);
                double increment = 0.0;
                for (int column = 0; column < n_eta_; ++column) {
                  increment += root(row, column) * eta_normals(
                    static_cast<Eigen::Index>(subject), column);
                }
                candidate.eta[row] = proposal_mode[row] +
                  proposal_scale * increment;
              }
              Vector candidate_eta_r = candidate.eta;
              candidate.current_quad = quadratic(
                current_eta, proposal_mode, proposal_precision);
              candidate.candidate_quad = quadratic(
                candidate_eta_r, proposal_mode, proposal_precision);
            } else {
              candidate.eta = eta.row(
                static_cast<Eigen::Index>(subject)).transpose() +
                eta_step * eta_roots[subject] * eta_normals.row(
                  static_cast<Eigen::Index>(subject)).transpose();
            }
            candidate.point = points_[subject];
            fill_point_native(candidate.point, parameters, candidate.eta);
          }
          parallel_subjects(tapes_.size(), [&](std::size_t subject) {
            candidates[subject].value = direct_value_raw(
              subject, parameters, candidates[subject].eta);
          });
          evaluations_ += static_cast<long long>(tapes_.size());
          fused_evaluations_ += static_cast<long long>(tapes_.size());
          for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
            EtaCandidate& candidate = candidates[subject];
            ++attempted_eta;
            double log_ratio = -0.5 *
              (candidate.value - subject_values[subject]);
            if (eta_independence && std::isfinite(candidate.value)) {
              if (eta_kernel == "student_t") {
                log_ratio += 0.5 * (eta_df + static_cast<double>(n_eta_)) *
                  (std::log1p(candidate.candidate_quad / eta_df) -
                   std::log1p(candidate.current_quad / eta_df));
              } else {
                log_ratio += 0.5 *
                  (candidate.candidate_quad - candidate.current_quad);
              }
            }
            if (std::isfinite(candidate.value) &&
                eta_log_uniforms[subject] < log_ratio) {
              eta.row(static_cast<Eigen::Index>(subject)) =
                candidate.eta.transpose();
              points_[subject].swap(candidate.point);
              current -= 0.5 *
                (candidate.value - subject_values[subject]);
              subject_values[subject] = candidate.value;
              ++accepted_eta;
            }
          }
        } else for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
          Vector candidate_eta(n_eta_);
          double current_quad = 0.0;
          Vector proposal_mode;
          Matrix proposal_precision;
          if (eta_independence) {
            proposal_mode = Vector(n_eta_);
            for (int effect = 0; effect < n_eta_; ++effect) {
              proposal_mode[effect] = eta_proposal_modes(
                static_cast<int>(subject), effect);
            }
            const Matrix& root = eta_proposal_roots[
              static_cast<int>(subject)];
            proposal_precision = eta_proposal_precisions[static_cast<int>(subject)];
            Vector current_eta(n_eta_);
            const double proposal_scale = eta_kernel == "student_t" ?
              std::sqrt(eta_df / runtime.chisq(eta_df)) : 1.0;
            for (int row = 0; row < n_eta_; ++row) {
              current_eta[row] = eta(static_cast<Eigen::Index>(subject), row);
              double increment = 0.0;
              for (int column = 0; column < n_eta_; ++column) {
                increment += root(row, column) * eta_normals(
                  static_cast<Eigen::Index>(subject), column);
              }
              candidate_eta[row] = proposal_mode[row] +
                proposal_scale * increment;
            }
            current_quad = quadratic(
              current_eta, proposal_mode, proposal_precision);
          } else {
            candidate_eta = eta.row(
              static_cast<Eigen::Index>(subject)).transpose() +
              eta_step * eta_roots[subject] * eta_normals.row(
                static_cast<Eigen::Index>(subject)).transpose();
          }
          std::vector<double> candidate_point = points_[subject];
          fill_point_native(
            candidate_point, parameters, candidate_eta);
          const double candidate_value = guarded_value(
            subject, parameters, candidate_eta, candidate_point,
            "native BAYES stochastic objective");
          ++attempted_eta;
          double log_ratio = -0.5 *
            (candidate_value - subject_values[subject]);
          if (eta_independence && std::isfinite(candidate_value)) {
            Vector candidate_eta_r = candidate_eta;
            const double candidate_quad = quadratic(
              candidate_eta_r, proposal_mode, proposal_precision);
            if (eta_kernel == "student_t") {
              log_ratio += 0.5 * (eta_df + static_cast<double>(n_eta_)) *
                (std::log1p(candidate_quad / eta_df) -
                 std::log1p(current_quad / eta_df));
            } else {
              log_ratio += 0.5 * (candidate_quad - current_quad);
            }
          }
          if (std::isfinite(candidate_value) &&
              eta_log_uniforms[subject] < log_ratio) {
            eta.row(static_cast<Eigen::Index>(subject)) =
              candidate_eta.transpose();
            points_[subject].swap(candidate_point);
            current -= 0.5 * (candidate_value - subject_values[subject]);
            subject_values[subject] = candidate_value;
            ++accepted_eta;
          }
        }
        if (eta_independence) {
          const double acceptance =
            static_cast<double>(accepted_eta - accepted_eta_before) /
            static_cast<double>(std::max(
              attempted_eta - attempted_eta_before, 1));
          if (acceptance < eta_low_acceptance) {
            eta_force_refresh = true;
            ++eta_acceptance_refreshes;
          }
        }
      }

      if (dimension > 0 && outer_kernel == "adaptive_metropolis") {
        ++adaptive_n;
        Vector adaptive_value(dimension);
        for (int index = 0; index < dimension; ++index) {
          adaptive_value[index] = outer[
            random_positions[static_cast<std::size_t>(index)]];
        }
        const Vector delta = adaptive_value - adaptive_mean;
        adaptive_mean += delta / static_cast<double>(adaptive_n);
        adaptive_m2 += delta * (adaptive_value - adaptive_mean).transpose();
        if (adapt && iteration <= n_burn) {
          const double gain = std::min(
            0.02, std::pow(static_cast<double>(adaptive_n + 10), -0.6));
          log_multiplier += gain *
            ((accepted_outer_iteration ? 1.0 : 0.0) - target_acceptance);
          if (adaptive_n >= adaptive_start &&
              adaptive_n % adaptive_interval == 0) {
            const Matrix empirical = adaptive_m2 /
              static_cast<double>(std::max(adaptive_n - 1, 1));
            const double optimal = 2.38 * 2.38 /
              static_cast<double>(std::max(dimension, 1));
            const double ridge = step_scale * step_scale * 1e-3;
            Matrix candidate = std::exp(2.0 * log_multiplier) *
              (optimal * empirical +
               Matrix::Identity(dimension, dimension) * ridge);
            const double jitter = regularize_curvature(
              candidate, "adaptive native BAYES population proposal");
            covariance_regularizations += jitter > 0.0 ? 1 : 0;
            Eigen::LLT<Matrix> factor(candidate);
            if (factor.info() != Eigen::Success) {
              throw std::runtime_error(
                "Adaptive native BAYES proposal factorization failed.");
            }
            proposal_covariance = candidate;
            proposal_root = Matrix(factor.matrixL());
            ++covariance_updates;
          }
        }
      } else if (dimension > 0 && adapt && iteration <= n_burn &&
                 iteration % 50 == 0) {
        const double rate = static_cast<double>(accepted_outer) /
          static_cast<double>(std::max(attempted_outer, 1));
        step_scale *= std::exp(rate > 0.3 ? 0.1 : -0.1);
        proposal_root = Matrix::Identity(dimension, dimension) * step_scale;
        proposal_covariance = proposal_root * proposal_root.transpose();
      }

      if (iteration > n_burn && (iteration - n_burn) % n_thin == 0) {
        int column = 0;
        for (double value : parameters.theta) chain(keep, column++) = value;
        for (double value : parameters.sigma) chain(keep, column++) = value;
        for (double value : parameters.omega) chain(keep, column++) = value;
        for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
          for (int effect = 0; effect < n_eta_; ++effect) {
            chain(keep, column++) = eta(
              static_cast<Eigen::Index>(subject), effect);
          }
        }
        chain(keep, column) = current;
        ++keep;
      }
      if (iteration % 50 == 0 && runtime.interrupt) runtime.interrupt();
    }
    ++calls_;
    return BayesSampleResult{
      std::move(parameters.theta),
      std::move(parameters.sigma),
      std::move(parameters.omega),
      std::move(eta),
      current,
      static_cast<double>(accepted_outer) /
        static_cast<double>(std::max(attempted_outer, 1)),
      static_cast<double>(accepted_eta) /
        static_cast<double>(std::max(attempted_eta, 1)),
      accepted_outer,
      attempted_outer,
      accepted_delayed,
      attempted_delayed,
      delayed_rejection_scale,
      accepted_eta,
      attempted_eta,
      accepted_mu,
      attempted_mu,
      static_cast<double>(accepted_mu) /
        static_cast<double>(std::max(attempted_mu, 1)),
      static_cast<int>(gibbs_omegas.size()),
      gibbs_omega_updates,
      gibbs_omega_draws,
      outer_kernel == "adaptive_metropolis" ?
        std::exp(log_multiplier) : step_scale,
      covariance_updates,
      covariance_regularizations,
      std::move(proposal_covariance),
      std::exp(log_multiplier),
      omega_factorizations,
      omega_cache_hits,
      eta_kernel,
      eta_refreshes,
      eta_refresh_failures,
      eta_rescue_iterations,
      eta_parameter_refreshes,
      eta_acceptance_refreshes,
      eta_fallback_iterations,
      eta_last_error,
      "persistent-native-cpp-bayes-coordinator"};
}
