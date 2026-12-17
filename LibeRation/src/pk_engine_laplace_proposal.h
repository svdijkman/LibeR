// Native conditional-mode/curvature proposal service.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// Retaping, safeguarded restarts, accepted curvature and root construction
// remain one operation so that no stale curvature can cross this interface.
LaplaceProposalResult NativeStochasticContext::laplace_proposal_native(
      const StochasticBayesParameters& native_parameters,
      const ConstMatrixView& starts, int maxit, double tolerance,
      const std::function<void()>& interrupt) {
    require_owner();
    validate_stochastic_parameters_native(
      ConstVectorView<double>(native_parameters.theta.data(), native_parameters.theta.size()),
      starts,
      ConstVectorView<double>(native_parameters.sigma.data(), native_parameters.sigma.size()),
      ConstVectorView<double>(native_parameters.omega.data(), native_parameters.omega.size()),
      n_theta_, n_eta_, n_sigma_, n_omega_, static_cast<int>(tapes_.size()));
    if (maxit < 1 || !std::isfinite(tolerance) || tolerance <= 0.0) {
      throw std::invalid_argument(
        "Persistent f-SAEM mode controls are invalid.");
    }
    Matrix modes(
      static_cast<int>(tapes_.size()), n_eta_);
    std::vector<double> values(tapes_.size());
    std::vector<Matrix> roots(tapes_.size());
    std::vector<Matrix> precisions(tapes_.size());
    std::vector<double> jitters(tapes_.size());
    int total_iterations = 0;
    int total_evaluations = 0;
    int total_gradient_evaluations = 0;
    int restarts = 0;
    int relative_convergence = 0;
    int newton_convergence = 0;
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      Vector starting_eta(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect)
        starting_eta[effect] = starts(static_cast<int>(subject), effect);
      fill_point_native(points_[subject], native_parameters, starting_eta);
      Vector start(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect) {
        start[effect] = starts(static_cast<int>(subject), effect);
      }
      EtaModeResult mode;
      Matrix accepted_hessian;
      bool has_hessian = false;
      bool converged = false;
      for (int restart = 0; restart < 8 && !converged; ++restart) {
        // Any curvature calculated below belongs to the candidate produced by
        // this mode search only.  A restarted search must never reuse it.
        has_hessian = false;
        try {
          mode = objective_eta_mode_native(
            *tapes_[subject], points_[subject], eta_positions_, ConstVectorView<double>(start.data(), start.size()),
            maxit, tolerance, false, nullptr, false, interrupt);
        } catch (const TapePathChange& change) {
          Vector anchor(n_eta_);
          for (int effect = 0; effect < n_eta_; ++effect) {
            const std::size_t position = eta_positions_[
              static_cast<std::size_t>(effect)];
            anchor[effect] = change.point().size() > position ?
              change.point()[position] : start[effect];
            start[effect] = anchor[effect];
          }
          record_subject_tape(subject, native_parameters, anchor, true);
          Vector starting_eta(n_eta_);
          for (int effect = 0; effect < n_eta_; ++effect)
            starting_eta[effect] = starts(static_cast<int>(subject), effect);
          fill_point_native(points_[subject], native_parameters, starting_eta);
          ++restarts;
          continue;
        }
        total_iterations += mode.iterations;
        total_evaluations += mode.evaluations;
        total_gradient_evaluations +=
          mode.gradient_evaluations;
        const Vector par = mode.par;
        const Vector gradient = mode.gradient;
        const double value = mode.value;
        std::vector<double> mode_point = points_[subject];
        Vector eta_eigen(n_eta_), gradient_eigen(n_eta_);
        double gradient_norm = 0.0;
        for (int effect = 0; effect < n_eta_; ++effect) {
          eta_eigen[effect] = par[effect];
          gradient_eigen[effect] = gradient[effect];
          gradient_norm = std::max(
            gradient_norm, std::abs(gradient_eigen[effect]));
          mode_point[eta_positions_[static_cast<std::size_t>(effect)]] =
            eta_eigen[effect];
        }
        converged = mode.convergence == 0;
        if (!converged && std::isfinite(value) &&
            gradient_eigen.allFinite() && std::isfinite(gradient_norm) &&
            gradient_norm <= std::max(
              10.0 * tolerance, tolerance * (1.0 + std::abs(value)))) {
          converged = true;
          ++relative_convergence;
        }
        if (!converged && std::isfinite(value) &&
            gradient_eigen.allFinite()) {
          try {
            accepted_hessian = objective_eta_hessian(
              *tapes_[subject], mode_point, eta_positions_);
            const double jitter = regularize_curvature(
              accepted_hessian, "f-SAEM conditional curvature");
            const Vector displacement =
              accepted_hessian.ldlt().solve(gradient_eigen);
            has_hessian = true;
            if (displacement.allFinite() &&
                displacement.lpNorm<Eigen::Infinity>() <=
                  std::sqrt(tolerance) *
                  (1.0 + eta_eigen.lpNorm<Eigen::Infinity>())) {
              converged = true;
              ++newton_convergence;
              jitters[subject] = jitter;
            }
          } catch (const std::exception&) {
            has_hessian = false;
          }
        }
        if (!converged) {
          start = par;
          ++restarts;
        }
      }
      if (!converged) {
        throw std::runtime_error(
          "Persistent f-SAEM conditional mode failed for subject " +
          std::to_string(subject + 1U) + ".");
      }
      const Vector par = mode.par;
      std::vector<double> mode_point = points_[subject];
      for (int effect = 0; effect < n_eta_; ++effect) {
        modes(static_cast<int>(subject), effect) = par[effect];
        mode_point[eta_positions_[static_cast<std::size_t>(effect)]] =
          par[effect];
      }
      if (!has_hessian) {
        try {
          accepted_hessian = objective_eta_hessian(
            *tapes_[subject], mode_point, eta_positions_);
        } catch (const TapePathChange&) {
          Vector anchor(n_eta_);
          for (int effect = 0; effect < n_eta_; ++effect) {
            anchor[effect] = par[effect];
          }
          record_subject_tape(subject, native_parameters, anchor, true);
          accepted_hessian = objective_eta_hessian(
            *tapes_[subject], mode_point, eta_positions_);
        }
        jitters[subject] = regularize_curvature(
          accepted_hessian, "f-SAEM conditional curvature");
      }
      Eigen::LLT<Matrix> precision_factor(accepted_hessian);
      if (precision_factor.info() != Eigen::Success) {
        throw std::runtime_error(
          "f-SAEM conditional precision factorization failed.");
      }
      Matrix covariance = 2.0 * precision_factor.solve(
        Matrix::Identity(n_eta_, n_eta_));
      covariance = 0.5 * (covariance + covariance.transpose()).eval();
      Eigen::LLT<Matrix> covariance_factor(covariance);
      if (covariance_factor.info() != Eigen::Success) {
        throw std::runtime_error(
          "f-SAEM proposal covariance factorization failed.");
      }
      roots[static_cast<int>(subject)] = Matrix(covariance_factor.matrixL());
      precisions[static_cast<int>(subject)] = 0.5 * accepted_hessian;
      values[subject] =
        mode.value;
      if ((subject + 1U) % 32U == 0U && interrupt) interrupt();
    }
    laplace_refreshes_ += 1;
    laplace_mode_evaluations_ += total_evaluations;
    return LaplaceProposalResult{std::move(modes), std::move(values),
      std::move(roots), std::move(precisions), std::move(jitters),
      total_iterations, total_evaluations, total_gradient_evaluations,
      restarts, relative_convergence, newton_convergence};
}
