// Native signed-grid reduction and score kernel; proposal derivatives and
// coordinator policies remain in pk_engine_quadrature.h.
// Internal fragment included inside namespace liberation by pk_engine.cpp.

NativeGqEvaluation NativeStochasticContext::quadrature(
      const StochasticBayesParameters& parameters, const Matrix& nodes,
      const Vector& log_measure, const Vector& measure_sign,
      const Matrix& modes, const std::vector<Matrix>& roots,
      bool gradient, const std::function<void()>& interrupt) {
    require_owner();
    const Eigen::Index draws = nodes.rows();
    if (draws < 1 || nodes.cols() != n_eta_ ||
        log_measure.size() != draws || measure_sign.size() != draws ||
        modes.rows() != static_cast<Eigen::Index>(tapes_.size()) ||
        modes.cols() != n_eta_ || roots.size() != tapes_.size()) {
      throw std::invalid_argument("Native GQ proposal dimensions are inconsistent.");
    }
    for (const Matrix& root : roots) {
      if (root.rows() != n_eta_ || root.cols() != n_eta_ ||
          !root.allFinite()) {
        throw std::invalid_argument("A native GQ proposal root is invalid.");
      }
    }
    NativeGqEvaluation result;
    result.value = 0.0;
    result.native_gradient = Vector::Zero(static_cast<Eigen::Index>(domain_));
    result.modes = modes;
    result.effective_points.assign(tapes_.size(), 0.0);
    result.cancellation_ratio.assign(tapes_.size(), 0.0);
    result.valid = true;
    const double log_two_pi = std::log(2.0 * std::acos(-1.0));
    const std::vector<double> reverse_weight(1U, 1.0);

    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      const Matrix& root = roots[subject];
      double logdet = 0.0;
      for (int effect = 0; effect < n_eta_; ++effect) {
        const double diagonal = root(effect, effect);
        if (!(diagonal > 0.0) || !std::isfinite(diagonal)) {
          throw std::domain_error("A native GQ proposal factor is singular.");
        }
        logdet += 2.0 * std::log(diagonal);
      }
      std::vector<double> log_integrand(static_cast<std::size_t>(draws));
      Matrix sample_gradient;
      if (gradient) {
        sample_gradient = Matrix::Zero(draws, static_cast<Eigen::Index>(domain_));
      }
      double maximum = -std::numeric_limits<double>::infinity();
      for (Eigen::Index draw = 0; draw < draws; ++draw) {
        const Vector eta = modes.row(static_cast<Eigen::Index>(subject)).transpose() +
          root * nodes.row(draw).transpose();
        std::vector<double>& point = points_[subject];
        fill_point_native(point, parameters, eta);
        if (material_movement(subject, parameters, eta)) {
          record_subject_tape(subject, parameters, eta, true);
        }
        double objective = std::numeric_limits<double>::infinity();
        Vector derivative;
        bool evaluated = false;
        for (int attempt = 0; attempt < 4 && !evaluated; ++attempt) {
          try {
            std::ostringstream messages;
            const std::vector<double> value = tapes_[subject]->fun.Forward(
              0, point, messages);
            require_unchanged_path(tapes_[subject]->fun, "native GQ objective");
            objective = value.empty() ?
              std::numeric_limits<double>::infinity() : value[0];
            if (gradient) {
              const std::vector<double> current = tapes_[subject]->fun.Reverse(
                1, reverse_weight);
              require_unchanged_path(tapes_[subject]->fun, "native GQ score");
              if (current.size() != domain_) {
                throw std::runtime_error(
                  "A native GQ tape returned an invalid gradient length.");
              }
              derivative = Eigen::Map<const Vector>(
                current.data(), static_cast<Eigen::Index>(current.size()));
            }
            evaluated = true;
          } catch (const TapePathChange&) {
            record_subject_tape(subject, parameters, eta, true);
          }
        }
        if (!evaluated) {
          throw std::runtime_error(
            "A GQ objective remained structurally unstable after retaping.");
        }
        ++evaluations_;
        ++recorded_evaluations_;
        ++result.node_evaluations;
        const double log_proposal = -0.5 * (
          static_cast<double>(n_eta_) * log_two_pi + logdet +
          nodes.row(draw).squaredNorm());
        const double integrand = -0.5 * objective - log_proposal +
          log_measure[draw];
        log_integrand[static_cast<std::size_t>(draw)] = integrand;
        if (std::isfinite(integrand) && std::isfinite(measure_sign[draw]) &&
            measure_sign[draw] != 0.0) {
          maximum = std::max(maximum, integrand);
        }
        if (gradient && derivative.size() == static_cast<Eigen::Index>(domain_)) {
          sample_gradient.row(draw) = derivative.transpose();
        }
      }

      double signed_total = 0.0;
      double absolute_total = 0.0;
      std::vector<double> scaled(static_cast<std::size_t>(draws), 0.0);
      if (std::isfinite(maximum)) {
        for (Eigen::Index draw = 0; draw < draws; ++draw) {
          const double integrand = log_integrand[static_cast<std::size_t>(draw)];
          if (!std::isfinite(integrand) ||
              !std::isfinite(measure_sign[draw]) ||
              measure_sign[draw] == 0.0) continue;
          const double current = measure_sign[draw] *
            std::exp(integrand - maximum);
          scaled[static_cast<std::size_t>(draw)] = current;
          signed_total += current;
          absolute_total += std::abs(current);
        }
      }
      const bool valid = std::isfinite(signed_total) &&
        std::isfinite(absolute_total) && signed_total >
          std::numeric_limits<double>::epsilon() *
            std::max(1.0, absolute_total);
      if (!valid) {
        result.value = 1e100;
        result.native_gradient.setZero();
        result.valid = false;
        return result;
      }
      result.value += -2.0 * (maximum + std::log(signed_total));
      double squared_absolute_weights = 0.0;
      for (Eigen::Index draw = 0; draw < draws; ++draw) {
        const double absolute_weight =
          std::abs(scaled[static_cast<std::size_t>(draw)]) / absolute_total;
        squared_absolute_weights += absolute_weight * absolute_weight;
        if (gradient) {
          const double normalized =
            scaled[static_cast<std::size_t>(draw)] / signed_total;
          result.native_gradient.noalias() +=
            normalized * sample_gradient.row(draw).transpose();
        }
      }
      result.effective_points[subject] =
        squared_absolute_weights > 0.0 ? 1.0 / squared_absolute_weights : 0.0;
      result.cancellation_ratio[subject] = signed_total / absolute_total;
      if ((subject + 1U) % 32U == 0U && interrupt) interrupt();
    }
    ++calls_;
    return result;
  }
