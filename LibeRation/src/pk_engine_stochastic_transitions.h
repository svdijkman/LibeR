// Native complete subject transitions, kept fused with objective evaluation.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// Random draws are explicit input views; this service never advances an RNG.
// Subject order, proposals, acceptance arithmetic and parallel reductions are
// identical in the reference and fused routes retained below.
StochasticTransitionResult NativeStochasticContext::metropolis_native(
      const StochasticBayesParameters& native_parameters,
      const ConstMatrixView& eta_input,
      const std::vector<ConstMatrixView>& roots,
      const ConstMatrixView& modes, const std::vector<ConstMatrixView>& precisions,
      const ConstMatrixView& normals, const ConstVectorView<double>& log_uniforms,
      int steps, double scale, bool use_current, const ConstVectorView<double>& supplied,
      bool independent, double proposal_df, const ConstVectorView<double>& proposal_scales,
      const std::function<void()>& interrupt) {
    require_owner();
    validate_dimensions(native_parameters, eta_input);
    const bool student_t = independent && std::isfinite(proposal_df);
    if (steps < 1 || steps > std::numeric_limits<int>::max() / subjects() ||
        roots.size() != tapes_.size() || normals.ncol() != n_eta_ ||
        normals.nrow() != subjects() * steps ||
        log_uniforms.size() != static_cast<std::size_t>(normals.nrow()) ||
        (use_current && supplied.size() != tapes_.size()) ||
        (independent && (modes.nrow() != subjects() || modes.ncol() != n_eta_ ||
                         precisions.size() != tapes_.size())) ||
        (student_t && proposal_scales.size() != log_uniforms.size())) {
      throw std::invalid_argument("Inconsistent stochastic transition inputs.");
    }
    if (fused_enabled_) {
      const std::size_t subjects = tapes_.size();
      Matrix eta_native(eta_input.nrow(), eta_input.ncol());
      for (int subject = 0; subject < eta_input.nrow(); ++subject) {
        for (int effect = 0; effect < eta_input.ncol(); ++effect) {
          eta_native(subject, effect) = eta_input(subject, effect);
        }
      }
      std::vector<Matrix> roots_native(subjects);
      std::vector<Vector> modes_native(subjects);
      std::vector<Matrix> precisions_native(subjects);
      for (std::size_t subject = 0; subject < subjects; ++subject) {
        const ConstMatrixView& root = roots[subject];
        if (root.nrow() != n_eta_ || root.ncol() != n_eta_) {
          throw std::invalid_argument(
            "A fused stochastic proposal root has invalid dimensions.");
        }
        roots_native[subject].resize(n_eta_, n_eta_);
        for (int row = 0; row < n_eta_; ++row) {
          for (int column = 0; column < n_eta_; ++column) {
            roots_native[subject](row, column) = root(row, column);
          }
        }
        if (independent) {
          modes_native[subject].resize(n_eta_);
          for (int effect = 0; effect < n_eta_; ++effect) {
            modes_native[subject][effect] = modes(
              static_cast<int>(subject), effect);
          }
          const ConstMatrixView& precision = precisions[subject];
          if (precision.nrow() != n_eta_ || precision.ncol() != n_eta_) {
            throw std::invalid_argument(
              "A fused stochastic proposal precision has invalid dimensions.");
          }
          precisions_native[subject].resize(n_eta_, n_eta_);
          for (int row = 0; row < n_eta_; ++row) {
            for (int column = 0; column < n_eta_; ++column) {
              precisions_native[subject](row, column) = precision(row, column);
            }
          }
        }
      }
      Matrix normals_native(normals.nrow(), normals.ncol());
      for (int row = 0; row < normals.nrow(); ++row) {
        for (int column = 0; column < normals.ncol(); ++column) {
          normals_native(row, column) = normals(row, column);
        }
      }
      const std::vector<double> uniforms_native =
        std::vector<double>(log_uniforms.data(), log_uniforms.data() + log_uniforms.size());
      const std::vector<double> supplied_native = use_current ?
        std::vector<double>(supplied.data(), supplied.data() + supplied.size()) : std::vector<double>();
      const std::vector<double> scales_native = student_t ?
        std::vector<double>(proposal_scales.data(), proposal_scales.data() + proposal_scales.size()) :
        std::vector<double>(subjects * static_cast<std::size_t>(steps), 1.0);
      struct FusedResult {
        Vector eta;
        std::vector<double> point;
        double value = std::numeric_limits<double>::infinity();
        int accepted = 0;
      };
      std::vector<FusedResult> results(subjects);
      parallel_subjects(subjects, [&](std::size_t subject) {
        FusedResult& result = results[subject];
        result.eta = eta_native.row(
          static_cast<Eigen::Index>(subject)).transpose();
        result.point = points_[subject];
        double current_value = use_current ? supplied_native[subject] :
          direct_value_raw(subject, native_parameters, result.eta);
        if (!std::isfinite(current_value)) {
          throw std::domain_error(
            "Current fused stochastic ETA objective is not finite.");
        }
        double current_quad = independent ?
          (result.eta - modes_native[subject]).dot(
            precisions_native[subject] *
            (result.eta - modes_native[subject])) : 0.0;
        for (int step = 0; step < steps; ++step) {
          const int draw = static_cast<int>(subject) * steps + step;
          Vector candidate_eta = independent ? modes_native[subject] : result.eta;
          const Vector increment = roots_native[subject] *
            normals_native.row(draw).transpose();
          if (independent) {
            candidate_eta +=
              scales_native[static_cast<std::size_t>(draw)] * increment;
          } else {
            candidate_eta += scale * increment;
          }
          const double candidate_value = direct_value_raw(
            subject, native_parameters, candidate_eta);
          double log_ratio = std::isfinite(candidate_value) ?
            -0.5 * (candidate_value - current_value) :
            -std::numeric_limits<double>::infinity();
          double candidate_quad = 0.0;
          if (independent && std::isfinite(candidate_value)) {
            const Vector difference = candidate_eta - modes_native[subject];
            candidate_quad = difference.dot(
              precisions_native[subject] * difference);
            if (student_t) {
              log_ratio += 0.5 *
                (proposal_df + static_cast<double>(n_eta_)) *
                (std::log1p(candidate_quad / proposal_df) -
                 std::log1p(current_quad / proposal_df));
            } else {
              log_ratio += 0.5 * (candidate_quad - current_quad);
            }
          }
          if (uniforms_native[static_cast<std::size_t>(draw)] < log_ratio) {
            result.eta = std::move(candidate_eta);
            current_value = candidate_value;
            current_quad = candidate_quad;
            ++result.accepted;
          }
        }
        fill_point_native(result.point, native_parameters, result.eta);
        result.value = current_value;
      });
      Matrix eta(eta_input.nrow(), eta_input.ncol());
      for (int row = 0; row < eta_input.nrow(); ++row)
        for (int column = 0; column < eta_input.ncol(); ++column)
          eta(row, column) = eta_input(row, column);
      std::vector<double> values(subjects);
      int accepted = 0;
      for (std::size_t subject = 0; subject < subjects; ++subject) {
        for (int effect = 0; effect < n_eta_; ++effect) {
          eta(static_cast<int>(subject), effect) = results[subject].eta[effect];
        }
        points_[subject].swap(results[subject].point);
        values[subject] = results[subject].value;
        accepted += results[subject].accepted;
      }
      const long long candidates = static_cast<long long>(subjects) * steps;
      const long long currents = use_current ? 0LL :
        static_cast<long long>(subjects);
      evaluations_ += candidates + currents;
      fused_evaluations_ += candidates + currents;
      ++calls_;
      return StochasticTransitionResult{
        std::move(eta), std::move(values), accepted,
        static_cast<int>(subjects) * steps, static_cast<int>(currents),
        use_current ? static_cast<int>(subjects) : 0,
        static_cast<int>(candidates), independent ?
          (student_t ? "fused-laplace-student-t-independence" :
           "fused-laplace-independence") : "fused-random-walk"};
    }
    Matrix eta(eta_input.nrow(), eta_input.ncol());
      for (int row = 0; row < eta_input.nrow(); ++row)
        for (int column = 0; column < eta_input.ncol(); ++column)
          eta(row, column) = eta_input(row, column);
    std::vector<double> values(tapes_.size());
    int accepted = 0;
    int current_evaluations = 0;
    int current_cache_hits = 0;
    int candidate_evaluations = 0;
    std::ostringstream messages;
    for (std::size_t subject = 0; subject < tapes_.size(); ++subject) {
      Vector subject_eta_point(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect)
        subject_eta_point[effect] = eta(static_cast<int>(subject), effect);
      fill_point_native(points_[subject], native_parameters, subject_eta_point);
      EtaEvaluation current;
      if (use_current) {
        current.value = supplied[subject];
        current.finite = std::isfinite(current.value);
        ++current_cache_hits;
      } else {
        Vector subject_eta(n_eta_);
        for (int effect = 0; effect < n_eta_; ++effect) {
          subject_eta[effect] = eta(static_cast<int>(subject), effect);
        }
        current.value = guarded_value(
          subject, native_parameters, subject_eta, points_[subject],
          "persistent stochastic current ETA objective");
        current.finite = std::isfinite(current.value);
        ++current_evaluations;
      }
      if (!current.finite) {
        throw std::domain_error("Current stochastic ETA objective is not finite.");
      }
      const ConstMatrixView& root = roots[subject];
      if (root.nrow() != n_eta_ || root.ncol() != n_eta_) {
        throw std::invalid_argument(
          "A persistent stochastic proposal root has invalid dimensions.");
      }
      Vector mode;
      ConstMatrixView precision(nullptr, 0, 0);
      Vector current_eta(n_eta_);
      for (int effect = 0; effect < n_eta_; ++effect) {
        current_eta[effect] = eta(static_cast<int>(subject), effect);
      }
      double current_quad = 0.0;
      if (independent) {
        mode = Vector(n_eta_);
        for (int effect = 0; effect < n_eta_; ++effect) {
          mode[effect] = modes(static_cast<int>(subject), effect);
        }
        precision = precisions[subject];
        if (precision.nrow() != n_eta_ || precision.ncol() != n_eta_) {
          throw std::invalid_argument(
            "A Laplace proposal precision has invalid dimensions.");
        }
        current_quad = quadratic(current_eta, mode, precision);
      }
      for (int step = 0; step < steps; ++step) {
        const int draw = static_cast<int>(subject) * steps + step;
        Vector candidate_eta(n_eta_);
        std::vector<double> candidate_point = points_[subject];
        for (int row = 0; row < n_eta_; ++row) {
          double increment = 0.0;
          for (int column = 0; column < n_eta_; ++column) {
            increment += root(row, column) * normals(draw, column);
          }
          const double proposal_scale = student_t ? proposal_scales[draw] : 1.0;
          candidate_eta[row] = independent ?
            mode[row] + proposal_scale * increment :
            eta(static_cast<int>(subject), row) + scale * increment;
          candidate_point[eta_positions_[static_cast<std::size_t>(row)]] =
            candidate_eta[row];
        }
        Vector candidate_eta_eigen(n_eta_);
        for (int effect = 0; effect < n_eta_; ++effect) {
          candidate_eta_eigen[effect] = candidate_eta[effect];
        }
        EtaEvaluation candidate;
        candidate.value = guarded_value(
          subject, native_parameters, candidate_eta_eigen, candidate_point,
          "persistent stochastic candidate ETA objective");
        candidate.finite = std::isfinite(candidate.value);
        ++candidate_evaluations;
        double log_ratio = candidate.finite ?
          -0.5 * (candidate.value - current.value) :
          -std::numeric_limits<double>::infinity();
        double candidate_quad = 0.0;
        if (independent && candidate.finite) {
          candidate_quad = quadratic(candidate_eta, mode, precision);
          if (student_t) {
            log_ratio += 0.5 * (proposal_df + static_cast<double>(n_eta_)) *
              (std::log1p(candidate_quad / proposal_df) -
               std::log1p(current_quad / proposal_df));
          } else {
            log_ratio += 0.5 * (candidate_quad - current_quad);
          }
        }
        if (log_uniforms[draw] < log_ratio) {
          for (int effect = 0; effect < n_eta_; ++effect) {
            eta(static_cast<int>(subject), effect) = candidate_eta[effect];
            current_eta[effect] = candidate_eta[effect];
          }
          points_[subject].swap(candidate_point);
          current = std::move(candidate);
          current_quad = candidate_quad;
          ++accepted;
        }
      }
      values[subject] = current.value;
      if ((subject + 1U) % 64U == 0U && interrupt) interrupt();
    }
    ++calls_;
    return StochasticTransitionResult{
      std::move(eta), std::move(values), accepted,
      static_cast<int>(tapes_.size()) * steps, current_evaluations,
      current_cache_hits, candidate_evaluations, independent ?
        (student_t ? "laplace-student-t-independence" :
         "laplace-independence") : "random-walk"};
}
