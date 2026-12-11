// Native weighted-support storage, normalization, moments and stochastic updates.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// Support and moment arithmetic stay together; the owner receives invalidation
// synchronously at the same point as before. No R data or tape ownership here.
class WeightedEtaSupport {
 public:
  WeightedEtaSupport() = default;
  WeightedEtaSupport(std::size_t subjects, int effects) {
    initialize_support(subjects, effects);
  }
  virtual ~WeightedEtaSupport() = default;
  const Matrix& mean_native() const { return mean_eta_; }

  void set_grids_native(const std::vector<ConstMatrixView>& eta_input,
                        const std::vector<ConstVectorView<double>>& weight_input) {
    if (eta_input.size() != grids_.size() ||
        weight_input.size() != grids_.size()) {
      throw std::invalid_argument(
        "Weighted ETA grids require one matrix and weight vector per subject.");
    }
    common_support_ = true;
    int reference_support = -1;
    std::vector<double> reference_weights;
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      const ConstMatrixView& eta = eta_input[subject];
      const ConstVectorView<double>& weights = weight_input[subject];
      if (eta.nrow() < 1 || eta.ncol() != support_eta_ ||
          weights.size() != static_cast<std::size_t>(eta.nrow())) {
        throw std::invalid_argument("A weighted ETA grid has invalid dimensions.");
      }
      Matrix grid(eta.nrow(), eta.ncol());
      std::vector<double> normalized(static_cast<std::size_t>(weights.size()));
      double total = 0.0;
      for (int row = 0; row < eta.nrow(); ++row) {
        const double weight = weights[row];
        if (!std::isfinite(weight) || weight < 0.0) {
          throw std::invalid_argument("Weighted ETA probabilities must be finite and non-negative.");
        }
        normalized[static_cast<std::size_t>(row)] = weight;
        total += weight;
        for (int effect = 0; effect < support_eta_; ++effect) {
          const double value = eta(row, effect);
          if (!std::isfinite(value)) {
            throw std::invalid_argument("Weighted ETA support points must be finite.");
          }
          grid(row, effect) = value;
        }
      }
      if (!(total > 0.0) || !std::isfinite(total)) {
        throw std::invalid_argument("Weighted ETA probabilities have zero mass.");
      }
      for (double& weight : normalized) weight /= total;
      grids_[subject] = std::move(grid);
      weights_[subject] = std::move(normalized);
      if (reference_support < 0) {
        reference_support = eta.nrow();
        reference_weights = weights_[subject];
      } else if (reference_support != eta.nrow() ||
                 reference_weights != weights_[subject]) {
        common_support_ = false;
      }
    }
    if (common_support_) {
      common_weights_ = std::move(reference_weights);
      for (std::vector<double>& subject_weights : weights_) {
        subject_weights.clear();
        subject_weights.shrink_to_fit();
      }
    } else {
      common_weights_.clear();
    }
    ++grid_updates_;
    recompute_moments();
    support_changed(true);
  }

  void update_common_native(const ConstMatrixView& eta, double gamma,
                     int max_support = 0, double prune_tolerance = 0.0) {
    if (eta.nrow() != static_cast<int>(grids_.size()) ||
        eta.ncol() != support_eta_ || !std::isfinite(gamma) || gamma <= 0.0 ||
        gamma > 1.0 || max_support < 0 || !std::isfinite(prune_tolerance) ||
        prune_tolerance < 0.0 || prune_tolerance >= 1.0) {
      throw std::invalid_argument(
        "The stochastic weighted-ETA update is invalid.");
    }
    if (support_count() && !common_support_) {
      throw std::logic_error(
        "A common stochastic update cannot extend subject-specific weights.");
    }
    const bool reset = support_count() == 0 ||
      gamma >= 1.0 - std::numeric_limits<double>::epsilon();
    for (int subject = 0; subject < eta.nrow(); ++subject) {
      for (int effect = 0; effect < support_eta_; ++effect) {
        if (!std::isfinite(eta(subject, effect))) {
          throw std::invalid_argument("Stochastic ETA states must be finite.");
        }
      }
    }
    if (reset) {
      common_weights_.assign(1U, 1.0);
    } else {
      for (double& weight : common_weights_) weight *= 1.0 - gamma;
      common_weights_.push_back(gamma);
      normalize(common_weights_);
    }
    const Eigen::Index previous_support = reset ? 0 :
      static_cast<Eigen::Index>(common_weights_.size() - 1U);
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      if (reset) {
        if (grids_[subject].rows() < 1) grids_[subject].resize(1, support_eta_);
        for (int effect = 0; effect < support_eta_; ++effect) {
          grids_[subject](0, effect) = eta(static_cast<int>(subject), effect);
        }
      } else {
        if (grids_[subject].rows() <= previous_support) {
          const Eigen::Index capacity = std::max<Eigen::Index>(
            previous_support + 1,
            std::max<Eigen::Index>(4, 2 * grids_[subject].rows()));
          Matrix next(capacity, support_eta_);
          if (previous_support) {
            next.topRows(previous_support) =
              grids_[subject].topRows(previous_support);
          }
          grids_[subject].swap(next);
          ++support_reallocations_;
        }
        for (int effect = 0; effect < support_eta_; ++effect) {
          grids_[subject](previous_support, effect) =
            eta(static_cast<int>(subject), effect);
        }
      }
      weights_[subject].clear();
    }
    common_support_ = true;
    if (!reset && (prune_tolerance > 0.0 || max_support > 0)) {
      compress_common(max_support, prune_tolerance);
    } else {
      if (reset) {
        for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
          const Vector current = grids_[subject].row(0).transpose();
          mean_eta_.row(static_cast<Eigen::Index>(subject)) = current.transpose();
          second_moment_[subject].noalias() = current * current.transpose();
        }
      } else {
        for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
          Vector current(support_eta_);
          for (int effect = 0; effect < support_eta_; ++effect) {
            current[effect] = eta(static_cast<int>(subject), effect);
          }
          mean_eta_.row(static_cast<Eigen::Index>(subject)) =
            (1.0 - gamma) * mean_eta_.row(static_cast<Eigen::Index>(subject)) +
            gamma * current.transpose();
          second_moment_[subject] =
            (1.0 - gamma) * second_moment_[subject] +
            gamma * current * current.transpose();
        }
      }
    }
    support_changed(true);
    ++stochastic_updates_;
  }

  void recenter_native(const ConstMatrixView& adjustment) {
    if (adjustment.nrow() != static_cast<int>(grids_.size()) ||
        adjustment.ncol() != support_eta_) {
      throw std::invalid_argument("ETA recentering adjustment has invalid dimensions.");
    }
    for (int subject = 0; subject < adjustment.nrow(); ++subject) {
      for (int effect = 0; effect < adjustment.ncol(); ++effect) {
        if (!std::isfinite(adjustment(subject, effect))) {
          throw std::invalid_argument("ETA recentering adjustment must be finite.");
        }
      }
    }
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      Vector shift(support_eta_);
      for (int effect = 0; effect < support_eta_; ++effect) {
        shift[effect] = adjustment(static_cast<int>(subject), effect);
      }
      const Vector previous_mean =
        mean_eta_.row(static_cast<Eigen::Index>(subject)).transpose();
      second_moment_[subject].noalias() +=
        previous_mean * shift.transpose() +
        shift * previous_mean.transpose() + shift * shift.transpose();
      mean_eta_.row(static_cast<Eigen::Index>(subject)) += shift.transpose();
      for (int effect = 0; effect < support_eta_; ++effect) {
        const double value = adjustment(static_cast<int>(subject), effect);
        grids_[subject].topRows(subject_support_count(subject)).col(effect).array() +=
          value;
      }
    }
    support_changed(false);
    ++recenters_;
  }

  std::vector<double> omega_sufficient_native(
      int n_eta_base, int iov, const ConstVectorView<int>& omega_rows,
      const ConstVectorView<int>& omega_cols) const {
    if (!support_count() || n_eta_base < 1 || iov < 0 || iov > n_eta_base ||
        omega_rows.size() != omega_cols.size()) {
      throw std::invalid_argument("Weighted OMEGA sufficient-statistic inputs are invalid.");
    }
    const int between = n_eta_base - iov;
    const int occasions = iov ? (support_eta_ - between) / iov : 0;
    if ((!iov && support_eta_ != n_eta_base) ||
        (iov && (support_eta_ < between || (support_eta_ - between) % iov != 0 ||
                 occasions < 1))) {
      throw std::invalid_argument("Weighted ETA columns do not match the IOV layout.");
    }
    Matrix covariance = Matrix::Zero(n_eta_base, n_eta_base);
    if (!iov) {
      for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
        covariance.noalias() += second_moment_[subject];
      }
      covariance /= static_cast<double>(grids_.size());
    } else {
      if (between > 0) {
        for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
          covariance.topLeftCorner(between, between).noalias() +=
            second_moment_[subject].topLeftCorner(between, between);
        }
        covariance.topLeftCorner(between, between) /=
          static_cast<double>(grids_.size());
      }
      for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
        for (int occasion = 0; occasion < occasions; ++occasion) {
          const int offset = between + occasion * iov;
          covariance.bottomRightCorner(iov, iov).noalias() +=
            second_moment_[subject].block(offset, offset, iov, iov);
        }
      }
      covariance.bottomRightCorner(iov, iov) /=
        static_cast<double>(grids_.size() * static_cast<std::size_t>(occasions));
    }
    covariance.diagonal().array() += 1e-8;
    std::vector<double> result(omega_rows.size());
    for (std::size_t entry = 0; entry < omega_rows.size(); ++entry) {
      const int row = omega_rows[entry] - 1;
      const int column = omega_cols[entry] - 1;
      if (row < 0 || column < 0 || row >= n_eta_base || column >= n_eta_base) {
        throw std::invalid_argument("An OMEGA sufficient-statistic coordinate is invalid.");
      }
      result[entry] = covariance(row, column);
    }
    return result;
  }

  int support_count() const {
    if (grids_.empty()) return 0;
    return common_support_ ? static_cast<int>(common_weights_.size()) :
      static_cast<int>(grids_.front().rows());
  }

  Eigen::Index subject_support_count(std::size_t subject) const {
    return common_support_ ? static_cast<Eigen::Index>(common_weights_.size()) :
      grids_[subject].rows();
  }

  double probability_at(std::size_t subject, Eigen::Index support) const {
    return common_support_ ?
      common_weights_[static_cast<std::size_t>(support)] :
      weights_[subject][static_cast<std::size_t>(support)];
  }

  std::vector<int> support_shape() const {
    std::vector<int> result;
    result.reserve(grids_.size());
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      result.push_back(static_cast<int>(subject_support_count(subject)));
    }
    return result;
  }

  long long support_point_count() const {
    long long result = 0;
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      result += subject_support_count(subject);
    }
    return result;
  }

 protected:
  int support_eta_ = 0;
  std::vector<Matrix> grids_;
  std::vector<std::vector<double>> weights_;
  std::vector<double> common_weights_;
  Matrix mean_eta_;
  std::vector<Matrix> second_moment_;
  bool common_support_ = false;
  long long grid_updates_ = 0;
  long long stochastic_updates_ = 0;
  long long recenters_ = 0;
  long long compressed_points_ = 0;
  long long support_reallocations_ = 0;
  double pruned_mass_ = 0.0;
  void initialize_support(std::size_t subjects, int effects) {
    support_eta_ = effects;
    grids_.resize(subjects);
    weights_.resize(subjects);
    mean_eta_ = Matrix::Zero(subjects, support_eta_);
    second_moment_.assign(subjects, Matrix::Zero(support_eta_, support_eta_));
  }
  virtual void support_changed(bool shape) { (void)shape; }

  static void normalize(std::vector<double>& weights) {
    const double total = std::accumulate(weights.begin(), weights.end(), 0.0);
    if (!(total > 0.0) || !std::isfinite(total)) {
      throw std::domain_error("Weighted ETA probabilities have zero mass.");
    }
    for (double& weight : weights) weight /= total;
  }

  void compress_common(int max_support, double tolerance) {
    const std::vector<double>& weights = common_weights_;
    if (weights.empty()) return;
    std::vector<int> keep;
    keep.reserve(weights.size());
    for (int index = 0; index < static_cast<int>(weights.size()); ++index) {
      if (weights[static_cast<std::size_t>(index)] >= tolerance) {
        keep.push_back(index);
      }
    }
    if (keep.empty()) {
      keep.push_back(static_cast<int>(std::distance(
        weights.begin(), std::max_element(weights.begin(), weights.end()))));
    }
    if (max_support > 0 && static_cast<int>(keep.size()) > max_support) {
      std::vector<int> ranked = keep;
      std::stable_sort(ranked.begin(), ranked.end(), [&](int left, int right) {
        return weights[static_cast<std::size_t>(left)] >
          weights[static_cast<std::size_t>(right)];
      });
      ranked.resize(static_cast<std::size_t>(max_support));
      std::sort(ranked.begin(), ranked.end());
      keep.swap(ranked);
    }
    if (keep.size() == weights.size()) {
      recompute_moments();
      return;
    }
    double retained = 0.0;
    for (int index : keep) retained += weights[static_cast<std::size_t>(index)];
    pruned_mass_ += std::max(0.0, 1.0 - retained);
    compressed_points_ += static_cast<long long>(weights.size() - keep.size());
    std::vector<double> compact_weights;
    compact_weights.reserve(keep.size());
    for (int index : keep) {
      compact_weights.push_back(weights[static_cast<std::size_t>(index)]);
    }
    normalize(compact_weights);
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      Matrix compact(static_cast<Eigen::Index>(keep.size()), support_eta_);
      for (std::size_t row = 0; row < keep.size(); ++row) {
        compact.row(static_cast<Eigen::Index>(row)) =
          grids_[subject].row(keep[row]);
      }
      grids_[subject].swap(compact);
      weights_[subject].clear();
    }
    common_weights_.swap(compact_weights);
    recompute_moments();
  }

  void recompute_moments() {
    mean_eta_.setZero();
    for (Matrix& moment : second_moment_) moment.setZero();
    for (std::size_t subject = 0; subject < grids_.size(); ++subject) {
      for (Eigen::Index support = 0;
           support < subject_support_count(subject); ++support) {
        const double probability = probability_at(subject, support);
        const Vector eta = grids_[subject].row(support).transpose();
        mean_eta_.row(static_cast<Eigen::Index>(subject)) +=
          probability * eta.transpose();
        second_moment_[subject].noalias() +=
          probability * eta * eta.transpose();
      }
    }
  }
};
