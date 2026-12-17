// Native NPML/NPAG weight estimation and ordered responsibility reduction.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// The EM and interior-point policies remain separate, with unchanged defaults.
struct NonparametricResult {
  std::vector<double> weights;
  double log_likelihood;
  int iterations = 0;
  std::vector<double> history;
};

// Consecutive subjects occupy adjacent cells in a column. Work on a small
// block so score, exponential and normalization passes reuse those cells.
// Each subject still sums supports in order and enters the likelihood in
// subject order. EM keeps its own handling of nonfinite totals.
double np_expectation(const ConstMatrixView& loglik,
                      const ConstVectorView<double>& weights,
                      MatrixOutputView responsibilities, bool check_totals) {
  const int subjects = loglik.nrow(), supports = loglik.ncol();
  if (subjects < 1 || supports < 1 || weights.size() != static_cast<std::size_t>(supports)) {
    throw std::invalid_argument("Nonparametric responsibility dimensions are invalid.");
  }
  responsibilities.require_shape(subjects, supports);
  std::vector<double> log_weights(supports);
  for (int j = 0; j < supports; ++j) {
    log_weights[j] = std::log(std::max(weights[j], std::numeric_limits<double>::min()));
  }
  double log_likelihood = 0.0;
  constexpr int block = 64;
  for (int first = 0; first < subjects; ) {
    const int count = std::min(block, subjects - first);
    double maximum[block], total[block] = {};
    std::fill_n(maximum, count, -std::numeric_limits<double>::infinity());
    for (int j = 0; j < supports; ++j) {
      for (int i = 0; i < count; ++i) {
        const double score = log_weights[j] + loglik(first + i, j);
        responsibilities(first + i, j) = score;
        maximum[i] = std::max(maximum[i], score);
      }
    }
    for (int j = 0; j < supports; ++j) {
      for (int i = 0; i < count; ++i) {
        double& value = responsibilities(first + i, j);
        value = std::exp(value - maximum[i]);
        total[i] += value;
      }
    }
    for (int i = 0; i < count; ++i) {
      if (check_totals && (!(total[i] > 0.0) || !std::isfinite(total[i]))) {
        throw std::invalid_argument("Nonparametric responsibilities are not finite.");
      }
      log_likelihood += maximum[i] + std::log(total[i]);
    }
    for (int j = 0; j < supports; ++j) {
      for (int i = 0; i < count; ++i) responsibilities(first + i, j) /= total[i];
    }
    first += count;
  }
  return log_likelihood;
}

NonparametricResult np_responsibilities_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& weights, MatrixOutputView responsibilities) {
  return NonparametricResult{{}, np_expectation(loglik, weights, responsibilities, true)};
}

NonparametricResult np_weights_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& initial, MatrixOutputView responsibilities,
    int maxit = 1000,
    double tolerance = 1e-8) {
  const int subjects = loglik.nrow();
  const int supports = loglik.ncol();
  if (subjects < 1 || supports < 1 || maxit < 1 ||
      !std::isfinite(tolerance) || tolerance < 0.0) {
    throw std::invalid_argument("Nonparametric weight inputs are invalid.");
  }
  std::vector<double> weights(supports);
  if (initial.size() == static_cast<std::size_t>(supports)) {
    double total = 0.0;
    for (int support = 0; support < supports; ++support) {
      weights[support] = std::max(initial[support], 0.0);
      total += weights[support];
    }
    if (!(total > 0.0)) total = 1.0;
    for (double& weight : weights) weight /= total;
  } else {
    std::fill(weights.begin(), weights.end(), 1.0 / supports);
  }
  responsibilities.require_shape(subjects, supports);
  std::vector<double> history;
  history.reserve(static_cast<std::size_t>(maxit));
  double log_likelihood = -std::numeric_limits<double>::infinity();
  std::vector<double> next(supports);
  auto expectation = [&]() {
    log_likelihood = np_expectation(loglik,
      ConstVectorView<double>(weights.data(), weights.size()), responsibilities, false);
  };
  int iterations = 0;
  for (; iterations < maxit; ++iterations) {
    expectation();
    for (int support = 0; support < supports; ++support) {
      double total = 0.0;
      for (int subject = 0; subject < subjects; ++subject) {
        total += responsibilities(subject, support);
      }
      next[support] = std::max(
        total / subjects, std::numeric_limits<double>::epsilon());
    }
    double total = std::accumulate(next.begin(), next.end(), 0.0);
    double maximum_change = 0.0;
    for (int support = 0; support < supports; ++support) {
      next[support] /= total;
      maximum_change = std::max(
        maximum_change, std::abs(next[support] - weights[support]));
    }
    history.push_back(log_likelihood);
    weights.swap(next);
    if (maximum_change <= tolerance) {
      ++iterations;
      break;
    }
  }
  expectation();
  return NonparametricResult{std::move(weights), log_likelihood, iterations, std::move(history)};
}

// The barrier solver owns a large likelihood matrix. End its lifetime before
// allocating the result matrix and evaluating the fitted responsibilities.
struct InteriorWeightFit {
  std::vector<double> weights;
  int iterations;
  std::vector<double> history;
};

InteriorWeightFit np_weights_interior_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& initial,
    int maxit = 1000,
    double tolerance = 1e-8, const std::function<void()>& interrupt = {}) {
  const int subjects = loglik.nrow();
  const int supports = loglik.ncol();
  if (subjects < 1 || supports < 1 || maxit < 1 ||
      !std::isfinite(tolerance) || tolerance <= 0.0) {
    throw std::invalid_argument("Interior nonparametric weight inputs are invalid.");
  }
  Eigen::MatrixXd likelihood(subjects, supports);
  Eigen::VectorXd row_shift(subjects);
  for (int subject = 0; subject < subjects; ++subject) {
    double maximum = -std::numeric_limits<double>::infinity();
    for (int support = 0; support < supports; ++support) {
      maximum = std::max(maximum, loglik(subject, support));
    }
    if (!std::isfinite(maximum)) {
      throw std::invalid_argument("Nonparametric log likelihood contains a non-finite row.");
    }
    row_shift[subject] = maximum;
    for (int support = 0; support < supports; ++support) {
      likelihood(subject, support) = std::exp(
        loglik(subject, support) - maximum);
    }
  }
  Eigen::VectorXd weights(supports);
  if (initial.size() == static_cast<std::size_t>(supports)) {
    for (int support = 0; support < supports; ++support) {
      weights[support] = std::max(initial[support], 1e-12);
    }
    weights /= weights.sum();
  } else {
    weights.setConstant(1.0 / static_cast<double>(supports));
  }
  double lambda = 0.0;
  double barrier = 0.1;
  int iterations = 0;
  std::vector<double> history;
  history.reserve(static_cast<std::size_t>(maxit));
  const double minimum = std::numeric_limits<double>::min();
  auto objective = [&](const Eigen::VectorXd& value, double mu) {
    if ((value.array() <= 0.0).any()) {
      return std::numeric_limits<double>::infinity();
    }
    const Eigen::VectorXd marginal = likelihood * value;
    if ((marginal.array() <= 0.0).any() || !marginal.allFinite()) {
      return std::numeric_limits<double>::infinity();
    }
    return -marginal.array().log().sum() - mu * value.array().log().sum();
  };
  while (barrier > std::max(tolerance * 0.1, 1e-12) &&
         iterations < maxit) {
    const int inner_limit = std::min(50, maxit - iterations);
    for (int inner = 0; inner < inner_limit; ++inner) {
      const Eigen::VectorXd marginal =
        (likelihood * weights).array().max(minimum);
      Eigen::MatrixXd scaled = likelihood;
      for (int subject = 0; subject < subjects; ++subject) {
        scaled.row(subject) /= marginal[subject];
      }
      const Eigen::VectorXd gradient =
        -scaled.colwise().sum().transpose() -
        barrier * weights.cwiseInverse();
      Eigen::MatrixXd hessian = scaled.transpose() * scaled;
      hessian.diagonal().array() +=
        barrier * weights.array().square().inverse();
      Eigen::MatrixXd kkt(supports + 1, supports + 1);
      kkt.setZero();
      kkt.topLeftCorner(supports, supports) = hessian;
      kkt.topRightCorner(supports, 1).setOnes();
      kkt.bottomLeftCorner(1, supports).setOnes();
      Eigen::VectorXd residual(supports + 1);
      residual.head(supports) = gradient.array() + lambda;
      residual[supports] = weights.sum() - 1.0;
      const Eigen::FullPivLU<Eigen::MatrixXd> factor(kkt);
      if (!factor.isInvertible()) break;
      const Eigen::VectorXd direction = factor.solve(-residual);
      if (!direction.allFinite()) break;
      const Eigen::VectorXd delta = direction.head(supports);
      const double decrement = residual.cwiseAbs().maxCoeff();
      if (decrement <= std::max(tolerance, barrier * 0.1)) break;
      double step = 1.0;
      for (int support = 0; support < supports; ++support) {
        if (delta[support] < 0.0) {
          step = std::min(step, 0.99 * -weights[support] / delta[support]);
        }
      }
      const double current = objective(weights, barrier);
      const double directional = gradient.dot(delta);
      bool accepted = false;
      for (int line = 0; line < 40; ++line) {
        Eigen::VectorXd candidate = weights + step * delta;
        candidate /= candidate.sum();
        if ((candidate.array() > 0.0).all() &&
            objective(candidate, barrier) <=
              current + 1e-4 * step * directional) {
          weights.swap(candidate);
          lambda += step * direction[supports];
          accepted = true;
          break;
        }
        step *= 0.5;
      }
      ++iterations;
      const Eigen::VectorXd fitted =
        (likelihood * weights).array().max(minimum);
      history.push_back((row_shift.array() + fitted.array().log()).sum());
      if (!accepted) break;
    }
    barrier *= 0.1;
    if (interrupt) interrupt();
  }
  std::vector<double> weights_r(supports);
  for (int support = 0; support < supports; ++support) {
    weights_r[support] = weights[support];
  }
  return InteriorWeightFit{std::move(weights_r), iterations, std::move(history)};
}

std::vector<double> np_gradient_reduce_native(
    const ConstVectorView<double>& gradient,
    const ConstMatrixView& responsibilities,
    const ConstVectorView<int>& dimensions) {
  const int subjects = dimensions[0];
  const int supports = dimensions[1];
  const int parameters = dimensions[2];
  std::vector<double> result(parameters);
  for (int parameter = 0; parameter < parameters; ++parameter) {
    double total = 0.0;
    const std::ptrdiff_t parameter_offset =
      static_cast<std::ptrdiff_t>(parameter) * subjects * supports;
    for (int support = 0; support < supports; ++support) {
      const std::ptrdiff_t support_offset = parameter_offset +
        static_cast<std::ptrdiff_t>(support) * subjects;
      for (int subject = 0; subject < subjects; ++subject) {
        total += gradient[support_offset + subject] *
          responsibilities(subject, support);
      }
    }
    result[parameter] = total;
  }
  return result;
}
