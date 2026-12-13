// Native NPML/NPAG weight estimation and ordered responsibility reduction.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// The EM and interior-point policies remain separate, with unchanged defaults.
struct NonparametricResult {
  std::vector<double> weights;
  Matrix responsibilities;
  double log_likelihood;
  int iterations = 0;
  std::vector<double> history;
};

NonparametricResult np_responsibilities_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& weights) {
  const int subjects = loglik.nrow();
  const int supports = loglik.ncol();
  if (subjects < 1 || supports < 1 || weights.size() != static_cast<std::size_t>(supports)) {
    throw std::invalid_argument("Nonparametric responsibility dimensions are invalid.");
  }
  Matrix responsibilities(subjects, supports);
  double log_likelihood = 0.0;
  for (int subject = 0; subject < subjects; ++subject) {
    double maximum = -std::numeric_limits<double>::infinity();
    for (int support = 0; support < supports; ++support) {
      const double score = std::log(std::max(
        weights[support], std::numeric_limits<double>::min())) +
        loglik(subject, support);
      responsibilities(subject, support) = score;
      maximum = std::max(maximum, score);
    }
    double total = 0.0;
    for (int support = 0; support < supports; ++support) {
      const double value = std::exp(responsibilities(subject, support) - maximum);
      responsibilities(subject, support) = value;
      total += value;
    }
    if (!(total > 0.0) || !std::isfinite(total)) {
      throw std::invalid_argument("Nonparametric responsibilities are not finite.");
    }
    log_likelihood += maximum + std::log(total);
    for (int support = 0; support < supports; ++support) {
      responsibilities(subject, support) /= total;
    }
  }
  return NonparametricResult{{}, std::move(responsibilities), log_likelihood};
}

NonparametricResult np_weights_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& initial, int maxit = 1000,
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
  Matrix responsibilities(subjects, supports);
  std::vector<double> history;
  history.reserve(static_cast<std::size_t>(maxit));
  double log_likelihood = -std::numeric_limits<double>::infinity();
  auto expectation = [&]() {
    log_likelihood = 0.0;
    for (int subject = 0; subject < subjects; ++subject) {
      double maximum = -std::numeric_limits<double>::infinity();
      for (int support = 0; support < supports; ++support) {
        const double score = std::log(std::max(
          weights[support], std::numeric_limits<double>::min())) +
          loglik(subject, support);
        responsibilities(subject, support) = score;
        maximum = std::max(maximum, score);
      }
      double total = 0.0;
      for (int support = 0; support < supports; ++support) {
        const double current = std::exp(
          responsibilities(subject, support) - maximum);
        responsibilities(subject, support) = current;
        total += current;
      }
      const double normalizer = maximum + std::log(total);
      log_likelihood += normalizer;
      for (int support = 0; support < supports; ++support) {
        responsibilities(subject, support) /= total;
      }
    }
  };
  int iterations = 0;
  for (; iterations < maxit; ++iterations) {
    expectation();
    std::vector<double> next(supports);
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
    weights = next;
    if (maximum_change <= tolerance) {
      ++iterations;
      break;
    }
  }
  expectation();
  return NonparametricResult{std::move(weights), std::move(responsibilities),
    log_likelihood, iterations, std::move(history)};
}

NonparametricResult np_weights_interior_native(
    const ConstMatrixView& loglik,
    const ConstVectorView<double>& initial, int maxit = 1000,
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
  NonparametricResult state = np_responsibilities_native(
    loglik, ConstVectorView<double>(weights_r.data(), weights_r.size()));
  state.weights = std::move(weights_r);
  state.iterations = iterations;
  state.history = std::move(history);
  return state;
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
