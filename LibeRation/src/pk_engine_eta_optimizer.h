// Conditional objective sweeps and the full ETA optimizer/curvature contract.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
// Native values stay native; interruption is an explicit calling-thread port.
struct EtaModeResult {
  Vector par;
  double value;
  int convergence;
  Matrix hessian;
  Vector gradient;
  int iterations;
  int evaluations;
  int gradient_evaluations;
  bool optimizer_state_reused;
};

struct EtaEvaluation {
  double value = std::numeric_limits<double>::infinity();
  Vector gradient;
  bool finite = false;
};

struct EtaPriorAdjustment {
  Vector mean;
  Matrix base_precision;
  Matrix prior_precision;
};

inline void apply_eta_prior_adjustment(
    EtaEvaluation& evaluation, const Vector& eta,
    const EtaPriorAdjustment* adjustment, bool gradient) {
  if (!adjustment || !evaluation.finite) return;
  const Vector centered = eta - adjustment->mean;
  evaluation.value += centered.dot(adjustment->prior_precision * centered) -
    eta.dot(adjustment->base_precision * eta);
  if (gradient) {
    evaluation.gradient += 2.0 * (
      adjustment->prior_precision * centered -
      adjustment->base_precision * eta);
  }
  evaluation.finite = std::isfinite(evaluation.value) &&
    (!gradient || evaluation.gradient.allFinite());
}

EtaEvaluation objective_eta_evaluate(
    ObjectiveTape& tape, const std::vector<double>& point,
    const std::vector<std::size_t>& positions, bool gradient = true,
    std::ostream* message_stream = nullptr) {
  std::ostringstream local_messages;
  std::ostream& messages = message_stream ? *message_stream : local_messages;
  const std::vector<double> value = tape.fun.Forward(0, point, messages);
  EtaEvaluation result;
  // An invalid line-search trial must be rejected by the optimizer, not used
  // as a retaping anchor. At extreme ETAs an exponentiated rate can underflow
  // to zero; replay then becomes non-finite and comparison changes at that
  // same point are immaterial. Only finite trials are eligible for retaping.
  if (value.empty() || !std::isfinite(value[0])) return result;
  if (tape.fun.compare_change_number() != 0U) {
    throw TapePathChange("conditional objective", point);
  }
  result.value = value[0];
  result.finite = true;
  result.gradient = Vector::Zero(static_cast<Eigen::Index>(positions.size()));
  if (!gradient || positions.empty()) return result;
  const std::vector<double> weight(1, 1.0);
  const std::vector<double> full = tape.fun.Reverse(1, weight);
  for (std::size_t i = 0; i < positions.size(); ++i) {
    result.gradient[static_cast<Eigen::Index>(i)] = full[positions[i]];
    if (!std::isfinite(result.gradient[static_cast<Eigen::Index>(i)])) {
      result.finite = false;
    }
  }
  return result;
}

// Complete a value-only Forward(0) evaluation with Reverse(1) without replaying
// the same zero-order sweep.  Line searches deliberately avoid reverse work on
// rejected trials; accepted trials leave the tape at the candidate point, so
// their gradient can be recovered directly and exactly from that state.
EtaEvaluation objective_eta_reverse_current(
    ObjectiveTape& tape, double value,
    const std::vector<std::size_t>& positions) {
  EtaEvaluation result;
  if (!std::isfinite(value)) return result;
  require_unchanged_path(tape.fun, "conditional objective gradient");
  result.value = value;
  result.finite = true;
  result.gradient = Vector::Zero(static_cast<Eigen::Index>(positions.size()));
  if (positions.empty()) return result;
  const std::vector<double> full = tape.fun.Reverse(
    1, std::vector<double>(1U, 1.0));
  for (std::size_t i = 0; i < positions.size(); ++i) {
    result.gradient[static_cast<Eigen::Index>(i)] = full[positions[i]];
    if (!std::isfinite(result.gradient[static_cast<Eigen::Index>(i)])) {
      result.finite = false;
    }
  }
  return result;
}

Matrix objective_eta_hessian(
    ObjectiveTape& tape, const std::vector<double>& point,
    const std::vector<std::size_t>& positions,
    bool zero_order_forward = true) {
  const std::size_t domain = tape.domain_names.size();
  const std::size_t dimension = positions.size();
  Matrix hessian = Matrix::Zero(
    static_cast<Eigen::Index>(dimension), static_cast<Eigen::Index>(dimension));
  std::ostringstream messages;
  if (zero_order_forward) {
    tape.fun.Forward(0, point, messages);
    require_unchanged_path(tape.fun, "conditional objective Hessian");
  }
  const std::vector<double> weight(1, 1.0);
  std::vector<double> direction(domain, 0.0);
  for (std::size_t column = 0; column < dimension; ++column) {
    direction[positions[column]] = 1.0;
    tape.fun.Forward(1, direction, messages);
    direction[positions[column]] = 0.0;
    const std::vector<double> reverse = tape.fun.Reverse(2, weight);
    for (std::size_t row = 0; row < dimension; ++row) {
      hessian(static_cast<Eigen::Index>(row), static_cast<Eigen::Index>(column)) =
        reverse[positions[row] * 2U + 1U];
    }
  }
  return 0.5 * (hessian + hessian.transpose()).eval();
}

inline std::size_t eta_optimizer_state_key(const ObjectiveTape& tape,
                                           Eigen::Index dimension) {
  std::size_t seed = std::hash<Eigen::Index>{}(dimension);
  for (double value : tape.dynamic_values) {
    const std::size_t current = std::hash<double>{}(value);
    seed ^= current + static_cast<std::size_t>(0x9e3779b9U) +
      (seed << 6U) + (seed >> 2U);
  }
  return seed;
}

inline Matrix eta_optimizer_initial_inverse(ObjectiveTape& tape,
                                            Eigen::Index dimension,
                                            bool reuse,
                                            bool& reused) {
  reused = false;
  if (!reuse || dimension == 0) return Matrix::Identity(dimension, dimension);
  const std::size_t key = eta_optimizer_state_key(tape, dimension);
  const auto found = tape.eta_optimizer_states.find(key);
  if (found == tape.eta_optimizer_states.end()) {
    return Matrix::Identity(dimension, dimension);
  }
  for (const ObjectiveTape::EtaOptimizerState& state : found->second) {
    if (state.dynamic_values == tape.dynamic_values &&
        state.inverse_hessian.rows() == dimension &&
        state.inverse_hessian.cols() == dimension &&
        state.inverse_hessian.allFinite()) {
      const Matrix symmetric =
        0.5 * (state.inverse_hessian + state.inverse_hessian.transpose());
      Eigen::LDLT<Matrix> factor(symmetric);
      if (factor.info() == Eigen::Success && factor.isPositive()) {
        reused = true;
        ++tape.eta_optimizer_state_hits;
        return symmetric;
      }
    }
  }
  return Matrix::Identity(dimension, dimension);
}

inline void eta_optimizer_store_inverse(ObjectiveTape& tape,
                                        const Matrix& inverse,
                                        bool reuse) {
  if (!reuse || !inverse.size() || !inverse.allFinite()) return;
  const Matrix symmetric = 0.5 * (inverse + inverse.transpose()).eval();
  Eigen::LDLT<Matrix> factor(symmetric);
  if (factor.info() != Eigen::Success || !factor.isPositive()) return;
  const std::size_t key = eta_optimizer_state_key(tape, inverse.rows());
  if (tape.eta_optimizer_states.size() > 2048U &&
      tape.eta_optimizer_states.find(key) == tape.eta_optimizer_states.end()) {
    tape.eta_optimizer_states.clear();
  }
  std::vector<ObjectiveTape::EtaOptimizerState>& states =
    tape.eta_optimizer_states[key];
  for (ObjectiveTape::EtaOptimizerState& state : states) {
    if (state.dynamic_values == tape.dynamic_values) {
      state.inverse_hessian = symmetric;
      ++tape.eta_optimizer_state_updates;
      return;
    }
  }
  states.push_back(ObjectiveTape::EtaOptimizerState{
    tape.dynamic_values, symmetric});
  ++tape.eta_optimizer_state_updates;
}

// A caller may replace an invalid comparison-path tape at the requested point.
// Reacquire the returned pointer after recording: the caller can destroy the
// previously owned tape while replacing it. A null result rejects a line-search
// trial; it is not permission to evaluate derivatives on a stale tape.
using EtaRetapeRecovery = std::function<ObjectiveTape*(
  const std::vector<double>&, const std::vector<double>&)>;

EtaModeResult objective_eta_mode_native(
    ObjectiveTape& tape, std::vector<double> point,
    const std::vector<std::size_t>& positions,
    const ConstVectorView<double>& start, int maxit, double tolerance,
    bool exact_hessian,
    const EtaPriorAdjustment* prior_adjustment = nullptr,
    bool reuse_optimizer_state = false,
    const std::function<void()>& interrupt = {},
    const EtaRetapeRecovery& retape_recovery = {}) {
  const Eigen::Index dimension = static_cast<Eigen::Index>(positions.size());
  if (start.size() != static_cast<std::size_t>(dimension)) {
    throw std::invalid_argument("ETA starting point has the wrong length.");
  }
  if (maxit < 1 || !std::isfinite(tolerance) || tolerance <= 0.0) {
    throw std::invalid_argument("ETA optimizer controls are invalid.");
  }
  Vector eta(dimension);
  for (Eigen::Index i = 0; i < dimension; ++i) {
    eta[i] = start[i];
    point[positions[static_cast<std::size_t>(i)]] = eta[i];
  }
  ObjectiveTape* active_tape = &tape;
  const auto evaluate = [&](const std::vector<double>& evaluation_point,
                            bool gradient, bool trial) {
    for (int retry = 0; ; ++retry) {
      try {
        return objective_eta_evaluate(
          *active_tape, evaluation_point, positions, gradient);
      } catch (const TapePathChange&) {
        if (!retape_recovery || retry >= 2) throw;
        ObjectiveTape* replacement = nullptr;
        try {
          replacement = retape_recovery(evaluation_point, point);
        } catch (const std::domain_error&) {
          // A recording failure at a provisional trial is a rejected trial,
          // not a reason to move the accepted point or discard BFGS state.
          if (trial) return EtaEvaluation{};
          throw;
        }
        if (!replacement) {
          if (trial) return EtaEvaluation{};
          throw;
        }
        active_tape = replacement;
      }
    }
  };
  EtaEvaluation current = evaluate(point, true, false);
  apply_eta_prior_adjustment(current, eta, prior_adjustment, true);
  // An invalid zero-order sweep has no gradient to copy or differentiate.
  // Keep the failed mode dimensioned and never report zero derivatives.
  if (!current.finite) {
    const double invalid = std::numeric_limits<double>::quiet_NaN();
    const Eigen::Index size = exact_hessian ? dimension : 0;
    return EtaModeResult{std::move(eta), current.value, 52,
      Matrix::Constant(size, size, invalid), Vector::Constant(dimension, invalid),
      0, 1, 1, false};
  }
  int evaluations = 1;
  int gradient_evaluations = 1;
  int convergence = 1;
  int iterations = 0;
  bool optimizer_state_reused = false;
  Matrix inverse = eta_optimizer_initial_inverse(
    *active_tape, dimension, reuse_optimizer_state, optimizer_state_reused);
  const Matrix identity = Matrix::Identity(dimension, dimension);
  // Require a gradient-based stop so that warm starts do not change the
  // conditional objective through an early relative-function-value stop.
  const double gradient_tolerance = std::max(1e-8, tolerance);

  for (int iteration = 0; iteration < maxit; ++iteration) {
    iterations = iteration;
    if (current.gradient.lpNorm<Eigen::Infinity>() <= gradient_tolerance) {
      convergence = 0;
      break;
    }
    Vector direction = -inverse * current.gradient;
    double directional = current.gradient.dot(direction);
    if (!std::isfinite(directional) || directional >= -1e-14) {
      inverse.setIdentity();
      direction = -current.gradient;
      directional = -current.gradient.squaredNorm();
    }
    double step_scale = 1.0;
    EtaEvaluation candidate;
    Vector candidate_eta(dimension);
    std::vector<double> candidate_point;
    bool accepted = false;
    double accepted_objective_value =
      std::numeric_limits<double>::quiet_NaN();
    for (int line_search = 0; line_search < 32; ++line_search) {
      candidate_eta = eta + step_scale * direction;
      candidate_point = point;
      for (Eigen::Index i = 0; i < dimension; ++i) {
        candidate_point[positions[static_cast<std::size_t>(i)]] = candidate_eta[i];
      }
      candidate = evaluate(candidate_point, false, true);
      const double objective_value = candidate.value;
      apply_eta_prior_adjustment(
        candidate, candidate_eta, prior_adjustment, false);
      ++evaluations;
      if (candidate.finite &&
          candidate.value <= current.value + 1e-4 * step_scale * directional) {
        accepted = true;
        accepted_objective_value = objective_value;
        break;
      }
      step_scale *= 0.5;
    }
    if (!accepted) {
      convergence = 52;
      break;
    }
    candidate = objective_eta_reverse_current(
      *active_tape, accepted_objective_value, positions);
    apply_eta_prior_adjustment(
      candidate, candidate_eta, prior_adjustment, true);
    ++gradient_evaluations;
    if (!candidate.finite) {
      convergence = 52;
      break;
    }
    const Vector displacement = candidate_eta - eta;
    const Vector gradient_change = candidate.gradient - current.gradient;
    const double curvature = gradient_change.dot(displacement);
    if (std::isfinite(curvature) &&
        curvature > 1e-12 * displacement.norm() * gradient_change.norm()) {
      const double rho = 1.0 / curvature;
      const Matrix left = identity - rho * displacement * gradient_change.transpose();
      inverse = left * inverse * left.transpose() +
        rho * displacement * displacement.transpose();
    } else {
      inverse.setIdentity();
    }
    eta = candidate_eta;
    point.swap(candidate_point);
    current = std::move(candidate);
    iterations = iteration + 1;
    if (current.gradient.lpNorm<Eigen::Infinity>() <= gradient_tolerance) {
      convergence = 0;
      break;
    }
    if ((iteration + 1) % 20 == 0 && interrupt) interrupt();
  }

  // A rejected trial leaves Forward(0) at the trial ETA even on a fixed
  // tape. Restore the accepted point before the relaxed gradient test can
  // change status 52 to success. The Hessian below reuses this sweep.
  if (convergence == 52 && (exact_hessian || retape_recovery)) {
    if (!evaluate(point, false, false).finite) {
      throw std::domain_error("Cannot restore the accepted conditional objective.");
    }
    ++evaluations;
  }
  if (convergence != 0 &&
      current.gradient.lpNorm<Eigen::Infinity>() <= 10.0 * gradient_tolerance) {
    convergence = 0;
  }
  Matrix hessian = exact_hessian ?
    objective_eta_hessian(*active_tape, point, positions, false) :
    Matrix::Zero(0, 0);
  if (exact_hessian && prior_adjustment) {
    hessian += 2.0 * (
      prior_adjustment->prior_precision - prior_adjustment->base_precision);
    hessian = 0.5 * (hessian + hessian.transpose()).eval();
  }
  if (convergence == 0) {
    eta_optimizer_store_inverse(*active_tape, inverse, reuse_optimizer_state);
  }
  return EtaModeResult{std::move(eta), current.value, convergence,
    std::move(hessian), std::move(current.gradient), iterations, evaluations,
    gradient_evaluations, optimizer_state_reused};
}
