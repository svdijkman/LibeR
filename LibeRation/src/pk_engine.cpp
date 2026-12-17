// [[Rcpp::depends(LibeRtAD)]]
// [[Rcpp::plugins(cpp17)]]

#include <Rcpp.h>
#include <LibeRtAD/eigen_r.hpp>
#include <Eigen/Eigenvalues>
#include "execution_contract.h"
#include "population_objective_api.h"
#include "native_optimizer_api.h"
#include "native_event_column.h"
#include "native_numeric_view.h"
#include "r_subject_execution_lease.h"
#include <LibeRtAD/sparse_hessian.hpp>
#include <unsupported/Eigen/MatrixFunctions>
#include <LibeRtAD/program.hpp>
#include <LibeRtAD/eigen_solver.hpp>

#include <algorithm>
#include <array>
#include <atomic>
#include <cstdint>
#include <cmath>
#include <condition_variable>
#include <functional>
#include <iomanip>
#include <limits>
#include <memory>
#include <mutex>
#include <numeric>
#include <optional>
#include <queue>
#include <random>
#include <sstream>
#include <stdexcept>
#include <string>
#include <thread>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace liberation {

using Matrix = Eigen::MatrixXd;
using Vector = Eigen::VectorXd;

// Internal implementation units are included into one coordinator TU so
// CppAD/Eigen template definitions remain visible without duplication.
// The population-objective R boundary is separately compiled in
// population_objective_api.cpp.
#include "pk_engine_support.h"
#include "pk_engine_advan_topology.h"
#include "pk_engine_model_engine.h"
#include "pk_engine_model_r.h"
#include "pk_engine_event_data.h"
#include "pk_engine_model_evaluation.h"
#include "pk_engine_differential_systems.h"
#include "pk_engine_ad_propagation.h"
#include "pk_engine_tape_state.h"
#include "pk_engine_objective_tape.h"
#include "pk_engine_residual_models.h"
#include "pk_engine_fo_marginal.h"
#include "pk_engine_conditional.h"
#include "pk_engine_eta_optimizer.h"
#include "pk_engine_eta_optimizer_r.h"
#include "pk_engine_population_contract.h"
#include "pk_engine_population_config_r.h"
#include "pk_engine_population.h"
#include "pk_engine_stochastic_support.h"
#include "pk_engine_stochastic_config_r.h"
#include "pk_engine_subject_pool.h"
#include "pk_engine_stochastic_context_native.h"
#include "pk_engine_stochastic_transitions.h"
#include "pk_engine_laplace_proposal.h"
#include "pk_engine_bayes_coordinator.h"
#include "pk_engine_quadrature_kernel.h"
#include "pk_engine_stochastic_eta_context.h"
#include "pk_engine_quadrature.h"
#include "pk_engine_saem_context.h"
#include "pk_engine_weighted_support.h"
#include "pk_engine_weighted_eta_context.h"
#include "pk_engine_saem.h"
#include "pk_engine_state_space.h"
#include "hmc_sampler.h"
#include "pk_engine_population_r.h"
#include "pk_engine_r_api.h"
#include "pk_engine_data_r.h"
#include "pk_engine_simulation_r.h"
#include "pk_engine_objective_r.h"
#include "pk_engine_stochastic_r.h"
#include "pk_engine_nonparametric.h"
#include "pk_engine_nonparametric_r.h"
#include "pk_engine_diagnostics_r.h"

}  // namespace liberation

// Retain stochastic subject tapes, dynamic inputs, and point buffers across
// optimized SAEM/BAYES iterations.
// [[Rcpp::export(name = ".liberation_stochastic_eta_context_create")]]
SEXP liberation_stochastic_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data, int n_theta, int n_eta, int n_sigma,
    int n_omega, bool use_ode, const Rcpp::NumericVector& initial_theta,
    const Rcpp::NumericVector& initial_sigma,
    const Rcpp::NumericVector& initial_omega, double guard_radius,
    bool fused_values, int native_threads) {
  return liberation::r_api_liberation_stochastic_eta_context_create(engine_pointer, tape_pointers, subject_data, n_theta, n_eta, n_sigma, n_omega, use_ode, initial_theta, initial_sigma, initial_omega, guard_radius, fused_values, native_threads);
}

// [[Rcpp::export(name = ".liberation_stochastic_eta_context_eval")]]
Rcpp::NumericVector liberation_stochastic_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_stochastic_eta_context_eval(context_pointer, theta, eta, sigma, omega);
}

// Build all subject-specific Gaussian Laplace proposals in the persistent
// stochastic context.  Conditional modes use the same scale-aware convergence,
// restart, and bounded-curvature repair policy as the optimized Laplace
// estimator, while curvature is evaluated only at the accepted mode.
// [[Rcpp::export(name = ".liberation_stochastic_eta_context_laplace_proposal")]]
Rcpp::List liberation_stochastic_eta_context_laplace_proposal(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& starts, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, int maxit, double tolerance) {
  return liberation::r_api_liberation_stochastic_eta_context_laplace_proposal(context_pointer, theta, starts, sigma, omega, maxit, tolerance);
}

// [[Rcpp::export(name = ".liberation_stochastic_eta_context_random_walk")]]
Rcpp::List liberation_stochastic_eta_context_random_walk(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, const Rcpp::List& proposal_roots,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale,
    Rcpp::Nullable<Rcpp::NumericVector> current_values = R_NilValue) {
  return liberation::r_api_liberation_stochastic_eta_context_random_walk(context_pointer, theta, eta, sigma, omega, proposal_roots, normals, log_uniforms, mcmc_steps, step_scale, current_values);
}

// [[Rcpp::export(name = ".liberation_stochastic_eta_context_independence")]]
Rcpp::List liberation_stochastic_eta_context_independence(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::NumericMatrix& proposal_modes,
    const Rcpp::List& proposal_roots,
    const Rcpp::List& proposal_precisions,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    Rcpp::Nullable<Rcpp::NumericVector> current_values = R_NilValue,
    double proposal_df = 1e300,
    Rcpp::Nullable<Rcpp::NumericVector> proposal_scales = R_NilValue) {
  return liberation::r_api_liberation_stochastic_eta_context_independence(context_pointer, theta, eta, sigma, omega, proposal_modes, proposal_roots, proposal_precisions, normals, log_uniforms, mcmc_steps, current_values, proposal_df, proposal_scales);
}

// [[Rcpp::export(name = ".liberation_stochastic_eta_context_bayes")]]
Rcpp::List liberation_stochastic_eta_context_bayes(
    SEXP context_pointer, const Rcpp::List& map_config,
    int n_burn, int n_sample, int n_thin, double step_scale,
    double eta_step, bool adapt, const std::string& outer_kernel,
    int adaptive_start, int adaptive_interval, double target_acceptance,
    double delayed_rejection_scale,
    const std::string& eta_kernel, int eta_refresh, int eta_maxit,
    double eta_tolerance, double eta_df, double eta_rescue_probability,
    double eta_parameter_refresh, double eta_low_acceptance,
    bool gibbs_omega) {
  return liberation::r_api_liberation_stochastic_eta_context_bayes(context_pointer, map_config, n_burn, n_sample, n_thin, step_scale, eta_step, adapt, outer_kernel, adaptive_start, adaptive_interval, target_acceptance, delayed_rejection_scale, eta_kernel, eta_refresh, eta_maxit, eta_tolerance, eta_df, eta_rescue_probability, eta_parameter_refresh, eta_low_acceptance, gibbs_omega);
}

// Retain the complete adaptive/fixed Gaussian-quadrature coordinator across
// native optimizer callbacks.  The referenced stochastic subject context is
// preserved by the coordinator for its full lifetime, including refinement
// and final diagnostic evaluation.
// [[Rcpp::export(name = ".liberation_gq_context_create")]]
SEXP liberation_gq_context_create(
    SEXP stochastic_context_pointer, const Rcpp::List& map_config,
    const Rcpp::NumericMatrix& nodes,
    const Rcpp::NumericVector& log_measure,
    const Rcpp::NumericVector& measure_sign, bool adaptive,
    int eta_maxit, double tolerance) {
  return liberation::r_api_liberation_gq_context_create(stochastic_context_pointer, map_config, nodes, log_measure, measure_sign, adaptive, eta_maxit, tolerance);
}

// [[Rcpp::export(name = ".liberation_gq_context_eval")]]
Rcpp::List liberation_gq_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& encoded,
    bool gradient = true) {
  return liberation::r_api_liberation_gq_context_eval(context_pointer, encoded, gradient);
}

// [[Rcpp::export(name = ".liberation_gq_context_optimize")]]
Rcpp::List liberation_gq_context_optimize(
    SEXP context_pointer, int maxit, int trace = 0,
    bool exact_refinement = true) {
  return liberation::r_api_liberation_gq_context_optimize(context_pointer, maxit, trace, exact_refinement);
}

// [[Rcpp::export(name = ".liberation_stochastic_eta_context_telemetry")]]
Rcpp::List liberation_stochastic_eta_context_telemetry(SEXP context_pointer) {
  return liberation::r_api_liberation_stochastic_eta_context_telemetry(context_pointer);
}

// Retain fixed ETAs and objective-tape references across R optim() callbacks.
// [[Rcpp::export(name = ".liberation_saem_fixed_eta_context_create")]]
SEXP liberation_saem_fixed_eta_context_create(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    int n_theta, int n_sigma, int n_omega) {
  return liberation::r_api_liberation_saem_fixed_eta_context_create(tape_pointers, eta, n_theta, n_sigma, n_omega);
}

// [[Rcpp::export(name = ".liberation_saem_fixed_eta_context_eval")]]
Rcpp::List liberation_saem_fixed_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_saem_fixed_eta_context_eval(context_pointer, theta, sigma, omega);
}

// Aggregate the same subject-ordered objective and gradient on the native
// side.  This avoids returning an N-subject gradient matrix on every R
// L-BFGS-B callback while retaining the established optimizer coordinator.
// [[Rcpp::export(name = ".liberation_saem_fixed_eta_context_eval_aggregate")]]
Rcpp::List liberation_saem_fixed_eta_context_eval_aggregate(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_saem_fixed_eta_context_eval_aggregate(context_pointer, theta, sigma, omega);
}

// Persistent weighted complete-data expectation for ITS, IMP and SAEM.
// [[Rcpp::export(name = ".liberation_weighted_eta_context_create")]]
SEXP liberation_weighted_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data,
    int n_theta, int n_eta, int n_sigma, int n_omega,
    bool use_ode = false, bool reduced_population_tape = false,
    int native_threads = 1, int ode_support_tape_limit = 4096) {
  return liberation::r_api_liberation_weighted_eta_context_create(engine_pointer, tape_pointers, subject_data, n_theta, n_eta, n_sigma, n_omega, use_ode, reduced_population_tape, native_threads, ode_support_tape_limit);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_set")]]
void liberation_weighted_eta_context_set(
    SEXP context_pointer, const Rcpp::List& eta,
    const Rcpp::List& weights) {
  return liberation::r_api_liberation_weighted_eta_context_set(context_pointer, eta, weights);
}

// Evaluate and normalize all IMP proposal points and install the resulting
// subject-specific probabilities without returning ETA/weight lists to R.
// [[Rcpp::export(name = ".liberation_weighted_eta_context_set_importance")]]
Rcpp::List liberation_weighted_eta_context_set_importance(
    SEXP context_pointer,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::List& eta,
    const Rcpp::List& log_proposal) {
  return liberation::r_api_liberation_weighted_eta_context_set_importance(context_pointer, theta, sigma, omega, eta, log_proposal);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_update")]]
void liberation_weighted_eta_context_update(
    SEXP context_pointer, const Rcpp::NumericMatrix& eta, double gamma,
    int max_support = 0, double prune_tolerance = 0.0) {
  return liberation::r_api_liberation_weighted_eta_context_update(context_pointer, eta, gamma, max_support, prune_tolerance);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_eval")]]
Rcpp::List liberation_weighted_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_weighted_eta_context_eval(context_pointer, theta, sigma, omega);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_mean")]]
Rcpp::NumericMatrix liberation_weighted_eta_context_mean(
    SEXP context_pointer) {
  return liberation::r_api_liberation_weighted_eta_context_mean(context_pointer);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_weights")]]
Rcpp::NumericVector liberation_weighted_eta_context_weights(
    SEXP context_pointer) {
  return liberation::r_api_liberation_weighted_eta_context_weights(context_pointer);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_recenter")]]
void liberation_weighted_eta_context_recenter(
    SEXP context_pointer, const Rcpp::NumericMatrix& adjustment) {
  return liberation::r_api_liberation_weighted_eta_context_recenter(context_pointer, adjustment);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_omega")]]
Rcpp::NumericVector liberation_weighted_eta_context_omega(
    SEXP context_pointer, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols) {
  return liberation::r_api_liberation_weighted_eta_context_omega(context_pointer, n_eta_base, iov, omega_rows, omega_cols);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_sigma")]]
Rcpp::NumericVector liberation_weighted_eta_context_sigma(
    SEXP context_pointer, SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_weighted_eta_context_sigma(context_pointer, engine_pointer, data, theta, sigma);
}

// [[Rcpp::export(name = ".liberation_weighted_eta_context_telemetry")]]
Rcpp::List liberation_weighted_eta_context_telemetry(SEXP context_pointer) {
  return liberation::r_api_liberation_weighted_eta_context_telemetry(context_pointer);
}

// Run one fixed-ETA SAEM maximisation entirely in C++.  Objective tapes,
// exact gradients, line search, and BFGS state remain on the native side.
// [[Rcpp::export(name = ".liberation_saem_mstep")]]
Rcpp::List liberation_saem_mstep(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit = 20, double tolerance = 1e-6, int trace = 0,
    SEXP optimizer_state = R_NilValue) {
  return liberation::r_api_liberation_saem_mstep(tape_pointers, eta, theta, sigma, omega, theta_free, sigma_free, lower, upper, prior_config, maxit, tolerance, trace, optimizer_state);
}

// Run the native SAEM maximizer against the complete retained weighted-Q
// support.  The weighted context and L-BFGS history both remain resident, so
// post-burn iterations no longer fall back to R optimizer callbacks.
// [[Rcpp::export(name = ".liberation_saem_weighted_mstep")]]
Rcpp::List liberation_saem_weighted_mstep(
    SEXP weighted_context,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit = 20, double tolerance = 1e-6, int trace = 0,
    SEXP optimizer_state = R_NilValue) {
  return liberation::r_api_liberation_saem_weighted_mstep(weighted_context, theta, sigma, omega, theta_free, sigma_free, lower, upper, prior_config, maxit, tolerance, trace, optimizer_state);
}

// [[Rcpp::export(name = ".liberation_saem_omega_sufficient")]]
Rcpp::NumericVector liberation_saem_omega_sufficient(
    const Rcpp::NumericMatrix& eta, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols) {
  return liberation::r_api_liberation_saem_omega_sufficient(eta, n_eta_base, iov, omega_rows, omega_cols);
}

// [[Rcpp::export(name = ".liberation_engine_create")]]
SEXP liberation_engine_create(const Rcpp::List& specification) {
  return liberation::r_api_liberation_engine_create(specification);
}

// [[Rcpp::export(name = ".liberation_engine_simulate")]]
Rcpp::List liberation_engine_simulate(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_engine_simulate(engine_pointer, data, theta, eta, sigma);
}

// Retain one canonical event table and its contiguous subject ranges.  The
// returned external pointer owns only R column references and integer ranges;
// no subject columns are duplicated.
// [[Rcpp::export(name = ".liberation_subject_store_create")]]
SEXP liberation_subject_store_create(
    const Rcpp::DataFrame& data, const Rcpp::IntegerVector& starts,
    const Rcpp::IntegerVector& lengths) {
  return liberation::r_api_liberation_subject_store_create(data, starts, lengths);
}

// [[Rcpp::export(name = ".liberation_subject_view_signature")]]
std::string liberation_subject_view_signature(
    SEXP data_input, const Rcpp::CharacterVector& ignored_columns,
    bool include_fo_layout = false) {
  return liberation::r_api_liberation_subject_view_signature(data_input, ignored_columns, include_fo_layout);
}

// Return only the columns/rows still needed by an R-side calculation.  This is
// deliberately a named list rather than a data frame, avoiding row.names,
// class reconstruction, and unrelated column copies.
// [[Rcpp::export(name = ".liberation_subject_view_project")]]
Rcpp::List liberation_subject_view_project(
    SEXP data_input, const Rcpp::CharacterVector& columns,
    bool observed_only = false, bool first_only = false) {
  return liberation::r_api_liberation_subject_view_project(data_input, columns, observed_only, first_only);
}

// Build the subject-specific random-effect covariance directly from a native
// row view.  This replaces R-side projection of .OCC_INDEX/.RE_TOTAL_* and
// avoids constructing an intermediate subject data frame.
// [[Rcpp::export(name = ".liberation_subject_effect_covariance")]]
Rcpp::NumericMatrix liberation_subject_effect_covariance(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& omega, int expanded_dimension) {
  return liberation::r_api_liberation_subject_effect_covariance(engine_pointer, data_input, omega, expanded_dimension);
}

// Evaluate the established first-order Gaussian conditional covariance used
// by ITS in one native subject sweep. This changes execution only; the
// conditional-mode approximation and curvature formula remain unchanged.
// [[Rcpp::export(name = ".liberation_its_gaussian_covariance")]]
Rcpp::List liberation_its_gaussian_covariance(
    SEXP engine_pointer, const Rcpp::List& prediction_tapes,
    const Rcpp::List& subject_data, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& modes, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_its_gaussian_covariance(engine_pointer, prediction_tapes, subject_data, theta, modes, sigma, omega);
}

// [[Rcpp::export(name = ".liberation_subject_observation_count")]]
int liberation_subject_observation_count(SEXP data_input) {
  return liberation::r_api_liberation_subject_observation_count(data_input);
}

// [[Rcpp::export(name = ".liberation_subject_observation_counts")]]
Rcpp::IntegerVector liberation_subject_observation_counts(SEXP subject_source) {
  return liberation::r_api_liberation_subject_observation_counts(subject_source);
}

// Draw a batch from a positive-semidefinite multivariate Gaussian in one
// native allocation. Small round-off eigenvalues are clipped; materially
// indefinite covariance remains an error.
// [[Rcpp::export(name = ".liberation_mvn_draws")]]
Rcpp::NumericMatrix liberation_mvn_draws(
    const Rcpp::NumericVector& mean_input,
    const Rcpp::NumericMatrix& covariance_input, int draws) {
  return liberation::r_api_liberation_mvn_draws(mean_input, covariance_input, draws);
}

// Preserve R's replicate-wise, column-major normal stream while avoiding one
// R matrix allocation and BLAS dispatch per simulation replicate.
// [[Rcpp::export(name = ".liberation_eta_draw_pool")]]
Rcpp::NumericMatrix liberation_eta_draw_pool(
    const Rcpp::NumericMatrix& root_input, int subjects, int replicates) {
  return liberation::r_api_liberation_eta_draw_pool(root_input, subjects, replicates);
}

// Build ADDL expansion indices once. R subsets every user column with this
// layout in one operation instead of constructing and rbinding one data frame
// per generated dose.
// [[Rcpp::export(name = ".liberation_expand_addl_layout")]]
Rcpp::List liberation_expand_addl_layout(
    const Rcpp::NumericVector& time, const Rcpp::IntegerVector& evid,
    const Rcpp::NumericVector& amount, const Rcpp::NumericVector& interval,
    const Rcpp::IntegerVector& addl,
    const Rcpp::IntegerVector& source_row) {
  return liberation::r_api_liberation_expand_addl_layout(time, evid, amount, interval, addl, source_row);
}

// [[Rcpp::export(name = ".liberation_event_order")]]
Rcpp::IntegerVector liberation_event_order(
    const Rcpp::IntegerVector& id, const Rcpp::NumericVector& time,
    const Rcpp::IntegerVector& priority,
    const Rcpp::IntegerVector& source_row) {
  return liberation::r_api_liberation_event_order(id, time, priority, source_row);
}

// [[Rcpp::export(name = ".liberation_mu_program_create")]]
SEXP liberation_mu_program_create(
    const Rcpp::List& ir, const Rcpp::IntegerVector& eta) {
  return liberation::r_api_liberation_mu_program_create(ir, eta);
}


// Evaluate all subject MU values while reading covariates by row reference.
// [[Rcpp::export(name = ".liberation_mu_program_eval")]]
Rcpp::NumericMatrix liberation_mu_program_eval(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta, int n_eta) {
  return liberation::r_api_liberation_mu_program_eval(program_pointer, subject_source, theta, n_eta);
}

// Derive the exact affine MU offset/design through basis evaluations of the
// compiled equations.  R establishes that the equations are affine; C++ then
// evaluates every subject without projecting covariate columns into R.
// [[Rcpp::export(name = ".liberation_mu_affine_design")]]
Rcpp::List liberation_mu_affine_design(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta,
    const Rcpp::IntegerVector& theta_indices,
    const Rcpp::CharacterVector& links, int n_eta) {
  return liberation::r_api_liberation_mu_affine_design(program_pointer, subject_source, theta, theta_indices, links, n_eta);
}

// [[Rcpp::export(name = ".liberation_saem_sigma_sufficient")]]
Rcpp::NumericVector liberation_saem_sigma_sufficient(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_saem_sigma_sufficient(engine_pointer, data, theta, eta, sigma);
}

// [[Rcpp::export(name = ".liberation_engine_simulate_batch")]]
Rcpp::List liberation_engine_simulate_batch(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::List& eta_values,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_engine_simulate_batch(engine_pointer, data, theta, eta_values, sigma);
}

// [[Rcpp::export(name = ".liberation_engine_hmm_filter")]]
Rcpp::List liberation_engine_hmm_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_engine_hmm_filter(engine_pointer, data, theta, eta, sigma);
}

// [[Rcpp::export(name = ".liberation_engine_kalman_filter")]]
Rcpp::List liberation_engine_kalman_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_engine_kalman_filter(engine_pointer, data, theta, eta, sigma);
}

// [[Rcpp::export(name = ".liberation_engine_kalman_simulate")]]
Rcpp::NumericVector liberation_engine_kalman_simulate(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericMatrix& process_normals,
    const Rcpp::NumericVector& observation_normals) {
  return liberation::r_api_liberation_engine_kalman_simulate(engine_pointer, data, theta, eta, sigma, process_normals, observation_normals);
}

// [[Rcpp::export(name = ".liberation_engine_derivative")]]
Rcpp::NumericVector liberation_engine_derivative(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    int row,
    int subject,
    double time,
    const Rcpp::NumericVector& state,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_engine_derivative(engine_pointer, data, row, subject, time, state, theta, eta, sigma);
}

// [[Rcpp::export(name = ".liberation_matrix_exp")]]
Rcpp::NumericMatrix liberation_matrix_exp(const Rcpp::NumericMatrix& matrix,
                                           double dt = 1.0) {
  return liberation::r_api_liberation_matrix_exp(matrix, dt);
}

// [[Rcpp::export(name = ".liberation_advan_matrix")]]
Rcpp::List liberation_advan_matrix(int advan, const Rcpp::List& parameters) {
  return liberation::r_api_liberation_advan_matrix(advan, parameters);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_create")]]
SEXP liberation_prediction_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_prediction_tape_create(engine_pointer, data_input, theta, eta, sigma);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_info")]]
Rcpp::List liberation_prediction_tape_info(SEXP tape_pointer) {
  return liberation::r_api_liberation_prediction_tape_info(tape_pointer);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_new_dynamic")]]
Rcpp::NumericVector liberation_prediction_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  return liberation::r_api_liberation_prediction_tape_new_dynamic(tape_pointer, data_input);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_set_dynamic")]]
void liberation_prediction_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values) {
  return liberation::r_api_liberation_prediction_tape_set_dynamic(tape_pointer, values);
}

// [[Rcpp::export(name = ".liberation_fo_tape_new_dynamic")]]
Rcpp::NumericVector liberation_fo_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  return liberation::r_api_liberation_fo_tape_new_dynamic(tape_pointer, data_input);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_eval")]]
Rcpp::List liberation_prediction_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point, bool jacobian = true) {
  return liberation::r_api_liberation_prediction_tape_eval(tape_pointer, point, jacobian);
}

// [[Rcpp::export(name = ".liberation_prediction_tape_eval_subset")]]
Rcpp::List liberation_prediction_tape_eval_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& columns) {
  return liberation::r_api_liberation_prediction_tape_eval_subset(tape_pointer, point, columns);
}

// [[Rcpp::export(name = ".liberation_matrix_exp_pade")]]
Rcpp::NumericMatrix liberation_matrix_exp_pade(const Rcpp::NumericMatrix& matrix,
                                                double dt = 1.0) {
  return liberation::r_api_liberation_matrix_exp_pade(matrix, dt);
}

// [[Rcpp::export(name = ".liberation_fo_tape_create")]]
SEXP liberation_fo_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool low_rank = false, double low_rank_tolerance = 1e-9,
    double low_rank_condition_tolerance = 1e-12) {
  return liberation::r_api_liberation_fo_tape_create(engine_pointer, prediction_tape_pointer, data_input, theta, sigma, omega, low_rank, low_rank_tolerance, low_rank_condition_tolerance);
}

// [[Rcpp::export(name = ".liberation_curvature_tape_create")]]
SEXP liberation_curvature_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP objective_tape_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    const std::string& approximation) {
  return liberation::r_api_liberation_curvature_tape_create(engine_pointer, prediction_tape_pointer, objective_tape_pointer, data_input, theta, eta, sigma, omega, approximation);
}

// [[Rcpp::export(name = ".liberation_objective_tape_create")]]
SEXP liberation_objective_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool interaction = true) {
  return liberation::r_api_liberation_objective_tape_create(engine_pointer, data_input, theta, eta, sigma, omega, interaction);
}

// [[Rcpp::export(name = ".liberation_shared_fo_objective_tape_create")]]
SEXP liberation_shared_fo_objective_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega) {
  return liberation::r_api_liberation_shared_fo_objective_tape_create(engine_pointer, prediction_tape_pointer, data_input, theta, eta, sigma, omega);
}

// [[Rcpp::export(name = ".liberation_objective_tape_new_dynamic")]]
Rcpp::NumericVector liberation_objective_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input) {
  return liberation::r_api_liberation_objective_tape_new_dynamic(tape_pointer, data_input);
}

// [[Rcpp::export(name = ".liberation_objective_tape_set_dynamic")]]
void liberation_objective_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values) {
  return liberation::r_api_liberation_objective_tape_set_dynamic(tape_pointer, values);
}

// [[Rcpp::export(name = ".liberation_objective_tape_eval")]]
Rcpp::List liberation_objective_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    bool gradient = true, bool hessian = false) {
  return liberation::r_api_liberation_objective_tape_eval(tape_pointer, point, gradient, hessian);
}

// [[Rcpp::export(name = ".liberation_objective_tape_info")]]
Rcpp::List liberation_objective_tape_info(SEXP tape_pointer) {
  return liberation::r_api_liberation_objective_tape_info(tape_pointer);
}

// [[Rcpp::export(name = ".liberation_hmc_target_eval")]]
Rcpp::List liberation_hmc_target_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& q,
    const Rcpp::List& config) {
  return liberation::r_api_liberation_hmc_target_eval(tape_pointer, q, config);
}

// [[Rcpp::export(name = ".liberation_hmc_sample")]]
Rcpp::List liberation_hmc_sample(
    SEXP tape_pointer, const Rcpp::List& config, const std::string& method,
    int n_warmup, int n_sample, int n_thin, int n_chains, double seed,
    double step_size, double target_acceptance, bool adapt_mass,
    int n_leapfrog, int max_depth, double divergence_threshold,
    int print_every) {
  return liberation::r_api_liberation_hmc_sample(tape_pointer, config, method, n_warmup, n_sample, n_thin, n_chains, seed, step_size, target_acceptance, adapt_mass, n_leapfrog, max_depth, divergence_threshold, print_every);
}

// [[Rcpp::export(name = ".liberation_objective_tape_eta_values")]]
Rcpp::NumericVector liberation_objective_tape_eta_values(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta) {
  return liberation::r_api_liberation_objective_tape_eta_values(tape_pointer, point, eta_positions, eta);
}

// [[Rcpp::export(name = ".liberation_objective_tape_collection_values")]]
Rcpp::NumericVector liberation_objective_tape_collection_values(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  return liberation::r_api_liberation_objective_tape_collection_values(tape_pointers, points, subject_data);
}

// [[Rcpp::export(name = ".liberation_objective_tape_collection_gradients")]]
Rcpp::NumericMatrix liberation_objective_tape_collection_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  return liberation::r_api_liberation_objective_tape_collection_gradients(tape_pointers, points, subject_data);
}

// Evaluate fixed-ETA subject objectives and exact gradients in one pass.
// R's L-BFGS-B driver normally requests fn and gr consecutively at the same
// point; returning both avoids a duplicate Forward(0) replay while retaining
// R-side subject-order aggregation in compatibility-sensitive estimators.
// [[Rcpp::export(name = ".liberation_objective_tape_collection_value_gradients")]]
Rcpp::List liberation_objective_tape_collection_value_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data) {
  return liberation::r_api_liberation_objective_tape_collection_value_gradients(tape_pointers, points, subject_data);
}

// [[Rcpp::export(name = ".liberation_objective_tape_hessian_subset")]]
Rcpp::NumericMatrix liberation_objective_tape_hessian_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& row_positions,
    const Rcpp::IntegerVector& column_positions) {
  return liberation::r_api_liberation_objective_tape_hessian_subset(tape_pointer, point, row_positions, column_positions);
}

// [[Rcpp::export(name = ".liberation_nested_population_gradient")]]
Rcpp::List liberation_nested_population_gradient(
    const Rcpp::List& objective_tapes, const Rcpp::List& curvature_tapes,
    const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::IntegerVector& population_positions,
    const Rcpp::NumericMatrix& transform) {
  return liberation::r_api_liberation_nested_population_gradient(objective_tapes, curvature_tapes, points, eta_positions, population_positions, transform);
}

// [[Rcpp::export(name = ".liberation_objective_tape_eta_mode")]]
Rcpp::List liberation_objective_tape_eta_mode(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start, int maxit = 100,
    double tolerance = 1e-7, bool exact_hessian = true) {
  return liberation::r_api_liberation_objective_tape_eta_mode(tape_pointer, point, eta_positions, start, maxit, tolerance, exact_hessian);
}

// Native conditional-mode fitting with a non-zero/custom Gaussian prior. The
// recorded objective already contains the population ETA prior; this applies
// the exact quadratic replacement without any R optimizer callbacks.
// [[Rcpp::export(name = ".liberation_objective_tape_eta_mode_prior")]]
Rcpp::List liberation_objective_tape_eta_mode_prior(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start,
    const Rcpp::NumericVector& prior_mean,
    const Rcpp::NumericMatrix& base_precision_input,
    const Rcpp::NumericMatrix& prior_precision_input,
    int maxit = 100, double tolerance = 1e-7,
    bool exact_hessian = true) {
  return liberation::r_api_liberation_objective_tape_eta_mode_prior(tape_pointer, point, eta_positions, start, prior_mean, base_precision_input, prior_precision_input, maxit, tolerance, exact_hessian);
}

// [[Rcpp::export(name = ".liberation_objective_tape_eta_modes")]]
Rcpp::List liberation_objective_tape_eta_modes(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& starts, int maxit = 100,
    double tolerance = 1e-7, bool exact_hessian = true,
    SEXP subject_data_input = R_NilValue,
    bool reuse_optimizer_state = false) {
  return liberation::r_api_liberation_objective_tape_eta_modes(tape_pointers, points, eta_positions, starts, maxit, tolerance, exact_hessian, subject_data_input, reuse_optimizer_state);
}

// [[Rcpp::export(name = ".liberation_objective_tape_point_gradients")]]
Rcpp::List liberation_objective_tape_point_gradients(
    SEXP tape_pointer, const Rcpp::NumericMatrix& points) {
  return liberation::r_api_liberation_objective_tape_point_gradients(tape_pointer, points);
}

// [[Rcpp::export(name = ".liberation_objective_tape_eta_metropolis")]]
Rcpp::List liberation_objective_tape_eta_metropolis(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& current_eta,
    const Rcpp::List& proposal_roots, const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale = 0.5,
    Rcpp::Nullable<Rcpp::NumericVector> current_values_input = R_NilValue) {
  return liberation::r_api_liberation_objective_tape_eta_metropolis(tape_pointers, points, eta_positions, current_eta, proposal_roots, normals, log_uniforms, mcmc_steps, step_scale, current_values_input);
}

// [[Rcpp::export(name = ".liberation_objective_tape_importance_collection")]]
Rcpp::List liberation_objective_tape_importance_collection(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::List& eta_samples, const Rcpp::List& log_proposals,
    const Rcpp::List& log_measures, const Rcpp::List& measure_signs,
    bool gradient = true, SEXP subject_data_input = R_NilValue) {
  return liberation::r_api_liberation_objective_tape_importance_collection(tape_pointers, base_points, eta_positions, eta_samples, log_proposals, log_measures, measure_signs, gradient, subject_data_input);
}

// Evaluate a common support grid against every subject tape without crossing
// the R/C++ boundary once per subject/support combination.  This is used by
// the optimized NPML/NPAG path; the compatibility path keeps the original R
// orchestration for paired reference work.
// [[Rcpp::export(name = ".liberation_objective_tape_eta_grid")]]
Rcpp::List liberation_objective_tape_eta_grid(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta_grid, bool gradient = false) {
  return liberation::r_api_liberation_objective_tape_eta_grid(tape_pointers, base_points, eta_positions, eta_grid, gradient);
}

// [[Rcpp::export(name = ".liberation_np_weights")]]
Rcpp::List liberation_np_weights(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit = 1000,
    double tolerance = 1e-8) {
  return liberation::r_api_liberation_np_weights(loglik, initial, maxit, tolerance);
}

Rcpp::List liberation_np_responsibilities(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& weights);

// [[Rcpp::export(name = ".liberation_np_weights_interior")]]
Rcpp::List liberation_np_weights_interior(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit = 1000,
    double tolerance = 1e-8) {
  return liberation::r_api_liberation_np_weights_interior(loglik, initial, maxit, tolerance);
}

// [[Rcpp::export(name = ".liberation_np_responsibilities")]]
Rcpp::List liberation_np_responsibilities(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& weights) {
  return liberation::r_api_liberation_np_responsibilities(loglik, weights);
}

// Sum subject/support population gradients under posterior support weights.
// The gradient array is stored in R column-major order with dimensions
// subject x support x parameter.
// [[Rcpp::export(name = ".liberation_np_gradient_reduce")]]
Rcpp::NumericVector liberation_np_gradient_reduce(
    const Rcpp::NumericVector& gradient,
    const Rcpp::NumericMatrix& responsibilities) {
  return liberation::r_api_liberation_np_gradient_reduce(gradient, responsibilities);
}

// [[Rcpp::export(name = ".liberation_waic_components")]]
Rcpp::List liberation_waic_components(const Rcpp::NumericMatrix& loglik) {
  return liberation::r_api_liberation_waic_components(loglik);
}

// [[Rcpp::export(name = ".liberation_ar1_standardize")]]
Rcpp::NumericVector liberation_ar1_standardize(
    const Rcpp::LogicalVector& observed,
    const Rcpp::IntegerVector& groups, double rho, bool use_ar1) {
  return liberation::r_api_liberation_ar1_standardize(observed, groups, rho, use_ar1);
}

// [[Rcpp::export(name = ".liberation_mixture_component_nll")]]
Rcpp::NumericMatrix liberation_mixture_component_nll(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  return liberation::r_api_liberation_mixture_component_nll(engine_pointer, data, theta, eta, sigma);
}
