// Typed R adapter declarations included inside namespace liberation by
// pk_engine.cpp. No include guard/namespace by design. No numerical work here.

SEXP r_api_liberation_stochastic_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data, int n_theta, int n_eta, int n_sigma,
    int n_omega, bool use_ode, const Rcpp::NumericVector& initial_theta,
    const Rcpp::NumericVector& initial_sigma,
    const Rcpp::NumericVector& initial_omega, double guard_radius,
    bool fused_values, int native_threads);

Rcpp::NumericVector r_api_liberation_stochastic_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega);

Rcpp::List r_api_liberation_stochastic_eta_context_laplace_proposal(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& starts, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, int maxit, double tolerance);

Rcpp::List r_api_liberation_stochastic_eta_context_random_walk(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega, const Rcpp::List& proposal_roots,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale,
    Rcpp::Nullable<Rcpp::NumericVector> current_values);

Rcpp::List r_api_liberation_stochastic_eta_context_independence(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::NumericMatrix& proposal_modes,
    const Rcpp::List& proposal_roots,
    const Rcpp::List& proposal_precisions,
    const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    Rcpp::Nullable<Rcpp::NumericVector> current_values,
    double proposal_df,
    Rcpp::Nullable<Rcpp::NumericVector> proposal_scales);

Rcpp::List r_api_liberation_stochastic_eta_context_bayes(
    SEXP context_pointer, const Rcpp::List& map_config,
    int n_burn, int n_sample, int n_thin, double step_scale,
    double eta_step, bool adapt, const std::string& outer_kernel,
    int adaptive_start, int adaptive_interval, double target_acceptance,
    double delayed_rejection_scale,
    const std::string& eta_kernel, int eta_refresh, int eta_maxit,
    double eta_tolerance, double eta_df, double eta_rescue_probability,
    double eta_parameter_refresh, double eta_low_acceptance,
    bool gibbs_omega);

SEXP r_api_liberation_gq_context_create(
    SEXP stochastic_context_pointer, const Rcpp::List& map_config,
    const Rcpp::NumericMatrix& nodes,
    const Rcpp::NumericVector& log_measure,
    const Rcpp::NumericVector& measure_sign, bool adaptive,
    int eta_maxit, double tolerance);

Rcpp::List r_api_liberation_gq_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& encoded,
    bool gradient);

Rcpp::List r_api_liberation_gq_context_optimize(
    SEXP context_pointer, int maxit, int trace,
    bool exact_refinement);

Rcpp::List r_api_liberation_stochastic_eta_context_telemetry(SEXP context_pointer);

SEXP r_api_liberation_saem_fixed_eta_context_create(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    int n_theta, int n_sigma, int n_omega);

Rcpp::List r_api_liberation_saem_fixed_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega);

Rcpp::List r_api_liberation_saem_fixed_eta_context_eval_aggregate(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega);

SEXP r_api_liberation_weighted_eta_context_create(
    SEXP engine_pointer, const Rcpp::List& tape_pointers,
    const Rcpp::List& subject_data,
    int n_theta, int n_eta, int n_sigma, int n_omega,
    bool use_ode, bool reduced_population_tape,
    int native_threads, int ode_support_tape_limit);

void r_api_liberation_weighted_eta_context_set(
    SEXP context_pointer, const Rcpp::List& eta,
    const Rcpp::List& weights);

Rcpp::List r_api_liberation_weighted_eta_context_set_importance(
    SEXP context_pointer,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::List& eta,
    const Rcpp::List& log_proposal);

void r_api_liberation_weighted_eta_context_update(
    SEXP context_pointer, const Rcpp::NumericMatrix& eta, double gamma,
    int max_support, double prune_tolerance);

Rcpp::List r_api_liberation_weighted_eta_context_eval(
    SEXP context_pointer, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega);

Rcpp::NumericMatrix r_api_liberation_weighted_eta_context_mean(
    SEXP context_pointer);

Rcpp::NumericVector r_api_liberation_weighted_eta_context_weights(
    SEXP context_pointer);

void r_api_liberation_weighted_eta_context_recenter(
    SEXP context_pointer, const Rcpp::NumericMatrix& adjustment);

Rcpp::NumericVector r_api_liberation_weighted_eta_context_omega(
    SEXP context_pointer, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols);

Rcpp::NumericVector r_api_liberation_weighted_eta_context_sigma(
    SEXP context_pointer, SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma);

Rcpp::List r_api_liberation_weighted_eta_context_telemetry(SEXP context_pointer);

Rcpp::List r_api_liberation_saem_mstep(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit, double tolerance, int trace,
    SEXP optimizer_state);

Rcpp::List r_api_liberation_saem_weighted_mstep(
    SEXP weighted_context,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega,
    const Rcpp::IntegerVector& theta_free,
    const Rcpp::IntegerVector& sigma_free,
    const Rcpp::NumericVector& lower,
    const Rcpp::NumericVector& upper,
    const Rcpp::List& prior_config,
    int maxit, double tolerance, int trace,
    SEXP optimizer_state);

Rcpp::NumericVector r_api_liberation_saem_omega_sufficient(
    const Rcpp::NumericMatrix& eta, int n_eta_base, int iov,
    const Rcpp::IntegerVector& omega_rows,
    const Rcpp::IntegerVector& omega_cols);

SEXP r_api_liberation_engine_create(const Rcpp::List& specification);

Rcpp::List r_api_liberation_engine_simulate(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

SEXP r_api_liberation_subject_store_create(
    const Rcpp::DataFrame& data, const Rcpp::IntegerVector& starts,
    const Rcpp::IntegerVector& lengths);

std::string r_api_liberation_subject_view_signature(
    SEXP data_input, const Rcpp::CharacterVector& ignored_columns,
    bool include_fo_layout);

Rcpp::List r_api_liberation_subject_view_project(
    SEXP data_input, const Rcpp::CharacterVector& columns,
    bool observed_only, bool first_only);

Rcpp::NumericMatrix r_api_liberation_subject_effect_covariance(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& omega, int expanded_dimension);

Rcpp::List r_api_liberation_its_gaussian_covariance(
    SEXP engine_pointer, const Rcpp::List& prediction_tapes,
    const Rcpp::List& subject_data, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& modes, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega);

int r_api_liberation_subject_observation_count(SEXP data_input);

Rcpp::IntegerVector r_api_liberation_subject_observation_counts(SEXP subject_source);

Rcpp::NumericMatrix r_api_liberation_mvn_draws(
    const Rcpp::NumericVector& mean_input,
    const Rcpp::NumericMatrix& covariance_input, int draws);

Rcpp::NumericMatrix r_api_liberation_eta_draw_pool(
    const Rcpp::NumericMatrix& root_input, int subjects, int replicates);

Rcpp::List r_api_liberation_expand_addl_layout(
    const Rcpp::NumericVector& time, const Rcpp::IntegerVector& evid,
    const Rcpp::NumericVector& amount, const Rcpp::NumericVector& interval,
    const Rcpp::IntegerVector& addl,
    const Rcpp::IntegerVector& source_row);

Rcpp::IntegerVector r_api_liberation_event_order(
    const Rcpp::IntegerVector& id, const Rcpp::NumericVector& time,
    const Rcpp::IntegerVector& priority,
    const Rcpp::IntegerVector& source_row);

SEXP r_api_liberation_mu_program_create(
    const Rcpp::List& ir, const Rcpp::IntegerVector& eta);

Rcpp::NumericMatrix r_api_liberation_mu_program_eval(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta, int n_eta);

Rcpp::List r_api_liberation_mu_affine_design(
    SEXP program_pointer, SEXP subject_source,
    const Rcpp::NumericVector& theta,
    const Rcpp::IntegerVector& theta_indices,
    const Rcpp::CharacterVector& links, int n_eta);

Rcpp::NumericVector r_api_liberation_saem_sigma_sufficient(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

Rcpp::List r_api_liberation_engine_simulate_batch(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::List& eta_values,
    const Rcpp::NumericVector& sigma);

Rcpp::List r_api_liberation_engine_hmm_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

Rcpp::List r_api_liberation_engine_kalman_filter(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

Rcpp::NumericVector r_api_liberation_engine_kalman_simulate(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma,
    const Rcpp::NumericMatrix& process_normals,
    const Rcpp::NumericVector& observation_normals);

Rcpp::NumericVector r_api_liberation_engine_derivative(
    SEXP engine_pointer,
    const Rcpp::DataFrame& data,
    int row,
    int subject,
    double time,
    const Rcpp::NumericVector& state,
    const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

Rcpp::NumericMatrix r_api_liberation_matrix_exp(const Rcpp::NumericMatrix& matrix,
                                           double dt);

Rcpp::List r_api_liberation_advan_matrix(int advan, const Rcpp::List& parameters);

SEXP r_api_liberation_prediction_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);

Rcpp::List r_api_liberation_prediction_tape_info(SEXP tape_pointer);

Rcpp::NumericVector r_api_liberation_prediction_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input);

void r_api_liberation_prediction_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values);

Rcpp::NumericVector r_api_liberation_fo_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input);

Rcpp::List r_api_liberation_prediction_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point, bool jacobian);

Rcpp::List r_api_liberation_prediction_tape_eval_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& columns);

Rcpp::NumericMatrix r_api_liberation_matrix_exp_pade(const Rcpp::NumericMatrix& matrix,
                                                double dt);

SEXP r_api_liberation_fo_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool low_rank, double low_rank_tolerance,
    double low_rank_condition_tolerance);

SEXP r_api_liberation_curvature_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP objective_tape_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericVector& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    const std::string& approximation);

SEXP r_api_liberation_objective_tape_create(
    SEXP engine_pointer, SEXP data_input,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma, const Rcpp::NumericVector& omega,
    bool interaction);

SEXP r_api_liberation_shared_fo_objective_tape_create(
    SEXP engine_pointer, SEXP prediction_tape_pointer,
    SEXP data_input, const Rcpp::NumericVector& theta,
    const Rcpp::NumericMatrix& eta, const Rcpp::NumericVector& sigma,
    const Rcpp::NumericVector& omega);

Rcpp::NumericVector r_api_liberation_objective_tape_new_dynamic(
    SEXP tape_pointer, SEXP data_input);

void r_api_liberation_objective_tape_set_dynamic(
    SEXP tape_pointer, const Rcpp::NumericVector& values);

Rcpp::List r_api_liberation_objective_tape_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    bool gradient, bool hessian);

Rcpp::List r_api_liberation_objective_tape_info(SEXP tape_pointer);

Rcpp::List r_api_liberation_hmc_target_eval(
    SEXP tape_pointer, const Rcpp::NumericVector& q,
    const Rcpp::List& config);

Rcpp::List r_api_liberation_hmc_sample(
    SEXP tape_pointer, const Rcpp::List& config, const std::string& method,
    int n_warmup, int n_sample, int n_thin, int n_chains, double seed,
    double step_size, double target_acceptance, bool adapt_mass,
    int n_leapfrog, int max_depth, double divergence_threshold,
    int print_every);

Rcpp::NumericVector r_api_liberation_objective_tape_eta_values(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta);

Rcpp::NumericVector r_api_liberation_objective_tape_collection_values(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data);

Rcpp::NumericMatrix r_api_liberation_objective_tape_collection_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data);

Rcpp::List r_api_liberation_objective_tape_collection_value_gradients(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::List& subject_data);

Rcpp::NumericMatrix r_api_liberation_objective_tape_hessian_subset(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& row_positions,
    const Rcpp::IntegerVector& column_positions);

Rcpp::List r_api_liberation_nested_population_gradient(
    const Rcpp::List& objective_tapes, const Rcpp::List& curvature_tapes,
    const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::IntegerVector& population_positions,
    const Rcpp::NumericMatrix& transform);

Rcpp::List r_api_liberation_objective_tape_eta_mode(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start, int maxit,
    double tolerance, bool exact_hessian);

Rcpp::List r_api_liberation_objective_tape_eta_mode_prior(
    SEXP tape_pointer, const Rcpp::NumericVector& point,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericVector& start,
    const Rcpp::NumericVector& prior_mean,
    const Rcpp::NumericMatrix& base_precision_input,
    const Rcpp::NumericMatrix& prior_precision_input,
    int maxit, double tolerance,
    bool exact_hessian);

Rcpp::List r_api_liberation_objective_tape_eta_modes(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& starts, int maxit,
    double tolerance, bool exact_hessian,
    SEXP subject_data_input,
    bool reuse_optimizer_state);

Rcpp::List r_api_liberation_objective_tape_point_gradients(
    SEXP tape_pointer, const Rcpp::NumericMatrix& points);

Rcpp::List r_api_liberation_objective_tape_eta_metropolis(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& current_eta,
    const Rcpp::List& proposal_roots, const Rcpp::NumericMatrix& normals,
    const Rcpp::NumericVector& log_uniforms, int mcmc_steps,
    double step_scale,
    Rcpp::Nullable<Rcpp::NumericVector> current_values_input);

Rcpp::List r_api_liberation_objective_tape_importance_collection(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::List& eta_samples, const Rcpp::List& log_proposals,
    const Rcpp::List& log_measures, const Rcpp::List& measure_signs,
    bool gradient, SEXP subject_data_input);

Rcpp::List r_api_liberation_objective_tape_eta_grid(
    const Rcpp::List& tape_pointers, const Rcpp::NumericMatrix& base_points,
    const Rcpp::IntegerVector& eta_positions,
    const Rcpp::NumericMatrix& eta_grid, bool gradient);

Rcpp::List r_api_liberation_np_weights(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit,
    double tolerance);

Rcpp::List r_api_liberation_np_weights_interior(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& initial, int maxit,
    double tolerance);

Rcpp::List r_api_liberation_np_responsibilities(
    const Rcpp::NumericMatrix& loglik,
    const Rcpp::NumericVector& weights);

Rcpp::NumericVector r_api_liberation_np_gradient_reduce(
    const Rcpp::NumericVector& gradient,
    const Rcpp::NumericMatrix& responsibilities);

Rcpp::List r_api_liberation_waic_components(const Rcpp::NumericMatrix& loglik);

Rcpp::NumericVector r_api_liberation_ar1_standardize(
    const Rcpp::LogicalVector& observed,
    const Rcpp::IntegerVector& groups, double rho, bool use_ar1);

Rcpp::NumericMatrix r_api_liberation_mixture_component_nll(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma);
