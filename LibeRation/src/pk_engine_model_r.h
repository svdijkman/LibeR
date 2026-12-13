// R model-specification adapter included inside namespace liberation by
// pk_engine.cpp, after pk_engine_model_engine.h. No guard/namespace by design.
// Only this builder may create a configuration before validation has completed.
// Conversion/default/validation order follows the original engine constructor.
class RModelEngineParser : public ModelEngine {
 public:
  explicit RModelEngineParser(const Rcpp::List& spec) {
    advan = Rcpp::as<int>(spec["advan"]);
    trans = Rcpp::as<int>(spec["trans"]);
    model_ss = Rcpp::as<int>(spec["model_ss"]);
    dose_cmp = Rcpp::as<int>(spec["dose_cmp"]);
    obs_cmp = Rcpp::as<int>(spec["obs_cmp"]);
    n_theta = Rcpp::as<int>(spec["n_theta"]);
    n_eta = Rcpp::as<int>(spec["n_eta"]);
    n_state = Rcpp::as<int>(spec["n_state"]);
    direct_prediction =
          spec.containsElementNamed("pred_mode") &&
          Rcpp::as<std::string>(spec["pred_mode"]) == "pred";
    liber_optimized =
          spec.containsElementNamed("numerical_mode") &&
          Rcpp::as<std::string>(spec["numerical_mode"]) == "liber_optimized";
    solver = Rcpp::as<std::string>(spec["solver"]);
    error_type = Rcpp::as<std::string>(spec["error_type"]);
    pred = std::make_shared<const libertad::Program>(Rcpp::as<Rcpp::List>(spec["pred_ir"]));
    all_outputs.resize(pred->output_names.size());
    std::iota(all_outputs.begin(), all_outputs.end(), 0U);
    Rcpp::RObject post_pred_ir = spec.containsElementNamed("post_pred_ir") ?
      Rcpp::RObject(spec["post_pred_ir"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(post_pred_ir)) {
      post_pred = std::make_shared<const libertad::Program>(
        Rcpp::as<Rcpp::List>(post_pred_ir));
      post_all_outputs.resize(post_pred->output_names.size());
      std::iota(post_all_outputs.begin(), post_all_outputs.end(), 0U);
    }
    if (spec.containsElementNamed("output_names")) {
      selected_output_names = Rcpp::as<std::vector<std::string>>(spec["output_names"]);
      // Validate the serialized selection at engine construction rather than
      // failing part-way through a long estimation or simulation.
      for (const std::string& name : selected_output_names) {
        const bool in_pk = std::find(
          pred->output_names.begin(), pred->output_names.end(), name
        ) != pred->output_names.end();
        const bool in_post = post_pred && std::find(
          post_pred->output_names.begin(), post_pred->output_names.end(), name
        ) != post_pred->output_names.end();
        if (!in_pk && !in_post) {
          throw std::invalid_argument(
            "Selected model output '" + name + "' is not compiled.");
        }
      }
    }
    Rcpp::RObject des_ir = spec["des_ir"];
    if (!Rf_isNull(des_ir)) {
      des = std::make_shared<const libertad::Program>(Rcpp::as<Rcpp::List>(des_ir));
      derivative_outputs.reserve(static_cast<std::size_t>(n_state));
      for (int i = 1; i <= n_state; ++i) {
        derivative_outputs.push_back(des->select_outputs({"DADT_" + std::to_string(i)}).front());
      }
    }
    Rcpp::RObject dde_object = spec.containsElementNamed("dde_config") ?
      Rcpp::RObject(spec["dde_config"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(dde_object)) {
      Rcpp::List dde(dde_object);
      dde_enabled = true;
      dde_step = Rcpp::as<double>(dde["step"]);
      dde_max_steps = Rcpp::as<int>(dde["max_steps"]);
      dde_history = Rcpp::as<std::vector<double>>(dde["history"]);
      if (dde.containsElementNamed("minimum_delay") &&
          !Rf_isNull(dde["minimum_delay"])) {
        dde_minimum_delay = Rcpp::as<double>(dde["minimum_delay"]);
      } else {
        dde_minimum_delay = dde_step;
      }
      Rcpp::List lags(dde["lags"]);
      for (R_xlen_t lag = 0; lag < lags.size(); ++lag) {
        Rcpp::List value(lags[lag]);
        dde_lag_inputs.push_back(Rcpp::as<std::string>(value["input"]));
        dde_lag_states.push_back(Rcpp::as<int>(value["state"]) - 1);
        dde_lag_delays.push_back(Rcpp::as<std::string>(value["delay"]));
      }
      if (!des || dde_step <= 0.0 || dde_max_steps < 1 ||
          dde_lag_inputs.empty() || dde_lag_inputs.size() != dde_lag_states.size() ||
          dde_lag_inputs.size() != dde_lag_delays.size()) {
        throw std::invalid_argument("DDE configuration is inconsistent with the compiled model.");
      }
    }
    Rcpp::RObject alg_ir = spec.containsElementNamed("alg_ir") ?
      Rcpp::RObject(spec["alg_ir"]) : Rcpp::RObject(R_NilValue);
    Rcpp::RObject dae_object = spec.containsElementNamed("dae_config") ?
      Rcpp::RObject(spec["dae_config"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(dae_object)) {
      if (Rf_isNull(alg_ir)) {
        throw std::invalid_argument("DAE configuration requires a compiled ALG residual program.");
      }
      alg = std::make_shared<const libertad::Program>(Rcpp::as<Rcpp::List>(alg_ir));
      Rcpp::List dae(dae_object);
      dae_enabled = true;
      dae_variables = Rcpp::as<std::vector<std::string>>(dae["variables"]);
      dae_initial = Rcpp::as<std::vector<double>>(dae["initial"]);
      dae_tolerance = Rcpp::as<double>(dae["tolerance"]);
      dae_maxit = Rcpp::as<int>(dae["maxit"]);
      dae_jacobian_step = Rcpp::as<double>(dae["jacobian_step"]);
      std::vector<std::string> names;
      names.reserve(dae_variables.size());
      for (std::size_t index = 0; index < dae_variables.size(); ++index) {
        names.push_back("DAE_RES_" + std::to_string(index + 1U));
      }
      algebraic_outputs = alg->select_outputs(names);
      if (dae.containsElementNamed("sparsity") && !Rf_isNull(dae["sparsity"])) {
        Rcpp::LogicalMatrix sparsity(dae["sparsity"]);
        if (sparsity.nrow() != static_cast<int>(dae_variables.size()) ||
            sparsity.ncol() != static_cast<int>(dae_variables.size())) {
          throw std::invalid_argument("DAE sparsity dimensions are inconsistent.");
        }
        for (int row = 0; row < sparsity.nrow(); ++row) {
          for (int column = 0; column < sparsity.ncol(); ++column) {
            dae_sparsity.push_back(sparsity(row, column) == TRUE);
          }
        }
      }
      if (!des || dae_variables.empty() || dae_initial.size() != dae_variables.size() ||
          dae_tolerance <= 0.0 || dae_maxit < 1 || dae_jacobian_step <= 0.0) {
        throw std::invalid_argument("DAE configuration is inconsistent with the compiled model.");
      }
      const int dimension = static_cast<int>(dae_variables.size());
      if (dae_sparsity.empty()) {
        std::vector<int> all(static_cast<std::size_t>(dimension));
        std::iota(all.begin(), all.end(), 0);
        dae_block_rows.push_back(all);
        dae_block_columns.push_back(all);
      } else {
        std::vector<bool> visited(static_cast<std::size_t>(2 * dimension), false);
        for (int start = 0; start < 2 * dimension; ++start) {
          if (visited[static_cast<std::size_t>(start)]) continue;
          std::queue<int> pending; pending.push(start);
          std::vector<int> rows, columns;
          visited[static_cast<std::size_t>(start)] = true;
          while (!pending.empty()) {
            const int node = pending.front(); pending.pop();
            if (node < dimension) {
              rows.push_back(node);
              for (int column = 0; column < dimension; ++column) {
                if (dae_sparsity[static_cast<std::size_t>(node * dimension + column)] &&
                    !visited[static_cast<std::size_t>(dimension + column)]) {
                  visited[static_cast<std::size_t>(dimension + column)] = true;
                  pending.push(dimension + column);
                }
              }
            } else {
              const int column = node - dimension;
              columns.push_back(column);
              for (int row = 0; row < dimension; ++row) {
                if (dae_sparsity[static_cast<std::size_t>(row * dimension + column)] &&
                    !visited[static_cast<std::size_t>(row)]) {
                  visited[static_cast<std::size_t>(row)] = true;
                  pending.push(row);
                }
              }
            }
          }
          if (rows.size() != columns.size() || rows.empty()) {
            throw std::invalid_argument(
              "Every DAE sparsity block must contain the same non-zero number of residuals and variables.");
          }
          dae_block_rows.push_back(std::move(rows));
          dae_block_columns.push_back(std::move(columns));
        }
      }
    }
    if (dde_enabled) {
      const std::size_t history_size = static_cast<std::size_t>(n_state) +
        dae_variables.size();
      const bool valid_lag_states = std::all_of(
        dde_lag_states.begin(), dde_lag_states.end(),
        [history_size](int state) {
          return state >= 0 && static_cast<std::size_t>(state) < history_size;
        });
      if (dde_history.size() != history_size || !valid_lag_states) {
        throw std::invalid_argument(
          "DDE history or lag targets are inconsistent with the differential/algebraic state dimension.");
      }
    }
    Rcpp::RObject error_ir = spec.containsElementNamed("error_ir") ?
      Rcpp::RObject(spec["error_ir"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(error_ir)) {
      error = std::make_shared<const libertad::Program>(Rcpp::as<Rcpp::List>(error_ir));
      Rcpp::RObject hmm_object = spec.containsElementNamed("hmm_config") ?
        Rcpp::RObject(spec["hmm_config"]) : Rcpp::RObject(R_NilValue);
      if (!Rf_isNull(hmm_object)) {
        Rcpp::List hmm(hmm_object);
        hmm_enabled = true;
        hmm_state_names = Rcpp::as<std::vector<std::string>>(hmm["states"]);
        hmm_states = static_cast<int>(hmm_state_names.size());
        hmm_by_dvid = Rcpp::as<bool>(hmm["by_dvid"]);
        const std::string transition_type = hmm.containsElementNamed("transition_type") ?
          Rcpp::as<std::string>(hmm["transition_type"]) : "discrete";
        hmm_continuous = transition_type == "continuous";
        hmm_initial_scale = Rcpp::as<std::string>(hmm["initial_scale"]);
        if (hmm_continuous) {
          hmm_rate_scale = Rcpp::as<std::string>(hmm["rate_scale"]);
        } else {
          hmm_transition_scale = Rcpp::as<std::string>(hmm["transition_scale"]);
        }
        hmm_emission_scale = Rcpp::as<std::string>(hmm["emission_scale"]);
        if (hmm_states < 2 ||
            (hmm_initial_scale != "probability" && hmm_initial_scale != "log") ||
            (!hmm_continuous && hmm_transition_scale != "probability" &&
             hmm_transition_scale != "log") ||
            (hmm_continuous && hmm_rate_scale != "rate" && hmm_rate_scale != "log") ||
            (hmm_emission_scale != "likelihood" && hmm_emission_scale != "log")) {
          throw std::invalid_argument("Hidden Markov likelihood scales or state count are inconsistent.");
        }
        std::vector<std::string> names =
          Rcpp::as<std::vector<std::string>>(hmm["initial"]);
        const std::vector<std::string> emission =
          Rcpp::as<std::vector<std::string>>(hmm["emission"]);
        if (names.size() != static_cast<std::size_t>(hmm_states) ||
            emission.size() != static_cast<std::size_t>(hmm_states)) {
          throw std::invalid_argument("Hidden Markov output dimensions are inconsistent.");
        }
        if (hmm_continuous) {
          Rcpp::CharacterMatrix generator(hmm["generator"]);
          if (generator.nrow() != hmm_states || generator.ncol() != hmm_states) {
            throw std::invalid_argument("Continuous-time HMM generator dimensions are inconsistent.");
          }
          names.reserve(static_cast<std::size_t>(hmm_states * (hmm_states + 1)));
          for (int from = 0; from < hmm_states; ++from) {
            for (int to = 0; to < hmm_states; ++to) {
              if (from != to) {
                names.push_back(Rcpp::as<std::string>(generator(from, to)));
              }
            }
          }
        } else {
          Rcpp::CharacterMatrix transition(hmm["transition"]);
          if (transition.nrow() != hmm_states || transition.ncol() != hmm_states) {
            throw std::invalid_argument("Discrete-time HMM transition dimensions are inconsistent.");
          }
          names.reserve(static_cast<std::size_t>(hmm_states * (hmm_states + 2)));
          for (int from = 0; from < hmm_states; ++from) {
            for (int to = 0; to < hmm_states; ++to) {
              names.push_back(Rcpp::as<std::string>(transition(from, to)));
            }
          }
        }
        names.insert(names.end(), emission.begin(), emission.end());
        hmm_outputs = error->select_outputs(names);
      } else {
        Rcpp::RObject kalman_object = spec.containsElementNamed("kalman_config") ?
          Rcpp::RObject(spec["kalman_config"]) : Rcpp::RObject(R_NilValue);
        if (!Rf_isNull(kalman_object)) {
          Rcpp::List kalman(kalman_object);
          kalman_enabled = true;
          kalman_state_names = Rcpp::as<std::vector<std::string>>(kalman["states"]);
          kalman_states = static_cast<int>(kalman_state_names.size());
          kalman_by_dvid = Rcpp::as<bool>(kalman["by_dvid"]);
          kalman_prediction_baseline =
            Rcpp::as<std::string>(kalman["baseline"]) == "prediction";
          kalman_filter_type = kalman.containsElementNamed("filter") ?
            Rcpp::as<std::string>(kalman["filter"]) : "linear";
          kalman_state_inputs = kalman.containsElementNamed("state_inputs") ?
            Rcpp::as<std::vector<std::string>>(kalman["state_inputs"]) :
            std::vector<std::string>();
          kalman_jacobian_step = kalman.containsElementNamed("jacobian_step") ?
            Rcpp::as<double>(kalman["jacobian_step"]) : 1e-5;
          kalman_ukf_alpha = kalman.containsElementNamed("ukf_alpha") ?
            Rcpp::as<double>(kalman["ukf_alpha"]) : 0.5;
          kalman_ukf_beta = kalman.containsElementNamed("ukf_beta") ?
            Rcpp::as<double>(kalman["ukf_beta"]) : 2.0;
          kalman_ukf_kappa = kalman.containsElementNamed("ukf_kappa") ?
            Rcpp::as<double>(kalman["ukf_kappa"]) : 0.0;
          kalman_particles = kalman.containsElementNamed("particles") ?
            Rcpp::as<int>(kalman["particles"]) : 256;
          kalman_ess_threshold = kalman.containsElementNamed("ess_threshold") ?
            Rcpp::as<double>(kalman["ess_threshold"]) : 0.5;
          kalman_seed = kalman.containsElementNamed("seed") ?
            Rcpp::as<int>(kalman["seed"]) : 20260721;
          kalman_dynamics = kalman.containsElementNamed("dynamics") ?
            Rcpp::as<std::string>(kalman["dynamics"]) : "discrete";
          kalman_sde_method = kalman.containsElementNamed("sde_method") ?
            Rcpp::as<std::string>(kalman["sde_method"]) : "euler";
          kalman_sde_substeps = kalman.containsElementNamed("sde_substeps") ?
            Rcpp::as<int>(kalman["sde_substeps"]) : 8;
          if (kalman_filter_type != "linear" && kalman_filter_type != "ekf" &&
              kalman_filter_type != "ukf" && kalman_filter_type != "particle") {
            throw std::invalid_argument("Unknown state-space filter type.");
          }
          if ((kalman_dynamics != "discrete" && kalman_dynamics != "sde") ||
              (kalman_sde_method != "euler" && kalman_sde_method != "milstein") ||
              kalman_sde_substeps < 1) {
            throw std::invalid_argument("Invalid state-space dynamics controls.");
          }
          std::vector<std::string> names =
            Rcpp::as<std::vector<std::string>>(kalman["initial_mean"]);
          const std::vector<std::string> observation =
            Rcpp::as<std::vector<std::string>>(kalman["observation"]);
          const std::vector<std::string> observation_variance =
            Rcpp::as<std::vector<std::string>>(kalman["observation_variance"]);
          Rcpp::CharacterMatrix initial_covariance(kalman["initial_covariance"]);
          Rcpp::CharacterMatrix process_covariance(kalman["process_covariance"]);
          if (kalman_states < 1 || names.size() != static_cast<std::size_t>(kalman_states) ||
              observation_variance.size() != 1U ||
              initial_covariance.nrow() != kalman_states ||
              initial_covariance.ncol() != kalman_states ||
              process_covariance.nrow() != kalman_states ||
              process_covariance.ncol() != kalman_states) {
            throw std::invalid_argument("Kalman state-space output dimensions are inconsistent.");
          }
          names.reserve(static_cast<std::size_t>(
            3 * kalman_states * kalman_states + 2 * kalman_states + 1));
          auto append_matrix = [&](const Rcpp::CharacterMatrix& matrix) {
            for (int row = 0; row < kalman_states; ++row) {
              for (int column = 0; column < kalman_states; ++column) {
                names.push_back(Rcpp::as<std::string>(matrix(row, column)));
              }
            }
          };
          append_matrix(initial_covariance);
          if (kalman_filter_type == "linear") {
            Rcpp::CharacterMatrix transition(kalman["transition"]);
            if (transition.nrow() != kalman_states || transition.ncol() != kalman_states ||
                observation.size() != static_cast<std::size_t>(kalman_states)) {
              throw std::invalid_argument("Linear Kalman transition/observation dimensions are inconsistent.");
            }
            append_matrix(transition);
          } else {
            const std::vector<std::string> transition =
              Rcpp::as<std::vector<std::string>>(kalman["transition"]);
            if (transition.size() != static_cast<std::size_t>(kalman_states) ||
                observation.size() != 1U ||
                kalman_state_inputs.size() != static_cast<std::size_t>(kalman_states)) {
              throw std::invalid_argument("Nonlinear state-space transition/observation dimensions are inconsistent.");
            }
            names.insert(names.end(), transition.begin(), transition.end());
          }
          append_matrix(process_covariance);
          names.insert(names.end(), observation.begin(), observation.end());
          names.push_back(observation_variance.front());
          kalman_outputs = error->select_outputs(names);
          if (kalman.containsElementNamed("switching") &&
              !Rf_isNull(kalman["switching"])) {
            if (kalman_filter_type != "particle") {
              throw std::invalid_argument("Switching state-space inference requires the particle filter.");
            }
            Rcpp::List switching(kalman["switching"]);
            switching_regime_names =
              Rcpp::as<std::vector<std::string>>(switching["regimes"]);
            switching_regimes = static_cast<int>(switching_regime_names.size());
            switching_initial_scale =
              Rcpp::as<std::string>(switching["initial_scale"]);
            switching_transition_scale =
              Rcpp::as<std::string>(switching["transition_scale"]);
            std::vector<std::string> switching_names =
              Rcpp::as<std::vector<std::string>>(switching["initial"]);
            Rcpp::CharacterMatrix regime_transition(switching["transition"]);
            Rcpp::List state_transition(switching["state_transition"]);
            Rcpp::List process(switching["process"]);
            const std::vector<std::string> observation =
              Rcpp::as<std::vector<std::string>>(switching["observation"]);
            const std::vector<std::string> observation_variance =
              Rcpp::as<std::vector<std::string>>(switching["observation_variance"]);
            if (switching_regimes < 2 ||
                switching_names.size() != static_cast<std::size_t>(switching_regimes) ||
                regime_transition.nrow() != switching_regimes ||
                regime_transition.ncol() != switching_regimes ||
                state_transition.size() != switching_regimes ||
                process.size() != switching_regimes ||
                observation.size() != static_cast<std::size_t>(switching_regimes) ||
                observation_variance.size() != static_cast<std::size_t>(switching_regimes)) {
              throw std::invalid_argument("Switching state-space dimensions are inconsistent.");
            }
            for (int from = 0; from < switching_regimes; ++from) {
              for (int to = 0; to < switching_regimes; ++to) {
                switching_names.push_back(
                  Rcpp::as<std::string>(regime_transition(from, to)));
              }
            }
            for (int regime = 0; regime < switching_regimes; ++regime) {
              const std::vector<std::string> local_transition =
                Rcpp::as<std::vector<std::string>>(state_transition[regime]);
              Rcpp::CharacterMatrix local_process(process[regime]);
              if (local_transition.size() != static_cast<std::size_t>(kalman_states) ||
                  local_process.nrow() != kalman_states ||
                  local_process.ncol() != kalman_states) {
                throw std::invalid_argument("Switching regime state dimensions are inconsistent.");
              }
              switching_names.insert(
                switching_names.end(), local_transition.begin(), local_transition.end());
              for (int matrix_row = 0; matrix_row < kalman_states; ++matrix_row) {
                for (int matrix_column = 0; matrix_column < kalman_states; ++matrix_column) {
                  switching_names.push_back(
                    Rcpp::as<std::string>(local_process(matrix_row, matrix_column)));
                }
              }
              switching_names.push_back(observation[static_cast<std::size_t>(regime)]);
              switching_names.push_back(
                observation_variance[static_cast<std::size_t>(regime)]);
            }
            switching_outputs = error->select_outputs(switching_names);
            switching_enabled = true;
          }
        } else {
        const std::string output = Rcpp::as<std::string>(spec["likelihood_output"]);
        likelihood_scale = Rcpp::as<std::string>(spec["likelihood_scale"]);
        likelihood_output = error->select_outputs({output});
        if (likelihood_output.size() != 1U ||
            (likelihood_scale != "log" && likelihood_scale != "likelihood")) {
          throw std::invalid_argument("User likelihood specification is inconsistent.");
        }
        }
      }
    }
    state_names = Rcpp::as<std::vector<std::string>>(spec["state_names"]);
    if (state_names.size() != static_cast<std::size_t>(n_state)) {
      state_names.clear();
      for (int i = 1; i <= n_state; ++i) state_names.push_back("COMPARTMENT" + std::to_string(i));
    }
    Rcpp::List control = spec["ode_control"];
    ode_control.rtol = Rcpp::as<double>(control["rtol"]);
    ode_control.atol = Rcpp::as<double>(control["atol"]);
    ode_control.max_steps = Rcpp::as<int>(control["max_steps"]);
    ode_control.initial_step = Rcpp::as<double>(control["initial_step"]);
    Rcpp::List likelihood = spec["lik_config"];
    error_type = Rcpp::as<std::string>(likelihood["error"]);
    omega_type = Rcpp::as<std::string>(likelihood["omega"]);
    sigma_correlation = Rcpp::as<std::string>(likelihood["sigma_corr"]);
    if (likelihood.containsElementNamed("sigma_parameterization")) {
      sigma_parameterization = Rcpp::as<std::string>(likelihood["sigma_parameterization"]);
    }
    blq_method = Rcpp::as<std::string>(likelihood["blq_method"]);
    ar1_rho = Rcpp::as<double>(likelihood["ar1_rho"]);
    if (likelihood.containsElementNamed("ar1_source")) {
      ar1_parameter_source = Rcpp::as<std::string>(likelihood["ar1_source"]);
    }
    if (likelihood.containsElementNamed("ar1_index")) {
      ar1_parameter_index = Rcpp::as<int>(likelihood["ar1_index"]) - 1;
    }
    if (likelihood.containsElementNamed("ar1_transform")) {
      ar1_transform = Rcpp::as<std::string>(likelihood["ar1_transform"]);
    }
    lloq = Rcpp::as<double>(likelihood["lloq"]);
    iov = Rcpp::as<int>(likelihood["iov"]);
    if (likelihood.containsElementNamed("residual_groups") &&
        !Rf_isNull(likelihood["residual_groups"])) {
      Rcpp::List groups(likelihood["residual_groups"]);
      residual_groups.reserve(groups.size());
      for (R_xlen_t group_index = 0; group_index < groups.size(); ++group_index) {
        Rcpp::List input(groups[group_index]);
        ResidualGroupSpec group;
        group.label = Rcpp::as<std::string>(input["label"]);
        group.dvid = Rcpp::as<std::vector<double>>(input["dvid"]);
        group.transform = Rcpp::as<std::string>(input["parameter_transform"]);
        Rcpp::CharacterMatrix source(input["source"]);
        Rcpp::IntegerMatrix index(input["index"]);
        Rcpp::NumericMatrix value(input["value"]);
        const int dimension = static_cast<int>(group.dvid.size());
        if (dimension < 2 || source.nrow() != dimension || source.ncol() != dimension ||
            index.nrow() != dimension || index.ncol() != dimension ||
            value.nrow() != dimension || value.ncol() != dimension) {
          throw std::invalid_argument("Correlated residual group dimensions are inconsistent.");
        }
        group.source.reserve(static_cast<std::size_t>(dimension * dimension));
        group.index.reserve(static_cast<std::size_t>(dimension * dimension));
        group.value.reserve(static_cast<std::size_t>(dimension * dimension));
        for (int row = 0; row < dimension; ++row) {
          for (int column = 0; column < dimension; ++column) {
            group.source.push_back(Rcpp::as<std::string>(source(row, column)));
            group.index.push_back(index(row, column) - 1);
            group.value.push_back(value(row, column));
          }
        }
        residual_groups.push_back(std::move(group));
      }
    }
    if (spec.containsElementNamed("specialized_advan")) {
      specialized_advan = Rcpp::as<bool>(spec["specialized_advan"]);
    }
    Rcpp::IntegerVector omega_row = spec["omega_row"];
    Rcpp::IntegerVector omega_col = spec["omega_col"];
    if (omega_row.size() != omega_col.size()) {
      throw std::invalid_argument("OMEGA row/column vectors have different lengths.");
    }
    omega_rows.reserve(static_cast<std::size_t>(omega_row.size()));
    omega_cols.reserve(static_cast<std::size_t>(omega_col.size()));
    for (R_xlen_t i = 0; i < omega_row.size(); ++i) {
      omega_rows.push_back(omega_row[i] - 1);
      omega_cols.push_back(omega_col[i] - 1);
    }
    Rcpp::RObject re_object = spec.containsElementNamed("re_config") ?
      Rcpp::RObject(spec["re_config"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(re_object)) {
      Rcpp::List re_config(re_object);
      Rcpp::List blocks(re_config["blocks"]);
      re_blocks.reserve(blocks.size());
      std::vector<bool> assigned(static_cast<std::size_t>(n_eta), false);
      for (R_xlen_t block_index = 0; block_index < blocks.size(); ++block_index) {
        Rcpp::List block(blocks[block_index]);
        std::vector<int> indices = Rcpp::as<std::vector<int>>(block["etas"]);
        for (int& index : indices) {
          --index;
          if (index < 0 || index >= n_eta || assigned[static_cast<std::size_t>(index)]) {
            throw std::invalid_argument("Random-effect block ETA indices are inconsistent.");
          }
          assigned[static_cast<std::size_t>(index)] = true;
        }
        re_blocks.push_back(std::move(indices));
      }
      if (std::find(assigned.begin(), assigned.end(), false) != assigned.end()) {
        throw std::invalid_argument("Random-effect design does not assign every ETA.");
      }
      re_enabled = true;
    }
    Rcpp::RObject mixture_object = likelihood.containsElementNamed("mixtures") ?
      Rcpp::RObject(likelihood["mixtures"]) : Rcpp::RObject(R_NilValue);
    if (!Rf_isNull(mixture_object)) {
      Rcpp::List mixture(mixture_object);
      mixture_probabilities = Rcpp::as<std::vector<double>>(mixture["probability"]);
      if (mixture_probabilities.size() < 2U) {
        throw std::invalid_argument("A finite mixture requires at least two components.");
      }
    }

    Rcpp::RObject graph_object = spec["matrix_graph"];
    if (!Rf_isNull(graph_object)) {
      Rcpp::List graph(graph_object);
      matrix_graph.names = Rcpp::as<std::vector<std::string>>(graph["names"]);
      matrix_graph.scale_parameters =
        Rcpp::as<std::vector<std::string>>(graph["scale_parameter"]);
      Rcpp::IntegerVector from = graph["from"];
      Rcpp::IntegerVector to = graph["to"];
      std::vector<std::string> type = Rcpp::as<std::vector<std::string>>(graph["type"]);
      std::vector<std::string> parameter =
        Rcpp::as<std::vector<std::string>>(graph["parameter"]);
      std::vector<std::string> volume =
        Rcpp::as<std::vector<std::string>>(graph["volume_parameter"]);
      const std::size_t count = static_cast<std::size_t>(from.size());
      if (to.size() != from.size() || type.size() != count ||
          parameter.size() != count || volume.size() != count) {
        throw std::invalid_argument("Matrix graph flow vectors have different lengths.");
      }
      matrix_graph.flows.reserve(count);
      for (std::size_t i = 0; i < count; ++i) {
        matrix_graph.flows.push_back({
          from[static_cast<R_xlen_t>(i)] - 1,
          to[static_cast<R_xlen_t>(i)] - 1,
          type[i], parameter[i], volume[i]
        });
      }
      matrix_graph.enabled = true;
      n_state = static_cast<int>(matrix_graph.names.size());
      state_names = matrix_graph.names;
    }
    pred_inputs = compile_input_bindings(pred->input_names);
    if (post_pred) post_pred_inputs = compile_input_bindings(post_pred->input_names);
    if (des) {
      des_inputs = compile_input_bindings(
        des->input_names, dae_variables, dde_lag_inputs);
    }
    if (alg) alg_inputs = compile_input_bindings(alg->input_names, dae_variables);
    if (error) error_inputs = compile_input_bindings(error->input_names);
  }

};

inline ModelEngine model_engine_from_r(const Rcpp::List& spec) {
  return RModelEngineParser(spec);
}
