// Internal implementation fragment included inside namespace liberation by
// pk_engine.cpp. It intentionally has no include guard or namespace declaration.
// Contains native compiled model configuration, bindings, and metadata.
// R parsing/validation lives in pk_engine_model_r.h; numerical consumers only
// receive the completed configuration. Program evaluation remains R-independent.

struct ResidualGroupSpec {
  std::string label;
  std::vector<double> dvid;
  std::vector<std::string> source;
  std::vector<int> index;
  std::vector<double> value;
  std::string transform = "tanh";
};

// Input names are fixed for the lifetime of a compiled model.  Parsing
// THETA_*, ETA_*, SIGMA_*, and A_* on every data row (and, for ODE models, on
// every right-hand-side evaluation) was measurable for dense designs.  Keep
// the original names for data/derived-parameter lookup, but resolve indexed
// bindings once when the engine is constructed.
struct CompiledInputBinding {
  std::string name;
  int theta = -1;
  int eta = -1;
  int sigma = -1;
  int state = -1;
  int algebraic = -1;
  int lag = -1;
  bool zero_error = false;
};

inline int compiled_indexed_name(const std::string& name, const char* prefix) {
  const std::string prefix_string(prefix);
  if (name.rfind(prefix_string, 0) != 0) return -1;
  try {
    const int index = std::stoi(name.substr(prefix_string.size()));
    return index - 1;
  } catch (...) {
    return -1;
  }
}

inline std::vector<CompiledInputBinding> compile_input_bindings(
    const std::vector<std::string>& names,
    const std::vector<std::string>& algebraic_names = {},
    const std::vector<std::string>& lag_names = {}) {
  std::vector<CompiledInputBinding> result;
  result.reserve(names.size());
  for (const std::string& name : names) {
    CompiledInputBinding binding;
    binding.name = name;
    binding.theta = compiled_indexed_name(name, "THETA_");
    binding.eta = compiled_indexed_name(name, "ETA_");
    binding.sigma = compiled_indexed_name(name, "SIGMA_");
    binding.state = compiled_indexed_name(name, "A_");
    const auto algebraic = std::find(
      algebraic_names.begin(), algebraic_names.end(), name);
    if (algebraic != algebraic_names.end()) {
      binding.algebraic = static_cast<int>(
        std::distance(algebraic_names.begin(), algebraic));
    }
    const auto lag = std::find(lag_names.begin(), lag_names.end(), name);
    if (lag != lag_names.end()) {
      binding.lag = static_cast<int>(std::distance(lag_names.begin(), lag));
    }
    binding.zero_error = name.rfind("ERR_", 0) == 0 || name == "F";
    result.push_back(std::move(binding));
  }
  return result;
}

class ModelEngine {
 public:
  int advan;
  int trans;
  int model_ss;
  int dose_cmp;
  int obs_cmp;
  int n_theta;
  int n_eta;
  int n_state;
  bool direct_prediction = false;
  bool liber_optimized = false;
  std::string solver;
  std::string error_type;
  std::string omega_type;
  std::string sigma_correlation;
  std::string sigma_parameterization = "sd";
  std::string blq_method;
  double ar1_rho = 0.0;
  std::string ar1_parameter_source = "fixed";
  int ar1_parameter_index = -1;
  std::string ar1_transform = "tanh";
  double lloq = std::numeric_limits<double>::quiet_NaN();
  int iov = 0;
  bool specialized_advan = true;
  std::vector<int> omega_rows;
  std::vector<int> omega_cols;
  bool re_enabled = false;
  std::vector<std::vector<int>> re_blocks;
  std::vector<double> mixture_probabilities;
  std::vector<ResidualGroupSpec> residual_groups;
  std::shared_ptr<const libertad::NativeProgram> pred;
  std::shared_ptr<const libertad::NativeProgram> post_pred;
  std::shared_ptr<const libertad::NativeProgram> des;
  std::shared_ptr<const libertad::NativeProgram> alg;
  std::shared_ptr<const libertad::NativeProgram> error;
  std::vector<CompiledInputBinding> pred_inputs;
  std::vector<CompiledInputBinding> post_pred_inputs;
  std::vector<CompiledInputBinding> des_inputs;
  std::vector<CompiledInputBinding> alg_inputs;
  std::vector<CompiledInputBinding> error_inputs;
  std::vector<std::size_t> all_outputs;
  std::vector<std::size_t> post_all_outputs;
  std::vector<std::size_t> likelihood_output;
  std::string likelihood_scale;
  bool hmm_enabled = false;
  bool hmm_by_dvid = true;
  bool hmm_continuous = false;
  int hmm_states = 0;
  std::vector<std::string> hmm_state_names;
  std::vector<std::size_t> hmm_outputs;
  std::string hmm_initial_scale;
  std::string hmm_transition_scale;
  std::string hmm_rate_scale;
  std::string hmm_emission_scale;
  bool kalman_enabled = false;
  bool kalman_by_dvid = true;
  bool kalman_prediction_baseline = true;
  std::string kalman_filter_type = "linear";
  int kalman_states = 0;
  std::vector<std::string> kalman_state_names;
  std::vector<std::string> kalman_state_inputs;
  double kalman_jacobian_step = 1e-5;
  double kalman_ukf_alpha = 0.5;
  double kalman_ukf_beta = 2.0;
  double kalman_ukf_kappa = 0.0;
  int kalman_particles = 256;
  double kalman_ess_threshold = 0.5;
  int kalman_seed = 20260721;
  std::string kalman_dynamics = "discrete";
  std::string kalman_sde_method = "euler";
  int kalman_sde_substeps = 8;
  std::vector<std::size_t> kalman_outputs;
  bool switching_enabled = false;
  int switching_regimes = 0;
  std::vector<std::string> switching_regime_names;
  std::string switching_initial_scale = "probability";
  std::string switching_transition_scale = "probability";
  std::vector<std::size_t> switching_outputs;
  std::vector<std::string> selected_output_names;
  std::vector<std::size_t> derivative_outputs;
  std::vector<std::size_t> algebraic_outputs;
  bool dde_enabled = false;
  // ADVAN16/17 select the clean-room Radau IIA DDE path by ADVAN number.
  // ADVAN18 and general DDE models intentionally remain on RK4.
  double dde_step = 0.05;
  int dde_max_steps = 100000;
  double dde_minimum_delay = 0.0;
  std::vector<double> dde_history;
  std::vector<std::string> dde_lag_inputs;
  std::vector<int> dde_lag_states;
  std::vector<std::string> dde_lag_delays;
  bool dae_enabled = false;
  std::vector<std::string> dae_variables;
  std::vector<double> dae_initial;
  double dae_tolerance = 1e-9;
  int dae_maxit = 12;
  double dae_jacobian_step = 1e-6;
  std::vector<bool> dae_sparsity;
  std::vector<std::vector<int>> dae_block_rows;
  std::vector<std::vector<int>> dae_block_columns;
  std::vector<std::string> state_names;
  OdeControl ode_control;
  MatrixGraph matrix_graph;

  bool is_ode() const { return static_cast<bool>(des); }

 private:
  friend class RModelEngineParser;
  ModelEngine() = default;
};

inline bool implicit_ode_advan(int advan) {
  return advan == 8 || advan == 9 || advan == 13 || advan == 14 ||
    advan == 15 || advan == 17;
}

inline std::string ode_kernel_name(int advan) {
  switch (advan) {
    case 8: return "advan8-stiff-implicit";
    case 9: return "advan9-dae-implicit";
    case 10: return "advan10-michaelis-menten-rk45";
    case 13: return "advan13-implicit";
    case 14: return "advan14-stiff-nonstiff-implicit";
    case 15: return "advan15-dae-implicit";
    case 16: return "advan16-dde-radau-iia5";
    case 17: return "advan17-ddae-radau-iia5";
    case 18: return "advan18-dde-method-of-steps";
    default: return "advan6-rk45";
  }
}

bool starts_with(const std::string& value, const char* prefix) {
  return value.rfind(prefix, 0) == 0;
}

int indexed_name(const std::string& name, const char* prefix) {
  if (!starts_with(name, prefix)) return -1;
  try {
    int index = std::stoi(name.substr(std::string(prefix).size()));
    return index - 1;
  } catch (...) {
    return -1;
  }
}

// An immutable native copy used only by value-only worker threads.  Constructing
// it resolves and copies R columns on the owning R thread; subsequent access is
// ordinary C++ memory access and cannot invoke the R API or trigger ALTREP.
