// Internal implementation fragment included inside namespace liberation by
// pk_engine.cpp. It intentionally has no include guard or namespace declaration.
// Contains objective/prediction tape types and shared tape plumbing.

struct ObjectiveTape {
  struct EtaOptimizerState {
    std::vector<double> dynamic_values;
    Matrix inverse_hessian;
  };

  CppAD::ADFun<double> fun;
  std::vector<std::string> domain_names;
  std::vector<std::string> dynamic_columns;
  std::vector<int> dynamic_observed_rows;
  std::vector<int> structural_dvid;
  std::vector<double> dynamic_values;
  int n_rows = 0;
  bool fo_low_rank = false;
  bool fo_low_rank_fallback = false;
  std::string fo_low_rank_reason;
  double fo_low_rank_relative_difference = 0.0;
  libertad::SparseHessianCache hessian_cache;
  std::unordered_map<std::size_t, std::vector<EtaOptimizerState>>
    eta_optimizer_states;
  std::size_t eta_optimizer_state_hits = 0U;
  std::size_t eta_optimizer_state_updates = 0U;
};

class TapePathChange : public std::runtime_error {
 public:
  explicit TapePathChange(const std::string& context,
                          std::vector<double> point = std::vector<double>())
      : std::runtime_error("CppAD tape path changed in " + context +
                           "; automatic retaping is required."),
        point_(std::move(point)) {}

  const std::vector<double>& point() const { return point_; }

 private:
  std::vector<double> point_;
};

void require_unchanged_path(CppAD::ADFun<double>& fun,
                            const std::string& context) {
  if (fun.compare_change_number() != 0U) throw TapePathChange(context);
}
struct PredictionTape {
  CppAD::ADFun<double> fun;
  std::vector<std::string> domain_names;
  std::vector<std::string> dynamic_columns;
  std::vector<double> dynamic_values;
  int n_rows = 0;
  std::string propagation_kernel;
  std::size_t operation_count = 0;
  std::size_t variable_count = 0;
  std::string derivative_strategy = "not-evaluated";
  std::size_t jacobian_nonzeros = 0;
};


template <class Tape>
void set_tape_dynamic_values(Tape& tape, const std::vector<double>& values,
                             const std::string& context) {
  if (values.size() != tape.fun.size_dyn_ind()) {
    throw std::invalid_argument(
      context + " dynamic-data length does not match the recorded tape.");
  }
  // new_dynamic() invalidates CppAD's current Taylor state.  Dedicated
  // subject tapes commonly receive the same covariates/observations for many
  // consecutive objective evaluations, so replaying an identical dynamic
  // vector only adds work and prevents later Forward/Reverse reuse.
  if (tape.dynamic_values == values) return;
  if (!values.empty()) tape.fun.new_dynamic(values);
  tape.dynamic_values = values;
}
