// Native subject scheduling and CppAD allocator identity contract.
// Internal fragment included inside namespace liberation by pk_engine.cpp.

// CppAD's allocator needs a stable thread identity whenever independent ADFun
// instances are evaluated concurrently.  Subject workers occupy slots 1..47;
// the R/main thread remains slot zero.  The callbacks are process-global, but
// parallel mode is enabled only for the bounded lifetime of a pool dispatch.
inline thread_local std::size_t cppad_subject_thread_number = 0U;
inline std::atomic<int> cppad_subject_parallel_dispatches{0};

inline bool cppad_subject_in_parallel() {
  return cppad_subject_parallel_dispatches.load(std::memory_order_acquire) > 0;
}

inline std::size_t cppad_subject_thread_num() {
  return cppad_subject_thread_number;
}

inline void configure_cppad_subject_parallelism() {
  static std::once_flag configured;
  std::call_once(configured, []() {
    CppAD::thread_alloc::parallel_setup(
      CPPAD_MAX_NUM_THREADS, cppad_subject_in_parallel,
      cppad_subject_thread_num);
    CppAD::thread_alloc::hold_memory(true);
  });
}

// A small persistent worker team for both direct-double stochastic kernels and
// independent subject CppAD tapes.  Work is statically partitioned and every
// result is reduced later on the main thread in subject order.  CppAD mode must
// only be used when no ADFun pointer is shared between subjects because Forward
// and Reverse mutate per-tape work state.
class NativeSubjectPool {
 public:
  explicit NativeSubjectPool(int workers)
      : workers_(std::max(1, workers)), errors_(static_cast<std::size_t>(workers_)) {
    threads_.reserve(static_cast<std::size_t>(workers_));
    try {
      for (int worker = 0; worker < workers_; ++worker) {
        threads_.emplace_back([this, worker]() { worker_loop(worker); });
      }
    } catch (...) {
      // A partially constructed pool has no destructor to join its workers.
      shutdown();
      throw;
    }
  }

  ~NativeSubjectPool() { shutdown(); }

 private:
  void shutdown() {
    {
      std::lock_guard<std::mutex> lock(mutex_);
      stopping_ = true;
      ++generation_;
    }
    start_.notify_all();
    for (std::thread& worker : threads_) {
      if (worker.joinable()) worker.join();
    }
  }

 public:
  NativeSubjectPool(const NativeSubjectPool&) = delete;
  NativeSubjectPool& operator=(const NativeSubjectPool&) = delete;

  template <class Function>
  void run(std::size_t count, Function&& function) {
    run_impl(count, std::forward<Function>(function), false);
  }

  template <class Function>
  void run_cppad(std::size_t count, Function&& function) {
    configure_cppad_subject_parallelism();
    run_impl(count, std::forward<Function>(function), true);
  }

  long long dispatches() const { return dispatches_; }
  long long cppad_dispatches() const { return cppad_dispatches_; }
  int workers() const { return workers_; }

 private:
  template <class Function>
  void run_impl(std::size_t count, Function&& function, bool cppad) {
    if (!count) return;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      if (active_ != 0) {
        throw std::logic_error("The native subject pool cannot be nested.");
      }
      count_ = count;
      task_ = std::forward<Function>(function);
      if (!task_) throw std::invalid_argument("Empty native subject task.");
      cppad_task_ = cppad;
      std::fill(errors_.begin(), errors_.end(), std::exception_ptr());
      active_ = workers_;
      ++generation_;
      ++dispatches_;
      if (cppad) {
        ++cppad_dispatches_;
        cppad_subject_parallel_dispatches.fetch_add(1, std::memory_order_release);
      }
    }
    start_.notify_all();
    {
      std::unique_lock<std::mutex> lock(mutex_);
      finished_.wait(lock, [this]() { return active_ == 0; });
      task_ = nullptr;
    }
    if (cppad) {
      cppad_subject_parallel_dispatches.fetch_sub(1, std::memory_order_release);
    }
    for (const std::exception_ptr& error : errors_) {
      if (error) std::rethrow_exception(error);
    }
  }
  int workers_ = 1;
  std::vector<std::thread> threads_;
  mutable std::mutex mutex_;
  std::condition_variable start_;
  std::condition_variable finished_;
  bool stopping_ = false;
  std::size_t generation_ = 0U;
  std::size_t count_ = 0U;
  int active_ = 0;
  std::function<void(std::size_t)> task_;
  bool cppad_task_ = false;
  std::vector<std::exception_ptr> errors_;
  long long dispatches_ = 0;
  long long cppad_dispatches_ = 0;

  void worker_loop(int worker) {
    std::size_t observed_generation = 0U;
    for (;;) {
      std::function<void(std::size_t)> task;
      std::size_t count = 0U;
      bool cppad = false;
      {
        std::unique_lock<std::mutex> lock(mutex_);
        start_.wait(lock, [&]() {
          return stopping_ || generation_ != observed_generation;
        });
        if (stopping_) return;
        observed_generation = generation_;
        count = count_;
        cppad = cppad_task_;
        try {
          task = task_;
        } catch (...) {
          // A task copy can allocate. Propagate failure through the same
          // completion barrier as a failure inside the objective.
          errors_[static_cast<std::size_t>(worker)] = std::current_exception();
        }
      }
      try {
        if (task) {
          if (cppad) cppad_subject_thread_number =
            static_cast<std::size_t>(worker + 1);
          const std::size_t begin = count * static_cast<std::size_t>(worker) /
            static_cast<std::size_t>(workers_);
          const std::size_t end = count * static_cast<std::size_t>(worker + 1) /
            static_cast<std::size_t>(workers_);
          for (std::size_t subject = begin; subject < end; ++subject) {
            task(subject);
          }
        }
      } catch (...) {
        errors_[static_cast<std::size_t>(worker)] = std::current_exception();
      }
      cppad_subject_thread_number = 0U;
      task = nullptr;
      {
        std::lock_guard<std::mutex> lock(mutex_);
        --active_;
        if (active_ == 0) finished_.notify_one();
      }
    }
  }
};
