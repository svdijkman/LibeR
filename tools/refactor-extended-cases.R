# Regression fixtures promoted from the independent December 2026 review.
# Definitions are lazy: listing cases does not load packages or run a fit.
# Short runs test preservation, not scientific convergence or model validation.
.liber_extended_cases <- function(root) {
  source(file.path(root, "validation", "benchmark", "scenarios.R"), local = TRUE)
  scenario <- function(name, subjects = 20L, times = c(0.5, 1, 2, 4, 8, 12, 24)) {
    benchmark_scenario(name, subjects, times, 20260713L)
  }
  with_priors <- function(scn, gibbs = FALSE) {
    m <- scn$model
    pm <- as.numeric(m$THETAS$Value)
    psd <- pmax(abs(pm) * 0.5, 0.5)
    pri <- do.call(rbind, lapply(seq_along(pm), function(i)
      LibeRation::nm_prior(paste0("THETA", i), "normal", mean = pm[[i]], sd = psd[[i]])))
    if (gibbs) {
      pri <- rbind(pri, LibeRation::nm_prior("OMEGA1", "inverse_gamma", shape = 3, rate = 0.2))
    } else {
      m$OMEGAS$FIX[] <- TRUE
    }
    m$SIGMAS$FIX[] <- TRUE
    m$LIK_CONFIG$priors <- pri
    scn$model <- m
    scn
  }
  est <- function(scn, method, mode, ...) {
    a <- modifyList(list(model = scn$model, data = scn$data, method = method,
      numerical_mode = mode, maxit = 2L, eta_maxit = 50L, tolerance = 1e-7,
      collect_output = FALSE, n_cores = 1L, covariance = FALSE), list(...))
    do.call(LibeRation::nm_est, a)
  }
  seed <- 20260713L
  saem <- function(...) list(n_iter = 6L, burn = 2L, seed = seed, ...)
  imp <- function(...) list(n_imp = 16L, seed = seed, ...)
  bayes <- function(...) list(n_burn = 6L, n_sample = 8L, seed = seed, ...)
  hmc <- function(...) list(n_warmup = 12L, n_sample = 10L, n_chains = 1L, seed = seed, ...)
  call_est <- function(scn, method, mode, extra) do.call(est, c(list(scn, method, mode), extra))

  cases <- list()
  add <- function(name, f) cases[[name]] <<- f
  modes <- c("nonmem_compatibility", "liber_optimized")
  delayedAssign("scn_iv", scenario("iv-bolus", 40L))
  delayedAssign("scn_iv_bayes", with_priors(scn_iv))
  delayedAssign("scn_iv_gibbs", with_priors(scn_iv, gibbs = TRUE))

  for (mode in modes) local({
    mode <- mode
    # Estimator defaults (not the official gate's forced compatibility kernels).
    add(paste0("default/SAEM/", mode), function() call_est(scn_iv, "SAEM", mode, saem()))
    add(paste0("default/IMP/", mode), function() call_est(scn_iv, "IMP", mode, imp()))
    add(paste0("default/BAYES/", mode), function() call_est(scn_iv_bayes, "BAYES", mode, bayes()))
    add(paste0("default/ITS/", mode), function() call_est(scn_iv, "ITS", mode, list()))
    add(paste0("default/GQ/", mode), function() call_est(scn_iv, "GQ", mode, list()))
    add(paste0("default/NPAG/", mode), function() call_est(scn_iv, "NPAG", mode, list(np_points = 5L, np_cycles = 1L)))
    add(paste0("HMC/", mode), function() call_est(scn_iv_bayes, "HMC", mode, hmc(n_leapfrog = 5L)))
    add(paste0("NUTS/", mode), function() call_est(scn_iv_bayes, "NUTS", mode, hmc(max_depth = 4L)))
    add(paste0("HMC-r-backend/", mode), function() call_est(scn_iv_bayes, "HMC", mode, hmc(n_leapfrog = 5L, sampler_backend = "r")))
    # BAYES kernels outside the official gate.
    add(paste0("BAYES-gibbs-omega/", mode), function() call_est(scn_iv_gibbs, "BAYES", mode, bayes(bayes_gibbs_omega = TRUE)))
    add(paste0("BAYES-adaptive-DR/", mode), function() call_est(scn_iv_bayes, "BAYES", mode,
      bayes(outer_kernel = "adaptive_metropolis", delayed_rejection_scale = 0.5, adaptive_start = 2L, adaptive_interval = 1L)))
    add(paste0("BAYES-student-t/", mode), function() call_est(scn_iv_bayes, "BAYES", mode,
      bayes(eta_kernel = "student_t", bayes_eta_rescue_probability = 0.3)))
    add(paste0("BAYES-laplace/", mode), function() call_est(scn_iv_bayes, "BAYES", mode, bayes(eta_kernel = "laplace")))
    add(paste0("SAEM-fsaem-gaussian/", mode), function() call_est(scn_iv, "SAEM", mode, saem(saem_kernel = "fsaem", fsaem_distribution = "gaussian")))
    add(paste0("SAEM-fsaem-t/", mode), function() call_est(scn_iv, "SAEM", mode, saem(saem_kernel = "fsaem", fsaem_distribution = "student_t")))
    # Native optimizer core (the official gate uses the R driver).
    for (m in c("FO", "FOCEI", "LAPLACE")) local({
      m <- m
      add(paste0("native-optimizer/", m, "/", mode), function() call_est(scn_iv, m, mode, list(optimizer_backend = "native", maxit = 6L)))
    })
    # Covariance step (the official gate disables it).
    cov_controls <- list(FO = list(), FOCE = list(), FOCEI = list(), LAPLACE = list(),
      ITS = list(), GQ = list(gq_order = 3L), IMP = imp(), SAEM = saem())
    for (m in names(cov_controls)) local({
      m <- m
      add(paste0("covariance/", m, "/", mode), function() call_est(scn_iv, m, mode, c(cov_controls[[m]], list(covariance = TRUE, maxit = 3L))))
    })
    for (type in c("hessian", "opg", "auto")) local({
      type <- type
      add(paste0("covariance-", type, "/FOCEI/", mode), function() call_est(scn_iv, "FOCEI", mode, list(covariance = TRUE, covariance_type = type, maxit = 3L)))
    })
    # Parallel subject workers (the official gate uses one core).
    add(paste0("parallel2/FOCEI/", mode), function() call_est(scn_iv, "FOCEI", mode, list(n_cores = 2L)))
    add(paste0("parallel2/IMP/", mode), function() call_est(scn_iv, "IMP", mode, c(imp(), list(n_cores = 2L))))
    add(paste0("parallel2/SAEM/", mode), function() call_est(scn_iv, "SAEM", mode, c(saem(), list(n_cores = 2L))))
    add(paste0("parallel2/BAYES/", mode), function() call_est(scn_iv_bayes, "BAYES", mode, c(bayes(), list(n_cores = 2L))))
    # Model/event/solver families (the official gate uses one IV-bolus ADVAN1 model).
    for (name in setdiff(benchmark_scenario_names(), "iv-bolus")) local({
      name <- name
      add(paste0("scenario/", name, "/FOCEI/", mode), function() call_est(scenario(name), "FOCEI", mode, list()))
      add(paste0("scenario/", name, "/SAEM/", mode), function() call_est(scenario(name), "SAEM", mode, saem()))
      add(paste0("scenario/", name, "/IMP/", mode), function() call_est(scenario(name), "IMP", mode, imp()))
    })
    for (name in c("oral", "full-omega", "iov")) local({
      name <- name
      add(paste0("scenario/", name, "/BAYES/", mode), function() call_est(with_priors(scenario(name)), "BAYES", mode, bayes()))
    })
    # Diagnostics entry points.
    add(paste0("diagnostics/FOCEI/", mode), function() {
      fit <- call_est(scn_iv, "FOCEI", mode, list(maxit = 3L))
      list(gof = LibeRation::nm_gof(fit), npde = LibeRation::nm_npde(fit, nsim = 20L, seed = 5L),
           vpc = LibeRation::nm_vpc(fit, nsim = 20L, seed = 5L))
    })
  })
  for (name in benchmark_scenario_names()) local({
    name <- name
    add(paste0("data/", name), function() scenario(name)$data)
    add(paste0("objective/", name), function() {
      s <- scenario(name)
      LibeRation::nm_objective(s$model, s$data, gradient = TRUE, hessian = TRUE)
    })
    add(paste0("derivatives/", name), function() {
      s <- scenario(name)
      LibeRation::nm_prediction_derivatives(s$model, s$data)
    })
    add(paste0("simulate/", name), function() {
      s <- scenario(name)
      LibeRation::nm_simulate(s$model, s$data, nsim = 2L, random_effects = TRUE, residual = TRUE, seed = 11L)
    })
  })
  add("simulate-parallel2/oral", function() {
    s <- scenario("oral")
    LibeRation::nm_simulate(s$model, s$data, nsim = 4L, random_effects = TRUE, residual = TRUE, seed = 11L, n_cores = 2L)
  })
  stopifnot(length(cases) == 189L, !anyDuplicated(names(cases)))
  cases
}
