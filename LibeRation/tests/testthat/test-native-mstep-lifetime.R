# A new native L-BFGS state must remain an R GC root throughout its first
# M-step and result construction. Run forced-GC probes in isolated children:
# the old implementation can dereference a finalized state during ODE retaping.
.native_mstep_gc_probe <- function(kind, package_path) {
  if (file.exists(file.path(package_path, "Meta", "package.rds"))) {
    loadNamespace("LibeRation", lib.loc = dirname(package_path))
  } else {
    pkgload::load_all(package_path, quiet = TRUE, compile = FALSE)
  }
  ns <- asNamespace("LibeRation")
  internal <- function(name) get(name, envir = ns, inherits = FALSE)
  weighted <- identical(kind, "weighted")
  model <- LibeRation::nm_model(
    INPUT = c("ID", "TIME", "EVID", "AMT", "DV", "MDV"),
    ADVAN = if (weighted) 13L else 1L,
    TRANS = if (weighted) 1L else 2L,
    DOSECMP = 1L, OBSCMP = 1L,
    PRED = "CL=THETA(1)*exp(ETA(1)); V=THETA(2); K=CL/V; S1=V",
    DES = if (weighted) "DADT(1)=-K*A(1)" else NULL,
    ERROR = "Y=F+ERR(1)",
    THETAS = data.frame(THETA = 1:2, Value = c(2, 20), FIX = c(FALSE, TRUE)),
    OMEGAS = data.frame(OMEGA = 1L, Value = 0.1, FIX = TRUE),
    SIGMAS = data.frame(SIGMA = 1L, Value = 0.2, FIX = TRUE),
    ODE_CONTROL = list(rtol = 1e-4, atol = 1e-6)
  )
  data <- data.frame(
    ID = c(1L, 1L), TIME = c(0, 1), EVID = c(1L, 0L),
    AMT = c(100, 0), DV = c(NA_real_, 4.6), MDV = c(1L, 0L)
  )
  context <- internal(".nm_estimation_context_build")(
    model, data, method = "SAEM"
  )
  theta <- as.numeric(context$model$THETAS$Value)
  sigma <- as.numeric(context$model$SIGMAS$Value)
  omega <- as.numeric(context$model$OMEGAS$Value)
  arguments <- list(
    theta = theta, sigma = sigma, omega = omega,
    theta_free = 1L, sigma_free = integer(), lower = 0.2, upper = 20,
    prior_config = list(), maxit = 1L, tolerance = 1e-3, trace = 0L,
    optimizer_state = NULL
  )
  if (weighted) {
    pointer <- internal(".nm_weighted_eta_context")(
      context, reduced_population_tape = FALSE
    )
    if (is.null(pointer)) stop("The weighted GC probe needs its native context.")
    internal(".liberation_weighted_eta_context_set")(
      pointer, list(matrix(c(-0.1, 0.1), ncol = 1L)), list(c(0.5, 0.5))
    )
    arguments$weighted_context <- pointer
    mstep <- internal(".liberation_saem_weighted_mstep")
  } else {
    arguments$tape_pointers <- lapply(context$subjects, function(subject) {
      subject$objective_tape$pointer
    })
    arguments$eta <- matrix(0, context$n_subjects, context$n_eta)
    mstep <- internal(".liberation_saem_mstep")
  }
  # Do all expensive fixture setup before torture. The weighted first call has
  # no retained support tapes, so it allocates R vectors during ODE recording.
  # The analytical first call still allocates while assembling its result.
  on.exit(gctorture(FALSE), add = TRUE)
  gctorture(TRUE)
  first <- do.call(mstep, arguments)
  gctorture(FALSE)
  arguments$optimizer_state <- first$optimizer_state
  second <- do.call(mstep, arguments)
  # An R round trip retains the class but clears the native address.
  arguments$optimizer_state <- unserialize(serialize(first$optimizer_state, NULL))
  expired <- tryCatch(do.call(mstep, arguments), error = conditionMessage)
  list(
    first_value = first$value, second_value = second$value,
    state_class = inherits(first$optimizer_state, "liberation_saem_lbfgs_state_ptr"),
    state_reused = identical(first$optimizer_state, second$optimizer_state),
    expired = expired
  )
}

for (kind in c("fixed", "weighted")) {
  test_that(paste("native", kind, "M-step keeps its new optimizer state alive under GC"), {
    skip_if_not_installed("callr")
    result <- tryCatch(
      callr::r(
        .native_mstep_gc_probe,
        args = list(kind = kind, package_path = find.package("LibeRation")),
        libpath = .libPaths(), timeout = 60,
        user_profile = FALSE, system_profile = FALSE
      ),
      error = identity
    )
    expect_false(inherits(result, "error"), info = if (inherits(result, "error")) {
      paste(
        conditionMessage(result),
        paste("Condition classes:", paste(class(result), collapse = ", ")),
        paste("Child status:", if (is.null(result$status)) "not recorded" else result$status),
        sep = "\n"
      )
    } else NULL)
    if (!inherits(result, "error")) {
      expect_true(is.finite(result$first_value))
      expect_true(is.finite(result$second_value))
      expect_true(result$state_class)
      expect_true(result$state_reused)
      expect_match(result$expired, "Invalid or expired native SAEM optimizer state")
    }
  })
}
