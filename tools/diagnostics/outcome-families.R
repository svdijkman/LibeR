# Opt-in I05 characterization, separate from the 189-case release gate.
# From the repository root, supply two isolated libraries containing both
# LibeRtAD and LibeRation, and a new evidence directory.
#
# Rscript --vanilla tools/diagnostics/outcome-families.R \
#   --baseline-library=path/to/base --candidate-library=path/to/candidate \
#   --output=path/to/new-directory
#
# Each build gets one fresh process, sequentially, with a 60-second limit.
# Four fixed-effects fits and four fits with a Gaussian random intercept
# per build must match independent references. Cross-build comparisons use the
# existing canonical encoder on each full fit, initial objective and decoder
# result separately, retaining the gate's exact timing exclusions for fits.
# The output contains baseline.rds and candidate.rds with the package hashes,
# environment and canonical results, plus each worker's stdout/stderr logs.
# A nonzero exit indicates an error, failed reference check or output change.

capture_outcomes <- function(lib, label) {
  source("tools/refactor-validation.R", local = TRUE)
  source("tools/refactor-extended-validation.R", local = TRUE)
  for (package in c("LibeRtAD", "LibeRation")) {
    loadNamespace(package, lib.loc = lib)
    .liber_refactor_assert_library(package, lib)
  }
  build <- .liber_extended_provenance(lib, label)
  options(warn = 2)
  check <- function(actual, expected, tolerance = 1e-10) {
    stopifnot(is.numeric(actual), length(actual) == length(expected),
              all(is.finite(actual)), max(abs(actual - expected)) <= tolerance)
  }

  path_mass <- function(dv) {
    paths <- as.matrix(expand.grid(rep(list(1:2), length(dv))))
    mass <- apply(paths, 1L, function(s) {
      prod(ifelse(diff(s) == 0, 0.8, 0.2)) *
        prod(ifelse(s == dv + 1, 0.9, 0.1))
    })
    list(paths = paths, mass = mass, low = paths[, 1L] == 1L)
  }
  hmm <- function(policy) {
    # The two sequences are complements. With symmetric transitions and
    # emissions their joint likelihood is maximised at initial weight p = 1/2.
    p <- 0.7
    data <- data.frame(ID = rep(1:2, each = 4), TIME = rep(0:3, 2),
                       DV = c(0, 0, 1, 1, 1, 1, 0, 0), MDV = 0L)
    model <- LibeRation::nm_model(
      INPUT = names(data), ADVAN = 1L, NUMERICAL_MODE = policy,
      PRED = "CL=1; V=1; S1=V; F=0",
      ERROR = paste("I1=THETA(1); I2=1-I1; STAY=0.8; SWITCH=0.2",
                    "E1=ifelse(DV==0,0.9,0.1); E2=1-E1", sep = "\n"),
      THETAS = data.frame(THETA = 1L, Value = p, LOWER = 0.01, UPPER = 0.99),
      HMM_CONFIG = LibeRation::nm_hmm_config(
        states = c("low", "high"), initial = c("I1", "I2"),
        transition = matrix(c("STAY", "SWITCH", "SWITCH", "STAY"), 2L),
        emission = c("E1", "E2"), by_dvid = FALSE
      )
    )
    # Sum all 16 paths per subject. Each path is linear in p, giving the
    # derivatives of -2 log L directly from the likelihood slope L'.
    decoded <- LibeRation::nm_hmm_decode(model, data, method = "all")
    reference <- vapply(split(seq_len(nrow(data)), data$ID), function(rows) {
      paths_for_subject <- path_mass(data$DV[rows])
      paths <- paths_for_subject$paths
      mass <- paths_for_subject$mass
      low <- paths_for_subject$low
      weight <- mass * ifelse(low, p, 1 - p)
      likelihood <- sum(weight)
      slope <- sum(ifelse(low, mass, -mass)) / likelihood
      posterior <- colSums((paths == 1L) * weight) / likelihood
      check(decoded$HMM_SMOOTH_PROB_low[rows], posterior)
      check(decoded$HMM_SMOOTH_PROB_high[rows], 1 - posterior)
      check(decoded$HMM_VITERBI_STATE_INDEX[rows], paths[which.max(weight), ], 0)
      c(-2 * log(likelihood), -2 * slope, 2 * slope^2, -2 * log(sum(mass) / 2))
    }, numeric(4))
    expected <- rowSums(reference)
    check(attr(decoded, "log_likelihood"), -expected[1L] / 2)
    list(model = model, data = data, decoded = decoded, expected = expected,
         optimum = 0.5)
  }

  tte <- function(policy) {
    # Two terminal events and one right-censoring, with irregular visit times.
    # For log hazard b, -2 log L = 2 (exposure * exp(b) - events * b).
    data <- data.frame(ID = rep(1:3, each = 3), MDV = 0L,
                       TIME = c(0, 0.5, 2, 0, 1, 3.5, 0, 2, 4.5),
                       DV = c(0, 0, 1, 0, 0, 0, 0, 0, 1))
    b <- log(0.4)
    model <- LibeRation::nm_model(
      INPUT = names(data), ADVAN = 1L, NUMERICAL_MODE = policy,
      PRED = "HAZ=exp(THETA(1)); CL=1; V=1; S1=V; F=HAZ",
      THETAS = data.frame(THETA = 1L, Value = b, LOWER = -10, UPPER = 2),
      OUTCOMES = LibeRation::nm_outcome("tte", prediction = "HAZ")
    )
    exposure <- sum(tapply(data$TIME, data$ID, max))
    events <- sum(data$DV)
    optimum <- log(events / exposure)
    expected <- 2 * c(exposure * exp(b) - events * b, exposure * exp(b) - events,
                      exposure * exp(b), events * (1 - optimum))
    list(model = model, data = data, expected = expected, optimum = optimum)
  }

  mixed <- function(family, fixture, policy) {
    # One shared random intercept per subject, fixed variance. The HMM
    # intercept acts on the initial log odds, the TTE intercept on log hazard.
    data <- fixture$data
    subjects <- split(data, data$ID)
    n <- length(subjects)
    variance <- 0.16
    hidden <- family == "HMM"
    theta <- if (hidden) 0.7 else log(0.4)
    model <- LibeRation::nm_model(
      INPUT = names(data), ADVAN = 1L, NUMERICAL_MODE = policy,
      PRED = if (hidden) "CL=1; V=1; S1=V; F=0" else
        "HAZ=exp(THETA(1)+ETA(1)); CL=1; V=1; S1=V; F=HAZ",
      ERROR = if (hidden) paste("I1=1/(1+exp(-THETA(1)-ETA(1))); I2=1-I1",
        "STAY=0.8; SWITCH=0.2; E1=ifelse(DV==0,0.9,0.1); E2=1-E1", sep = "\n") else
        fixture$model$ERROR,
      THETAS = data.frame(THETA = 1L, Value = theta, LOWER = -5, UPPER = 2),
      OMEGAS = data.frame(OMEGA = 1L, Value = variance, FIX = TRUE),
      HMM_CONFIG = if (hidden) fixture$model$HMM_CONFIG,
      OUTCOMES = if (!hidden) LibeRation::nm_outcome("tte", prediction = "HAZ")
    )
    # Each function returns log likelihood and its first two derivatives
    # with respect to theta + eta. No shared AD or quadrature implementation.
    contributions <- lapply(subjects, function(subject) {
      if (hidden) {
        paths <- path_mass(subject$DV)
        a <- sum(paths$mass[paths$low])
        b <- sum(paths$mass[!paths$low])
        function(x) {
          p <- plogis(x)
          prob <- a * p + b * (1 - p)
          first <- (a - b) * p * (1 - p) / prob
          list(value = log(prob), first = first, second = first * (1 - 2 * p - first))
        }
      } else {
        time <- max(subject$TIME)
        event <- sum(subject$DV)
        function(x) list(value = event * x - time * exp(x),
                         first = event - time * exp(x), second = -time * exp(x))
      }
    })
    eta <- seq(-0.12, 0.12, length.out = n)
    score <- LibeRation::nm_objective(model, data, eta = matrix(eta, ncol = 1L),
                                      gradient = TRUE, hessian = TRUE)
    terms <- vapply(seq_len(n), function(i) {
      unlist(contributions[[i]](theta + eta[i]))
    }, numeric(3))
    g <- -2 * terms[2L, ]
    h <- -2 * terms[3L, ]
    check(score$value, sum(-2 * terms[1L, ] + eta^2 / variance + log(variance)))
    check(score$gradient, c(sum(g), g + 2 * eta / variance,
                            n / variance - sum(eta^2) / variance^2))
    cross <- -2 * eta / variance^2
    expected <- rbind(c(sum(h), h, 0), cbind(h, diag(h + 2 / variance), cross),
                      c(0, cross, 2 * sum(eta^2) / variance^3 - n / variance^2))
    stopifnot(identical(dim(score$hessian), dim(expected)))
    check(score$hessian, expected)

    # Integrate over 12 standard deviations either side of zero. The engine
    # omits the Gaussian normalising constant from the random-effect prior.
    objective <- function(b) sum(vapply(contributions, function(term) {
      integrand <- function(z) exp(term(b + sqrt(variance) * z)$value - z^2 / 2)
      -2 * log(integrate(integrand, -12, 12, rel.tol = 1e-12)$value)
    }, numeric(1)))
    oracle <- optimize(objective, c(-5, 2), tol = 1e-10)
    fit <- LibeRation::nm_est(model, data, method = "GQ", numerical_mode = policy,
      gq_order = 17L, maxit = 35L, tolerance = 1e-9, collect_output = FALSE, n_cores = 1L)
    stopifnot(inherits(fit, "nm_fit"), identical(fit$numerical_mode, policy),
              isTRUE(fit$convergence == 0L), length(fit$eta) == n)
    check(fit$theta, oracle$minimum, 1e-5)
    check(fit$objective, oracle$objective, 1e-8)
    check(fit$omega, variance)
    modes <- vapply(contributions, function(term) {
      uniroot(function(z) term(fit$theta + z)$first - z / variance,
              c(-3, 3), tol = 1e-12)$root
    }, numeric(1))
    check(fit$eta, modes, 1e-5)
    list(score = score, fit = fit)
  }

  records <- list()
  families <- list(HMM = hmm, TTE = tte)
  for (policy in c("nonmem_compatibility", "liber_optimized")) {
    for (family in names(families)) {
      id <- paste(family, policy, sep = "/")
      message("Checking ", id)
      fixture <- families[[family]](policy)
      score <- LibeRation::nm_objective(fixture$model, fixture$data,
                                        gradient = TRUE, hessian = TRUE)
      stopifnot(identical(dim(score$hessian), c(1L, 1L)))
      check(score$value, fixture$expected[1L])
      check(score$gradient, fixture$expected[2L])
      check(score$hessian, fixture$expected[3L])
      fit <- LibeRation::nm_est(
        fixture$model, fixture$data, method = "LAPLACE", numerical_mode = policy,
        maxit = 20L, tolerance = 1e-9, n_cores = 1L, collect_output = FALSE
      )
      stopifnot(inherits(fit, "nm_fit"), identical(fit$numerical_mode, policy),
                isTRUE(fit$convergence == 0L),
                isTRUE(fit$diagnostics$optimizer$gradient_fallbacks == 0L))
      check(fit$theta, fixture$optimum, 1e-5)
      check(fit$objective, fixture$expected[4L], 1e-8)
      message(sprintf("Reference checks passed for %s, theta=%.12g, objective=%.12g",
                      id, fit$theta, fit$objective))
      records[[id]] <- lapply(list(score = score, decoded = fixture$decoded, fit = fit),
                              .liber_extended_encode)
      mixed_id <- paste0("mixed/", id)
      message("Checking ", mixed_id)
      random <- mixed(family, fixture, policy)
      records[[mixed_id]] <- lapply(random, .liber_extended_encode)
      message("Reference checks passed for ", mixed_id)
    }
  }
  stopifnot(identical(build, .liber_extended_provenance(lib, label)))
  list(build = build, records = records)
}

main <- function(args) {
  usage <- paste("Rscript --vanilla tools/diagnostics/outcome-families.R",
                 "--baseline-library=<library> --candidate-library=<library>",
                 "--output=<new-directory>")
  if (identical(args, "--help")) return(cat(usage, "\n"))
  keys <- sub("^--([^=]+)=.*$", "\\1", args)
  if (any(!grepl("^--[^=]+=.+$", args)) || anyDuplicated(keys) ||
      !setequal(keys, c("baseline-library", "candidate-library", "output"))) {
    stop(usage, call. = FALSE)
  }
  opts <- setNames(sub("^--[^=]+=", "", args), keys)
  libs <- normalizePath(opts[c("baseline-library", "candidate-library")], mustWork = TRUE)
  if (anyDuplicated(if (.Platform$OS.type == "windows") tolower(libs) else libs)) {
    stop("Supply two distinct isolated libraries.")
  }
  output <- opts[["output"]]
  if (!dir.create(output, showWarnings = FALSE)) stop("Supply a new writable directory.")
  source("tools/refactor-extended-validation.R", local = TRUE)
  capture <- function(lib, label) {
    out <- function(suffix) file.path(output, paste0(label, suffix))
    result <- callr::r(
      capture_outcomes, args = list(lib, label), timeout = 60,
      libpath = unique(c(lib, .libPaths())), user_profile = FALSE, system_profile = FALSE,
      stdout = out(".stdout.log"), stderr = out(".stderr.log")
    )
    saveRDS(result, out(".rds"))
    result
  }
  baseline <- capture(libs[[1L]], "baseline")
  candidate <- capture(libs[[2L]], "candidate")
  stopifnot(identical(baseline$build$environment, candidate$build$environment),
            identical(names(baseline$records), names(candidate$records)),
            length(baseline$records) == 8L)
  differences <- vapply(names(baseline$records), function(id) {
    .liber_extended_first_difference(baseline$records[[id]], candidate$records[[id]])
  }, character(1))
  print(data.frame(case = names(differences), matched = !nzchar(differences),
                   difference = differences), row.names = FALSE)
  if (any(nzchar(differences))) stop("Outcome-family results changed across builds.")
}

if (sys.nframe() == 0L) main(commandArgs(TRUE))
