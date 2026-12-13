# Importance sampling designs and covariance draw pools. Seed use, random/QMC
# sequence order, and design reuse remain unchanged by estimator orchestration.

.nm_radical_inverse <- function(index, base) {
  index <- as.integer(index)
  result <- numeric(length(index))
  factor <- 1 / base
  while (any(index > 0L)) {
    result <- result + factor * (index %% base)
    index <- index %/% base
    factor <- factor / base
  }
  result
}

.nm_imp_rqmc_uniform <- function(draws, dimension, offset = 0L) {
  if (!dimension) return(matrix(numeric(), draws, 0L))
  primes <- c(
    2L, 3L, 5L, 7L, 11L, 13L, 17L, 19L, 23L, 29L, 31L, 37L,
    41L, 43L, 47L, 53L, 59L, 61L, 67L, 71L, 73L, 79L, 83L,
    89L, 97L, 101L, 103L, 107L, 109L, 113L, 127L, 131L
  )
  if (dimension > length(primes)) {
    .nm_stop("Randomized quasi-Monte Carlo IMP currently supports at most ",
             length(primes), " ETA dimensions.")
  }
  sequence <- offset + seq_len(draws)
  result <- vapply(seq_len(dimension), function(axis) {
    (.nm_radical_inverse(sequence, primes[[axis]]) + stats::runif(1L)) %% 1
  }, numeric(draws))
  matrix(pmin(1 - 1e-12, pmax(1e-12, result)), draws, dimension)
}

.nm_imp_normals <- function(context, n_imp, seed,
                            sampling = c("random", "antithetic", "rqmc"),
                            proposal = c("gaussian", "student_t", "defensive"),
                            proposal_df = 7) {
  sampling <- match.arg(sampling)
  proposal <- match.arg(proposal)
  n_imp <- as.integer(n_imp)
  seed <- as.integer(seed)
  if (length(n_imp) == 1L) n_imp <- rep.int(n_imp, context$n_subjects)
  if (length(n_imp) != context$n_subjects || anyNA(n_imp) || any(n_imp < 5L)) {
    .nm_stop("Importance-sampling information requires at least 5 samples.")
  }
  if (length(seed) != 1L || is.na(seed)) .nm_stop("`seed` must be one integer.")
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) previous_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_seed) assign(".Random.seed", previous_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  lapply(seq_len(context$n_subjects), function(subject) {
    draws <- n_imp[[subject]]
    dimension <- context$n_eta
    draw_gaussian <- function(draws) {
      if (sampling == "rqmc") {
        uniforms <- .nm_imp_rqmc_uniform(
          draws, dimension, offset = (subject - 1L) * max(n_imp)
        )
        return(matrix(stats::qnorm(uniforms), draws, dimension))
      }
      if (sampling == "antithetic" && draws > 1L) {
        half <- as.integer(ceiling(draws / 2))
        base <- matrix(stats::rnorm(half * dimension), half, dimension)
        rbind(base, -base)[seq_len(draws), , drop = FALSE]
      } else matrix(stats::rnorm(draws * dimension), draws, dimension)
    }
    draw_student_t <- function(draws) {
      scale <- sqrt((proposal_df - 2) / proposal_df)
      if (sampling == "rqmc") {
        uniforms <- .nm_imp_rqmc_uniform(
          draws, dimension, offset = (subject - 1L) * max(n_imp)
        )
        return(matrix(stats::qt(uniforms, df = proposal_df), draws, dimension) *
                 scale)
      }
      if (sampling == "antithetic" && draws > 1L) {
        half <- as.integer(ceiling(draws / 2))
        base <- matrix(
          stats::rt(half * dimension, df = proposal_df),
          half, dimension
        ) * scale
        rbind(base, -base)[seq_len(draws), , drop = FALSE]
      } else {
        matrix(
          stats::rt(draws * dimension, df = proposal_df),
          draws, dimension
        ) * scale
      }
    }
    if (proposal == "gaussian") {
      z <- draw_gaussian(draws)
    } else if (proposal == "student_t") {
      z <- draw_student_t(draws)
    } else {
      gaussian_draws <- as.integer(ceiling(draws / 2))
      t_draws <- draws - gaussian_draws
      z <- rbind(
        draw_gaussian(gaussian_draws),
        if (t_draws) draw_student_t(t_draws) else
          matrix(numeric(), 0L, dimension)
      )
      # Deterministic-mixture importance sampling must evaluate the same
      # component allocation that was drawn. Odd budgets are not exactly
      # 50:50, so retain the realised Gaussian fraction for the balance
      # heuristic used when constructing the proposal density.
      attr(z, "imp_defensive_gaussian_weight") <- gaussian_draws / draws
    }
    attr(z, "imp_proposal") <- proposal
    attr(z, "imp_proposal_df") <- proposal_df
    attr(z, "imp_sampling") <- sampling
    z
  })
}

.nm_imp_covariance_design <- function(context, samples, seed) {
  samples <- as.integer(samples)
  dimension <- as.integer(context$n_eta)
  if (!dimension) {
    normals <- rep(list(matrix(numeric(), 1L, 0L)), context$n_subjects)
    return(list(
      normals = normals, method = "none", actual_samples = 1L,
      quadrature_order = 0L
    ))
  }
  order <- min(15L, max(3L, as.integer(ceiling(samples^(1 / dimension)))))
  nodes_required <- order^dimension
  use_quadrature <- nodes_required <= max(4L * samples, 1024L)
  if (!use_quadrature) {
    return(list(
      normals = .nm_imp_normals(context, samples, seed),
      method = "random-normal", actual_samples = samples,
      quadrature_order = NA_integer_
    ))
  }
  .nm_gq_design(context, order = order, max_points = nodes_required)
}
