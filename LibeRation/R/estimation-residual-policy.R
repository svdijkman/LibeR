# Shared residual scaling and positive-definiteness policy. Keep numerical
# conventions independent from subject-store allocation and estimator schedules.

.nm_residual_variance <- function(model, prediction, sigma, dvid = 1L) {
  type <- model$LIK_CONFIG$error
  if (length(dvid) == 1L && length(prediction) > 1L) {
    dvid <- rep.int(dvid, length(prediction))
  }
  per_response <- if (type %in% c("combined", "power")) 2L else 1L
  offset <- (pmax(as.integer(dvid), 1L) - 1L) * per_response
  offset[offset + per_response > length(sigma)] <- 0L
  s1 <- sigma[offset + 1L]
  square <- function(value) {
    if (identical(model$LIK_CONFIG$sigma_parameterization, "variance")) value else value^2
  }
  variance <- switch(
    type,
    additive = square(s1),
    proportional = square(s1) * prediction^2,
    exponential = square(s1),
    power = square(s1) * pmax(abs(prediction), 1e-12)^(2 * sigma[offset + 2L]),
    combined = square(s1) * prediction^2 + square(sigma[offset + 2L]),
    .nm_stop("A residual likelihood is required for estimation.")
  )
  pmax(variance, 1e-16)
}

.nm_positive_definite <- function(matrix, context = "curvature") {
  matrix <- (matrix + t(matrix)) / 2
  if (!length(matrix)) return(list(matrix = matrix, logdet = 0, jitter = 0))
  eigenvalues <- eigen(matrix, symmetric = TRUE, only.values = TRUE)$values
  largest <- max(abs(eigenvalues), 1)
  repair <- nm_covariance_repair(
    matrix, method = "jitter", tolerance = 1e-9,
    preserve_diagonal = FALSE
  )
  jitter <- repair$diagnostics$diagonal_shift
  if (jitter > largest * 1e-2) {
    .nm_stop(context, " is not sufficiently positive definite.")
  }
  adjusted <- repair$matrix
  determinant <- determinant(adjusted, logarithm = TRUE)
  if (determinant$sign <= 0 || !is.finite(determinant$modulus)) {
    .nm_stop(context, " determinant is not positive and finite.")
  }
  list(matrix = adjusted, logdet = as.numeric(determinant$modulus), jitter = jitter)
}
