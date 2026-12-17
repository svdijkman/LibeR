#' Draw multivariate normal random effects
#'
#' Draws each row using R's current normal generator and the symmetric
#' eigendecomposition of the covariance matrix. Use `set.seed()` before
#' calling to reproduce a sequence in the same numerical environment.
#'
#' @param mean Finite numeric vector of ETA means.
#' @param covariance Finite square numeric matrix with one row per ETA.
#'   The sampler uses the average of this matrix and its transpose. Singular
#'   matrices are allowed. Negative eigenvalues within the square root of
#'   machine epsilon times the larger of one and the largest absolute
#'   eigenvalue are clipped to zero. More negative values raise an error.
#' @param draws Positive integer number of independent draws.
#' @return A numeric matrix with one row per draw and one column per ETA.
#'   An empty mean and a zero-by-zero matrix consume no random numbers.
#' @examples
#' set.seed(123)
#' nm_eta_draws(c(0, 0), diag(c(0.09, 0.04)), 3L)
#' @export
nm_eta_draws <- function(mean, covariance, draws) {
  if (!is.numeric(draws) || !is.null(dim(draws)) || length(draws) != 1L ||
      !is.finite(draws) || draws < 1 || draws > .Machine$integer.max ||
      draws != floor(draws)) {
    .nm_stop("The number of draws must be a positive integer.")
  }
  if (!is.numeric(mean) || !is.null(dim(mean)) || any(!is.finite(mean))) {
    .nm_stop("ETA mean must be a finite numeric vector.")
  }
  if (!is.numeric(covariance) || !is.matrix(covariance) ||
      !identical(dim(covariance), c(length(mean), length(mean))) ||
      any(!is.finite(covariance))) {
    .nm_stop("ETA covariance must be a finite square matrix matching the ETA mean.")
  }
  draws <- as.integer(draws)
  if (!length(mean)) return(matrix(numeric(), draws, 0L))
  .liberation_mvn_draws(as.numeric(mean), covariance, draws)
}
