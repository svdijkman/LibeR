# Finite Gaussian quadrature design: tensor/Smolyak nodes and integration
# measure. Proposal adaptation and estimator schedules are separate consumers.

.nm_gq_tensor_fits <- function(order, dimension, max_points) {
  points <- 1
  for (axis in seq_len(dimension)) {
    if (points > max_points / order) return(FALSE)
    points <- points * order
  }
  TRUE
}

.nm_gq_design <- function(context, order = 5L, max_points = 100000L,
                          grid = c("auto", "tensor", "smolyak"), level = 3L) {
  order <- as.integer(order)
  level <- as.integer(level)
  max_points <- as.integer(max_points)
  if (!length(grid)) .nm_stop("`gq_grid` must contain one grid strategy.")
  grid <- tolower(as.character(grid[[1L]] %||% "auto"))
  if (length(grid) != 1L || is.na(grid)) {
    .nm_stop("`gq_grid` must contain one grid strategy.")
  }
  if (identical(grid, "sparse")) grid <- "smolyak"
  if (!grid %in% c("auto", "tensor", "smolyak")) {
    .nm_stop("`gq_grid` must be one of auto, tensor, or smolyak.")
  }
  requested_grid <- grid
  if (grid == "auto") {
    tensor_fits <- .nm_gq_tensor_fits(order, context$n_eta, max_points)
    grid <- if (tensor_fits && (context$n_eta <= 3L || order == 1L)) {
      "tensor"
    } else "smolyak"
  }
  rule <- if (grid == "tensor") {
    LibeRtAD::ad_gauss_hermite(
      order = order, dimension = context$n_eta, max_points = max_points
    )
  } else {
    LibeRtAD::ad_smolyak_gauss_hermite(
      level = level, dimension = context$n_eta, max_points = max_points
    )
  }
  nodes <- rule$nodes
  attr(nodes, "log_measure") <- as.numeric(
    rule$log_abs_weights %||% rule$log_weights
  )
  attr(nodes, "measure_sign") <- as.numeric(rule$signs %||% sign(rule$weights))
  attr(nodes, "quadrature_method") <- paste0(grid, "-gauss-hermite")
  list(
    normals = rep(list(nodes), context$n_subjects),
    method = paste0(grid, "-gauss-hermite"),
    actual_samples = as.integer(rule$points),
    candidate_points = as.integer(rule$candidate_points %||% rule$points),
    quadrature_order = if (grid == "tensor") as.integer(rule$order) else NA_integer_,
    quadrature_level = if (grid == "smolyak") as.integer(rule$level) else NA_integer_,
    requested_grid = requested_grid,
    resolved_grid = grid,
    negative_weights = as.integer(rule$negative_weights %||% 0L),
    max_points = max_points
  )
}
