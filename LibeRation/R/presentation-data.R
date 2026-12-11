# Pure fit/row projections shared by UI, report evidence and comparisons.
.liber_payload_rows <- function(data, limit = Inf) {
  data <- as.data.frame(data %||% data.frame(), stringsAsFactors = FALSE)
  if (!nrow(data)) return(list())
  if (is.finite(limit)) data <- utils::head(data, as.integer(limit))
  unname(lapply(seq_len(nrow(data)), function(i) {
    row <- as.list(data[i, , drop = FALSE])
    lapply(row, function(value) {
      if (!length(value) || (length(value) == 1L && is.na(value))) NULL else unname(value)
    })
  }))
}

.liber_fit_parameter_values <- function(fit) {
  values <- c(fit$theta, fit$omega, fit$sigma)
  names(values) <- c(
    .nm_numbered_names("THETA", length(fit$theta)),
    .nm_numbered_names("OMEGA", length(fit$omega)),
    .nm_numbered_names("SIGMA", length(fit$sigma))
  )
  values
}
