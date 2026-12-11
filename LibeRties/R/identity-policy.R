.ls_default_limits <- function() {
  list(
    max_concurrent_jobs = 2L,
    max_queued_jobs = 20L,
    max_payload_mb = 100,
    max_result_mb = 500,
    max_storage_mb = 5120,
    max_runtime_seconds = 86400,
    max_cpu_seconds = 86400,
    max_memory_mb = 4096
  )
}

.ls_limits <- function(limits = list(), base = .ls_default_limits()) {
  if (!is.list(limits) || (length(limits) && is.null(names(limits)))) {
    .ls_stop("`limits` must be a named list.")
  }
  unknown <- setdiff(names(limits), names(base))
  if (length(unknown)) .ls_stop("Unknown user limit(s): ", paste(unknown, collapse = ", "), ".")
  result <- utils::modifyList(base, limits)
  result$max_concurrent_jobs <- as.integer(result$max_concurrent_jobs)
  result$max_queued_jobs <- as.integer(result$max_queued_jobs)
  for (name in c("max_payload_mb", "max_result_mb", "max_storage_mb",
                 "max_runtime_seconds", "max_cpu_seconds", "max_memory_mb")) {
    result[[name]] <- as.numeric(result[[name]])
  }
  values <- unlist(result, use.names = FALSE)
  if (any(lengths(result) != 1L) || anyNA(values) || any(!is.finite(values)) || any(values <= 0)) {
    .ls_stop("All user limits must be finite positive scalar values.")
  }
  result
}

.ls_token <- function() {
  paste0("lr_", format(Sys.time(), "%Y%m%d", tz = "UTC"), "_", .ls_random_hex(32L))
}

.ls_person_name <- function(value, what) {
  value <- trimws(as.character(value %||% ""))
  if (length(value) != 1L || is.na(value) || nchar(value, type = "chars") > 128L ||
      grepl("[\r\n\t]", value)) {
    .ls_stop("`", what, "` must be one line containing at most 128 characters.")
  }
  value
}

.ls_scopes <- function(scopes = c("jobs:read", "jobs:write")) {
  allowed <- c("jobs:read", "jobs:write")
  scopes <- unique(trimws(as.character(scopes)))
  if (!length(scopes) || anyNA(scopes) || length(setdiff(scopes, allowed))) {
    .ls_stop("`scopes` must contain jobs:read and/or jobs:write.")
  }
  scopes
}

.ls_parse_time <- function(value) {
  if (inherits(value, "POSIXt")) return(as.POSIXct(value, tz = "UTC"))
  text <- as.character(value)
  parsed <- suppressWarnings(as.POSIXct(
    text, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"
  ))
  if (is.na(parsed)) parsed <- suppressWarnings(as.POSIXct(text, tz = "UTC"))
  parsed
}

.ls_expiry <- function(expires = NULL) {
  if (is.null(expires) || identical(expires, "")) return("")
  value <- .ls_parse_time(expires)
  if (length(value) != 1L || is.na(value) || value <= Sys.time()) {
    .ls_stop("`expires` must be a future date-time or NULL.")
  }
  format(value, "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
}

.ls_token_hash <- function(token) {
  token <- as.character(token)
  if (length(token) != 1L || is.na(token)) return("")
  unname(paste0(openssl::sha256(charToRaw(enc2utf8(token)))))
}

.ls_constant_time_equal <- function(left, right) {
  left <- charToRaw(as.character(left %||% ""))
  right <- charToRaw(as.character(right %||% ""))
  if (length(left) != length(right)) return(FALSE)
  difference <- 0L
  for (i in seq_along(left)) {
    difference <- bitwOr(difference, bitwXor(as.integer(left[[i]]), as.integer(right[[i]])))
  }
  identical(difference, 0L)
}

.ls_authorize <- function(root, token, scope = NULL) {
  supplied <- .ls_token_hash(token)
  if (!nzchar(supplied)) .ls_stop("Unauthorized: missing API token.")
  .ls_authorization_decision(.ls_identity_repository(root)$read(), supplied, scope)
}

# Pure authorization over an immutable registry snapshot. The caller hashes the
# supplied secret before repository access; the clock is consulted only for expiry.
.ls_authorization_decision <- function(users, supplied, scope = NULL, now = Sys.time) {
  match <- NULL
  for (username in names(users)) {
    if (.ls_constant_time_equal(users[[username]]$token_hash, supplied)) match <- username
  }
  if (is.null(match)) .ls_stop("Unauthorized: invalid API token.")
  user <- users[[match]]
  if (!isTRUE(user$enabled)) .ls_stop("Unauthorized: user account is disabled.")
  expires <- as.character(user$expires %||% "")
  expiry_time <- if (nzchar(expires)) .ls_parse_time(expires) else as.POSIXct(NA)
  if (nzchar(expires) && (is.na(expiry_time) || expiry_time <= now())) {
    .ls_stop("Unauthorized: API token has expired.")
  }
  scopes <- .ls_scopes(user$scopes %||% c("jobs:read", "jobs:write"))
  if (!is.null(scope) && !scope %in% scopes) {
    .ls_stop("Unauthorized: token scope is insufficient.")
  }
  list(username = match, limits = .ls_limits(user$limits %||% list()),
       created = user$created, scopes = scopes, expires = expires)
}
