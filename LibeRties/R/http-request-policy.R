.ls_bearer_token <- function(req) {
  authorization <- as.character(req$HTTP_AUTHORIZATION %||% "")
  if (!nzchar(authorization) && !is.null(req$headers)) {
    names <- names(req$headers)
    match <- which(tolower(names %||% character()) == "authorization")
    if (length(match)) authorization <- as.character(req$headers[[match[[1L]]]])
  }
  if (!grepl("^Bearer[[:space:]]+", authorization, ignore.case = TRUE)) {
    .ls_stop("Unauthorized: missing bearer token.")
  }
  trimws(sub("^Bearer[[:space:]]+", "", authorization, ignore.case = TRUE))
}

.ls_api_error <- function(res, error) {
  message <- conditionMessage(error)
  res$status <- if (grepl("^Unauthorized:", message)) 401L else if (
    grepl("^Unknown job id", message)
  ) 404L else if (
    grepl("limit|quota|no completed result| is (queued|running|failed|cancelled)",
          message, ignore.case = TRUE)
  ) 409L else 400L
  list(error = message)
}

.ls_api_jobs <- function(jobs) {
  if (!nrow(jobs)) return(list())
  unname(lapply(seq_len(nrow(jobs)), function(i) as.list(jobs[i, , drop = FALSE])))
}

.ls_request_header <- function(req, name) {
  direct <- req[[paste0("HTTP_", toupper(gsub("-", "_", name, fixed = TRUE)))]]
  if (!is.null(direct) && nzchar(as.character(direct))) return(as.character(direct))
  headers <- req$headers %||% list()
  hit <- which(tolower(names(headers) %||% character()) == tolower(name))
  if (length(hit)) as.character(headers[[hit[[1L]]]]) else ""
}

.ls_request_address <- function(req, policy) {
  peer <- .ls_clean_address(req$REMOTE_ADDR %||% "unknown")
  if (!.ls_trusted_address(peer, policy$trusted_proxies %||% character())) return(peer)
  forwarded <- .ls_request_header(req, "X-Forwarded-For")
  if (!nzchar(forwarded)) return(peer)
  chain <- trimws(strsplit(forwarded, ",", fixed = TRUE)[[1L]])
  chain <- vapply(chain, .ls_clean_address, character(1))
  chain <- chain[nzchar(chain)]
  if (!length(chain)) return(peer)
  for (address in rev(chain)) {
    if (!.ls_trusted_address(address, policy$trusted_proxies)) return(address)
  }
  chain[[1L]]
}

.ls_rate_take <- function(state, key, bucket, limit, max_keys) {
  previous <- attr(state, "bucket", exact = TRUE)
  if (is.null(previous) || !identical(previous, bucket)) {
    existing <- ls(state, all.names = TRUE)
    if (length(existing)) rm(list = existing, envir = state)
    attr(state, "bucket") <- bucket
  }
  effective_key <- key
  if (!exists(effective_key, state, inherits = FALSE)) {
    overflow_exists <- exists("__bounded_overflow__", state, inherits = FALSE)
    if (overflow_exists || length(ls(state, all.names = TRUE)) >= max_keys - 1L) {
      effective_key <- "__bounded_overflow__"
    }
  }
  count <- if (exists(effective_key, state, inherits = FALSE)) {
    get(effective_key, state, inherits = FALSE)
  } else 0L
  count <- as.integer(count) + 1L
  assign(effective_key, count, state)
  list(
    count = count, allowed = count <= limit,
    remaining = max(0L, limit - count), overflow = !identical(effective_key, key)
  )
}

.ls_redact_logs <- function(lines, max_lines = 5000L, max_bytes = 1024^2) {
  lines <- enc2utf8(as.character(lines))
  lines <- gsub("(?i)(authorization[[:space:]]*[:=][[:space:]]*bearer)[[:space:]]+[^[:space:]]+",
                "\\1 [REDACTED]", lines, perl = TRUE)
  lines <- gsub("(?i)(bearer)[[:space:]]+[A-Za-z0-9._~+/-]{12,}",
                "\\1 [REDACTED]", lines, perl = TRUE)
  lines <- gsub("(?i)((api[_ -]?key|password|secret|token)[[:space:]]*[:=][[:space:]]*)[^,;[:space:]]+",
                "\\1[REDACTED]", lines, perl = TRUE)
  lines <- gsub("[A-Z0-9._%+-]+@[A-Z0-9.-]+[.][A-Z]{2,}", "[REDACTED-EMAIL]",
                lines, ignore.case = TRUE, perl = TRUE)
  truncated <- length(lines) > max_lines
  lines <- utils::tail(lines, max_lines)
  sizes <- nchar(lines, type = "bytes") + 1L
  if (sum(sizes) > max_bytes) {
    keep <- rev(cumsum(rev(sizes)) <= max_bytes)
    lines <- lines[keep]
    truncated <- TRUE
  }
  if (truncated) c("[Earlier log content omitted by response limits.]", lines) else lines
}


# Stateful request policy independent of Plumber response objects. Authentication
# remains authoritative in LibeRServer; these buckets only bound request load.
.ls_http_request_policy <- function(policy, clock = Sys.time) {
  rate_state <- new.env(parent = emptyenv())
  list(rate = function(req) {
    credential <- tryCatch(.ls_bearer_token(req), error = function(error) "anonymous")
    client <- .ls_request_address(req, policy)
    key <- if (identical(credential, "anonymous")) {
      paste0("anonymous:", client)
    } else paste0("token:", .ls_token_hash(credential))
    bucket <- floor(as.numeric(clock()) / 60)
    state <- .ls_rate_take(
      rate_state, key, bucket, policy$requests_per_minute,
      policy$max_rate_limit_keys
    )
    list(state = state, bucket = bucket)
  })
}
