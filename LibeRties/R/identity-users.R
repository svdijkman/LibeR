#' Create a server user and one-time bearer token
#'
#' Only the SHA-256 digest of the cryptographically random 256-bit token is
#' persisted. The returned token is the only copy available to the caller.
#'
#' @param root LibeRties server storage root.
#' @param username Tenant identifier.
#' @param limits Named resource limits.
#' @param enabled Whether the account may authenticate.
#' @param first_name,last_name Optional human-readable user names used by the
#'   administration interface. Authentication continues to use `username`.
#' @param scopes API permissions assigned to the token.
#' @param expires Optional future expiry date-time. `NULL` creates a non-expiring
#'   research token; production preflight reports it.
#' @return User metadata plus the one-time token.
#' @export
ls_user_create <- function(root, username, limits = list(), enabled = TRUE,
                           first_name = "", last_name = "",
                           scopes = c("jobs:read", "jobs:write"), expires = NULL) {
  root <- .ls_ensure_dir(root)
  username <- .ls_safe_component(username, "user id")
  limits <- .ls_limits(limits)
  first_name <- .ls_person_name(first_name, "first_name")
  last_name <- .ls_person_name(last_name, "last_name")
  scopes <- .ls_scopes(scopes)
  expires <- .ls_expiry(expires)
  created <- .ls_identity_repository(root)$transaction(function(read, write) {
    users <- read()
    if (!is.null(users[[username]])) .ls_stop("User already exists: ", username, ".")
    token <- .ls_token()
    users[[username]] <- list(
      token_hash = .ls_token_hash(token), enabled = isTRUE(enabled),
      first_name = first_name, last_name = last_name,
      scopes = scopes, expires = expires,
      limits = limits, created = .ls_now(), token_rotated = .ls_now()
    )
    write(users)
    .ls_ensure_dir(file.path(root, "users", username, "jobs"))
    list(username = username, token = token, enabled = isTRUE(enabled),
         first_name = first_name, last_name = last_name, scopes = scopes,
         expires = expires, limits = limits)
  })
  .ls_audit_append(root, "user_created", username,
                   list(scopes = scopes, expires = expires, enabled = isTRUE(enabled)))
  created
}

#' List server users without credential material
#' @param root LibeRties server storage root.
#' @export
ls_user_list <- function(root) {
  users <- .ls_identity_repository(.ls_ensure_dir(root))$read()
  if (!length(users)) {
    return(data.frame(
      username = character(), first_name = character(), last_name = character(),
      enabled = logical(), created = character(), scopes = character(), expires = character(),
      max_concurrent_jobs = integer(), max_queued_jobs = integer(),
      max_payload_mb = numeric(), max_result_mb = numeric(), max_storage_mb = numeric(),
      max_runtime_seconds = numeric(), max_cpu_seconds = numeric(),
      max_memory_mb = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, lapply(names(users), function(username) {
    limits <- .ls_limits(users[[username]]$limits %||% list())
    data.frame(
      username = username,
      first_name = as.character(users[[username]]$first_name %||% ""),
      last_name = as.character(users[[username]]$last_name %||% ""),
      enabled = isTRUE(users[[username]]$enabled),
      created = users[[username]]$created,
      scopes = paste(.ls_scopes(users[[username]]$scopes %||%
                                c("jobs:read", "jobs:write")), collapse = ","),
      expires = as.character(users[[username]]$expires %||% ""),
      max_concurrent_jobs = limits$max_concurrent_jobs,
      max_queued_jobs = limits$max_queued_jobs,
      max_payload_mb = limits$max_payload_mb,
      max_result_mb = limits$max_result_mb,
      max_storage_mb = limits$max_storage_mb,
      max_runtime_seconds = limits$max_runtime_seconds,
      max_cpu_seconds = limits$max_cpu_seconds,
      max_memory_mb = limits$max_memory_mb,
      stringsAsFactors = FALSE
    )
  }))
}

#' Rotate a server user's bearer token
#' @param root LibeRties server storage root.
#' @param username Tenant identifier.
#' @param expires Optional replacement expiry date-time; `NULL` retains the
#'   current expiry.
#' @return New one-time bearer token.
#' @export
ls_user_rotate_token <- function(root, username, expires = NULL) {
  root <- .ls_ensure_dir(root)
  username <- .ls_safe_component(username, "user id")
  token <- .ls_identity_repository(root)$transaction(function(read, write) {
    users <- read()
    if (is.null(users[[username]])) .ls_stop("Unknown user: ", username, ".")
    token <- .ls_token()
    users[[username]]$token_hash <- .ls_token_hash(token)
    users[[username]]$token_rotated <- .ls_now()
    if (!is.null(expires)) users[[username]]$expires <- .ls_expiry(expires)
    write(users)
    token
  })
  .ls_audit_append(root, "token_rotated", username,
                   list(expires = as.character(expires %||% "unchanged")))
  token
}

#' Update server-user status and resource limits
#' @param root LibeRties server storage root.
#' @param username Tenant identifier.
#' @param enabled Optional account state.
#' @param limits Optional named limit overrides.
#' @param first_name,last_name Optional human-readable names. Pass an empty
#'   string to clear a value and `NULL` to leave it unchanged.
#' @param scopes,expires Optional token permissions and expiry.
#' @export
ls_user_update <- function(root, username, enabled = NULL, limits = NULL,
                           first_name = NULL, last_name = NULL,
                           scopes = NULL, expires = NULL) {
  root <- .ls_ensure_dir(root)
  username <- .ls_safe_component(username, "user id")
  .ls_identity_repository(root)$transaction(function(read, write) {
    users <- read()
    user <- users[[username]]
    if (is.null(user)) .ls_stop("Unknown user: ", username, ".")
    if (!is.null(enabled)) user$enabled <- isTRUE(enabled)
    if (!is.null(limits)) user$limits <- .ls_limits(limits, .ls_limits(user$limits))
    if (!is.null(first_name)) user$first_name <- .ls_person_name(first_name, "first_name")
    if (!is.null(last_name)) user$last_name <- .ls_person_name(last_name, "last_name")
    if (!is.null(scopes)) user$scopes <- .ls_scopes(scopes)
    if (!is.null(expires)) user$expires <- .ls_expiry(expires)
    users[[username]] <- user
    write(users)
    invisible(TRUE)
  })
  .ls_audit_append(root, "user_updated", username,
                   list(enabled = enabled, scopes = scopes, expires = expires))
  invisible(TRUE)
}

#' Delete a server user
#'
#' Active jobs must be cancelled or allowed to finish first. Job storage is
#' retained unless `remove_jobs = TRUE` is explicitly requested.
#'
#' @param root LibeRties server storage root.
#' @param username Tenant identifier.
#' @param remove_jobs Remove completed/cancelled/failed job storage as well.
#' @return `TRUE`, invisibly.
#' @export
ls_user_delete <- function(root, username, remove_jobs = FALSE) {
  root <- .ls_ensure_dir(root)
  username <- .ls_safe_component(username, "user id")
  deleted <- .ls_identity_repository(root)$transaction(function(read, write) {
    users <- read()
    if (is.null(users[[username]])) .ls_stop("Unknown user: ", username, ".")
    limits <- .ls_limits(users[[username]]$limits %||% list())
    queue <- LibeRQueue$new(root, username, max_workers = 1L, limits = limits)
    jobs <- queue$list()
    if (nrow(jobs) && any(!jobs$status %in% c("completed", "failed", "cancelled"))) {
      .ls_stop("User has active jobs; cancel them or wait for completion before deletion.")
    }
    user_path <- file.path(root, "users", username)
    if (dir.exists(user_path) && !isTRUE(remove_jobs)) {
      files <- list.files(user_path, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      if (length(files)) .ls_stop("User has retained job storage; set `remove_jobs = TRUE` to delete it.")
    }
    if (dir.exists(user_path) && isTRUE(remove_jobs)) {
      status <- unlink(user_path, recursive = TRUE, force = TRUE)
      if (!identical(status, 0L) || dir.exists(user_path)) {
        .ls_stop("Unable to remove storage for user ", username, ".")
      }
    }
    users[[username]] <- NULL
    write(users)
    invisible(TRUE)
  })
  .ls_audit_append(root, "user_deleted", username, list(remove_jobs = isTRUE(remove_jobs)))
  deleted
}
