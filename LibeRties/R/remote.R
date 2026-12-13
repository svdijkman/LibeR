# HTTP client adapter; wire codecs and authenticated server policy are separate.
.ls_remote_call <- function(remote, method, path, body = NULL, headers = list()) {
  request <- httr2::request(paste0(remote$url, path))
  request <- httr2::req_headers(request, Authorization = paste("Bearer", remote$token))
  if (length(headers)) {
    request <- do.call(httr2::req_headers, c(list(.req = request), headers))
  }
  request <- httr2::req_timeout(request, remote$timeout)
  request <- httr2::req_method(request, method)
  if (!is.null(body)) request <- httr2::req_body_json(request, body, auto_unbox = TRUE)
  request <- httr2::req_error(request, is_error = function(response) FALSE)
  response <- httr2::req_perform(request)
  if (httr2::resp_status(response) >= 400L) {
    error <- tryCatch(
      httr2::resp_body_json(response, simplifyVector = FALSE)$error,
      error = function(e) paste("HTTP", httr2::resp_status(response))
    )
    .ls_stop(as.character(error %||% paste("HTTP", httr2::resp_status(response))))
  }
  httr2::resp_body_json(response, simplifyVector = FALSE)
}

#' LibeRties remote-server client
#'
#' @export
LibeRRemote <- R6::R6Class(
  "LibeRRemote",
  public = list(
    #' @field url Normalized HTTP(S) service base URL.
    url = NULL,
    #' @field token Bearer token used for authenticated requests.
    token = NULL,
    #' @field timeout Per-request timeout in seconds.
    timeout = NULL,

    #' @description
    #' Configure an authenticated remote client.
    #' @param url HTTP(S) service base URL.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param timeout Per-request timeout in seconds.
    #' @return A new `LibeRRemote` object.
    initialize = function(url, token, timeout = 60) {
      self$url <- sub("/+$", "", as.character(url))
      self$token <- as.character(token)
      self$timeout <- as.numeric(timeout)
      if (length(self$url) != 1L || !grepl("^https?://", self$url) ||
          length(self$token) != 1L || !nzchar(self$token) ||
          length(self$timeout) != 1L || !is.finite(self$timeout) || self$timeout <= 0) {
        .ls_stop("Remote URL, token, or timeout is invalid.")
      }
    },

    #' @description
    #' Verify the bearer token and return the authenticated user metadata.
    #' @return Server authentication metadata.
    authenticate = function() .ls_remote_call(self, "GET", "/v1/auth"),

    #' @description
    #' Report the remote worker contracts and locally available execution
    #' engines. Availability is evaluated on the API submission host; scheduler
    #' prologues must make the same engines available on compute nodes.
    #' @return Remote queue capability metadata.
    capabilities = function() .ls_remote_call(self, "GET", "/v1/capabilities"),

    #' @description
    #' Submit a typed, non-executable job payload.
    #' @param job A job created by [ls_job()].
    #' @param idempotency_key Optional retry key scoped to the authenticated
    #'   remote user.
    #' @return The durable remote job identifier.
    submit = function(job, idempotency_key = NULL) {
      key <- .ls_idempotency_key(idempotency_key)
      headers <- if (is.null(key)) list() else
        stats::setNames(list(key), "Idempotency-Key")
      response <- .ls_remote_call(
        self, "POST", "/v1/jobs", ls_job_to_wire(job), headers = headers
      )
      as.character(response$id)
    },

    #' @description
    #' List jobs belonging to the authenticated user.
    #' @return A data frame of remote jobs.
    list = function() {
      jobs <- .ls_remote_call(self, "GET", "/v1/jobs")$jobs
      if (!length(jobs)) return(.ls_empty_jobs())
      result <- do.call(rbind, lapply(jobs, function(x) {
        as.data.frame(lapply(x, unlist, use.names = FALSE), stringsAsFactors = FALSE)
      }))
      rownames(result) <- NULL
      result
    },

    #' @description
    #' Read the status and metadata of one remote job.
    #' @param id Durable remote job identifier.
    #' @return A named metadata list.
    status = function(id) {
      .ls_remote_call(self, "GET", paste0("/v1/jobs/", utils::URLencode(id, reserved = TRUE)))
    },

    #' @description
    #' Download and validate a completed result.
    #' @param id Durable remote job identifier.
    #' @return The reconstructed result object.
    result = function(id) {
      payload <- .ls_remote_call(
        self, "GET", paste0("/v1/jobs/", utils::URLencode(id, reserved = TRUE), "/result")
      )
      ls_result_from_wire(payload)
    },

    #' @description
    #' Download a remote worker log stream.
    #' @param id Durable remote job identifier.
    #' @param stream Standard-output or standard-error stream.
    #' @return A character vector containing log lines.
    logs = function(id, stream = c("stdout", "stderr")) {
      stream <- match.arg(stream)
      payload <- .ls_remote_call(
        self, "GET", paste0("/v1/jobs/", utils::URLencode(id, reserved = TRUE),
                            "/logs?stream=", stream)
      )
      .ls_wire_character(payload$lines)
    },

    #' @description
    #' Request cancellation of a queued or running remote job.
    #' @param id Durable remote job identifier.
    #' @return `TRUE` if the server accepted cancellation.
    cancel = function(id) {
      payload <- .ls_remote_call(
        self, "DELETE", paste0("/v1/jobs/", utils::URLencode(id, reserved = TRUE))
      )
      isTRUE(payload$cancelled)
    }
  )
)

#' Connect to a LibeRties remote server
#' @param url Server base URL.
#' @param token Bearer token issued by [ls_user_create()].
#' @param timeout HTTP timeout in seconds.
#' @return A configured `LibeRRemote` client.
#' @examples
#' remote <- ls_remote("https://liberties.example.org", "replace-with-token")
#' remote$url
#' @export
ls_remote <- function(url, token, timeout = 60) LibeRRemote$new(url, token, timeout)
