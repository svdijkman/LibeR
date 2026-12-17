#' Build the authenticated LibeRties HTTP API
#'
#' The API accepts only the typed JSON wire contract. It does not expose an RDS
#' deserializer or an endpoint capable of evaluating submitted R code.
#'
#' @param server A [LibeRServer] instance.
#' @param policy HTTP security and rate-limit policy.
#' @return A configured Plumber router.
#' @export
ls_api <- function(server = ls_server(), policy = ls_security_policy()) {
  if (!inherits(server, "LibeRServer")) .ls_stop("`server` must be a LibeRServer.")
  if (!inherits(policy, "liberties_security_policy")) {
    .ls_stop("`policy` must be created by ls_security_policy().")
  }
  serializer <- plumber::serializer_unboxed_json(digits = 17, null = "null")
  api <- plumber::pr()
  request_policy <- .ls_http_request_policy(policy)
  api <- plumber::pr_set_error(api, function(req, res, err) .ls_api_error(res, err))
  api <- plumber::pr_filter(api, "security_headers", function(req, res) {
    res$setHeader("Cache-Control", "no-store")
    res$setHeader("X-Content-Type-Options", "nosniff")
    res$setHeader("X-Frame-Options", "DENY")
    res$setHeader("Referrer-Policy", "no-referrer")
    res$setHeader("Content-Security-Policy", "default-src 'none'; frame-ancestors 'none'")
    if (isTRUE(policy$production)) {
      res$setHeader("Strict-Transport-Security", "max-age=31536000; includeSubDomains")
    }
    plumber::forward()
  })
  api <- plumber::pr_filter(api, "rate_limit", function(req, res) {
    rate <- request_policy$rate(req)
    state <- rate$state
    bucket <- rate$bucket
    res$setHeader("X-RateLimit-Limit", as.character(policy$requests_per_minute))
    res$setHeader("X-RateLimit-Remaining", as.character(state$remaining))
    res$setHeader("X-RateLimit-Reset", as.character((bucket + 1) * 60))
    if (!state$allowed) {
      res$status <- 429L
      res$setHeader("Retry-After", as.character(max(1L, ceiling((bucket + 1) * 60 - as.numeric(Sys.time())))))
      return(list(error = "Request rate limit exceeded."))
    }
    plumber::forward()
  })
  api <- plumber::pr_get(api, "/v1/health", function() {
    list(status = "ok", contract = "liber.job.wire/2", result_contract = "liber.result.wire/2",
         time = .ls_now())
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/auth", function(req) {
    auth <- server$authenticate(.ls_bearer_token(req))
    list(username = auth$username, limits = auth$limits)
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/capabilities", function(req) {
    server$authenticate(.ls_bearer_token(req), "jobs:read")
    ls_queue_capabilities()
  }, serializer = serializer)
  api <- plumber::pr_post(api, "/v1/jobs", function(req) {
    token <- .ls_bearer_token(req)
    auth <- server$authenticate(token, "jobs:write")
    job <- ls_job_decode(req$postBody %||% "", auth$limits$max_payload_mb * 1024^2)
    key <- .ls_request_header(req, "Idempotency-Key")
    id <- server$submit(
      token, job, idempotency_key = if (nzchar(key)) key else NULL
    )
    response <- list(
      id = unname(as.character(id)), status = attr(id, "job_status", exact = TRUE) %||% "queued",
      idempotent_replay = isTRUE(attr(id, "idempotent_replay", exact = TRUE))
    )
    response$scheduler_state <- attr(id, "scheduler_state", exact = TRUE)
    response
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/jobs", function(req) {
    token <- .ls_bearer_token(req)
    server$poll(token)
    list(jobs = .ls_api_jobs(server$list(token)))
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/jobs/<id>", function(req, id) {
    token <- .ls_bearer_token(req)
    server$poll(token)
    server$status(token, id)
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/jobs/<id>/result", function(req, id) {
    ls_result_to_wire(server$result(.ls_bearer_token(req), id))
  }, serializer = serializer)
  api <- plumber::pr_get(api, "/v1/jobs/<id>/logs", function(req, id,
                                                               stream = "stdout") {
    lines <- server$logs(.ls_bearer_token(req), id, stream = stream)
    list(lines = .ls_redact_logs(
      lines, max_lines = policy$max_log_lines, max_bytes = policy$max_log_bytes
    ))
  }, serializer = serializer)
  api <- plumber::pr_delete(api, "/v1/jobs/<id>", function(req, id) {
    list(cancelled = server$cancel(.ls_bearer_token(req), id))
  }, serializer = serializer)
  api
}

#' Run the LibeRties HTTP service
#'
#' Bind to loopback by default and place a TLS reverse proxy in front of this
#' service for remote deployment.
#'
#' @param root Persistent server root.
#' @param host Listen address.
#' @param port TCP port.
#' @param max_workers_per_user Host-level per-user worker ceiling.
#' @param quiet Suppress Plumber startup messages.
#' @param production Enforce production preflight. Defaults to `TRUE` for a
#'   non-loopback host.
#' @param behind_tls_proxy Confirm that HTTPS is terminated by a maintained
#'   reverse proxy.
#' @param policy Optional security policy.
#' @param isolation_probe Deployment-integrated isolation verifier passed to
#'   [ls_server_preflight()].
#' @param executor Worker executor. Production defaults to
#'   [ls_systemd_executor()]; [ls_slurm_executor()] and
#'   [ls_grid_engine_executor()] are supported when the API runs on a scheduler
#'   submission host. Trusted loopback development defaults to subprocesses.
#' @export
ls_run_api <- function(root = .ls_default_root(), host = "127.0.0.1", port = 8000L,
                       max_workers_per_user = 2L, quiet = FALSE,
                       production = !.ls_loopback(host), behind_tls_proxy = FALSE,
                       policy = ls_security_policy(production = production),
                       isolation_probe = NULL,
                       executor = if (isTRUE(production)) ls_systemd_executor() else NULL) {
  executor <- .ls_executor(executor)
  if (isTRUE(production) && identical(executor$type, "subprocess")) {
    .ls_stop(
      paste(
        "Production ls_run_api() requires systemd or a scheduler executor",
        "with independently attested OS isolation."
      )
    )
  }
  if (executor$type %in% c("slurm", "grid_engine")) {
    scheduler <- .ls_scheduler_preflight(executor)
    if (length(scheduler$issues)) {
      .ls_stop(paste(scheduler$issues, collapse = " "))
    }
  }
  ls_server_preflight(
    root, host, behind_tls_proxy, policy, strict = isTRUE(production),
    isolation_probe = isolation_probe, executor = executor
  )
  api <- ls_api(ls_server(
    root, max_workers_per_user, executor = executor
  ), policy = policy)
  api$run(host = host, port = as.integer(port), swagger = FALSE, quiet = quiet)
}
