# Provider/cache coordination for one evidence investigation stage.
# The chat and artifact ports permit deterministic, offline contract tests.
.library_investigation_stage <- function(stage, messages, schema, cfg, role, bundle,
                                         cache = TRUE, force = FALSE,
                                         chat = library_llm_chat,
                                         artifacts = .library_stage_artifacts(bundle, stage)) {
  endpoint <- .library_llm_role(cfg, role)
  fingerprint <- digest::digest(list(
    source_sha256 = bundle$source$sha256 %||% "",
    prompt_version = LIBRARY_PROMPT_VERSION,
    stage = stage, provider = endpoint$provider, model = endpoint$model,
    instruction_override = cfg$llm[[role]]$instruction %||% "",
    messages = messages, schema = schema
  ), algo = "sha256", serialize = TRUE)
  path <- artifacts$path()
  if (isTRUE(cache) && !isTRUE(force) && artifacts$exists()) {
    saved <- tryCatch(artifacts$read(), error = function(e) NULL)
    valid <- !is.null(saved) && identical(saved$fingerprint %||% "", fingerprint) &&
      is.list(saved$result) && isTRUE(tryCatch({
        .library_validate_structured_value(saved$result, schema); TRUE
      }, error = function(e) FALSE))
    if (valid) {
      audit <- saved$audit %||% list()
      audit$cached <- TRUE
      audit$cache_path <- normalizePath(path, winslash = "/", mustWork = TRUE)
      return(list(value = saved$result, audit = audit, cached = TRUE, path = path))
    }
  }
  stage_started <- proc.time()[["elapsed"]]
  structured <- .library_structured_chat(
    messages, cfg, role = role, schema = schema, sensitive = TRUE, chat = chat
  )
  stage_elapsed <- unname(proc.time()[["elapsed"]] - stage_started)
  failure_path <- sub("[.]json$", ".failure.json", path)
  if (!isTRUE(structured$ok)) {
    artifacts$failure(list(
      schema_version = LIBRARY_SCHEMA_VERSION,
      prompt_version = LIBRARY_PROMPT_VERSION,
      fingerprint = fingerprint, stage = stage,
      failed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
      elapsed_seconds = stage_elapsed,
      error = structured$error, attempts = structured$attempts %||% list()
    ))
    stop("Investigation stage `", stage, "` failed: ", structured$error,
         " Failure audit: ", normalizePath(failure_path, winslash = "/", mustWork = TRUE),
         call. = FALSE)
  }
  response <- structured$response %||% list()
  audit <- unclass(response)
  audit$response_elapsed_seconds <- audit$elapsed_seconds %||% NULL
  audit$elapsed_seconds <- stage_elapsed
  audit$stage <- stage
  audit$role <- role
  audit$provider <- response$provider %||% endpoint$provider
  audit$model <- response$model %||% endpoint$model
  audit$prompt_version <- LIBRARY_PROMPT_VERSION
  audit$prompt_md5 <- .library_text_fingerprint(.library_messages_text(messages))
  audit$retry_count <- structured$retry_count %||% 0L
  audit$attempts <- structured$attempts %||% list()
  audit$source_sha256 <- bundle$source$sha256 %||% ""
  audit$cached <- FALSE
  envelope <- list(
    schema_version = LIBRARY_SCHEMA_VERSION,
    prompt_version = LIBRARY_PROMPT_VERSION,
    fingerprint = fingerprint, stage = stage,
    completed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
    result = structured$value, audit = audit
  )
  artifacts$write(envelope)
  artifacts$clear_failure()
  audit$cache_path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  list(value = structured$value, audit = audit, cached = FALSE, path = path)
}
