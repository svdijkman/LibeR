.liber_report_choose_directory <- function(initial = getwd()) {
  initial <- path.expand(as.character(initial %||% getwd())[[1L]])
  candidate <- initial
  while (!dir.exists(candidate) && !identical(dirname(candidate), candidate)) {
    candidate <- dirname(candidate)
  }
  if (!dir.exists(candidate)) candidate <- getwd()
  selected <- if (.Platform$OS.type == "windows") {
    utils::choose.dir(default = candidate, caption = "Choose report output folder")
  } else if (capabilities("tcltk") && requireNamespace("tcltk", quietly = TRUE)) {
    as.character(tcltk::tk_choose.dir(default = candidate,
                                      caption = "Choose report output folder"))
  } else {
    .nm_stop("A native folder chooser is unavailable; enter the report directory manually.")
  }
  if (!length(selected) || is.na(selected) || !nzchar(selected)) return(NULL)
  normalizePath(selected, winslash = "/", mustWork = TRUE)
}

#' Launch the LibeR React modelling application
#'
#' This is the interactive workbench used to manage model versions, datasets,
#' simulations, estimations, diagnostics, reports, and local or remote jobs.
#'
#' @param model Optional model loaded into the workbench.
#' @param data Optional dataset loaded into the workbench.
#' @param queue Optional `LibeRQueue`; simulation and estimation jobs are
#'   submitted to it. `NULL` creates a persistent local queue under the
#'   workspace when LibeRties is installed. Use `FALSE` for in-process work.
#' @param workspace Workspace object or directory. By default the GUI uses
#'   `C:/Users/<username>/Documents/LibeR/workspace` on Windows and
#'   `~/LibeR/workspace` on Linux and macOS.
#' @param session_workspace Create a separate ephemeral workspace beneath
#'   `workspace` for every browser session. This is intended for hosted
#'   demonstrations where application users must not share project files.
#' @param allow_ollama Whether the loopback-only Ollama backend may be offered.
#'   `NULL` enables it only for a locally bound, non-hosted application.
#'   Remote browser sessions are rejected even when this is `TRUE`. Set this
#'   to `FALSE` for cluster and hosted deployments.
#' @param allow_ssh_tunnel Whether LibeRation may manage a local OpenSSH port
#'   forward for a remote LibeRties connection. `NULL` enables this only for a
#'   locally bound, non-hosted application. Hosted sessions cannot enable it.
#' @param project Optional project id to open when the application starts.
#' @param launch.browser Passed to [shiny::runApp()]. Use `NULL` to return the
#'   Shiny app object without launching it.
#' @param ... Additional arguments passed to [shiny::runApp()].
#' @examples
#' if (interactive()) liber_gui()
#' @export
liber_gui <- function(model = NULL, data = NULL, queue = NULL,
                      workspace = NULL, project = NULL, session_workspace = FALSE,
                      allow_ollama = NULL, allow_ssh_tunnel = NULL,
                      launch.browser = TRUE, ...) {
  dots <- list(...)
  model_input <- model
  data_input <- data
  queue_input <- queue
  workspace_input <- workspace
  project_input <- project
  ollama_runtime_allowed <- .liber_ollama_runtime_allowed(
    allow_ollama = allow_ollama,
    session_workspace = session_workspace,
    host = dots$host %||% getOption("shiny.host", "127.0.0.1")
  )
  ssh_runtime_allowed <- .liber_ssh_runtime_allowed(
    allow_ssh_tunnel = allow_ssh_tunnel,
    session_workspace = session_workspace,
    host = dots$host %||% getOption("shiny.host", "127.0.0.1")
  )
  favicon <- system.file("assets", "favicon.svg", package = "LibeRation")
  favicon_href <- if (nzchar(favicon) && file.exists(favicon)) {
    prefix <- paste0(
      "liberation-assets-",
      gsub("[^A-Za-z0-9_-]", "-", as.character(utils::packageVersion("LibeRation")))
    )
    if (!prefix %in% names(shiny::resourcePaths())) {
      shiny::addResourcePath(prefix, dirname(favicon))
    }
    paste0(prefix, "/favicon.svg")
  } else ""
  widget_directory <- system.file("htmlwidgets", package = "LibeRation")
  ai_worker_href <- ""
  if (nzchar(widget_directory) && dir.exists(widget_directory)) {
    widget_prefix <- paste0(
      "liberation-widget-",
      gsub("[^A-Za-z0-9_-]", "-", as.character(utils::packageVersion("LibeRation")))
    )
    if (!widget_prefix %in% names(shiny::resourcePaths())) {
      shiny::addResourcePath(widget_prefix, widget_directory)
    }
    ai_worker_href <- paste0(widget_prefix, "/liber-ai-worker.js")
  }
  ai_models <- .liber_ai_models()
  allowed_ai_models <- vapply(ai_models, `[[`, character(1), "id")
  ui <- .liber_full_page_ui(
    htmltools::tags$head(
      htmltools::tags$title("LibeRation"),
      htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      htmltools::tags$script(htmltools::HTML(
        "(function(){try{var t=localStorage.getItem('liber.theme');if(t!=='dark'&&t!=='light'){var l=localStorage.getItem('liberationDarkTheme');t=l==='1'?'dark':l==='0'?'light':(matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light');}document.documentElement.setAttribute('data-liber-theme',t);}catch(e){}})();"
      )),
      if (nzchar(favicon_href)) {
        htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = favicon_href)
      }
    ),
    liberWorkbenchOutput("workbench", height = "100vh")
  )

  server <- function(input, output, session) {
    tasks <- .liber_shared_task_registry(session)
    task_signal <- shiny::reactiveVal(0L)
    ollama_allowed <- .liber_ollama_session_allowed(
      session, runtime_allowed = ollama_runtime_allowed
    )
    ssh_tunnel_allowed <- .liber_ssh_session_allowed(
      session, runtime_allowed = ssh_runtime_allowed
    )
    workspace_path <- if (isTRUE(session_workspace)) {
      base <- if (inherits(workspace_input, "nm_workspace")) {
        workspace_input$path
      } else {
        workspace_input %||% file.path(tempdir(), "LibeRation-cloud")
      }
      file.path(base, "sessions", gsub("[^A-Za-z0-9_-]", "-", session$token))
    } else if (inherits(workspace_input, "nm_workspace")) {
      workspace_input$path
    } else {
      workspace_input %||% .liber_default_workspace()
    }
    workspace <- nm_workspace(workspace_path)
    queue <- queue_input
    if (identical(queue, FALSE)) {
      queue <- NULL
    } else if (is.null(queue) && requireNamespace("LibeRties", quietly = TRUE)) {
      queue <- LibeRties::ls_local_queue(
        root = file.path(workspace$path, ".jobs"), user = "local", max_workers = 1L
      )
    }
    client_settings <- .liber_client_settings_read(workspace)
    client_settings$ai$backend <- .liber_ai_backend_setting(
      client_settings$ai$backend, ollama_allowed = ollama_allowed
    )
    ssh_tunnels <- new.env(parent = emptyenv())
    stop_managed_tunnel <- function(id) {
      id <- as.character(id)[[1L]]
      if (!exists(id, envir = ssh_tunnels, inherits = FALSE)) return(invisible(FALSE))
      tunnel <- get(id, envir = ssh_tunnels, inherits = FALSE)
      .liber_ssh_tunnel_stop(tunnel)
      rm(list = id, envir = ssh_tunnels)
      invisible(TRUE)
    }
    start_managed_tunnel <- function(id, config, force = FALSE) {
      if (!isTRUE(ssh_tunnel_allowed)) {
        .nm_stop(
          "Managed SSH tunnels are available only when LibeRation is running ",
          "locally. Use a direct HTTPS connection in hosted deployments."
        )
      }
      id <- as.character(id)[[1L]]
      if (!isTRUE(force) && exists(id, envir = ssh_tunnels, inherits = FALSE)) {
        current <- get(id, envir = ssh_tunnels, inherits = FALSE)
        if (.liber_ssh_tunnel_alive(current)) return(current)
        stop_managed_tunnel(id)
      }
      ssh <- .liber_ssh_tunnel_normalize(config$ssh)
      if (!ssh$local_port) ssh$local_port <- .liber_ssh_random_port()
      tunnel <- .liber_ssh_tunnel_start(ssh)
      assign(id, tunnel, envir = ssh_tunnels)
      tunnel
    }
    session$onSessionEnded(function() {
      for (id in ls(ssh_tunnels, all.names = TRUE)) stop_managed_tunnel(id)
    })
    saved_remote_config <- client_settings$remotes
    requested_queue <- as.character(client_settings$selected_queue %||% "local")[[1L]]
    saved_remote_queues <- list()
    saved_remote_meta <- list()
    if (length(saved_remote_config) && requireNamespace("LibeRties", quietly = TRUE)) {
      for (id in names(saved_remote_config)) {
        config <- saved_remote_config[[id]]
        mode <- as.character(config$connection_mode %||% "direct")[[1L]]
        tunnel_status <- if (identical(mode, "ssh_tunnel")) "Not started" else if (
          identical(mode, "ssh_scheduler")
        ) "SSH on demand" else "Direct"
        url <- as.character(config$url %||% "")[[1L]]
        if (identical(mode, "ssh_tunnel")) {
          ssh <- tryCatch(
            .liber_ssh_tunnel_normalize(config$ssh, check_identity = FALSE),
            error = function(error) NULL
          )
          if (is.null(ssh)) next
          if (!ssh$local_port) ssh$local_port <- .liber_ssh_random_port()
          url <- paste0("http://127.0.0.1:", ssh$local_port)
          if (identical(id, requested_queue) && isTRUE(ssh$auto_start) &&
              isTRUE(ssh_tunnel_allowed)) {
            launched <- tryCatch(
              start_managed_tunnel(id, utils::modifyList(config, list(ssh = ssh))),
              error = identity
            )
            if (inherits(launched, "error")) {
              tunnel_status <- paste("Unavailable:", conditionMessage(launched))
            } else {
              url <- launched$url
              tunnel_status <- "Connected"
            }
          } else if (!isTRUE(ssh_tunnel_allowed)) {
            tunnel_status <- "Unavailable in this hosted session"
          }
        }
        remote <- tryCatch(if (identical(mode, "ssh_scheduler")) {
          if (!isTRUE(ssh_tunnel_allowed)) NULL else
            .liber_direct_scheduler(config$scheduler, timeout = config$timeout %||% 30)
        } else {
          LibeRties::ls_remote(url, config$token, timeout = config$timeout %||% 30)
        }, error = function(error) NULL)
        if (is.null(remote)) next
        saved_remote_queues[[id]] <- remote
        saved_remote_meta[[id]] <- list(
          name = config$name %||% "Remote server", url = remote$url,
          user = config$user %||% "", connection_mode = mode,
          ssh = if (identical(mode, "ssh_tunnel")) config$ssh else if (
            identical(mode, "ssh_scheduler")
          ) config$scheduler$ssh else NULL,
          scheduler = if (identical(mode, "ssh_scheduler")) {
            .liber_direct_scheduler_public_config(config$scheduler)
          } else NULL,
          tunnel_status = tunnel_status
        )
      }
    }
    selected_queue <- requested_queue
    if (!identical(selected_queue, "local") &&
        is.null(saved_remote_queues[[selected_queue]])) {
      selected_queue <- "local"
    }
    if (!identical(selected_queue, "local") && !isTRUE(ssh_tunnel_allowed) &&
        as.character(saved_remote_config[[selected_queue]]$connection_mode %||% "direct") %in%
          c("ssh_tunnel", "ssh_scheduler")) {
      selected_queue <- "local"
    }
    initial_jobs <- if (identical(selected_queue, "local") && !is.null(queue)) {
      tryCatch(
        as.data.frame(queue$list(), stringsAsFactors = FALSE),
        error = function(error) data.frame()
      )
    } else data.frame()
    initial_result <- NULL
    initial_snapshot <- NULL
    initial_run <- NULL
    initial_diagnostics <- list()
    session_model <- model_input
    session_data <- data_input
    if (!is.null(project_input)) {
      records <- nm_project_list(workspace, project_input)
      versions <- records[records$entry_type == "version", , drop = FALSE]
      if (nrow(versions)) {
        opened <- nm_project_load(workspace, project_input, versions$id[[1L]])
        session_model <- session_model %||% opened$model
        session_data <- session_data %||% opened$data
        initial_result <- opened$result
        initial_snapshot <- opened$id
      }
    }
    initial_fit <- if (inherits(initial_result, "nm_fit")) initial_result else NULL
    if (!client_settings$ai$help_model %in% allowed_ai_models) {
      client_settings$ai$help_model <- .liber_ai_default_help_model()
    }
    if (!client_settings$ai$report_model %in%
        c("same_as_help", allowed_ai_models)) {
      client_settings$ai$report_model <- .liber_ai_default_report_model()
    }
    client_settings$ai$model <- client_settings$ai$help_model
    project_repository <- .liber_project_repository(workspace)
    saved_report_design <- project_repository$saved_report
    state <- shiny::reactiveValues(
      model = if (inherits(session_model, "NMEngine")) session_model$model else session_model,
      data = session_data, result = initial_result, fit = initial_fit,
      fit_payload = .liber_gui_fit(initial_fit, include_gof = FALSE),
      hmm_payload = NULL, kalman_payload = NULL,
      diagnostics = initial_diagnostics, report = NULL,
      report_design = saved_report_design(project_input),
      report_ai_context = list(
        available = FALSE, project = "", project_name = "", request_id = "",
        run_ids = character(), message = "Report evidence has not been requested.",
        runs = list()
      ),
      ai_config = client_settings$ai,
      ollama_models = list(),
      ollama_status = list(
        stage = if (ollama_allowed) "idle" else "unavailable",
        message = if (ollama_allowed) {
          "Select Ollama and refresh to discover installed models."
        } else {
          "Ollama is disabled for hosted or remote sessions."
        }
      ),
      ai_context = list(
        available = FALSE, project = "", project_name = "", request_id = "",
        scope = "index", message = "Project result summaries have not been requested.",
        runs = list()
      ),
      diagram_candidate = NULL,
      jobs = initial_jobs, job_log = character(), project = project_input,
      snapshot = initial_snapshot, run = initial_run, selection_revision = 0L,
      queue_id = selected_queue, remote_queues = saved_remote_queues,
      remote_meta = saved_remote_meta, remote_config = saved_remote_config,
      remote_test = list(status = "idle", message = "", nonce = 0),
      ssh_setup = if (isTRUE(ssh_tunnel_allowed)) .liber_ssh_readiness() else list(
        platform = .liber_ssh_platform(), available = FALSE, keys = list(),
        recommended_key = "", agent = list(status = "unavailable", message = ""),
        status = "unavailable", message = "SSH setup is available only in a local session.",
        nonce = 0
      ),
      job_context = client_settings$pending_jobs %||% list(),
      hidden_jobs = character(), selected_job = NULL,
      active_page = "home", comparison_open = FALSE,
      draft_outputs = NULL, data_payload = FALSE, gof_payload = FALSE,
      diagnostic_payload = character(), refreshed = "Queue ready",
      log_level = "info", log_current = "Workbench ready",
      log_history = "Workbench ready"
    )
    poll_backoff <- new.env(parent = emptyenv())
    poll_backoff$until <- 0
    poll_backoff$ready <- FALSE
    active_queue <- function(queue_id = state$queue_id) {
      if (identical(queue_id, "local")) return(queue)
      ensure_remote_connection(queue_id)
    }
    ensure_remote_connection <- function(id = state$queue_id, authenticate = FALSE) {
      id <- as.character(id %||% "local")[[1L]]
      if (identical(id, "local")) return(queue)
      config <- state$remote_config[[id]]
      if (is.null(config)) .nm_stop("Unknown remote execution queue.")
      mode <- as.character(config$connection_mode %||% "direct")[[1L]]
      remote <- state$remote_queues[[id]]
      if (identical(mode, "ssh_tunnel")) {
        tunnel <- if (exists(id, envir = ssh_tunnels, inherits = FALSE)) {
          get(id, envir = ssh_tunnels, inherits = FALSE)
        } else NULL
        if (!.liber_ssh_tunnel_alive(tunnel)) {
          tunnel <- start_managed_tunnel(id, config, force = TRUE)
          remote <- LibeRties::ls_remote(
            tunnel$url, config$token, timeout = config$timeout %||% 30
          )
          queues <- state$remote_queues
          queues[[id]] <- remote
          state$remote_queues <- queues
          metadata <- state$remote_meta
          metadata[[id]]$url <- tunnel$url
          metadata[[id]]$tunnel_status <- "Connected"
          state$remote_meta <- metadata
        }
      }
      if (is.null(remote)) {
        remote <- if (identical(mode, "ssh_scheduler")) {
          if (!isTRUE(ssh_tunnel_allowed)) {
            .nm_stop("Direct SSH scheduler queues are unavailable in this hosted session.")
          }
          .liber_direct_scheduler(config$scheduler, timeout = config$timeout %||% 30)
        } else LibeRties::ls_remote(
          config$url, config$token, timeout = config$timeout %||% 30
        )
        queues <- state$remote_queues
        queues[[id]] <- remote
        state$remote_queues <- queues
      }
      if (isTRUE(authenticate)) remote$authenticate()
      remote
    }
    ssh_event_config <- function(event, check_identity = TRUE) {
      .liber_ssh_tunnel_normalize(list(
        host = event$sshHost, user = event$sshUser, port = event$sshPort,
        remote_host = event$sshRemoteHost,
        remote_port = event$sshRemotePort,
        local_port = event$sshLocalPort,
        proxy_host = if (isTRUE(event$sshUseJump)) event$sshJumpHost else "",
        proxy_user = if (isTRUE(event$sshUseJump)) event$sshJumpUser else "",
        proxy_port = event$sshJumpPort,
        identity_file = event$sshIdentityFile,
        accept_new_host_key = isTRUE(event$sshAcceptNew),
        auto_start = isTRUE(event$sshAutoStart)
      ), check_identity = check_identity)
    }
    scheduler_event_config <- function(event, previous = NULL, check_identity = TRUE) {
      previous_scheduler <- previous$scheduler %||% list()
      storage_key <- as.character(previous_scheduler$storage_key %||% "")[[1L]]
      if (!nzchar(storage_key)) storage_key <- LibeRties::ls_generate_storage_key()
      .liber_direct_scheduler_normalize(list(
        backend = event$schedulerBackend,
        queue_name = event$schedulerQueueName,
        root = event$schedulerRoot,
        remote_rscript = event$schedulerRscript,
        max_workers = event$schedulerMaxWorkers,
        max_cores_per_job = event$schedulerMaxCores,
        max_queued_jobs = event$schedulerMaxQueued,
        max_runtime_seconds = event$schedulerMaxRuntime,
        max_cpu_seconds = event$schedulerMaxCpu,
        max_memory_mb = event$schedulerMaxMemory,
        partition = event$schedulerPartition,
        account = event$schedulerAccount,
        qos = event$schedulerQos,
        constraint = event$schedulerConstraint,
        queue = event$schedulerQueue,
        project = event$schedulerProject,
        parallel_environment = event$schedulerParallelEnvironment,
        memory_resource = event$schedulerMemoryResource,
        runtime_resource = event$schedulerRuntimeResource,
        tmpfs_resource = event$schedulerTmpfsResource,
        memory_per_core = isTRUE(event$schedulerMemoryPerCore),
        tmpfs_mb = event$schedulerTmpfsMb,
        user = "local", storage_key = storage_key,
        ssh = ssh_event_config(event, check_identity = check_identity)
      ), check_identity = check_identity)
    }
    update_ssh_setup <- function(identity_file = "", status = "idle", message = "",
                                 extra = list()) {
      value <- .liber_ssh_readiness(
        identity_file = identity_file, status = status, message = message
      )
      if (length(extra)) value <- utils::modifyList(value, extra)
      state$ssh_setup <- value
      invisible(value)
    }
    remote_event_config <- function(event, previous = NULL) {
      mode <- tolower(trimws(as.character(event$connectionMode %||% "direct")[[1L]]))
      if (!mode %in% c("direct", "ssh_tunnel", "ssh_scheduler")) {
        .nm_stop("Connection mode must be direct, SSH tunnel, or direct SSH scheduler.")
      }
      config <- list(
        name = trimws(as.character(event$name %||% "Remote server")[[1L]]),
        connection_mode = mode,
        timeout = 30
      )
      if (!nzchar(config$name)) config$name <- "Remote server"
      if (identical(mode, "direct")) {
        config$url <- trimws(as.character(event$url %||% "")[[1L]])
        if (!nzchar(config$url)) .nm_stop("Enter the remote LibeRties server URL.")
      } else if (identical(mode, "ssh_tunnel")) {
        if (!isTRUE(ssh_tunnel_allowed)) {
          .nm_stop("Managed SSH tunnels are unavailable in this hosted session.")
        }
        config$ssh <- ssh_event_config(event)
      } else {
        if (!isTRUE(ssh_tunnel_allowed)) {
          .nm_stop("Direct SSH scheduler queues are unavailable in this hosted session.")
        }
        config$scheduler <- scheduler_event_config(event, previous)
      }
      if (!identical(mode, "ssh_scheduler")) {
        token <- as.character(event$token %||% "")[[1L]]
        if (!nzchar(token) && !is.null(previous)) {
          token <- as.character(previous$token %||% "")[[1L]]
        }
        if (!nzchar(token)) .nm_stop("Enter the server bearer token.")
        config$token <- token
      }
      config
    }
    with_ui_remote_timeout <- function(q, background = FALSE, operation) {
      if (!inherits(q, c("LibeRRemote", "LibeRDirectScheduler"))) return(force(operation))
      original <- q$timeout
      on.exit(q$timeout <- original, add = TRUE)
      q$timeout <- min(original, if (inherits(q, "LibeRDirectScheduler")) {
        if (isTRUE(background)) 10 else 30
      } else if (isTRUE(background)) 2 else 5)
      force(operation)
    }
    job_context_key <- function(id, queue_id = state$queue_id) {
      .liber_run_context_key(id, queue_id)
    }
    save_client_settings <- function() {
      persistent_jobs <- lapply(state$job_context, function(context) {
        context$model <- NULL
        context$data <- NULL
        context
      })
      .liber_client_settings_write(
        workspace, selected_queue = state$queue_id,
        remotes = state$remote_config, pending_jobs = persistent_jobs,
        ai = state$ai_config
      )
    }
    submission_service <- .liber_run_submission_service(
      intent_repository = .liber_submission_repository(workspace),
      context_store = list(
        get = function() state$job_context,
        set = function(contexts) state$job_context <- contexts,
        save = save_client_settings
      ),
      notify = function(message, level) append_log(message, level)
    )
    retry_submission_intents <- function(q, queue_id = state$queue_id,
                                         force = FALSE) {
      submission_service$retry(q, queue_id, force = force)
    }
    submit_with_intent <- submission_service$submit
    append_log <- function(message, level = "info") {
      message <- as.character(message)
      line <- paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", message)
      state$log_level <- level
      state$log_current <- message
      state$log_history <- utils::tail(c(state$log_history, line), 500L)
      invisible(NULL)
    }
    # A full render already contains all preceding patches. Keep this counter
    # non-reactive so a patch alone never forces another full render.
    patch_revision <- 0L
    send_workbench_patch <- function(...) {
      patch_revision <<- patch_revision + 1L
      session$sendCustomMessage(
        "liber-workbench-patch",
        c(list(inputId = "liber_workbench", scope = tasks$scope,
               selectionRevision = state$selection_revision,
               patchRevision = patch_revision, queueId = state$queue_id), list(...))
      )
      invisible(NULL)
    }
    send_jobs_patch <- function() {
      jobs <- as.data.frame(
        state$jobs %||% data.frame(), stringsAsFactors = FALSE
      )
      rows <- unname(lapply(seq_len(nrow(jobs)), function(index) {
        as.list(jobs[index, , drop = FALSE])
      }))
      send_workbench_patch(
        jobs = rows,
        job_log = as.character(state$job_log %||% character()),
        server = list(
          refreshed = state$refreshed,
          job_count = nrow(jobs)
        )
      )
    }
    ollama_active <- new.env(parent = emptyenv())
    ollama_active$controllers <- list()
    ollama_active$promises <- list()
    send_ollama_message <- function(type, id, ...) {
      session$sendCustomMessage(
        "liber-ollama-ai",
        c(list(type = type, id = as.character(id)[[1L]]), list(...))
      )
      invisible(NULL)
    }
    finish_ollama_request <- function(id) {
      ollama_active$controllers[[id]] <- NULL
      ollama_active$promises[[id]] <- NULL
      invisible(NULL)
    }
    cancel_ollama_request <- function(id, reason = "Ollama generation cancelled.") {
      controller <- ollama_active$controllers[[id]]
      if (is.null(controller)) return(FALSE)
      try(controller$cancel(reason), silent = TRUE)
      finish_ollama_request(id)
      TRUE
    }
    session$onSessionEnded(function() {
      invisible(lapply(
        names(ollama_active$controllers),
        function(id) cancel_ollama_request(id, "LibeRation session ended.")
      ))
    })
    context_failure <- function(metadata, message) {
      if (!metadata$operation %in% c("ai_context", "report_ai_context")) return()
      context <- list(
        available = FALSE, project = metadata$project %||% "", project_name = "",
        request_id = metadata$request_id %||% "", message = message, error = TRUE,
        runs = list()
      )
      if (identical(metadata$operation, "ai_context")) {
        context$scope <- metadata$scope %||% "index"
        state$ai_context <- context
      } else {
        context$run_ids <- metadata$run_ids %||% character()
        state$report_ai_context <- context
      }
    }
    start_background <- function(operation, arguments, label, metadata = list()) {
      metadata <- c(list(operation = operation,
                         selection_revision = state$selection_revision), metadata)
      # Lazy view requests do not pass through record(). Reuse a duplicate
      # click and handle a busy or unavailable worker without ending Shiny.
      lazy <- operation %in% c("gof", "hmm", "kalman", "ai_context", "report_ai_context")
      if (lazy && .liber_shared_task_active(tasks)) {
        active <- tasks$jobs[[1L]]
        if (identical(metadata, active$metadata)) return(invisible(active$id))
      }
      id <- tryCatch(.liber_shared_task_start(
        tasks, "LibeRation", ".liber_execute_operation",
        args = list(operation = operation, arguments = arguments),
        label = label, metadata = metadata
      ), error = identity)
      if (inherits(id, "error")) {
        if (!lazy) stop(id)
        message <- conditionMessage(id)
        context_failure(metadata, message)
        append_log(message, "warning")
        return(invisible(NULL))
      }
      task_signal(task_signal() + 1L)
      .liber_shared_task_notify(session, "liber_workbench", tasks)
      invisible(id)
    }
    update_fit <- function(fit) {
      state$fit <- if (inherits(fit, "nm_fit")) fit else NULL
      state$gof_payload <- FALSE
      state$hmm_payload <- NULL
      state$kalman_payload <- NULL
      state$fit_payload <- .liber_gui_fit(state$fit, include_gof = FALSE)
      invisible(state$fit)
    }



    reset_lazy_payloads <- function(data = TRUE, diagnostics = TRUE) {
      state$selection_revision <- state$selection_revision + 1L
      state$comparison_open <- FALSE
      if (isTRUE(data)) state$data_payload <- FALSE
      state$gof_payload <- FALSE
      state$hmm_payload <- NULL
      state$kalman_payload <- NULL
      if (isTRUE(diagnostics)) state$diagnostic_payload <- character()
      invisible(NULL)
    }
    invalidate_ai_context <- function() {
      state$ai_context <- list(
        available = FALSE, project = "", project_name = "", request_id = "",
        scope = "index", message = "Project result summaries have not been requested.",
        runs = list()
      )
      invisible(NULL)
    }
    record <- function(success, value, update_result = TRUE) {
      value <- tryCatch(force(value), error = identity)
      if (inherits(value, "liber_gui_background_started")) {
        return(invisible(value))
      }
      if (isTRUE(update_result) || inherits(value, "error")) state$result <- value
      if (inherits(value, "nm_fit")) update_fit(value)
      if (inherits(value, "nm_report") || inherits(value, "nm_report_bundle")) {
        state$report <- value
      }
      if (inherits(value, "error")) {
        append_log(conditionMessage(value), "error")
      } else {
        append_log(success, "info")
      }
      invisible(value)
    }
    ensure_parent_version <- function() selection_service$ensure_parent()
    reconciliation_service <- .liber_run_reconciliation_service(
      run_repository = .liber_run_repository(workspace),
      context_store = list(
        get = function() state$job_context,
        set = function(contexts) state$job_context <- contexts,
        save = save_client_settings
      ),
      notify = function(message, level) append_log(message, level),
      on_import = function(context) {
        if (identical(as.character(context$project), as.character(state$project))) {
          invalidate_ai_context()
        }
      }
    )
    materialize_job_result <- reconciliation_service$materialize
    reconcile_job_results <- function(jobs, q) {
      reconciliation_service$reconcile(jobs, q, state$queue_id)
    }
    refresh_jobs <- function(start = FALSE, background = FALSE) {
      q <- if (!identical(state$queue_id, "local") &&
               identical(
                 as.character(state$remote_config[[state$queue_id]]$connection_mode %||% "direct"),
                 "ssh_tunnel"
               )) {
        ensure_remote_connection(state$queue_id)
      } else active_queue()
      if (!is.null(q)) {
        retry_submission_intents(
          q, state$queue_id, force = !isTRUE(background)
        )
      }
      jobs <- if (is.null(q)) {
        data.frame()
      } else if (inherits(q, "LibeRQueue")) {
        q$poll(start = isTRUE(start))
        q$list()
      } else {
        with_ui_remote_timeout(q, background, q$list())
      }
      jobs <- as.data.frame(jobs %||% data.frame(), stringsAsFactors = FALSE)
      if (nrow(jobs) && length(state$hidden_jobs) && "id" %in% names(jobs)) {
        jobs <- jobs[!jobs$id %in% state$hidden_jobs, , drop = FALSE]
      }
      state$jobs <- jobs
      reconcile_job_results(jobs, q)
      if (!isTRUE(background) && !is.null(state$selected_job) &&
          nzchar(state$selected_job)) {
        selected <- as.character(state$selected_job)
        state$job_log <- tryCatch(
          with_ui_remote_timeout(
            q, FALSE,
            c("--- stdout ---", q$logs(selected, stream = "stdout"),
              "--- stderr ---", q$logs(selected, stream = "stderr"))
          ),
          error = function(error) c("Unable to read worker log:", conditionMessage(error))
        )
      }
      state$refreshed <- paste("Last refreshed", format(Sys.time(), "%H:%M:%S"))
      send_jobs_patch()
      invisible(jobs)
    }
    application_ports <- list(
      record = record, update_fit = update_fit,
      reset_lazy_payloads = reset_lazy_payloads,
      invalidate_ai_context = invalidate_ai_context,
      start_background = start_background, append_log = append_log,
      send_workbench_patch = send_workbench_patch,
      compile = nm_compile, knowledge = .liber_evidence_knowledge(),
      publish_document = function(message) session$sendCustomMessage("liber-report-document", message),
      view = list(rows = .liber_gui_rows, fit = .liber_gui_fit,
                  hmm = .liber_gui_hmm, kalman = .liber_gui_kalman,
                  diagnostics = .liber_gui_diagnostics, result = .liber_gui_result)
    )
    selection_service <- .liber_selection_service(state, project_repository, application_ports)
    model_service <- .liber_model_service(state, project_repository, application_ports)
    diagnostic_service <- .liber_diagnostic_service(state, project_repository, application_ports)
    report_service <- .liber_report_service(state, project_repository, application_ports)
    load_snapshot <- selection_service$load_snapshot
    load_run <- selection_service$load_run
    persist_run <- selection_service$persist_run


    apply_background_result <- .liber_result_acceptance(
      state, project_repository, selection_service, application_ports
    )

    shiny::observe({
      q <- active_queue()
      shiny::invalidateLater(if (inherits(q, "LibeRQueue")) 1000 else 3000, session)
      contexts <- state$job_context
      needs_reconciliation <- any(vapply(contexts, function(context) {
        .liber_job_context_needs_reconciliation(context, state$queue_id)
      }, logical(1)))
      should_poll <- identical(state$active_page, "home") &&
        !isTRUE(state$comparison_open) && needs_reconciliation &&
        isTRUE(poll_backoff$ready) &&
        as.numeric(Sys.time()) >= poll_backoff$until
      if (should_poll && !is.null(q)) {
        tryCatch({
          refresh_jobs(
            start = inherits(q, "LibeRQueue"), background = !inherits(q, "LibeRQueue")
          )
          poll_backoff$until <- 0
        }, error = function(error) {
          poll_backoff$until <- as.numeric(Sys.time()) + 30
          append_log(paste("Queue polling paused for 30 seconds:", conditionMessage(error)),
                     "error")
        })
      }
    })

    session$onFlushed(function() {
      shiny::isolate({
        q <- active_queue()
        if (inherits(q, "LibeRQueue")) {
          tryCatch(refresh_jobs(start = TRUE), error = function(error) {
            append_log(paste("Initial queue refresh failed:", conditionMessage(error)), "error")
          })
        } else if (inherits(q, c("LibeRRemote", "LibeRDirectScheduler"))) {
          state$refreshed <- "Remote queue restored; open Jobs to connect"
        }
        poll_backoff$ready <- TRUE
      })
    }, once = TRUE)

    output$workbench <- renderLiberWorkbench({
      jobs_payload <- shiny::isolate(
        as.data.frame(state$jobs %||% data.frame(), stringsAsFactors = FALSE)
      )
      job_log_payload <- shiny::isolate(state$job_log)
      refreshed_payload <- shiny::isolate(state$refreshed)
      diagnostic_payload <- shiny::isolate(state$diagnostic_payload)
      fit_payload <- shiny::isolate(state$fit_payload)
      gof_payload <- shiny::isolate(state$gof_payload)
      remote_ids <- names(state$remote_meta)
      queues <- c(
        list(list(
          id = "local",
          name = if (is.null(queue)) "Local (in process)" else "Local queue",
          url = ""
        )),
        unname(lapply(remote_ids, function(id) c(list(id = id), state$remote_meta[[id]])))
      )
      q <- active_queue()
      selected_meta <- if (identical(state$queue_id, "local")) NULL else {
        state$remote_meta[[state$queue_id]]
      }
      server_info <- list(
        selectionRevision = state$selection_revision, patchRevision = patch_revision,
        mode = if (identical(state$queue_id, "local")) {
          if (is.null(queue)) "local" else "local queue"
        } else "remote queue",
        connected = TRUE, platform = R.version$platform,
        worker = if (is.null(q)) "in-process" else if (inherits(q, "LibeRQueue")) {
          paste(q$max_workers, "callr worker(s)")
        } else if (inherits(q, "LibeRDirectScheduler")) {
          paste0(q$config$backend, " via SSH")
        } else paste0("remote user ", selected_meta$user %||% "authenticated"),
        isolation = if (is.null(q)) "current R session" else if (inherits(q, "LibeRQueue")) {
          paste("tenant", q$user)
        } else if (inherits(q, "LibeRDirectScheduler")) {
          "personal scheduler account; encrypted durable queue"
        } else "server-managed tenant",
        queue_id = state$queue_id, queues = queues, refreshed = refreshed_payload,
        queue_root = if (inherits(q, "LibeRQueue")) q$root else "",
        package_version = as.character(utils::packageVersion("LibeRation")),
        icon = favicon_href,
        job_count = nrow(jobs_payload),
        ssh_tunnel_allowed = ssh_tunnel_allowed,
        connection_test = state$remote_test,
        ssh_setup = state$ssh_setup,
        execution_engines = .liber_gui_rows(nm_execution_engines())
      )
      run_output <- NULL
      if (isTRUE(state$data_payload)) {
        if (inherits(state$fit, "nm_fit")) {
          run_output <- state$fit$output
        } else if (is.data.frame(state$result) && length(state$model$OUTPUT %||% character())) {
          selected <- intersect(state$model$OUTPUT, names(state$result))
          if (length(selected)) {
            run_output <- state$result[, selected, drop = FALSE]
            run_output$.ROW <- seq_len(nrow(run_output))
          }
        }
      }
      liber_workbench(
        model = state$model, data = state$data, jobs = jobs_payload,
        result = state$result, fit = fit_payload, report = state$report,
        report_design = state$report_design,
        diagnostics = state$diagnostics, hmm = state$hmm_payload,
        kalman = state$kalman_payload,
        log = list(level = state$log_level, current = state$log_current,
                   history = state$log_history),
        job_log = job_log_payload, server = server_info,
        workspace = .liber_gui_workspace(
          workspace, state$project, state$snapshot, state$run,
          pending_jobs = state$job_context, jobs = jobs_payload,
          queue_id = state$queue_id
        ),
        library = .liber_gui_library(),
        ai = c(state$ai_config, list(
          worker_url = ai_worker_href, models = ai_models,
          ollama_allowed = ollama_allowed,
          ollama_models = state$ollama_models,
          ollama_status = state$ollama_status,
          secure_context = TRUE,
          privacy = if (identical(state$ai_config$backend, "ollama")) {
            "Inference runs through this local R session and the loopback-only Ollama service. Hosted and remote browser sessions cannot select this backend."
          } else {
            "Inference runs in a dedicated browser worker with no tools. Network APIs are disabled after the selected model has loaded."
          }
        )),
        ai_context = state$ai_context,
        report_ai_context = state$report_ai_context,
        report_directory = state$report_design$style$output_directory %||%
          .liber_report_default_directory(workspace, state$project),
        output_catalog = state$draft_outputs,
        run_output = run_output,
        data_payload = state$data_payload,
        gof_payload = gof_payload,
        diagnostic_payload = diagnostic_payload,
        task = .liber_shared_task_snapshot(tasks),
        input_id = "liber_workbench", height = "100vh"
      )
    })

    shiny::observeEvent(input$liber_workbench_event, {
      event <- input$liber_workbench_event
      action <- as.character(event$action %||% "")
      if (!.liber_shared_task_event_current(tasks, event, state$selection_revision)) {
        return(invisible(NULL))
      }

      if (identical(action, "cancel_task")) {
        active <- if (length(tasks$jobs)) tasks$jobs[[1L]]
        if (.liber_shared_task_cancel_request(tasks, event$id)) {
          if (.liber_background_current(state, active$metadata)) {
            context_failure(active$metadata, "Background calculation cancelled")
          }
          state$comparison_open <- FALSE
          append_log("Background calculation cancelled", "warning")
          .liber_shared_task_notify(session, "liber_workbench", tasks)
        }
        return(invisible(NULL))
      }
      if (identical(action, "support_bundle")) {
        return(record("Redacted support bundle created", {
          destination <- file.path(
            workspace$path, ".liberation", "support-bundles",
            paste0("LibeR-support-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".zip")
          )
          path <- liber_support_bundle(
            destination, workspace = workspace, model = state$model,
            data = state$data, fit = state$fit
          )
          structure(list(path = path), class = "liber_gui_support_bundle")
        }))
      }
      if (identical(action, "ollama_refresh")) {
        if (!ollama_allowed) {
          state$ollama_status <- list(
            stage = "unavailable",
            message = "Ollama is disabled for hosted or remote sessions."
          )
          return(invisible(NULL))
        }
        state$ollama_status <- list(
          stage = "loading", message = "Checking the local Ollama service..."
        )
        discovered <- tryCatch(
          .liber_ollama_models(state$ai_config$ollama_url),
          error = function(error) error
        )
        if (inherits(discovered, "error")) {
          state$ollama_models <- list()
          state$ollama_status <- list(
            stage = "error",
            message = paste0(
              "Ollama is not available at ",
              state$ai_config$ollama_url, ": ", conditionMessage(discovered)
            )
          )
        } else {
          state$ollama_models <- discovered
          state$ollama_status <- list(
            stage = "ready",
            message = if (length(discovered)) {
              paste(length(discovered), "installed Ollama model(s) available.")
            } else {
              "Ollama is running, but no models are installed."
            }
          )
          ids <- vapply(discovered, `[[`, character(1), "id")
          if (!nzchar(state$ai_config$ollama_help_model) && length(ids)) {
            state$ai_config$ollama_help_model <-
              .liber_ollama_default_model(discovered)
          }
          if (!state$ai_config$ollama_report_model %in%
              c("same_as_help", ids)) {
            state$ai_config$ollama_report_model <- "same_as_help"
          }
          save_client_settings()
        }
        return(invisible(NULL))
      }
      if (identical(action, "ollama_cancel")) {
        request_id <- as.character(event$id %||% "")[[1L]]
        if (nzchar(request_id)) cancel_ollama_request(request_id)
        return(invisible(NULL))
      }
      if (identical(action, "ollama_generate")) {
        request_id <- substr(as.character(event$id %||% "")[[1L]], 1L, 120L)
        if (!nzchar(request_id)) return(invisible(NULL))
        if (!ollama_allowed ||
            !identical(state$ai_config$backend, "ollama")) {
          send_ollama_message(
            "error", request_id,
            message = paste0(
              "The Ollama backend is available only from a local LibeRation ",
              "browser session."
            )
          )
          return(invisible(NULL))
        }
        if (length(ollama_active$controllers)) {
          send_ollama_message(
            "error", request_id,
            message = "Wait for the current Ollama response or cancel it first."
          )
          return(invisible(NULL))
        }
        purpose <- if (identical(event$purpose, "report")) "report" else "help"
        configured_model <- if (identical(purpose, "report")) {
          state$ai_config$ollama_report_model
        } else {
          state$ai_config$ollama_help_model
        }
        if (identical(configured_model, "same_as_help")) {
          configured_model <- state$ai_config$ollama_help_model
        }
        prepared <- tryCatch(
          .liber_ollama_chat(
            messages = event$messages,
            model = configured_model,
            base_url = state$ai_config$ollama_url,
            max_tokens = event$max_tokens,
            temperature = event$temperature,
            top_p = event$top_p
          ),
          error = function(error) error
        )
        if (inherits(prepared, "error")) {
          send_ollama_message(
            "error", request_id, message = conditionMessage(prepared)
          )
          return(invisible(NULL))
        }
        controller <- ellmer::stream_controller()
        ollama_active$controllers[[request_id]] <- controller
        send_ollama_message(
          "status", request_id, stage = "generating",
          message = paste0("Generating locally with ", configured_model)
        )
        stream <- prepared$chat$stream_async(
          prepared$prompt, controller = controller
        )
        promise <- coro::async(function() {
          response <- ""
          for (chunk in coro::await_each(stream)) {
            if (isTRUE(controller$cancelled)) break
            chunk <- enc2utf8(as.character(chunk %||% "")[[1L]])
            response <- paste0(response, chunk)
            send_ollama_message("token", request_id, token = chunk)
          }
          response
        })()
        ollama_active$promises[[request_id]] <- promises::then(
          promise,
          onFulfilled = function(response) {
            if (is.null(ollama_active$controllers[[request_id]])) {
              return(invisible(NULL))
            }
            finish_ollama_request(request_id)
            send_ollama_message(
              "complete", request_id, text = as.character(response %||% "")
            )
            invisible(NULL)
          },
          onRejected = function(error) {
            if (is.null(ollama_active$controllers[[request_id]])) {
              return(invisible(NULL))
            }
            finish_ollama_request(request_id)
            send_ollama_message(
              "error", request_id, message = conditionMessage(error)
            )
            invisible(NULL)
          }
        )
        return(invisible(NULL))
      }
      if (identical(action, "ai_settings")) {
        allowed_models <- vapply(ai_models, `[[`, character(1), "id")
        requested_backend <- .liber_ai_backend_setting(
          event$backend %||% state$ai_config$backend,
          ollama_allowed = ollama_allowed
        )
        requested_help <- as.character(event$help_model %||% event$model %||%
          state$ai_config$help_model %||% state$ai_config$model)[[1L]]
        requested_report <- as.character(event$report_model %||%
          state$ai_config$report_model)[[1L]]
        requested_help_context <- .liber_ai_context_setting(
          event$help_context %||% state$ai_config$help_context
        )
        requested_report_context <- .liber_ai_context_setting(
          event$report_context %||% state$ai_config$report_context
        )
        if (!requested_help %in% allowed_models) {
          requested_help <- .liber_ai_default_help_model()
        }
        if (!requested_report %in% c("same_as_help", allowed_models)) {
          requested_report <- .liber_ai_default_report_model()
        }
        requested_ollama_url <- tryCatch(
          .liber_ollama_url(
            event$ollama_url %||% state$ai_config$ollama_url
          ),
          error = function(error) {
            state$ollama_status <- list(
              stage = "error", message = conditionMessage(error)
            )
            state$ai_config$ollama_url
          }
        )
        requested_ollama_help <- .liber_ollama_model_setting(
          event$ollama_help_model %||%
            state$ai_config$ollama_help_model
        )
        requested_ollama_report <- .liber_ollama_model_setting(
          event$ollama_report_model %||%
            state$ai_config$ollama_report_model,
          "same_as_help"
        )
        ollama_ids <- vapply(
          state$ollama_models, `[[`, character(1), "id"
        )
        if (length(ollama_ids)) {
          if (!requested_ollama_help %in% ollama_ids) {
            requested_ollama_help <- ollama_ids[[1L]]
          }
          if (!requested_ollama_report %in%
              c("same_as_help", ollama_ids)) {
            requested_ollama_report <- "same_as_help"
          }
        }
        previous_backend <- state$ai_config$backend
        state$ai_config <- list(
          activated = isTRUE(event$activated),
          consented = isTRUE(event$consented),
          backend = requested_backend,
          help_model = requested_help,
          report_model = requested_report,
          help_context = requested_help_context,
          report_context = requested_report_context,
          ollama_url = requested_ollama_url,
          ollama_help_model = requested_ollama_help,
          ollama_report_model = requested_ollama_report,
          model = requested_help
        )
        if (!identical(previous_backend, requested_backend)) {
          invisible(lapply(
            names(ollama_active$controllers),
            function(id) cancel_ollama_request(
              id, "The local AI backend was changed."
            )
          ))
        }
        save_client_settings()
        append_log(if (state$ai_config$activated) {
          if (identical(requested_backend, "ollama")) {
            "Local Ollama AI enabled through ellmer; no model is contacted until first use"
          } else {
            paste0(
              "Browser-local WebLLM AI enabled; Help and Report models remain ",
              "unloaded until first use"
            )
          }
        } else {
          "Local AI settings saved; AI remains disabled"
        }, "info")
        return(invisible(NULL))
      }
      if (identical(action, "ai_context_request")) {
        return(report_service$handle(action, event))
      }
      if (identical(action, "diagram_preview")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "diagram_apply")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "report_document")) {
        return(report_service$handle(action, event))
      }
      if (identical(action, "report_directory_choose")) {
        selected <- tryCatch(
          .liber_report_choose_directory(
            as.character(event$directory %||%
              .liber_report_default_directory(workspace, state$project))
          ),
          error = identity
        )
        if (inherits(selected, "error")) {
          append_log(conditionMessage(selected), "error")
        } else if (!is.null(selected)) {
          session$sendCustomMessage("liber-report-directory", list(path = selected))
          append_log(paste("Report output folder selected:", selected), "info")
        }
        return(invisible(NULL))
      }
      if (identical(action, "report_ai_context_request")) {
        return(report_service$handle(action, event))
      }
      if (identical(action, "report_design_save")) {
        return(report_service$handle(action, event))
      }
      if (identical(action, "report_design_render")) {
        return(report_service$handle(action, event))
      }

      if (identical(action, "load_payload")) {
        return(diagnostic_service$handle(action, event))
      }
      if (identical(action, "page_change")) {
        state$active_page <- as.character(event$page %||% "home")
        if (identical(state$active_page, "jobs")) {
          tryCatch(refresh_jobs(start = TRUE), error = function(error) {
            append_log(paste("Queue refresh failed:", conditionMessage(error)), "error")
          })
        }
        return(invisible(NULL))
      }
      if (identical(action, "comparison_close")) {
        state$comparison_open <- FALSE
        if (inherits(state$result, "liber_gui_comparison")) state$result <- NULL
        return(invisible(NULL))
      }

      if (identical(action, "clear_log")) {
        state$log_history <- character()
        state$log_current <- "Log cleared"
        state$log_level <- "info"
        return(invisible(NULL))
      }
      if (identical(action, "validate")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "load_csv")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "control_import")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "library_import")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "control_export")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "model_template")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "update_model") || identical(action, "update_parameters")) {
        return(model_service$handle(action, event))
      }
      if (identical(action, "simulate")) {
        return(record("Simulation started or submitted", {
          if (is.null(state$model) || is.null(state$data)) {
            .nm_stop("Load both a model and dataset before simulation.")
          }
          simulation_data <- if (is.null(event$nSubjects) && !isTRUE(event$useDesign)) {
            state$data
          } else {
            .liber_simulation_dataset(state$data, state$model, event)
          }
          engine <- .nm_execution_engine(event$engine %||% "liber")
          arguments <- list(
            nsim = max(1L, as.integer(event$replicates %||% 1L)),
            random_effects = TRUE, residual = TRUE,
            seed = as.integer(event$seed %||% sample.int(.Machine$integer.max, 1L)),
            n_cores = max(1L, as.integer(event$nCores %||% 1L)),
            audit_artifacts = isTRUE(event$auditArtifacts)
          )
          if (identical(engine, "liber")) {
            arguments$numerical_mode <- .nm_numerical_mode(
              event$numericalMode %||% "nonmem_compatibility"
            )
          }
          if (isTRUE(event$useFit) && inherits(state$fit, "nm_fit")) {
            arguments$theta <- state$fit$theta
            arguments$sigma <- state$fit$sigma
            arguments$omega <- state$fit$omega
          }
          q <- active_queue()
          if (is.null(q)) {
            label <- as.character(event$label %||% "Simulation")
            parent_version <- ensure_parent_version()
            start_background(
              "simulate",
              list(
                engine = engine, model = state$model,
                data = simulation_data, args = arguments
              ),
              label = "Simulation",
              metadata = list(
                success = "Simulation completed",
                label = label, project = state$project,
                parent_version = parent_version,
                model = state$model, data = simulation_data
              )
            )
            structure(list(), class = "liber_gui_background_started")
          } else {
            if (!requireNamespace("LibeRties", quietly = TRUE) ||
                !"engine" %in% names(formals(LibeRties::ls_job))) {
              .nm_stop(
                "Queued execution requires LibeRties 0.8.3 or newer; ",
                "reinstall the current LibeRties package and restart R."
              )
            }
            parent_version <- ensure_parent_version()
            job <- LibeRties::ls_job(
              "simulate", state$model, simulation_data, arguments = arguments,
              label = as.character(event$label %||% "Simulation"),
              engine = engine
            )
            id <- submit_with_intent(q, job, list(
              project = state$project, model = state$model, data = simulation_data,
              label = as.character(event$label %||% "Simulation"),
              version = parent_version, type = "simulate",
              method = paste(toupper(engine), "simulation"),
              queue_id = state$queue_id
            ))
            refresh_jobs(start = TRUE)
            structure(list(id = id), class = "liber_gui_queued")
          }
        }))
      }
      if (identical(action, "estimate")) {
        return(record("Estimation started or submitted", {
          if (is.null(state$model) || is.null(state$data)) {
            .nm_stop("Load both a model and dataset before estimation.")
          }
          engine <- .nm_execution_engine(event$engine %||% "liber")
          stages <- .liber_estimation_stages(event)
          sequential <- length(stages) > 1L
          methods <- vapply(stages, `[[`, character(1), "method")
          arguments <- if (sequential) {
            list(stages = stages)
          } else {
            c(list(method = stages[[1L]]$method), stages[[1L]]$arguments)
          }
          arguments$audit_artifacts <- isTRUE(event$auditArtifacts)
          q <- active_queue()
          run_label <- trimws(as.character(event$label %||% ""))
          method_label <- paste(methods, collapse = " -> ")
          display_method_label <- paste(
            switch(engine, liber = "LibeR", nonmem = "NONMEM", nlmixr2 = "nlmixr2"),
            method_label
          )
          if (!nzchar(run_label)) run_label <- paste(method_label, "estimation")
          if (is.null(q)) {
            parent_version <- ensure_parent_version()
            start_background(
              if (sequential) "estimate_sequence" else "estimate",
              list(
                engine = engine, model = state$model,
                data = state$data, args = arguments
              ),
              label = paste(display_method_label, "estimation"),
              metadata = list(
                success = paste(display_method_label, "estimation completed"),
                label = run_label, project = state$project,
                parent_version = parent_version,
                model = state$model, data = state$data
              )
            )
            structure(list(), class = "liber_gui_background_started")
          } else {
            if (!requireNamespace("LibeRties", quietly = TRUE) ||
                !"engine" %in% names(formals(LibeRties::ls_job))) {
              .nm_stop(
                "Queued execution requires LibeRties 0.8.3 or newer; ",
                "reinstall the current LibeRties package and restart R."
              )
            }
            parent_version <- ensure_parent_version()
            job <- LibeRties::ls_job(
              if (sequential) "estimate_sequence" else "estimate",
              state$model, state$data, arguments = arguments,
              label = run_label, engine = engine
            )
            id <- submit_with_intent(q, job, list(
              project = state$project, model = state$model, data = state$data,
              label = run_label, version = parent_version,
              type = "estimate", method = display_method_label,
              queue_id = state$queue_id
            ))
            refresh_jobs(start = TRUE)
            structure(list(id = id), class = "liber_gui_queued")
          }
        }))
      }
      if (identical(action, "run_diagnostic")) {
        return(diagnostic_service$handle(action, event))
      }
      if (identical(action, "run_uncertainty")) {
        return(diagnostic_service$handle(action, event))
      }
      if (identical(action, "run_scm")) {
        return(diagnostic_service$handle(action, event))
      }
      if (identical(action, "report")) {
        return(report_service$handle(action, event))
      }
      if (identical(action, "project_create")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_save")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_open")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "run_open")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_copy")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_compare")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_compare_sync")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_delete_snapshot")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_delete_run")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "project_delete")) {
        return(selection_service$handle(action, event))
      }
      if (identical(action, "queue_select")) {
        return(record("Execution queue selected", {
          id <- as.character(event$id %||% "local")
          if (!identical(id, "local") && is.null(state$remote_queues[[id]])) {
            .nm_stop("Unknown execution queue.")
          }
          if (!identical(id, "local")) ensure_remote_connection(id, authenticate = TRUE)
          state$queue_id <- id
          state$hidden_jobs <- character()
          state$job_log <- character()
          state$selected_job <- NULL
          save_client_settings()
          refresh_jobs(start = TRUE)
          structure(list(), class = "liber_gui_validation")
        }, update_result = FALSE))
      }
      if (identical(action, "ssh_setup_refresh")) {
        identity <- as.character(event$sshIdentityFile %||% "")[[1L]]
        previous <- state$ssh_setup
        updated <- tryCatch({
          current <- .liber_ssh_readiness(identity)
          pending <- as.character(previous$pending_action %||% "")[[1L]]
          pending_path <- as.character(previous$pending_key %||% identity %||% "")[[1L]]
          fingerprint <- if (nzchar(pending_path) && file.exists(pending_path)) {
            .liber_ssh_key_fingerprint(pending_path)
          } else ""
          fingerprint <- sub("^.*(SHA256:[^ ]+).*$", "\\1", fingerprint)
          agent_identities <- unlist(current$agent$identities %||% list(), use.names = FALSE)
          complete <- switch(
            pending,
            install_client = isTRUE(current$available),
            enable_agent = !identical(current$agent$status, "unavailable"),
            generate_key = nzchar(.liber_ssh_public_key(pending_path)),
            load_key = nzchar(fingerprint) && any(grepl(
              fingerprint, agent_identities, fixed = TRUE
            )),
            TRUE
          )
          elapsed <- as.numeric(Sys.time()) - as.numeric(previous$pending_since %||% 0)
          if (nzchar(pending) && !isTRUE(complete) && elapsed < 120) {
            current$status <- "working"
            current$message <- previous$message
            current$pending_action <- pending
            current$pending_since <- previous$pending_since
            current$pending_key <- previous$pending_key
          } else if (nzchar(pending) && !isTRUE(complete)) {
            current$status <- "error"
            current$message <- paste(
              "The setup action has not completed after two minutes.",
              "Check the UAC or OpenSSH terminal and retry or refresh."
            )
          } else {
            current$status <- "success"
            current$message <- "SSH readiness refreshed."
          }
          state$ssh_setup <- current
          current
        }, error = base::identity)
        if (inherits(updated, "error")) {
          state$ssh_setup <- utils::modifyList(
            state$ssh_setup,
            list(status = "error", message = conditionMessage(updated), nonce = as.numeric(Sys.time()))
          )
        }
        return(invisible(NULL))
      }
      if (identical(action, "ssh_install_client")) {
        identity <- as.character(event$sshIdentityFile %||% "")[[1L]]
        launched <- tryCatch(.liber_ssh_install_client(), error = base::identity)
        message <- if (inherits(launched, "error")) conditionMessage(launched) else paste(
          "OpenSSH Client installation and ssh-agent enablement were opened.",
          "Approve the Windows UAC prompt; readiness will update when installation completes."
        )
        update_ssh_setup(
          identity, if (inherits(launched, "error")) "error" else "working", message,
          extra = if (inherits(launched, "error")) list() else list(
            pending_action = "install_client", pending_since = as.numeric(Sys.time())
          )
        )
        return(invisible(NULL))
      }
      if (identical(action, "ssh_enable_agent")) {
        identity <- as.character(event$sshIdentityFile %||% "")[[1L]]
        launched <- tryCatch(.liber_ssh_enable_agent(), error = base::identity)
        message <- if (inherits(launched, "error")) conditionMessage(launched) else paste(
          "ssh-agent enablement was opened.",
          "Approve the Windows UAC prompt; readiness will update when it completes."
        )
        update_ssh_setup(
          identity, if (inherits(launched, "error")) "error" else "working", message,
          extra = if (inherits(launched, "error")) list() else list(
            pending_action = "enable_agent", pending_since = as.numeric(Sys.time())
          )
        )
        return(invisible(NULL))
      }
      if (identical(action, "ssh_generate_key")) {
        path <- .liber_ssh_default_identity()
        launched <- tryCatch(.liber_ssh_generate_key(path), error = base::identity)
        message <- if (inherits(launched, "error")) conditionMessage(launched) else paste(
          "A protected Ed25519 key-generation terminal was opened.",
          "Choose a passphrase there; LibeRation will not receive it."
        )
        update_ssh_setup(
          if (file.exists(path)) path else "",
          if (inherits(launched, "error")) "error" else "working", message,
          extra = if (inherits(launched, "error")) list() else list(
            pending_action = "generate_key", pending_since = as.numeric(Sys.time()),
            pending_key = path
          )
        )
        return(invisible(NULL))
      }
      if (identical(action, "ssh_browse_key")) {
        chosen <- tryCatch(file.choose(), error = base::identity)
        if (inherits(chosen, "error")) {
          update_ssh_setup("", "error", conditionMessage(chosen))
        } else {
          update_ssh_setup(chosen, "success", "Selected the local identity file.")
        }
        return(invisible(NULL))
      }
      if (identical(action, "ssh_load_key")) {
        identity_file <- as.character(event$sshIdentityFile %||% "")[[1L]]
        launched <- tryCatch(.liber_ssh_load_key(identity_file), error = base::identity)
        message <- if (inherits(launched, "error")) conditionMessage(launched) else paste(
          "An ssh-add terminal was opened.",
          "Enter the key passphrase there, then refresh readiness."
        )
        update_ssh_setup(
          identity_file, if (inherits(launched, "error")) "error" else "working", message,
          extra = if (inherits(launched, "error")) list() else list(
            pending_action = "load_key", pending_since = as.numeric(Sys.time()),
            pending_key = identity_file
          )
        )
        return(invisible(NULL))
      }
      if (identical(action, "ssh_install_public_key")) {
        hop <- match.arg(as.character(event$hop %||% "destination")[[1L]],
                         c("gateway", "destination"))
        identity_file <- as.character(event$sshIdentityFile %||% "")[[1L]]
        launched <- tryCatch(
          .liber_ssh_install_public_key(ssh_event_config(event), hop = hop),
          error = base::identity
        )
        message <- if (inherits(launched, "error")) {
          conditionMessage(launched)
        } else paste(
          "An OpenSSH terminal was opened to install the public key on the", hop,
          "host. Enter any password, passphrase, or MFA response only in that terminal."
        )
        update_ssh_setup(identity_file, if (inherits(launched, "error")) "error" else "success", message)
        return(invisible(NULL))
      }
      if (identical(action, "ssh_test_hop")) {
        hop <- match.arg(as.character(event$hop %||% "destination")[[1L]],
                         c("gateway", "destination"))
        identity_file <- as.character(event$sshIdentityFile %||% "")[[1L]]
        tested <- tryCatch(.liber_ssh_test_host(ssh_event_config(event), hop = hop),
                           error = base::identity)
        message <- if (inherits(tested, "error")) conditionMessage(tested) else tested
        update_ssh_setup(
          identity_file, if (inherits(tested, "error")) "error" else "success", message,
          extra = stats::setNames(list(list(
            status = if (inherits(tested, "error")) "error" else "success",
            message = message
          )), paste0(hop, "_test"))
        )
        return(invisible(NULL))
      }
      if (identical(action, "queue_test_reset")) {
        state$remote_test <- list(status = "idle", message = "", nonce = as.numeric(Sys.time()))
        identity <- as.character(event$sshIdentityFile %||% "")[[1L]]
        update_ssh_setup(identity)
        return(invisible(NULL))
      }
      if (identical(action, "queue_test")) {
        id <- as.character(event$id %||% "")[[1L]]
        previous <- if (nzchar(id)) state$remote_config[[id]] else NULL
        tested <- tryCatch({
          if (!requireNamespace("LibeRties", quietly = TRUE)) {
            .nm_stop("LibeRties is required for remote execution.")
          }
          config <- remote_event_config(event, previous)
          tunnel <- NULL
          on.exit(if (!is.null(tunnel)) .liber_ssh_tunnel_stop(tunnel), add = TRUE)
          url <- config$url %||% ""
          if (identical(config$connection_mode, "ssh_tunnel")) {
            ssh <- config$ssh
            if (!ssh$local_port) ssh$local_port <- .liber_ssh_random_port()
            tunnel <- .liber_ssh_tunnel_start(ssh)
            url <- tunnel$url
          }
          remote <- if (identical(config$connection_mode, "ssh_scheduler")) {
            .liber_direct_scheduler(config$scheduler, timeout = 20)
          } else LibeRties::ls_remote(url, config$token, timeout = 10)
          authentication <- remote$authenticate()
          capabilities <- if (identical(config$connection_mode, "ssh_scheduler")) {
            remote$capabilities()
          } else NULL
          scheduler_issues <- capabilities$scheduler_preflight$issues %||% list()
          if (length(scheduler_issues)) {
            .nm_stop(paste(unlist(scheduler_issues, use.names = FALSE), collapse = " "))
          }
          list(
            status = "success",
            message = paste0(
              "Connected as ", as.character(authentication$username %||% "authenticated user"),
              if (identical(config$connection_mode, "ssh_tunnel"))
                paste0(" through 127.0.0.1:", tunnel$local_port) else if (
                  identical(config$connection_mode, "ssh_scheduler")
                ) paste0("; ", config$scheduler$backend, " is ready") else "", "."
            ),
            nonce = as.numeric(Sys.time())
          )
        }, error = function(error) list(
          status = "error", message = conditionMessage(error),
          nonce = as.numeric(Sys.time())
        ))
        state$remote_test <- tested
        if (identical(tested$status, "success")) {
          append_log(paste("Remote connection test:", tested$message), "info")
        } else {
          append_log(paste("Remote connection test failed:", tested$message), "error")
        }
        return(invisible(NULL))
      }
      if (identical(action, "queue_add")) {
        return(record("Remote server connected", {
          if (!requireNamespace("LibeRties", quietly = TRUE)) {
            .nm_stop("LibeRties is required for remote execution.")
          }
          id <- as.character(event$id %||% "")
          if (!nzchar(id)) id <- paste0(
            "remote-", format(Sys.time(), "%Y%m%d%H%M%S"), "-",
            sprintf("%04d", sample.int(9999L, 1L))
          )
          if (identical(id, "local")) .nm_stop("Remote queue id cannot be `local`.")
          previous <- state$remote_config[[id]]
          connection <- remote_event_config(event, previous)
          tunnel <- NULL
          connected <- FALSE
          on.exit({
            if (!connected && !is.null(tunnel)) .liber_ssh_tunnel_stop(tunnel)
          }, add = TRUE)
          url <- connection$url %||% ""
          if (identical(connection$connection_mode, "ssh_tunnel")) {
            stop_managed_tunnel(id)
            tunnel <- start_managed_tunnel(id, connection, force = TRUE)
            url <- tunnel$url
          }
          remote <- if (identical(connection$connection_mode, "ssh_scheduler")) {
            .liber_direct_scheduler(connection$scheduler, timeout = 30)
          } else LibeRties::ls_remote(url, connection$token, timeout = 30)
          authentication <- remote$authenticate()
          if (identical(connection$connection_mode, "ssh_scheduler")) {
            capabilities <- remote$capabilities()
            issues <- capabilities$scheduler_preflight$issues %||% list()
            if (length(issues)) .nm_stop(paste(unlist(issues, use.names = FALSE), collapse = " "))
          }
          connected <- TRUE
          if (!identical(connection$connection_mode, "ssh_tunnel")) {
            stop_managed_tunnel(id)
          }
          server_name <- connection$name
          queues <- state$remote_queues
          queues[[id]] <- remote
          state$remote_queues <- queues
          metadata <- state$remote_meta
          metadata[[id]] <- list(
            name = server_name,
            url = remote$url, user = as.character(authentication$username %||% ""),
            connection_mode = connection$connection_mode,
            ssh = if (identical(connection$connection_mode, "ssh_scheduler")) {
              connection$scheduler$ssh
            } else connection$ssh,
            scheduler = if (identical(connection$connection_mode, "ssh_scheduler")) {
              .liber_direct_scheduler_public_config(connection$scheduler)
            } else NULL,
            tunnel_status = if (identical(connection$connection_mode, "ssh_tunnel")) {
              paste0("Connected through 127.0.0.1:", tunnel$local_port)
            } else if (identical(connection$connection_mode, "ssh_scheduler")) {
              paste0("SSH on demand - ", connection$scheduler$backend)
            } else "Direct"
          )
          state$remote_meta <- metadata
          config <- state$remote_config
          connection$url <- remote$url
          connection$user <- as.character(authentication$username %||% "")
          config[[id]] <- connection
          state$remote_config <- config
          state$queue_id <- id
          state$hidden_jobs <- character()
          state$remote_test <- list(
            status = "success",
            message = paste("Connected as", connection$user),
            nonce = as.numeric(Sys.time())
          )
          save_client_settings()
          refresh_jobs()
          structure(list(), class = "liber_gui_validation")
        }, update_result = FALSE))
      }
      if (identical(action, "queue_remove")) {
        return(record("Remote server removed", {
          id <- as.character(event$id)
          if (identical(id, "local")) .nm_stop("The local execution target cannot be removed.")
          stop_managed_tunnel(id)
          queues <- state$remote_queues
          queues[[id]] <- NULL
          state$remote_queues <- queues
          metadata <- state$remote_meta
          metadata[[id]] <- NULL
          state$remote_meta <- metadata
          config <- state$remote_config
          config[[id]] <- NULL
          state$remote_config <- config
          state$queue_id <- "local"
          state$jobs <- data.frame()
          state$job_log <- character()
          state$selected_job <- NULL
          save_client_settings()
          refresh_jobs(start = TRUE)
          structure(list(), class = "liber_gui_validation")
        }, update_result = FALSE))
      }
      if (identical(action, "jobs_refresh")) {
        refreshed <- tryCatch(refresh_jobs(start = TRUE), error = identity)
        if (inherits(refreshed, "error")) {
          append_log(
            paste("Queue refresh failed:", conditionMessage(refreshed)), "error"
          )
        }
        return(invisible(NULL))
      }
      if (identical(action, "jobs_clear")) {
        return(record("Finished jobs hidden from this view", {
          jobs <- as.data.frame(state$jobs, stringsAsFactors = FALSE)
          terminal <- if (nrow(jobs) && all(c("id", "status") %in% names(jobs))) {
            jobs$id[jobs$status %in% c("completed", "failed", "cancelled")]
          } else character()
          state$hidden_jobs <- unique(c(state$hidden_jobs, terminal))
          refresh_jobs()
          structure(list(), class = "liber_gui_validation")
        }, update_result = FALSE))
      }
      if (identical(action, "job_cancel")) {
        if (!is.null(event$queueId) && !identical(event$queueId, state$queue_id)) {
          return(invisible(NULL))
        }
        return(record("Job cancellation requested", {
          q <- active_queue()
          if (is.null(q)) .nm_stop("No queued execution target is selected.")
          q$cancel(as.character(event$id))
          refresh_jobs(start = TRUE)
          structure(list(), class = "liber_gui_validation")
        }, update_result = FALSE))
      }
      if (identical(action, "job_result")) {
        return(record("Saved model run opened", {
          requested_queue <- as.character(event$queueId %||% state$queue_id)
          if (!identical(requested_queue, state$queue_id)) {
            state$queue_id <- requested_queue
            state$hidden_jobs <- character()
          }
          q <- active_queue(requested_queue)
          if (is.null(q)) .nm_stop("No queued execution target is selected.")
          id <- as.character(event$id)
          key <- job_context_key(id, requested_queue)
          context <- state$job_context[[key]] %||% state$job_context[[id]]
          if (!is.null(context) &&
              !nzchar(as.character(context$run_id %||% ""))) {
            context <- materialize_job_result(context, q, id)
            contexts <- state$job_context
            contexts[[key]] <- context
            contexts[[id]] <- NULL
            state$job_context <- contexts
            save_client_settings()
          }
          if (!is.null(context) &&
              nzchar(as.character(context$run_id %||% ""))) {
            opened <- load_run(context$project, context$run_id)
            return(opened$result)
          }
          result <- q$result(id)
          if (inherits(result, "nm_fit")) {
            state$run <- NULL
            state$diagnostics <- list()
            reset_lazy_payloads(data = FALSE)
          }
          result
        }))
      }
      if (identical(action, "job_select")) {
        value <- tryCatch({
          requested_queue <- as.character(event$queueId %||% state$queue_id)
          if (!identical(requested_queue, "local") &&
              is.null(state$remote_queues[[requested_queue]])) {
            .nm_stop("The execution queue for this model run is not configured.")
          }
          if (!identical(requested_queue, state$queue_id)) {
            state$queue_id <- requested_queue
            state$hidden_jobs <- character()
            save_client_settings()
          }
          q <- active_queue(requested_queue)
          if (is.null(q)) .nm_stop("No queued execution target is selected.")
          id <- as.character(event$id)
          state$selected_job <- id
          refresh_jobs(start = inherits(q, "LibeRQueue"))
          state$job_log <- with_ui_remote_timeout(
            q, FALSE,
            c("--- stdout ---", q$logs(id, stream = "stdout"),
              "--- stderr ---", q$logs(id, stream = "stderr"))
          )
          NULL
        }, error = identity)
        if (inherits(value, "error")) append_log(conditionMessage(value), "error")
        return(invisible(NULL))
      }
      invisible(NULL)
    }, ignoreInit = TRUE)

    shiny::observe({
      task_signal()
      if (!.liber_shared_task_active(tasks)) return()
      shiny::invalidateLater(100, session)
      .liber_shared_task_poll(tasks)
      completed <- .liber_shared_task_take_completed(tasks)
      if (!length(completed)) return()
      for (job in completed) {
        if (identical(job$status, "failed")) {
          if (!.liber_background_current(state, job$metadata)) next
          if (identical(job$metadata$operation, "comparison")) {
            state$comparison_open <- FALSE
          } else context_failure(job$metadata, job$error)
          append_log(job$error, "error")
          shiny::showNotification(job$error, type = "error", duration = 9)
        } else if (identical(job$status, "completed")) {
          applied <- tryCatch(apply_background_result(job), error = identity)
          if (inherits(applied, "error")) {
            if (identical(job$metadata$operation, "comparison")) {
              state$comparison_open <- FALSE
            }
            append_log(
              paste("Unable to apply background result:", conditionMessage(applied)),
              "error"
            )
            shiny::showNotification(
              conditionMessage(applied), type = "error", duration = 9
            )
          }
        }
      }
      .liber_shared_task_notify(session, "liber_workbench", tasks)
    })
  }
  app <- shiny::shinyApp(ui, server)
  if (is.null(launch.browser)) return(app)
  if (is.null(dots$port) && is.null(getOption("shiny.port"))) {
    # Browser model storage is origin-scoped. A stable default port lets the
    # downloaded WebLLM weights persist across ordinary GUI sessions.
    dots$port <- 38764L
  }
  do.call(shiny::runApp, c(list(appDir = app, launch.browser = launch.browser), dots))
}
