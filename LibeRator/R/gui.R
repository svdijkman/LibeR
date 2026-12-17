.lator_named_models <- function(models) {
  if (is.null(models)) return(list())
  if (inherits(models, "nm_model")) models <- list(model = models)
  if (!is.list(models) || any(!vapply(models, inherits, logical(1), "nm_model"))) {
    .lator_stop("`models` must be an nm_model or named list of nm_model objects.")
  }
  if (is.null(names(models)) || any(!nzchar(names(models)))) names(models) <- paste0("model-", seq_along(models))
  models
}

.lator_named_endpoints <- function(endpoints) {
  if (is.null(endpoints)) return(list())
  if (inherits(endpoints, "lator_endpoint")) endpoints <- list(endpoint = endpoints)
  if (!is.list(endpoints)) .lator_stop("`endpoints` must contain LibeRator endpoints.")
  endpoints <- lapply(endpoints, lator_endpoint_validate)
  if (is.null(names(endpoints)) || any(!nzchar(names(endpoints)))) names(endpoints) <- vapply(endpoints, `[[`, character(1), "id")
  endpoints
}

#' Launch the LibeRator longitudinal dosing workbench
#'
#' By default the server binds only to loopback. Exposing it to another host is
#' deliberately blocked unless `allow_remote = TRUE`; production deployment
#' additionally requires institutional authentication, TLS, authorization,
#' backup, monitoring, validation, and clinical governance. The current
#' Research label denotes validation status, not a separate product edition.
#'
#' @param workspace Optional unlocked workspace.
#' @param path Workspace path when `workspace` is not supplied.
#' @param passphrase Optional passphrase. If omitted, an unlock screen is shown.
#' @param key Optional managed 32-byte key.
#' @param models Session models in addition to encrypted registrations.
#' @param endpoints Session endpoints in addition to encrypted registrations.
#' @param library_root Optional LibeRary catalogue root used by automatic
#'   qualified-model selection.
#' @param session_workspace Create a separate ephemeral encrypted workspace for
#'   every browser session. This is intended for hosted research demonstrations
#'   and prevents application users from sharing a workspace directory.
#' @param auto_unlock_session Automatically create and unlock each ephemeral
#'   session workspace with a random managed key held only in server memory.
#'   This is intended for open hosted demonstrations and requires
#'   `session_workspace = TRUE`. Local and durable workspaces retain the normal
#'   passphrase or managed-key requirement.
#' @param teaching_example Seed an otherwise empty workspace with the synthetic
#'   AED teaching patient, model, individual efficacy and safety endpoints, and
#'   their combined dual-endpoint objective. Intended for demonstrations; all
#'   targets are explicitly non-clinical.
#' @param host,port,launch.browser Passed to [shiny::runApp()].
#' @param allow_remote Explicitly permit a non-loopback bind for governed test deployments.
#' @return Invisibly, the Shiny app.
#' @export
lator_gui <- function(workspace = NULL, path = NULL, passphrase = NULL, key = NULL,
                      models = NULL, endpoints = NULL, library_root = NULL,
                      host = "127.0.0.1",
                      port = NULL, launch.browser = TRUE, allow_remote = FALSE,
                      session_workspace = FALSE, auto_unlock_session = FALSE,
                      teaching_example = FALSE) {
  if (!host %in% c("127.0.0.1", "localhost", "::1") && !isTRUE(allow_remote)) {
    .lator_stop("Non-loopback hosting is disabled. Set `allow_remote = TRUE` only behind governed authentication and TLS.")
  }
  if (isTRUE(session_workspace) && !is.null(workspace)) {
    .lator_stop("`workspace` cannot be supplied when `session_workspace = TRUE`.")
  }
  if (isTRUE(auto_unlock_session) && !isTRUE(session_workspace)) {
    .lator_stop("`auto_unlock_session = TRUE` requires `session_workspace = TRUE`.")
  }
  if (isTRUE(auto_unlock_session) && (!is.null(passphrase) || !is.null(key))) {
    .lator_stop(
      "`auto_unlock_session = TRUE` creates its own per-session key; do not supply `passphrase` or `key`."
    )
  }
  initial_workspace <- workspace
  if (!is.null(initial_workspace)) initial_workspace <- .lator_require_workspace(initial_workspace)
  if (is.null(initial_workspace) && (!is.null(passphrase) || !is.null(key))) {
    if (isTRUE(session_workspace)) {
      .lator_stop("`passphrase` and `key` cannot pre-unlock a session-isolated workspace.")
    }
    initial_workspace <- lator_workspace(path, passphrase, key, create = TRUE)
  }
  supplied_models <- .lator_named_models(models)
  supplied_endpoints <- .lator_named_endpoints(endpoints)
  teaching <- if (isTRUE(teaching_example)) {
    lator_example_dual_endpoint()
  } else NULL
  if (!is.null(teaching)) {
    if (!"teaching-aed" %in% names(supplied_models)) {
      supplied_models[["teaching-aed"]] <- teaching$model
    }
    teaching_endpoint_id <- teaching$endpoint$id
    teaching_endpoints <- teaching$endpoints %||%
      stats::setNames(list(teaching$endpoint), teaching_endpoint_id)
    for (endpoint_id in names(teaching_endpoints)) {
      if (!endpoint_id %in% names(supplied_endpoints)) {
        supplied_endpoints[[endpoint_id]] <- teaching_endpoints[[endpoint_id]]
      }
    }
  }
  favicon <- system.file("assets", "favicon.svg", package = "LibeRator")
  if (!nzchar(favicon)) favicon <- file.path(getwd(), "LibeRator", "inst", "assets", "favicon.svg")
  prefix <- paste0("liberator-assets-", substr(.lator_id("gui"), 5, 16))
  if (file.exists(favicon)) shiny::addResourcePath(prefix, dirname(favicon))
  favicon_href <- if (file.exists(favicon)) paste0(prefix, "/favicon.svg") else ""
  hosted <- nzchar(Sys.getenv("LIBER_HOSTED")) ||
    nzchar(Sys.getenv("RSCONNECT_USER")) ||
    nzchar(Sys.getenv("SHINYAPPS_ACCOUNT"))
  liberary_catalog_available <- requireNamespace("LibeRary", quietly = TRUE) &&
    all(c(
      "library_get",
      "library_list",
      "library_model"
    ) %in% getNamespaceExports("LibeRary"))
  liberary_available <- liberary_catalog_available &&
    all(c(
      "library_clinical_qualifications",
      "library_get",
      "library_model"
    ) %in% getNamespaceExports("LibeRary"))
  model_discovery <- liberary_available &&
    (!hosted || (!is.null(library_root) && dir.exists(path.expand(library_root))))
  model_discovery_reason <- if (!liberary_available) {
    "The installed LibeRary package does not provide the current clinical-qualification API."
  } else if (hosted && !model_discovery) {
    "Automatic LibeRary matching is unavailable in this hosted deployment because no governed catalogue was mounted."
  } else ""
  model_library_available <- liberary_catalog_available &&
    (!hosted || (!is.null(library_root) && dir.exists(path.expand(library_root))))
  model_library_reason <- if (!liberary_catalog_available) {
    "Install the current LibeRary package to browse medication-specific models."
  } else if (hosted && !model_library_available) {
    "The LibeRary catalogue is not mounted in this hosted deployment."
  } else ""

  ui <- htmltools::tags$html(
    htmltools::tags$head(
      htmltools::tags$title("LibeRator"),
      if (nzchar(favicon_href)) htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = favicon_href),
      htmltools::tags$script(htmltools::HTML(
        "(function(){try{var t=localStorage.getItem('liber.theme');if(t!=='dark'&&t!=='light'){var l=localStorage.getItem('liberatorTheme');t=l==='dark'?'dark':l==='light'?'light':(matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light');}document.documentElement.setAttribute('data-liber-theme',t);}catch(e){}})();"
      )),
      htmltools::tags$style(htmltools::HTML(
        "html,body{margin:0;min-height:100%;background:#f1f6f6;font-family:'Segoe UI',Arial,sans-serif}html[data-liber-theme='dark'] body{background:#152426}.lator-unlock{min-height:100vh;display:grid;place-items:center;background:radial-gradient(circle at 20% 10%,#dceeee,transparent 35%),#f4f8f8}.lator-unlock-card{width:min(430px,calc(100vw - 40px));background:#fff;border:1px solid #cbdede;border-radius:18px;padding:32px;box-shadow:0 18px 55px rgba(25,74,76,.13)}.lator-unlock-brand{display:flex;align-items:center;gap:13px;margin-bottom:4px}.lator-unlock-brand img{width:52px;height:52px}.lator-unlock-card h1{color:#145c60;margin:0}.lator-unlock-card p{color:#617779;line-height:1.5}.lator-unlock-version{display:inline-block;margin-bottom:10px;color:#617779;font-size:12px}.lator-unlock-card .form-control{border-radius:9px;border-color:#bdd4d4}.lator-unlock-card .btn{width:100%;background:#19787b;color:#fff;border:0;border-radius:9px;margin-top:12px}.lator-safety{font-size:12px;border-left:3px solid #39999a;padding-left:10px;margin-top:20px}"
      ))
    ),
    htmltools::tags$body(shiny::uiOutput("lator_app", container = htmltools::tags$div))
  )

  server <- function(input, output, session) {
    tasks <- .liber_shared_task_registry(session)
    task_signal <- shiny::reactiveVal(0L)
    session_path <- if (isTRUE(session_workspace)) {
      base <- path %||% file.path(tempdir(), "LibeRator-cloud")
      file.path(base, "sessions", gsub("[^A-Za-z0-9_-]", "-", session$token))
    } else path
    if (isTRUE(session_workspace)) {
      session$onSessionEnded(function() {
        unlink(session_path, recursive = TRUE, force = TRUE)
      })
    }
    state <- shiny::reactiveValues(
      workspace = initial_workspace, patient_id = NULL, models = supplied_models,
      endpoints = supplied_endpoints, patient_endpoints = list(),
      model_id = NULL, endpoint_id = NULL,
      drug_id = NULL, endpoint_prompt = 0L,
      regimen = NULL, selected_candidate = NULL, prediction = NULL,
      model_selection = NULL,
      model_library = list(), model_library_loaded = FALSE,
      data_revision = 0L, selection_revision = 0L,
      status = list(level = "info", text = "Workbench ready")
    )
    invalidate_workspace_data <- function() {
      state$data_revision <- as.integer(state$data_revision %||% 0L) + 1L
      invisible(state$data_revision)
    }
    repository <- .lator_application_repository(function() state$workspace)
    require_selection <- function(...) shiny::req(...)
    therapy_service <- .lator_therapy_service(
      state, repository,
      library = list(import = lator_model_from_liberary,
                     select = lator_model_select_from_liberary,
                     list_for_drug = .lator_liberary_models_for_drug),
      defaults = list(models = supplied_models, endpoints = supplied_endpoints,
                      teaching = teaching,
                      teaching_endpoint_id = if (is.null(teaching)) NULL else teaching_endpoint_id),
      capabilities = list(model_library_available = model_library_available,
                          model_library_reason = model_library_reason,
                          model_discovery = model_discovery,
                          model_discovery_reason = model_discovery_reason),
      require_selection = require_selection,
      invalidate_workspace_data = invalidate_workspace_data, library_root = library_root
    )
    evidence_service <- .lator_evidence_service(
      state, repository, therapy_service, require_selection, invalidate_workspace_data
    )
    workflow_service <- .lator_workflow_service(
      state, repository, therapy_service,
      executor = list(
        start = function(...) .liber_shared_task_start(tasks, ...),
        signal = function() task_signal(task_signal() + 1L),
        notify = function() .liber_shared_task_notify(session, "liberator_workbench", tasks),
        cancel = function(id) .liber_shared_task_cancel_request(tasks, id)
      ),
      require_selection = require_selection,
      invalidate_workspace_data = invalidate_workspace_data,
      notify_error = function(message) shiny::showNotification(message, type = "error", duration = 9)
    )
    hydrate <- therapy_service$hydrate
    available_endpoints <- therapy_service$endpoints
    # A pre-unlocked workspace is hydrated while Shiny is constructing the
    # server function, before any observer/render consumer is active. Isolate
    # startup reads from `state` so reactiveValues are never accessed without a
    # reactive context.
    if (isTRUE(auto_unlock_session)) {
      session_workspace_key <- sodium::random(32L)
      on.exit({
        session_workspace_key <- raw()
      }, add = TRUE)
      automatic_workspace <- lator_workspace(
        session_path, key = session_workspace_key, create = TRUE
      )
      state$workspace <- automatic_workspace
      shiny::isolate(hydrate(automatic_workspace))
    } else if (!is.null(initial_workspace)) {
      shiny::isolate(hydrate(initial_workspace))
    }

    output$lator_app <- shiny::renderUI({
      if (is.null(state$workspace)) return(htmltools::tags$div(class = "lator-unlock",
        htmltools::tags$div(class = "lator-unlock-card",
          htmltools::tags$div(class = "lator-unlock-brand",
                             htmltools::tags$img(src = favicon_href, alt = ""),
                             htmltools::tags$h1("LibeRator")),
          htmltools::tags$span(class = "lator-unlock-version",
                              paste0("Version ", utils::packageVersion("LibeRator"))),
          htmltools::tags$p("Unlock or create the encrypted LibeRator workspace."),
          shiny::passwordInput("lator_passphrase", "Workspace passphrase", placeholder = "At least 12 characters"),
          shiny::actionButton("lator_unlock", "Unlock workspace"),
          htmltools::tags$p(
            class = "lator-safety",
            "Research status: LibeRator is being developed for eventual clinical use but is not yet clinically validated. Outputs require qualified human review."
          )
        )
      ))
      liberatorWorkbenchOutput("lator_workbench")
    })

    shiny::observeEvent(input$lator_unlock, {
      tryCatch({
        unlocked_workspace <- lator_workspace(session_path, input$lator_passphrase,
                                              create = TRUE)
        state$workspace <- unlocked_workspace
        hydrate(unlocked_workspace)
      }, error = function(error) shiny::showNotification(conditionMessage(error), type = "error", duration = 8))
    })

    workbench_payload <- shiny::reactive({
      shiny::req(state$workspace)
      state$data_revision
      payload <- .lator_gui_payload(
        state$workspace, state$patient_id, state$models,
        available_endpoints(),
        state$model_id, state$endpoint_id, state$regimen,
        state$selected_candidate, state$prediction, state$status,
        icon = favicon_href,
        task = .liber_shared_task_snapshot(tasks),
        model_selection = state$model_selection,
        selected_drug = state$drug_id,
        endpoint_prompt = state$endpoint_prompt,
        hosted = hosted,
        model_discovery = model_discovery,
        model_discovery_reason = model_discovery_reason,
        model_library = state$model_library,
        model_library_loaded = state$model_library_loaded,
        model_library_available = model_library_available,
        model_library_reason = model_library_reason
      )
      payload$selectionRevision <- state$selection_revision
      payload
    })

    output$lator_workbench <- renderLiberatorWorkbench({
      liberator_workbench(workbench_payload())
    })

    shiny::observeEvent(input$liberator_workbench_event, {
      event <- input$liberator_workbench_event; action <- as.character(event$action %||% "")
      if (!.liber_shared_task_event_current(tasks, event, state$selection_revision)) return()
      tryCatch({
        if (action == "select_patient") {
          therapy_service$handle(action, event)
        } else if (action == "delete_patient") {
          therapy_service$handle(action, event)
        } else if (action == "select_drug") {
          therapy_service$handle(action, event)
        } else if (action == "select_model") {
          therapy_service$handle(action, event)
        } else if (action == "load_model_library") {
          therapy_service$handle(action, event)
        } else if (action == "model_import_library") {
          therapy_service$handle(action, event)
        } else if (action == "model_create_template") {
          therapy_service$handle(action, event)
        } else if (action == "select_endpoint") {
          therapy_service$handle(action, event)
        }
        else if (action == "new_patient") {
          therapy_service$handle(action, event)
        } else if (action == "add_medication") {
          therapy_service$handle(action, event)
        } else if (action == "add_event") {
          evidence_service$handle(action, event)
        } else if (action == "correct_event") {
          evidence_service$handle(action, event)
        } else if (action %in% c(
          "create_endpoint_set", "revise_endpoint_set"
        )) {
          therapy_service$handle(action, event)
        } else if (action %in% c("create_endpoint", "revise_endpoint")) {
          therapy_service$handle(action, event)
        } else if (action == "auto_select_model") {
          therapy_service$handle(action, event)
        } else if (action == "assess") {
          workflow_service$handle(action, event)
        } else if (action == "optimise") {
          workflow_service$handle(action, event)
        } else if (action == "select_regimen") {
          workflow_service$handle(action, event)
        } else if (action == "predict_regimen") {
          workflow_service$handle(action, event)
        } else if (action == "cancel_task") {
          workflow_service$handle(action, event)

        }
      }, error = function(error) {
        state$status <- list(level = "error", text = conditionMessage(error))
        shiny::showNotification(conditionMessage(error), type = "error", duration = 9)
      })
    }, ignoreInit = TRUE)

    shiny::observe({
      task_signal()
      if (!.liber_shared_task_active(tasks)) return()
      shiny::invalidateLater(100, session)
      .liber_shared_task_poll(tasks)
      completed <- .liber_shared_task_take_completed(tasks)
      if (!length(completed)) return()
      for (job in completed) workflow_service$accept(job)
      .liber_shared_task_notify(session, "liberator_workbench", tasks)
    })
  }
  app <- shiny::shinyApp(ui, server)
  if (is.null(launch.browser)) return(app)
  shiny::runApp(app, host = host, port = port, launch.browser = launch.browser)
  invisible(app)
}
