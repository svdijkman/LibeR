.lity_gui_criterion <- function(type, design) .lity_design_criterion(type, design)

#' Launch the LibeRality optimal-design workbench
#'
#' @param design Initial design; the teaching example is used when omitted.
#' @param criterion Initial criterion.
#' @param queue Optional LibeRties local or remote queue.
#' @param workspace Optional LibeRation workspace path. By default the shared
#'   LibeR workspace is discovered without creating it.
#' @param library_root Optional LibeRary catalogue root.
#' @param host,port,launch.browser Passed to [shiny::runApp()]. Set
#'   `launch.browser = NULL` to return the Shiny application object for hosted
#'   deployment.
#' @return Invisibly, the Shiny app.
#' @export
liberality_gui <- function(design = NULL, criterion = lity_criterion_D(), queue = NULL,
                           workspace = NULL, library_root = NULL,
                           host = "127.0.0.1", port = NULL, launch.browser = TRUE) {
  if (is.null(design)) design <- lity_example()$design
  design <- .lity_design_upgrade(design)
  validation <- lity_validate(design)
  if (!validation$valid) .lity_stop("Cannot launch an invalid design: ", paste(validation$errors, collapse = "; "))
  workspace <- workspace %||% .lity_default_liberation_workspace()
  model_catalogue <- .lity_model_catalogue(workspace, library_root)
  initial_history <- lity_design_history(workspace)
  initial_hash <- .lity_hash(design)
  initial_match <- which(initial_history$design_hash == initial_hash)
  if (length(initial_match)) {
    initial_match <- initial_match[[1L]]
    initial_series <- initial_history$series_id[[initial_match]]
    initial_version <- initial_history$version_id[[initial_match]]
    initial_saved_hash <- initial_hash
  } else {
    initial_series <- ""
    initial_version <- ""
    initial_saved_hash <- ""
  }
  favicon <- system.file("assets", "favicon.svg", package = "LibeRality")
  if (!nzchar(favicon)) favicon <- file.path(getwd(), "LibeRality", "inst", "assets", "favicon.svg")
  prefix <- paste0("liberality-assets-", substr(.lity_id("gui"), 5, 16))
  if (file.exists(favicon)) shiny::addResourcePath(prefix, dirname(favicon))
  favicon_href <- if (file.exists(favicon)) paste0(prefix, "/favicon.svg") else ""
  ui <- htmltools::tags$html(
    htmltools::tags$head(
      htmltools::tags$title("LibeRality"),
      if (nzchar(favicon_href)) htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = favicon_href),
      htmltools::tags$script(htmltools::HTML(
        "(function(){try{var t=localStorage.getItem('liber.theme');if(t!=='dark'&&t!=='light'){var l=localStorage.getItem('LibeRality.theme');t=l==='dark'?'dark':l==='light'?'light':(matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light');}document.documentElement.setAttribute('data-liber-theme',t);}catch(e){}})();"
      )),
      htmltools::tags$style("html,body{margin:0;min-height:100%;background:#f3f5f6;font-family:'Segoe UI',Arial,sans-serif}html[data-liber-theme='dark'] body{background:#111a20}")
    ),
    htmltools::tags$body(liberalityWorkbenchOutput("liberality_workbench"))
  )
  server <- function(input, output, session) {
    tasks <- .liber_shared_task_registry(session)
    task_signal <- shiny::reactiveVal(0L)
    state <- shiny::reactiveValues(
      design = design, criterion = criterion, evaluation = NULL,
      optimisation = NULL, simulation = NULL,
      model_candidate = NULL,
      design_history = initial_history,
      current_series = initial_series,
      current_version = initial_version,
      saved_hash = initial_saved_hash,
      revision = 0L,
      status = list(level = "info", text = "Design workbench ready")
    )
    hosted <- identical(tolower(Sys.getenv("LIBER_HOSTED", "")), "true") ||
      nzchar(Sys.getenv("RSCONNECT_USER", "")) ||
      nzchar(Sys.getenv("SHINYAPPS_ACCOUNT", ""))
    repository <- .lity_application_repository(workspace, library_root)
    design_service <- .lity_design_session(state, repository)
    notify_browser <- function(message) {
      event <- input$liberality_workbench_event
      session$sendCustomMessage("liberality-model-browser", c(list(
        scope = tasks$scope, requestId = event$requestId,
        selectionRevision = event$selectionRevision %||% state$revision
      ), message))
    }
    model_service <- .lity_model_selection_service(
      state, repository, model_catalogue,
      notify_browser = notify_browser
    )
    operation_service <- .lity_design_operation_service(
      state,
      executor = list(
        start = function(...) .liber_shared_task_start(tasks, ...),
        signal = function() task_signal(task_signal() + 1L),
        notify = function() .liber_shared_task_notify(session, "liberality_workbench", tasks),
        report_path = function() tempfile("LibeRality-report-", fileext = ".html"),
        cancel = function(id) .liber_shared_task_cancel_request(tasks, id)
      ),
      queue = queue,
      notify_error = function(message) shiny::showNotification(message, type = "error", duration = 9)
    )
    output$liberality_workbench <- renderLiberalityWorkbench({
      liberality_workbench(.lity_gui_payload(
        state$design, state$criterion, state$evaluation, state$optimisation,
        state$simulation, state$status, favicon_href, !is.null(queue),
        .liber_shared_task_snapshot(tasks), model_catalogue,
        revision = state$revision, hosted = hosted,
        design_history = .lity_design_history_payload(
          state$design_history, state$current_series,
          state$current_version, design_service$dirty()
        )
      ))
    })
    shiny::observeEvent(input$liberality_workbench_event, {
      event <- input$liberality_workbench_event
      action <- as.character(event$action %||% "")
      if (!.liber_shared_task_event_current(tasks, event, state$revision)) return()
      tryCatch({
        if (action == "set_criterion") {
          design_service$handle(action, event)
        } else if (action == "set_design_identity") {
          design_service$handle(action, event)
        } else if (action == "model_preview") {
          model_service$handle(action, event)
        } else if (action == "model_control_preview") {
          model_service$handle(action, event)
        } else if (action == "model_apply") {
          model_service$handle(action, event)
        } else if (action == "model_edit") {
          design_service$handle(action, event)
        } else if (action == "wizard_apply") {
          design_service$handle(action, event)
        } else if (action == "evaluate") {
          operation_service$handle(action, event)
        } else if (action == "edit_arm") {
          design_service$handle(action, event)
        } else if (action == "arm_save") {
          design_service$handle(action, event)
        } else if (action == "arm_delete") {
          design_service$handle(action, event)
        } else if (action == "endpoint_save") {
          design_service$handle(action, event)
        } else if (action == "endpoint_delete") {
          design_service$handle(action, event)
        } else if (action == "scenario_save") {
          design_service$handle(action, event)
        } else if (action == "scenario_delete") {
          design_service$handle(action, event)
        } else if (action == "variable_save") {
          design_service$handle(action, event)
        } else if (action == "variable_delete") {
          design_service$handle(action, event)
        } else if (action == "constraint_save") {
          design_service$handle(action, event)
        } else if (action == "constraint_delete") {
          design_service$handle(action, event)
        } else if (action == "optimise") {
          operation_service$handle(action, event)
        } else if (action == "simulate") {
          operation_service$handle(action, event)
        } else if (action == "queue") {
          operation_service$handle(action, event)
        } else if (action == "design_save_version") {
          design_service$handle(action, event)
        } else if (action == "design_switch") {
          design_service$handle(action, event)
        } else if (action == "save") {
          design_service$handle(action, event)
        } else if (action == "load") {
          design_service$handle(action, event)
        } else if (action == "report") {
          operation_service$handle(action, event)
        } else if (action == "reset") {
          design_service$handle(action, event)
        } else if (action == "cancel_task") {
          operation_service$handle(action, event)

        }
      }, error = function(error) {
        state$status <- list(level = "error", text = conditionMessage(error))
        if (action %in% c("model_preview", "model_control_preview", "model_apply")) {
          notify_browser(list(
            busy = FALSE, applied = FALSE, error = conditionMessage(error)
          ))
        }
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
      for (job in completed) operation_service$accept(job)
      .liber_shared_task_notify(session, "liberality_workbench", tasks)
    })
  }
  app <- shiny::shinyApp(ui, server)
  if (is.null(launch.browser)) return(app)
  shiny::runApp(app, host = host, port = port, launch.browser = launch.browser)
  invisible(app)
}
