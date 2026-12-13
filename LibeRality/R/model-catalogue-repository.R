# Model-source repository: built-ins, LibeRation workspaces and LibeRary catalogues.
.lity_default_liberation_workspace <- function() {
  configured <- Sys.getenv("LIBERATION_WORKSPACE", "")
  if (!nzchar(configured)) configured <- getOption("LibeRation.workspace", "")
  if (nzchar(configured)) return(path.expand(configured))
  home <- path.expand(Sys.getenv("USERPROFILE", unset = "~"))
  base <- if (.Platform$OS.type == "windows") file.path(home, "Documents") else home
  file.path(base, "LibeR", "workspace")
}

.lity_model_record <- function(id, source, label, subtitle = "", group = "",
                               status = "", advan = NA_integer_,
                               trans = NA_integer_, family = "",
                               parameter_source = "", reviewed = TRUE,
                               metadata = list(), pred_mode = "",
                               type_label = "") {
  list(
    id = id, key = paste(source, id, sep = ":"),
    source = source, label = label, subtitle = subtitle, group = group,
    status = status, advan = as.integer(advan), trans = as.integer(trans),
    family = family, parameterSource = parameter_source,
    predMode = pred_mode, typeLabel = type_label,
    reviewed = isTRUE(reviewed), metadata = metadata
  )
}

.lity_builtin_catalogue <- function() {
  example <- lity_example()$design$model
  example_route <- .lity_model_route(example)
  records <- list(.lity_model_record(
    "teaching-oral-pk", "builtin", "One-compartment oral PK",
    "ADVAN2 / TRANS2 teaching model", "Teaching examples", "Built-in",
    example$ADVAN, example$TRANS, "Continuous PK", "template values",
    metadata = list(kind = "teaching"),
    pred_mode = example_route$mode, type_label = example_route$label
  ))
  templates <- tryCatch(LibeRation::nm_structural_templates(), error = function(e) NULL)
  if (is.null(templates) || !nrow(templates)) return(records)
  for (i in seq_len(nrow(templates))) {
    template <- as.character(templates$template[[i]])
    model <- LibeRation::nm_model_template(template)
    route <- .lity_model_route(model)
    label <- as.character(templates$model[[i]] %||% .lity_model_name(
      model, gsub("_", " ", template)
    ))
    records[[length(records) + 1L]] <- .lity_model_record(
      template, "builtin", label,
      as.character(templates$notes[[i]] %||% ""), "LibeRation templates",
      "Built-in", model$ADVAN, model$TRANS, .lity_model_family(model),
      "template values", metadata = list(kind = "template", template = template),
      pred_mode = route$mode, type_label = route$label
    )
  }
  records
}

.lity_liberation_catalogue <- function(workspace) {
  workspace_path <- if (inherits(workspace, "nm_workspace")) {
    workspace$path
  } else if (!is.null(workspace)) {
    path.expand(as.character(workspace)[[1L]])
  } else ""
  if (!nzchar(workspace_path) || !dir.exists(workspace_path)) {
    return(list(records = list(), message = "No LibeRation workspace was found."))
  }
  ws <- if (inherits(workspace, "nm_workspace")) workspace else
    tryCatch(LibeRation::nm_workspace(workspace), error = identity)
  if (inherits(ws, "error")) return(list(records = list(), message = conditionMessage(ws)))
  projects <- tryCatch(LibeRation::nm_project_list(ws), error = identity)
  if (inherits(projects, "error") || !nrow(projects)) {
    return(list(records = list(), message = "The LibeRation workspace contains no projects."))
  }
  records <- list()
  for (i in seq_len(nrow(projects))) {
    project_id <- as.character(projects$id[[i]])
    project_name <- as.character(projects$name[[i]])
    entries <- tryCatch(LibeRation::nm_project_list(ws, project_id), error = function(e) NULL)
    if (is.null(entries) || !nrow(entries)) next
    label_by_id <- stats::setNames(as.character(entries$label), as.character(entries$id))
    for (j in seq_len(nrow(entries))) {
      entry <- entries[j, , drop = FALSE]
      if (!isTRUE(entry$has_model[[1L]])) next
      kind <- as.character(entry$entry_type[[1L]] %||% "version")
      result_type <- as.character(entry$result_type[[1L]] %||% "")
      if (kind == "run" && !identical(result_type, "estimation")) next
      parent <- as.character(entry$parent_id[[1L]] %||% "")
      parent_label <- if (nzchar(parent) && parent %in% names(label_by_id)) {
        unname(label_by_id[[parent]])
      } else ""
      subtitle <- if (kind == "run") {
        paste(c(parent_label, as.character(entry$method[[1L]] %||% "estimation"),
                "final estimates"), collapse = " / ")
      } else "Model version / initial estimates"
      records[[length(records) + 1L]] <- .lity_model_record(
        as.character(entry$id[[1L]]), "liberation", as.character(entry$label[[1L]]),
        subtitle, project_name, if (kind == "run") "Completed run" else "Model version",
        parameter_source = if (kind == "run") "final estimates" else "initial estimates",
        metadata = list(project = project_id, projectName = project_name,
                        snapshot = as.character(entry$id[[1L]]), entryType = kind,
                        parent = parent, parentLabel = parent_label)
      )
    }
  }
  list(records = records, message = if (length(records)) "" else
    "No model versions or completed estimation runs were found.")
}

.lity_liberary_catalogue <- function(root = NULL) {
  if (!requireNamespace("LibeRary", quietly = TRUE)) {
    return(list(records = list(), message = "Install LibeRary to browse extracted models."))
  }
  arguments <- list()
  if (!is.null(root) && nzchar(as.character(root)[[1L]])) arguments$root <- root
  entries <- tryCatch(do.call(LibeRary::library_list, arguments), error = identity)
  if (inherits(entries, "error")) {
    return(list(records = list(), message = conditionMessage(entries)))
  }
  records <- lapply(seq_len(nrow(entries)), function(i) {
    entry <- entries[i, , drop = FALSE]
    status <- as.character(entry$status[[1L]] %||% "")
    reviewed <- isTRUE(entry$qualified[[1L]]) ||
      status %in% c("validated", "review", "reviewed", "published", "qualified")
    .lity_model_record(
      as.character(entry$library_id[[1L]]), "liberary",
      as.character(entry$title[[1L]] %||% entry$library_id[[1L]]),
      paste(Filter(nzchar, c(as.character(entry$compound[[1L]] %||% ""),
                             as.character(entry$population[[1L]] %||% ""))),
            collapse = " / "),
      as.character(entry$compound[[1L]] %||% "Catalogue"), status,
      entry$advan[[1L]], entry$trans[[1L]],
      as.character(entry$model_type[[1L]] %||% ""),
      "published values", reviewed,
      metadata = list(libraryId = as.character(entry$library_id[[1L]]),
                      confidence = as.numeric(entry$confidence_overall[[1L]] %||% NA_real_),
                      qualified = isTRUE(entry$qualified[[1L]]),
                      blockers = as.character(entry$qualification_blockers[[1L]] %||% ""))
    )
  })
  list(records = records, message = if (length(records)) "" else
    "The LibeRary catalogue contains no entries.")
}

.lity_model_catalogue <- function(workspace = NULL, library_root = NULL) {
  liberation <- .lity_liberation_catalogue(workspace)
  liberary <- .lity_liberary_catalogue(library_root)
  list(
    records = c(.lity_builtin_catalogue(), liberation$records, liberary$records),
    messages = list(liberation = liberation$message, liberary = liberary$message),
    workspace = as.character(workspace %||% ""),
    libraryRoot = as.character(library_root %||% "")
  )
}

.lity_resolve_model_record <- function(record, workspace = NULL,
                                       library_root = NULL) {
  source <- as.character(record$source)[[1L]]
  if (identical(source, "builtin")) {
    if (identical(record$id, "teaching-oral-pk")) {
      model <- lity_example()$design$model
      template <- "teaching-oral-pk"
    } else {
      model <- LibeRation::nm_model_template(as.character(record$id)[[1L]])
      template <- as.character(record$id)[[1L]]
    }
    provenance <- list(source = "Built-in", template = template,
                       label = record$label, parameter_source = "template values",
                       imported_at = .lity_now())
    attr(model, "lity_provenance") <- provenance
    return(list(model = model, provenance = provenance))
  }
  if (identical(source, "liberation")) {
    if (is.null(workspace)) .lity_stop("No LibeRation workspace is configured.")
    metadata <- record$metadata
    model <- lity_model_from_liberation(
      workspace, metadata$project, metadata$snapshot,
      use_estimates = identical(metadata$entryType, "run")
    )
    provenance <- attr(model, "liberation_provenance", exact = TRUE)
    provenance$label <- paste(metadata$projectName, record$label, sep = " / ")
    return(list(model = model, provenance = provenance))
  }
  if (identical(source, "liberary")) {
    model <- lity_model_from_liberary(
      record$metadata$libraryId, root = library_root,
      allow_draft = !isTRUE(record$reviewed)
    )
    provenance <- attr(model, "library_provenance", exact = TRUE)
    provenance$source <- "LibeRary"
    provenance$label <- record$label
    provenance$parameter_source <- "published values"
    return(list(model = model, provenance = provenance))
  }
  .lity_stop("Unsupported model source.")
}
