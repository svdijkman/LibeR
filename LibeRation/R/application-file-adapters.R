# File/format adapters for user-provided model data and report documents.
.liber_report_uploaded_text <- function(name, data) {
  name <- basename(as.character(name %||% "source.txt"))
  raw <- jsonlite::base64_dec(sub("^data:[^,]*,", "", as.character(data %||% "")))
  if (!length(raw)) .nm_stop("The uploaded report source is empty.")
  path <- tempfile(fileext = paste0(".", tolower(tools::file_ext(name))))
  on.exit(unlink(path, force = TRUE), add = TRUE)
  connection <- file(path, open = "wb")
  tryCatch(writeBin(raw, connection), finally = close(connection))
  extension <- tolower(tools::file_ext(path))
  if (extension == "pdf") {
    if (!requireNamespace("pdftools", quietly = TRUE)) {
      .nm_stop("Reading PDF source documents requires the optional `pdftools` package.")
    }
    return(paste(pdftools::pdf_text(path), collapse = "\n\n"))
  }
  .nm_report_document_text(path)
}
.liber_read_dataset_command <- function(text, filename = "data.csv", name = basename(filename)) {
  connection <- textConnection(as.character(text))
  on.exit(close(connection), add = TRUE)
  frame <- if (grepl("[.]csv$", tolower(filename))) {
    utils::read.csv(connection, check.names = FALSE)
  } else utils::read.table(connection, header = TRUE, check.names = FALSE)
  dataset <- nm_dataset(frame)
  attr(dataset, "name") <- name
  dataset
}

.liber_report_default_directory <- function(workspace, project = NULL) {
  root <- file.path(.nm_workspace_path(workspace), "reports")
  if (!is.null(project) && length(project) && nzchar(as.character(project)[[1L]])) {
    root <- file.path(root, as.character(project)[[1L]])
  }
  normalizePath(root, winslash = "/", mustWork = FALSE)
}
