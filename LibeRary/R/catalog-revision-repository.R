.library_version_next <- function(version) {
  parts <- suppressWarnings(as.integer(strsplit(as.character(version %||% "0.0.0"), "[.]", fixed = FALSE)[[1L]]))
  if (length(parts) != 3L || anyNA(parts)) parts <- c(0L, 0L, 0L)
  paste(parts[[1L]], parts[[2L]], parts[[3L]] + 1L, sep = ".")
}

.library_bibtex <- function(metadata, library_id) {
  meta <- ingest_coalesce_metadata(metadata)
  authors <- as.character(unlist(metadata$authors %||% character()))
  author <- if (length(authors)) paste(authors, collapse = " and ") else "Unknown"
  clean <- function(x) gsub("[{}]", "", as.character(x %||% ""))
  c(paste0("@article{", library_id, ","), paste0("  title = {", clean(meta$title), "},"),
    paste0("  author = {", clean(author), "},"), paste0("  journal = {", clean(meta$journal), "},"),
    paste0("  year = {", clean(meta$year), "},"),
    if (nzchar(meta$doi)) paste0("  doi = {", clean(meta$doi), "},") else NULL,
    if (nzchar(meta$pmid)) paste0("  pmid = {", clean(meta$pmid), "}") else "  note = {LibeRary literature entry}",
    "}")
}

.library_copy_tree <- function(source, destination) {
  dir.create(destination, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(source)) return(invisible(TRUE))
  items <- list.files(source, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (length(items) && !all(file.copy(items, destination, recursive = TRUE, copy.date = TRUE))) {
    stop("Unable to prepare a transactional catalogue copy.", call. = FALSE)
  }
  invisible(TRUE)
}

.library_swap_catalog_entry <- function(staged, destination, catalog_dir) {
  parent <- dirname(destination)
  backup <- file.path(parent, paste0(".", basename(destination), "-backup-", Sys.getpid(), "-", sample.int(1e9, 1L)))
  had_existing <- dir.exists(destination)
  if (had_existing && !file.rename(destination, backup)) {
    stop("Unable to move the current catalogue entry into transactional backup.", call. = FALSE)
  }
  if (!file.rename(staged, destination)) {
    if (had_existing) file.rename(backup, destination)
    stop("Unable to activate the staged catalogue entry.", call. = FALSE)
  }
  index_error <- tryCatch({
    .library_rebuild_index(catalog_dir)
    NULL
  }, error = identity)
  if (inherits(index_error, "error")) {
    failed <- file.path(parent, paste0(".", basename(destination), "-failed-", Sys.getpid(), "-", sample.int(1e9, 1L)))
    file.rename(destination, failed)
    if (had_existing) file.rename(backup, destination)
    try(.library_rebuild_index(catalog_dir), silent = TRUE)
    unlink(failed, recursive = TRUE, force = TRUE)
    stop("Catalogue index update failed; the prior entry was restored: ",
         conditionMessage(index_error), call. = FALSE)
  }
  if (had_existing) unlink(backup, recursive = TRUE, force = TRUE)
  invisible(TRUE)
}


# Root-bound catalogue revision repository. The supplied builder receives only
# a staged directory and immutable prior revision, never the active entry.
# Existing archive, rollback/index and cleanup ordering is retained.
.library_catalog_repository <- function(root) {
  transaction <- function(operation) .library_with_lock(root, operation())
  revise <- function(library_id, status, overwrite, build) {
    transaction(function() {
      final_entry_dir <- .library_entry_dir(library_id, root)
      old_manifest <- if (file.exists(file.path(final_entry_dir, "manifest.json")))
        jsonlite::fromJSON(file.path(final_entry_dir, "manifest.json"), simplifyVector = FALSE) else NULL
      if (!is.null(old_manifest) && !isTRUE(overwrite)) stop("Catalogue entry already exists: ", library_id)
      if (!is.null(old_manifest) && identical(old_manifest$status, "validated") && status != "validated") {
        stop("A validated entry cannot be overwritten by an unreviewed extraction.")
      }
      version <- if (is.null(old_manifest)) "1.0.0" else .library_version_next(old_manifest$version)
      entry_dir <- file.path(dirname(final_entry_dir), paste0(".", library_id, "-stage-", Sys.getpid(), "-", sample.int(1e9, 1L)))
      if (is.null(old_manifest)) dir.create(entry_dir, recursive = TRUE, showWarnings = FALSE) else
        .library_copy_tree(final_entry_dir, entry_dir)
      stage_active <- TRUE
      on.exit(if (isTRUE(stage_active)) unlink(entry_dir, recursive = TRUE, force = TRUE), add = TRUE)
      if (!is.null(old_manifest)) {
        archive <- file.path(entry_dir, "versions", old_manifest$version %||% "unknown")
        dir.create(archive, recursive = TRUE, showWarnings = FALSE)
        for (name in c("manifest.json", "model.ctl", "references.bib")) {
          source <- file.path(entry_dir, name)
          if (file.exists(source) && !file.exists(file.path(archive, name))) file.copy(source, archive)
        }
        old_extraction <- file.path(entry_dir, "extraction")
        archived_extraction <- file.path(archive, "extraction")
        if (dir.exists(old_extraction) && !dir.exists(archived_extraction)) {
          dir.create(archived_extraction, recursive = TRUE, showWarnings = FALSE)
          artefacts <- list.files(old_extraction, all.files = TRUE, no.. = TRUE, full.names = TRUE)
          if (length(artefacts) && !all(file.copy(artefacts, archived_extraction, recursive = TRUE))) {
            stop("Unable to archive the prior extraction audit for ", library_id, ".")
          }
        }
        old_reproduction <- file.path(entry_dir, "reproduction")
        archived_reproduction <- file.path(archive, "reproduction")
        if (dir.exists(old_reproduction) && !dir.exists(archived_reproduction)) {
          dir.create(archived_reproduction, recursive = TRUE, showWarnings = FALSE)
          artefacts <- list.files(old_reproduction, all.files = TRUE, no.. = TRUE, full.names = TRUE)
          if (length(artefacts) && !all(file.copy(artefacts, archived_reproduction, recursive = TRUE))) {
            stop("Unable to archive the prior reproduction audit for ", library_id, ".")
          }
        }
      }
      built <- build(entry_dir, old_manifest, version)
      .library_swap_catalog_entry(entry_dir, final_entry_dir, root)
      stage_active <- FALSE
      mapping <- built$mapping
      reproduction <- built$reproduction
      list(library_id = library_id, entry_dir = final_entry_dir,
           manifest_path = file.path(final_entry_dir, "manifest.json"),
           ctl_path = file.path(final_entry_dir, "model.ctl"), version = version,
           mapping = mapping, reproduction = reproduction)
    })
  }
  list(
    read_manifest = function(id) .library_read_manifest(id, root),
    read_index = function() .library_read_index(root),
    transaction = transaction,
    revise = revise
  )
}
