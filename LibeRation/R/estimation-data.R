# Subject-data execution port: canonical stores, immutable row views, projection
# and worker registry. No estimator schedules or objective arithmetic live here.

.nm_parallel_registry <- new.env(parent = emptyenv())

.nm_parallel_worker_state <- function() {
  state <- .nm_parallel_registry$state
  if (!is.environment(state)) {
    .nm_stop("Parallel estimation worker state is not initialized.")
  }
  state
}

.nm_subject_data <- function(data, subject) {
  out <- as.data.frame(data[data$.ID_INDEX == subject, , drop = FALSE])
  internal <- intersect(c(".ID_INDEX", ".source_row", ".generated", ".sort_priority"), names(out))
  out[internal] <- NULL
  nm_dataset(out)
}

.nm_subject_store <- function(data) {
  index <- as.integer(data$.ID_INDEX)
  subject_ids <- unique(index)
  if (!length(subject_ids) || anyNA(subject_ids)) {
    .nm_stop("A shared subject-data store requires valid subject indices.")
  }
  starts <- c(1L, which(diff(index) != 0L) + 1L)
  lengths <- diff(c(starts, length(index) + 1L))
  if (!identical(index[starts], subject_ids) ||
      anyDuplicated(index[starts]) || length(starts) != length(subject_ids)) {
    .nm_stop("Subject rows must be contiguous in the normalized dataset.")
  }
  store <- new.env(parent = emptyenv())
  store$data <- data
  store$subject_ids <- subject_ids
  store$starts <- unname(starts)
  store$lengths <- unname(lengths)
  store$pointer <- .liberation_subject_store_create(
    data, as.integer(store$starts), as.integer(store$lengths)
  )
  store$metadata <- new.env(parent = emptyenv())
  store$metadata$columns <- names(data)
  store$materializations <- 0L
  store$projections <- 0L
  class(store) <- c("nm_subject_store", "environment")
  store
}

.nm_subject_store_view <- function(store, subject) {
  if (!inherits(store, "nm_subject_store")) {
    .nm_stop("Invalid shared subject-data store.")
  }
  subject <- as.integer(subject)
  if (length(subject) != 1L || is.na(subject) || subject < 1L ||
      subject > length(store$subject_ids)) {
    .nm_stop("Subject view is outside the shared data store.")
  }
  structure(
    list(
      pointer = store$pointer, subject = subject,
      rows = as.integer(store$lengths[[subject]]), metadata = store$metadata
    ),
    class = "nm_subject_view"
  )
}

.nm_subject_store_data <- function(store, subject) {
  if (!inherits(store, "nm_subject_store")) {
    .nm_stop("Invalid shared subject-data store.")
  }
  subject <- as.integer(subject)
  if (length(subject) != 1L || is.na(subject) || subject < 1L ||
      subject > length(store$subject_ids)) {
    .nm_stop("Subject view is outside the shared data store.")
  }
  store$materializations <- store$materializations + 1L
  rows <- seq.int(store$starts[[subject]], length.out = store$lengths[[subject]])
  out <- as.data.frame(store$data[rows, , drop = FALSE])
  internal <- intersect(
    c(".ID_INDEX", ".source_row", ".generated", ".sort_priority"), names(out)
  )
  out[internal] <- NULL
  nm_dataset(out)
}

.nm_subject_view_project <- function(view, columns, observed_only = FALSE,
                                     first_only = FALSE) {
  store <- attr(view, "store", exact = TRUE)
  if (inherits(store, "nm_subject_store")) {
    store$projections <- store$projections + 1L
  }
  .liberation_subject_view_project(
    view, unique(as.character(columns)), isTRUE(observed_only),
    isTRUE(first_only)
  )
}

.nm_subject_store_chunk <- function(store, subjects) {
  subjects <- as.integer(subjects)
  if (!length(subjects)) return(NULL)
  first <- store$starts[[subjects[[1L]]]]
  last_subject <- tail(subjects, 1L)
  last <- store$starts[[last_subject]] + store$lengths[[last_subject]] - 1L
  raw <- as.data.frame(store$data[seq.int(first, last), , drop = FALSE])
  raw$.ID_INDEX <- match(raw$.ID_INDEX, unique(raw$.ID_INDEX))
  rownames(raw) <- NULL
  attr(raw, "addl_materialized") <- TRUE
  class(raw) <- unique(c("nm_dataset", class(raw)))
  raw
}

.nm_context_observation_counts <- function(context) {
  source <- if (!is.null(context$subject_store)) {
    context$subject_store$pointer
  } else {
    lapply(context$subjects, function(evaluator) evaluator$data_input())
  }
  as.integer(.liberation_subject_observation_counts(source))
}

.nm_subject_dynamic_input <- function(evaluator, interaction = TRUE) {
  value <- if (isTRUE(interaction)) evaluator$objective_dynamic else
    evaluator$noninteraction_dynamic
  if (!is.null(value)) return(value)
  value <- evaluator$data_input
  if (is.function(value)) value <- value()
  if (is.null(value)) {
    .nm_stop("Subject evaluator does not expose dynamic input data.")
  }
  value
}
