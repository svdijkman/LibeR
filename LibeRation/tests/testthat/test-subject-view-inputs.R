test_that("subject scans preserve offsets, observation masks and input lifetimes", {
  released <- FALSE
  on_release <- function(marker) released <<- TRUE
  view <- local({
    data <- data.frame(
      .ID_INDEX = rep(1:3, c(2L, 7L, 1L)), IDX = 1:10,
      EVID = c(0L, 0L, 1L, rep(0L, 7L)),
      MDV = c(FALSE, TRUE, FALSE, FALSE, TRUE, NA, rep(FALSE, 4L)),
      DV = c(2, 3, 4, 5, 6, 7, NA_real_, Inf, 9, NaN),
      FLAG = rep(c(NA, TRUE, FALSE), length.out = 10L)
    )
    marker <- new.env(parent = emptyenv())
    reg.finalizer(marker, on_release)
    attr(data, "lifetime_marker") <- marker
    store <- .nm_subject_store(data)
    subject <- .nm_subject_store_view(store, 2L)
    copied <- data[3:9, , drop = FALSE]
    expect_identical(
      .liberation_subject_view_signature(subject, ".ID_INDEX", TRUE),
      .liberation_subject_view_signature(copied, ".ID_INDEX", TRUE)
    )
    expect_identical(store$materializations, 0L)
    subject
  })

  # Only the descriptor's native store still owns the source frame.
  invisible(gc())
  expect_false(released)
  if (!released) {
    expect_identical(.liberation_subject_observation_counts(view$pointer), c(1L, 2L, 0L))
    expect_identical(.liberation_subject_observation_count(view), 2L)
    projected <- .nm_subject_view_project(
      view, c(".ID_INDEX", "IDX", "FLAG", "absent"), observed_only = TRUE
    )
    expect_identical(attr(projected, "rows"), c(1L, 6L))
    expect_identical(projected$.ID_INDEX, c(1, 1))
    expect_identical(projected$IDX, c(4, 9))
    expect_identical(projected$FLAG, c(NA_real_, 0))
    expect_null(projected$absent)
    expect_identical(.nm_subject_view_project(view, "DV", TRUE, TRUE)$DV, 5)
  }
  rm(view)
  # The pointer and then the preserved frame can be collected in separate GCs.
  for (i in seq_len(3L)) invisible(gc())
  expect_true(released)
})

test_that("observation scans bind only the columns required by a row", {
  dose <- data.frame(EVID = 1L)
  missing <- data.frame(EVID = 0L, MDV = TRUE)
  expect_identical(.liberation_subject_observation_counts(list(dose, missing)), c(0L, 0L))
  expect_identical(.nm_subject_view_project(dose, "EVID", TRUE)$EVID, numeric())
  expect_error(.liberation_subject_observation_count(data.frame(EVID = 0L, MDV = FALSE)),
               "PRED input 'DV'", fixed = TRUE)
})

test_that("logical signature inputs do not allocate a parent vector per row", {
  skip_if_not(isTRUE(capabilities("profmem")))
  data <- data.frame(.ID_INDEX = rep(1:8, each = 256L),
                     FLAG = rep(c(TRUE, NA, FALSE), length.out = 2048L))
  view <- .nm_subject_store_view(.nm_subject_store(data), 8L)
  reference <- .liberation_subject_view_signature(view, character())

  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  parent_bytes <- 4 * nrow(data)
  utils::Rprofmem(path, threshold = parent_bytes - 1L)
  actual <- tryCatch(.liberation_subject_view_signature(view, character()),
                     finally = utils::Rprofmem(NULL))
  expect_identical(actual, reference)
  # Allow occasional profiler or dispatch allocations. Per-row coercion of
  # the logical parent would allocate 256 vectors of at least this size.
  sizes <- suppressWarnings(as.numeric(sub(" .*", "", readLines(path))))
  expect_lt(sum(sizes >= parent_bytes, na.rm = TRUE), 8L)
})
