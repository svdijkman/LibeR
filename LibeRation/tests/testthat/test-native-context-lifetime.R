# These tests observe R finalizers, not freed native memory. In particular, the
# old implementation can collect a borrowed tape while its context is alive;
# the guard below must remain before any evaluation after gc().
.native_lifetime_watch <- function(object, counter, label) {
  # Do not capture the factory frame: that would itself keep every owner alive.
  callback_environment <- list2env(
    list(counter = counter, label = label), parent = baseenv()
  )
  callback <- eval(quote(function(object) {
    counter$finalized <- c(counter$finalized, label)
  }), callback_environment)
  reg.finalizer(object, callback, onexit = FALSE)
  invisible(NULL)
}

.native_lifetime_gc <- function() {
  # A context finalizer releases roots; a subsequent collection releases them.
  for (iteration in seq_len(4L)) invisible(gc())
}

.native_lifetime_factory <- function(kind, fail = FALSE, aliased = FALSE) {
  fixture <- estimation_fixture(FALSE)
  context <- .nm_estimation_context_build(
    fixture$model, fixture$data, method = "SAEM"
  )
  counter <- new.env(parent = emptyenv())
  counter$finalized <- character()
  if (!identical(kind, "fixed")) {
    .native_lifetime_watch(context$engine$pointer, counter, "engine")
  }
  tapes <- lapply(context$subjects, function(subject) {
    subject$objective_tape$pointer
  })
  if (aliased) tapes <- rep(tapes[1L], length(tapes))
  distinct <- list()
  for (tape in tapes) {
    if (!any(vapply(distinct, identical, logical(1), tape))) {
      distinct[[length(distinct) + 1L]] <- tape
      .native_lifetime_watch(tape, counter, paste0("tape", length(distinct)))
    }
  }
  subjects <- lapply(context$subjects, function(subject) subject$data_input())
  marker <- new.env(parent = emptyenv())
  if (!identical(kind, "fixed")) {
    .native_lifetime_watch(marker, counter, "subject-data")
  }
  attr(subjects, "lifetime_marker") <- marker
  labels <- c(if (!identical(kind, "fixed")) "engine",
              paste0("tape", seq_along(distinct)),
              if (!identical(kind, "fixed")) "subject-data")
  theta <- as.numeric(context$model$THETAS$Value)
  sigma <- as.numeric(context$model$SIGMAS$Value)
  omega <- as.numeric(context$model$OMEGAS$Value)
  # All public dimension guards pass; failure occurs inside the tape loop,
  # after the old code manually preserved its R roots.
  if (fail) theta <- c(theta, 1)
  common <- list(
    engine_pointer = context$engine$pointer, tape_pointers = tapes,
    subject_data = subjects, n_theta = length(theta), n_eta = context$n_eta,
    n_sigma = length(sigma), n_omega = length(omega), use_ode = FALSE
  )
  construct <- if (identical(kind, "fixed")) {
    function() .liberation_saem_fixed_eta_context_create(
      tapes, matrix(0, context$n_subjects, context$n_eta), length(theta),
      length(sigma), length(omega)
    )
  } else if (identical(kind, "weighted")) {
    function() do.call(.liberation_weighted_eta_context_create, c(
      common, list(reduced_population_tape = FALSE,
                   native_threads = if (aliased) 2L else 1L)
    ))
  } else {
    function() do.call(.liberation_stochastic_eta_context_create, c(
      common, list(initial_theta = theta, initial_sigma = sigma,
                   initial_omega = omega, guard_radius = 0.5,
                   fused_values = FALSE, native_threads = 1L)
    ))
  }
  if (fail) {
    error <- tryCatch({ construct(); NA_character_ }, error = function(error) {
      conditionMessage(error)
    })
    return(list(counter = counter, labels = labels, error = error))
  }
  pointer <- construct()
  eta <- matrix(0, context$n_subjects, context$n_eta)
  if (identical(kind, "fixed")) {
    reference <- .liberation_saem_fixed_eta_context_eval_aggregate(
      pointer, theta, sigma, omega
    )[c("value", "gradient")]
    telemetry <- NULL
  } else if (identical(kind, "weighted")) {
    .liberation_weighted_eta_context_set(
      pointer, rep(list(matrix(0, 1L, context$n_eta)), context$n_subjects),
      rep(list(1), context$n_subjects)
    )
    reference <- .liberation_weighted_eta_context_eval(
      pointer, theta, sigma, omega
    )[c("value", "gradient")]
    telemetry <- .liberation_weighted_eta_context_telemetry(pointer)
  } else {
    reference <- .liberation_stochastic_eta_context_eval(
      pointer, theta, eta, sigma, omega
    )
    telemetry <- .liberation_stochastic_eta_context_telemetry(pointer)
  }
  # Nothing returned may retain context, construct(), tapes, or subjects.
  list(pointer = pointer, counter = counter, labels = labels,
       theta = theta, sigma = sigma, omega = omega, eta = eta,
       reference = reference, telemetry = telemetry)
}

.native_lifetime_check_retention <- function(kind, aliased = FALSE) {
  state <- .native_lifetime_factory(kind, aliased = aliased)
  .native_lifetime_gc()
  released <- state$counter$finalized
  expect_equal(length(released), 0L,
               info = paste(kind, "retains all borrowed roots"))
  # Never dereference a context after its borrowed inputs were finalized. This
  # makes the regression safe to run against the known-defective old binary.
  if (!length(released)) {
    actual <- if (identical(kind, "fixed")) {
      .liberation_saem_fixed_eta_context_eval_aggregate(
        state$pointer, state$theta, state$sigma, state$omega
      )[c("value", "gradient")]
    } else if (identical(kind, "weighted")) {
      .liberation_weighted_eta_context_eval(
        state$pointer, state$theta, state$sigma, state$omega
      )[c("value", "gradient")]
    } else {
      .liberation_stochastic_eta_context_eval(
        state$pointer, state$theta, state$eta, state$sigma, state$omega
      )
    }
    expect_identical(actual, state$reference)
  }
  if (aliased && identical(kind, "weighted")) {
    expect_identical(state$telemetry$native_subject_threads, 1L)
    expect_match(state$telemetry$native_parallel_fallback_reason,
                 "share a mutable CppAD objective tape", fixed = TRUE)
  }
  state$pointer <- NULL
  .native_lifetime_gc()
  expect_setequal(state$counter$finalized, state$labels)
  expect_length(state$counter$finalized, length(state$labels))
}

test_that("weighted contexts own their borrowed inputs until destruction", {
  .native_lifetime_check_retention("weighted")
})

test_that("stochastic contexts own their borrowed inputs until destruction", {
  .native_lifetime_check_retention("stochastic")
})

test_that("aliased tapes retain ownership without changing scheduling policy", {
  .native_lifetime_check_retention("weighted", aliased = TRUE)
  .native_lifetime_check_retention("stochastic", aliased = TRUE)
})

test_that("weighted construction failure releases every acquired R root", {
  state <- .native_lifetime_factory("weighted", fail = TRUE)
  expect_match(state$error, "inconsistent domain", fixed = TRUE)
  .native_lifetime_gc()
  expect_setequal(state$counter$finalized, state$labels)
})

test_that("stochastic construction failure releases every acquired R root", {
  state <- .native_lifetime_factory("stochastic", fail = TRUE)
  expect_match(state$error, "inconsistent domain", fixed = TRUE)
  .native_lifetime_gc()
  expect_setequal(state$counter$finalized, state$labels)
})

test_that("fixed-ETA contexts own tapes independently of R orchestration", {
  .native_lifetime_check_retention("fixed")
  .native_lifetime_check_retention("fixed", aliased = TRUE)
})

test_that("fixed-ETA construction failure releases its borrowed tape roots", {
  state <- .native_lifetime_factory("fixed", fail = TRUE)
  expect_match(state$error, "inconsistent domain", fixed = TRUE)
  .native_lifetime_gc()
  expect_setequal(state$counter$finalized, state$labels)
})
