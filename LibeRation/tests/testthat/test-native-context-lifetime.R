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

.native_lifetime_factory <- function(kind, fail = FALSE, aliased = FALSE,
                                     ode = FALSE, other_owners = FALSE) {
  fixture <- if (ode) .weighted_ode_fixture(13L) else estimation_fixture(FALSE)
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
    n_sigma = length(sigma), n_omega = length(omega), use_ode = ode
  )
  construct <- if (identical(kind, "fixed")) {
    function() .liberation_saem_fixed_eta_context_create(
      tapes, matrix(0, context$n_subjects, context$n_eta), length(theta),
      length(sigma), length(omega)
    )
  } else if (identical(kind, "weighted")) {
    function() do.call(.liberation_weighted_eta_context_create, c(
      common, list(reduced_population_tape = ode,
                   native_threads = if (aliased || ode) 2L else 1L)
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
    install <- function(target) .liberation_weighted_eta_context_set(
      target, rep(list(matrix(0, 1L, context$n_eta)), context$n_subjects),
      rep(list(1), context$n_subjects))
    install(pointer)
    # Leave the ODE context unrecorded until after the inputs are collected.
    baseline <- if (ode) construct() else pointer
    if (ode) install(baseline)
    reference <- .liberation_weighted_eta_context_eval(
      baseline, theta, sigma, omega
    )[c("value", "gradient")]
    telemetry <- .liberation_weighted_eta_context_telemetry(pointer)
  } else {
    reference <- .liberation_stochastic_eta_context_eval(
      pointer, theta, eta, sigma, omega
    )
    telemetry <- .liberation_stochastic_eta_context_telemetry(pointer)
  }
  # Only the explicit extra owners below may keep the source tapes alive.
  if (other_owners) {
    fixed <- .liberation_saem_fixed_eta_context_create(
      tapes, eta, length(theta), length(sigma), length(omega)
    )
  }
  list(pointer = pointer, counter = counter, labels = labels,
       theta = theta, sigma = sigma, omega = omega, eta = eta,
       caller = if (other_owners) tapes, fixed = if (other_owners) fixed,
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

.native_ode_eval <- function(state, first = 0, second = 0, omega = state$omega) {
  .liberation_stochastic_eta_context_eval(
    state$pointer, state$theta, matrix(c(first, second), ncol = 1L),
    state$sigma, omega
  )
}

# Stop before replaying if a still-borrowed object could have been collected.
.native_expect_finalized <- function(state, expected = character()) {
  .native_lifetime_gc()
  actual <- sort(state$counter$finalized)
  expect_identical(actual, sort(expected))
  if (length(setdiff(actual, expected))) stop("A borrowed input was collected")
}

test_that("stochastic retaping retires only successfully replaced tape slots", {
  old <- options(LibeRation.profile_tape_roots = FALSE)
  on.exit(options(old), add = TRUE)
  for (aliased in c(FALSE, TRUE)) {
    options(LibeRation.profile_tape_roots = FALSE)
    state <- .native_lifetime_factory("stochastic", aliased = aliased, ode = TRUE)
    expect_null(state$telemetry$tape_profile)
    options(LibeRation.profile_tape_roots = TRUE)
    profile <- function() .liberation_stochastic_eta_context_telemetry(
      state$pointer
    )$tape_profile
    expect_equal(profile()$distinct_roots, if (aliased) 1 else 2)
    # Invalid OMEGA fails inside CppAD recording after the guard fires.
    expect_error(.native_ode_eval(state, 0.7, omega = -1), "positive definite")
    .native_expect_finalized(state)
    expect_equal(profile()$borrowed_slots, 2)
    expect_identical(.native_ode_eval(state), state$reference)

    first <- .native_ode_eval(state, 0.7)
    released <- if (aliased) character() else "tape1"
    .native_expect_finalized(state, released)
    expect_equal(profile()$borrowed_slots, 1)
    expect_equal(profile()$owned_tapes, 1)
    expect_identical(.native_ode_eval(state, 0.7), first)

    both <- .native_ode_eval(state, 0.7, 0.7)
    .native_expect_finalized(state, grep("^tape", state$labels, value = TRUE))
    expect_equal(profile()$borrowed_slots, 0)
    expect_equal(profile()$owned_tapes, 2)
    expect_identical(.native_ode_eval(state, 0.7, 0.7), both)
    expect_identical(.native_ode_eval(state), state$reference)
    state$pointer <- NULL
    .native_expect_finalized(state, state$labels)
  }
})

test_that("retaping leaves the caller and independent fixed-ETA owners intact", {
  state <- .native_lifetime_factory("stochastic", ode = TRUE, other_owners = TRUE)
  fixed <- function() .liberation_saem_fixed_eta_context_eval_aggregate(
    state$fixed, state$theta, state$sigma, state$omega
  )[c("value", "gradient")]
  reference <- fixed()
  .native_ode_eval(state, 0.7, 0.7)
  expect_identical(vapply(state$caller, typeof, ""), rep("externalptr", 2L))
  state$caller <- NULL
  .native_expect_finalized(state)
  expect_identical(fixed(), reference)
  state$fixed <- NULL
  .native_expect_finalized(state, c("tape1", "tape2"))
  expect_identical(.native_ode_eval(state), state$reference)
})

test_that("weighted ODE workers use private tapes after input finalization", {
  old <- options(LibeRation.profile_tape_roots = TRUE)
  on.exit(options(old), add = TRUE)
  state <- .native_lifetime_factory("weighted", ode = TRUE)
  expect_equal(state$telemetry$tape_profile$borrowed_slots, 0)
  expect_equal(state$telemetry$tape_profile$owned_tapes, 0)
  .native_expect_finalized(state, c("tape1", "tape2"))
  evaluate <- function(omega) .liberation_weighted_eta_context_eval(
    state$pointer, state$theta, state$sigma, omega
  )[c("value", "gradient")]
  expect_error(evaluate(-1), "positive definite")
  .native_expect_finalized(state, c("tape1", "tape2"))
  expect_identical(evaluate(state$omega), state$reference)
  telemetry <- .liberation_weighted_eta_context_telemetry(state$pointer)
  expect_identical(telemetry$native_subject_threads, 2L)
  expect_gt(telemetry$cppad_subject_dispatches, 0)
  expect_false(telemetry$reduced_population_requested)
  expect_equal(telemetry$tape_profile$owned_tapes, 2)
  expect_gt(telemetry$tape_profile$cppad_inuse_bytes, 0)
  expect_gte(telemetry$tape_profile$cppad_cached_bytes, 0)
  state$pointer <- NULL
  .native_expect_finalized(state, state$labels)
})

test_that("GQ retains its stochastic context while evaluators replace their tapes", {
  old <- options(LibeRation.tape_guard_radius = 0.1)
  on.exit(options(old), add = TRUE)
  state <- local({
    fixture <- .weighted_ode_fixture(13L)
    context <- .nm_estimation_context_build(fixture$model, fixture$data, method = "GQ")
    counter <- new.env(parent = emptyenv())
    counter$finalized <- character()
    for (i in 1:2) {
      .native_lifetime_watch(context$subjects[[i]]$objective_tape$pointer,
                             counter, paste0("tape", i))
    }
    stochastic <- .nm_stochastic_eta_context(context)
    .native_lifetime_watch(stochastic, counter, "stochastic")
    map <- .nm_outer_map(context$model)
    mu <- .nm_mu_specialization(context, map, enabled = TRUE)
    nodes <- .nm_gq_design(context, order = 3L)$normals[[1L]]
    pointer <- .liberation_gq_context_create(
      stochastic, .nm_bayes_cpp_map_config(context, map, mu), nodes,
      attr(nodes, "log_measure"), attr(nodes, "measure_sign"), FALSE, 40L, 1e-7
    )
    reference <- .liberation_gq_context_eval(pointer, map$start, TRUE)
    expect_true(reference$valid)
    expect_gte(.liberation_stochastic_eta_context_telemetry(stochastic)$tape_retapes, 2L)
    .native_expect_finalized(list(counter = counter))
    p <- map$decode(map$start)
    for (subject in context$subjects) {
      subject$record_tapes(p$theta, p$sigma, p$omega, retape = TRUE)
    }
    .native_expect_finalized(list(counter = counter), c("tape1", "tape2"))
    list(pointer = pointer, counter = counter, start = map$start,
         reference = reference[c("value", "gradient")])
  })
  .native_expect_finalized(state, c("tape1", "tape2"))
  # Displace the one-entry result cache before checking score and value.
  .liberation_gq_context_eval(state$pointer, state$start + 0.01, TRUE)
  actual <- .liberation_gq_context_eval(state$pointer, state$start, TRUE)
  expect_identical(actual[c("value", "gradient")], state$reference)
  state$pointer <- NULL
  .native_expect_finalized(state, c("tape1", "tape2", "stochastic"))
})
