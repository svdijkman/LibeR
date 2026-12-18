test_that("expm1 and log1p preserve small values and analytic derivatives", {
  # Relative error matters even when a derivative is much smaller than
  # machine epsilon. Compare zero exactly and scale every other entry.
  close <- function(actual, reference) {
    expect_lte(abs(as.numeric(actual) - reference),
               8 * .Machine$double.eps * abs(reference))
  }
  common <- c(0, 2^-60, -2^-60, 2^-30, -2^-30, -0.5, 0.5, 10)
  for (optimize in c(FALSE, TRUE)) {
    e <- ad_compile("Y = expm1(X)", at = c(X = 0.5), optimize = optimize)
    l <- ad_compile("Y = log1p(X)", at = c(X = 0.5), optimize = optimize)
    for (x in c(common, -1, -1 - 2^-50, -2.5, -50, -500)) {
      at <- c(X = x)
      direct <- e$value(at, taped = FALSE)
      combined <- e$value_gradient(at)
      close(direct, expm1(x))
      expect_identical(combined$value, direct)
      close(combined$gradient, exp(x))
      close(e$gradient(at), exp(x))
      close(e$hessian(at), exp(x))
    }
    for (x in c(common, -1 + 2^-50)) {
      at <- c(X = x)
      direct <- l$value(at, taped = FALSE)
      combined <- l$value_gradient(at)
      close(direct, log1p(x))
      expect_identical(combined$value, direct)
      close(combined$gradient, 1 / (1 + x))
      close(l$gradient(at), 1 / (1 + x))
      close(l$hessian(at), -1 / (1 + x)^2)
    }
    for (taped in c(FALSE, TRUE)) {
      expect_identical(1 / unname(e$value(c(X = -0.0), taped)), -Inf)
      expect_identical(1 / unname(l$value(c(X = -0.0), taped)), -Inf)
      expect_equal(unname(l$value(c(X = -1), taped)), -Inf)
      expect_true(is.nan(l$value(c(X = -1.1), taped)))
    }
  }
})

# The old optimized conditional exporter could write invalid node references.
# Keep the whole round trip in a child so a native regression fails one test.
.stable_math_cache_probe <- function(package_path) {
  if (file.exists(file.path(package_path, "Meta", "package.rds"))) {
    loadNamespace("LibeRtAD", lib.loc = dirname(package_path))
  } else {
    pkgload::load_all(package_path, quiet = TRUE, compile = FALSE)
  }
  restore <- getFromNamespace(".ad_load_tape_cache", "LibeRtAD")
  tiny <- 2^-60
  for (optimize in c(FALSE, TRUE)) {
    model <- LibeRtAD::ad_compile(
      "Y = expm1(X) * log1p(P)", at = c(X = 0.5, P = 0.25),
      wrt = "X", optimize = optimize
    )
    operations <- model$tape_info()$operations
    cache <- model$tape_cache()
    stopifnot(identical(operations, model$tape_info()$operations))
    for (candidate in list(model, restore(cache))) {
      candidate$set_dynamic(c(P = -tiny))
      # Both functions round to their argument at this scale. The first
      # two derivatives of expm1 round to one.
      stopifnot(
        candidate$value(c(X = tiny)) == -tiny^2,
        candidate$gradient(c(X = tiny)) == -tiny,
        candidate$hessian(c(X = tiny)) == -tiny,
        abs(candidate$gradient(c(X = -50)) / (-tiny * exp(-50)) - 1) < 2e-15
      )
    }
  }

  # Legacy graphs can pass ordinary-point probes yet cancel near zero.
  cache$stable_expm1_log1p <- NULL
  stale <- tryCatch(restore(cache), error = conditionMessage)

  # Optimizing an already optimized tape again is unsafe when both a
  # conditional and a cumulative sum with dynamic terms are present.
  summed <- LibeRtAD::ad_compile(
    "Y = expm1(X) + log1p(P) + log1p(X)", at = c(X = 0.5, P = 0.25), wrt = "X"
  )
  summed$set_dynamic(c(P = tiny))
  replay <- restore(summed$tape_cache())
  for (candidate in list(replay, restore(replay$tape_cache()))) {
    stopifnot(candidate$value(c(X = tiny)) == 3 * tiny,
              candidate$gradient(c(X = tiny)) == 2)
  }

  # Exercise conditional skips independently of expm1. The recording point
  # only exercises the false branch, so also check a true branch on replay.
  branch <- LibeRtAD::ad_compile("Y = ifelse(X < -1, exp(X) - 1, X)", at = c(X = 0.5))
  cache <- branch$tape_cache()
  copy <- restore(cache)
  stopifnot(copy$value(c(X = 0.5)) == 0.5, copy$gradient(c(X = 0.5)) == 1,
            abs(copy$value(c(X = -2)) - (exp(-2) - 1)) < 2e-15,
            abs(copy$gradient(c(X = -2)) / exp(-2) - 1) < 2e-15)
  # A representative old cache with zero and out-of-range operand indices.
  cache$graph_json <- '{
    "function_name":"", "op_define_vec":[3,[
      {"op_code":1,"name":"cexp_eq","n_arg":4},
      {"op_code":2,"name":"exp","n_arg":1},
      {"op_code":3,"name":"sub","n_arg":2}]],
    "n_dynamic_ind":0, "n_variable_ind":1, "constant_vec":[3,[1,-1,0]],
    "op_usage_vec":[3,[[2,0],[3,88,2],[1,3,4,99,99]]],
    "dependent_vec":[1,[7]]
  }'
  list(stale = stale, invalid = tryCatch(restore(cache), error = conditionMessage))
}

test_that("optimized conditional graphs restore safely across branch changes", {
  skip_if_not_installed("callr")
  result <- callr::r(
    .stable_math_cache_probe, args = list(find.package("LibeRtAD")),
    libpath = .libPaths(), stdout = NULL, stderr = NULL,
    timeout = 60, user_profile = FALSE, system_profile = FALSE
  )
  expect_match(result$stale, "Record the tape again")
  expect_match(result$invalid, "invalid node reference")
})

test_that("explicit subtraction and addition retain their original rounding", {
  original <- ad_compile("E = exp(X) - 1; L = log(1 + X)", at = c(X = 0.5))
  cache <- original$tape_cache()
  expect_null(cache$stable_expm1_log1p)
  restored <- LibeRtAD:::.ad_load_tape_cache(cache)
  for (taped in c(FALSE, TRUE)) {
    expect_identical(restored$value(c(X = 2^-60), taped), c(E = 0, L = 0))
  }
})

test_that("cached constants preserve adjacent double values and branch decisions", {
  restore <- LibeRtAD:::.ad_load_tape_cache
  threshold <- 1 + .Machine$double.eps
  for (optimize in c(FALSE, TRUE)) {
    # Sixteen significant digits round this threshold to 1. Probes near the
    # recording point cannot detect the resulting change to the strict test.
    model <- ad_compile(
      "Y = ifelse(X > 1.0000000000000002, expm1(X), log1p(X))",
      at = c(X = 0.2), optimize = optimize
    )
    cached <- restore(model$tape_cache())
    for (candidate in list(cached, restore(cached$tape_cache()))) {
      for (x in c(1, threshold, threshold + .Machine$double.eps)) {
        at <- c(X = x)
        expect_identical(candidate$value(at), model$value(at, taped = FALSE))
        expect_identical(candidate$gradient(at), model$gradient(at))
        expect_identical(candidate$hessian(at), model$hessian(at))
      }
    }
    linear <- ad_compile("Y = X * 0.12345678901234568", at = c(X = 1), optimize = optimize)
    expect_identical(restore(linear$tape_cache())$gradient(c(X = 1)),
                     linear$gradient(c(X = 1)))
  }
})

test_that("legacy rounded derived constants are recovered from verified source", {
  model <- ad_compile(
    "Y = ifelse(X > (1 + 2^(-52)), X + P, X - P)",
    at = c(X = 0.2, P = 0.25), wrt = "X"
  )
  model$set_dynamic(c(P = 0.5))
  cache <- model$tape_cache()
  expect_true(cache$exact_graph_constants)
  cache$exact_graph_constants <- NULL
  cache$graph_json <- sub("1.0000000000000002", "1", cache$graph_json, fixed = TRUE)
  restored <- LibeRtAD:::.ad_load_tape_cache(cache)
  expect_identical(restored$dynamic_values, model$dynamic_values)
  for (x in c(1 + .Machine$double.eps, 1 + 2 * .Machine$double.eps)) {
    expect_identical(restored$value(c(X = x)), model$value(c(X = x)))
  }
  expect_true(restored$tape_cache()$exact_graph_constants)
})
