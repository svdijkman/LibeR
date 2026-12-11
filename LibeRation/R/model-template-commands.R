# Reusable template and dataset command construction used by the workbench.
.liber_model_template <- function(advan = 1L, trans = NULL, n_state = NULL,
                                  problem = NULL) {
  advan <- as.integer(advan)
  input <- c("ID", "TIME", "EVID", "AMT", "RATE", "II", "SS", "CMT", "DV", "MDV")
  theta <- function(values) data.frame(
    THETA = seq_along(values), Value = values, FIX = FALSE
  )
  omega <- function(values) data.frame(
    OMEGA = seq_along(values), Value = as.numeric(values), FIX = FALSE
  )
  sigma <- data.frame(SIGMA = 1L, Value = 0.05, FIX = FALSE)
  specification <- switch(
    as.character(advan),
    `1` = list(
      trans = 2L, values = c(5, 50),
      pred = "CL = THETA(1) * exp(ETA(1))\nV = THETA(2) * exp(ETA(2))\nS1 = V",
      des = "", eta = 2L
    ),
    `2` = list(
      trans = 2L, values = c(1.2, 3.5, 40),
      pred = "KA = THETA(1) * exp(ETA(1))\nCL = THETA(2) * exp(ETA(2))\nV = THETA(3) * exp(ETA(3))\nS2 = V",
      des = "", eta = 3L, omega = c(0.15, 0.10, 0.10),
      error = "Y = F * (1 + ERR(1)) + ERR(2)",
      sigma = data.frame(
        SIGMA = 1:2, Value = c(0.20, 0.20), FIX = FALSE
      )
    ),
    `3` = list(
      trans = 4L, values = c(5, 30, 8, 70),
      pred = "CL = THETA(1) * exp(ETA(1))\nV1 = THETA(2) * exp(ETA(2))\nQ = THETA(3)\nV2 = THETA(4)\nS1 = V1",
      des = "", eta = 2L
    ),
    `4` = list(
      trans = 4L, values = c(1, 5, 30, 8, 70),
      pred = "KA = THETA(1) * exp(ETA(1))\nCL = THETA(2) * exp(ETA(2))\nV1 = THETA(3) * exp(ETA(3))\nQ = THETA(4)\nV2 = THETA(5)\nS2 = V1",
      des = "", eta = 3L
    ),
    `5` = list(
      trans = 1L, values = c(0.2, 0.1, 0.05, 20),
      pred = paste(
        "K10 = THETA(1) * exp(ETA(1))", "K12 = THETA(2)",
        "K21 = THETA(3)", "V = THETA(4) * exp(ETA(2))", "S1 = V",
        sep = "\n"
      ),
      des = "", eta = 2L,
      graph = nm_matrix_model(
        data.frame(id = 1:2, name = c("CENTRAL", "PERIPHERAL")),
        data.frame(
          from = c(1L, 1L, 2L), to = c(0L, 2L, 1L),
          type = "rate", parameter = c("K10", "K12", "K21")
        )
      )
    ),
    `6` = list(
      trans = 1L, values = c(5, 50),
      pred = "CL = THETA(1) * exp(ETA(1))\nV = THETA(2) * exp(ETA(2))\nK = CL / V\nS1 = V",
      des = "DADT(1) = -K * A(1)", eta = 2L
    ),
    `7` = list(
      trans = 1L, values = c(0.2, 0.1, 0.05, 20),
      pred = paste(
        "K10 = THETA(1) * exp(ETA(1))", "K12 = THETA(2)",
        "K21 = THETA(3)", "V = THETA(4) * exp(ETA(2))", "S1 = V",
        sep = "\n"
      ),
      des = "", eta = 2L,
      graph = nm_matrix_model(
        data.frame(id = 1:2, name = c("CENTRAL", "PERIPHERAL")),
        data.frame(
          from = c(1L, 1L, 2L), to = c(0L, 2L, 1L),
          type = "rate", parameter = c("K10", "K12", "K21")
        )
      )
    ),
    `8` = list(
      trans = 1L, values = c(1000, 1),
      pred = "KFAST = THETA(1) * exp(ETA(1))\nKSLOW = THETA(2)\nS2 = 1",
      des = "DADT(1) = -KFAST * A(1)\nDADT(2) = KFAST * A(1) - KSLOW * A(2)",
      eta = 1L, obs = 2L
    ),
    `9` = list(
      trans = 1L, values = c(1000, 1),
      pred = "KFAST = THETA(1) * exp(ETA(1))\nKSLOW = THETA(2)\nS2 = 1",
      des = "DADT(1) = -KFAST * A(1)\nDADT(2) = KFAST * A(1) - KSLOW * A(2)",
      eta = 1L, obs = 2L
    ),
    `10` = list(
      trans = 1L, values = c(20, 50, 20),
      pred = paste(
        "VM = THETA(1) * exp(ETA(1))", "KM = THETA(2) * exp(ETA(2))",
        "V = THETA(3)", "S1 = V", sep = "\n"
      ),
      des = "", eta = 2L
    ),
    `11` = list(
      trans = 4L, values = c(5, 20, 8, 40, 4, 80),
      pred = "CL = THETA(1) * exp(ETA(1))\nV1 = THETA(2) * exp(ETA(2))\nQ2 = THETA(3)\nV2 = THETA(4)\nQ3 = THETA(5)\nV3 = THETA(6)\nS1 = V1",
      des = "", eta = 2L
    ),
    `12` = list(
      trans = 4L, values = c(1, 5, 20, 8, 40, 4, 80),
      pred = "KA = THETA(1) * exp(ETA(1))\nCL = THETA(2) * exp(ETA(2))\nV1 = THETA(3) * exp(ETA(3))\nQ2 = THETA(4)\nV2 = THETA(5)\nQ3 = THETA(6)\nV3 = THETA(7)\nS2 = V1",
      des = "", eta = 3L
    ),
    `13` = list(
      trans = 1L, values = c(5, 30, 8, 70),
      pred = paste(
        "CL = THETA(1) * exp(ETA(1))", "V1 = THETA(2) * exp(ETA(2))",
        "Q = THETA(3)", "V2 = THETA(4)", "K10 = CL / V1",
        "K12 = Q / V1", "K21 = Q / V2", "S1 = V1", sep = "\n"
      ),
      des = "DADT(1) = -(K10 + K12) * A(1) + K21 * A(2)\nDADT(2) = K12 * A(1) - K21 * A(2)",
      eta = 2L
    ),
    `14` = list(
      trans = 1L, values = c(5, 30, 8, 70),
      pred = paste(
        "CL = THETA(1) * exp(ETA(1))", "V1 = THETA(2) * exp(ETA(2))",
        "Q = THETA(3)", "V2 = THETA(4)", "K10 = CL / V1",
        "K12 = Q / V1", "K21 = Q / V2", "S1 = V1", sep = "\n"
      ),
      des = "DADT(1) = -(K10 + K12) * A(1) + K21 * A(2)\nDADT(2) = K12 * A(1) - K21 * A(2)",
      eta = 2L
    ),
    `15` = list(
      trans = 1L, values = c(0.4, 1, 20),
      pred = paste(
        "K = THETA(1) * exp(ETA(1))", "BIND = THETA(2)",
        "V = THETA(3)", "S1 = V", sep = "\n"
      ),
      des = "DADT(1) = -K * FREE", eta = 1L,
      alg = "RES(1) = FREE - A(1) / (1 + BIND)",
      dae = nm_dae_config("FREE", initial = 0), solver = "dae"
    ),
    `16` = list(
      trans = 1L, values = c(0.4, 0.08, 2, 20),
      pred = paste(
        "K = THETA(1) * exp(ETA(1))", "FB = THETA(2)",
        "TAU1 = THETA(3)", "V = THETA(4)", "S1 = V", sep = "\n"
      ),
      des = "DADT(1) = -K * A(1) + FB * LAG(A(1), TAU1)", eta = 1L,
      dde = nm_dde_config(history = 0, step = 0.05, minimum_delay = 0.05),
      solver = "dde"
    ),
    `17` = list(
      trans = 1L, values = c(0.4, 0.08, 2, 1, 20),
      pred = paste(
        "K = THETA(1) * exp(ETA(1))", "FB = THETA(2)",
        "TAU1 = THETA(3)", "BIND = THETA(4)",
        "V = THETA(5)", "S1 = V", sep = "\n"
      ),
      des = "DADT(1) = -K * FREE + FB * LAG(FREE, TAU1)", eta = 1L,
      alg = "RES(1) = FREE - A(1) / (1 + BIND)",
      dde = nm_dde_config(history = 0, step = 0.05, minimum_delay = 0.05),
      dae = nm_dae_config("FREE", initial = 0), solver = "dde"
    ),
    `18` = list(
      trans = 1L, values = c(0.4, 0.08, 2, 20),
      pred = paste(
        "K = THETA(1) * exp(ETA(1))", "FB = THETA(2)",
        "TAU1 = THETA(3)", "V = THETA(4)", "S1 = V", sep = "\n"
      ),
      des = "DADT(1) = -K * A(1) + FB * LAG(A(1), TAU1)", eta = 1L,
      dde = nm_dde_config(history = 0, step = 0.05, minimum_delay = 0.05),
      solver = "dde"
    ),
    .nm_stop("No GUI template is available for ADVAN", advan, ".")
  )
  ode_advan <- c(6L, 8L, 9L, 13L:18L)
  resizable_ode_advan <- c(6L, 8L, 9L, 13L, 14L)
  if (!is.null(trans) && !advan %in% ode_advan) {
    trans <- as.integer(trans)
    if (length(trans) != 1L || is.na(trans) || !trans %in% 1:6) {
      .nm_stop("`trans` must be an integer from 1 through 6.")
    }
    specification$trans <- trans
  }
  if (advan %in% resizable_ode_advan && !is.null(n_state)) {
    n_state <- as.integer(n_state)
    if (length(n_state) != 1L || is.na(n_state) || n_state < 1L || n_state > 20L) {
      .nm_stop("ODE templates support between 1 and 20 compartments.")
    }
    existing <- length(gregexpr("DADT\\(", specification$des, fixed = FALSE)[[1L]])
    if (n_state != existing) {
      specification$des <- paste(c(
        "DADT(1) = -K * A(1)",
        if (n_state > 1L) paste0("DADT(", 2:n_state, ") = 0") else character()
      ), collapse = "\n")
      specification$values <- c(5, 50)
      specification$pred <- paste(
        "CL = THETA(1) * exp(ETA(1))",
        "V = THETA(2) * exp(ETA(2))", "K = CL / V", "S1 = V", sep = "\n"
      )
      specification$eta <- 2L
    }
  }
  observation_compartment <- specification$obs %||%
    if (advan %in% c(2L, 4L, 12L)) 2L else 1L
  model <- nm_model(
    INPUT = input, ADVAN = advan, TRANS = specification$trans,
    DOSECMP = 1L, OBSCMP = observation_compartment,
    PRED = specification$pred, DES = specification$des,
    ERROR = specification$error %||% "Y = F + ERR(1)",
    THETAS = theta(specification$values),
    OMEGAS = omega(specification$omega %||% rep(0.1, specification$eta)),
    SIGMAS = specification$sigma %||% sigma,
    GRAPH = specification$graph %||% NULL,
    ALG = specification$alg %||% "",
    DDE_CONFIG = specification$dde %||% NULL,
    DAE_CONFIG = specification$dae %||% NULL,
    SOLVER = specification$solver %||% "auto",
    EXPERIMENTAL = if (!is.null(specification$dde) ||
                           !is.null(specification$dae)) {
      nm_experimental_config(
        enabled = TRUE, label = paste0("ADVAN", advan, " template")
      )
    } else NULL
  )
  problem <- trimws(as.character(problem %||% ""))
  attr(model, "name") <- if (nzchar(problem)) problem else paste0("ADVAN", advan, " model")
  model
}

.liber_builtin_dataset <- function(model, example = "theophylline", n_subjects = 10L,
                                   seed = 1L) {
  n_subjects <- max(1L, min(500L, as.integer(n_subjects)))
  times <- switch(
    as.character(example),
    sparse = c(1, 4, 12, 24),
    rich = c(0.25, 0.5, 1, 1.5, 2, 3, 4, 6, 8, 12, 18, 24),
    c(0.5, 1, 2, 3, 4, 6, 8, 12, 24)
  )
  blocks <- lapply(seq_len(n_subjects), function(id) {
    rbind(
      data.frame(
        ID = id, TIME = 0, EVID = 1L, AMT = 320, RATE = 0, II = 0,
        SS = 0L, CMT = model$DOSECMP, DV = NA_real_, MDV = 1L
      ),
      data.frame(
        ID = id, TIME = times, EVID = 0L, AMT = 0, RATE = 0, II = 0,
        SS = 0L, CMT = model$OBSCMP, DV = 0, MDV = 0L
      )
    )
  })
  design <- nm_dataset(do.call(rbind, blocks))
  simulation_model <- model
  simulation_parameters <- NULL
  is_theophylline_model <- identical(as.integer(model$ADVAN), 2L) &&
    identical(as.integer(model$TRANS), 2L) &&
    nrow(model$THETAS) == 3L && nrow(model$OMEGAS) == 3L
  if (is_theophylline_model) {
    # The built-in data are generated from a separate, documented truth rather
    # than from the editable model initials. A combined residual model makes
    # IPRED-versus-DV meaningfully noisy, while moderate log-normal IIV keeps
    # the example realistic enough for population-method demonstrations.
    arguments <- model[intersect(names(model), names(formals(nm_model)))]
    arguments$THETAS$Value <- c(1.5, 3.0, 35)
    arguments$OMEGAS$Value <- c(0.20, 0.12, 0.10)
    arguments$ERROR <- "Y = F * (1 + ERR(1)) + ERR(2)"
    arguments$SIGMAS <- data.frame(
      SIGMA = 1:2, Value = c(0.15, 0.20), FIX = FALSE
    )
    arguments$ERROR_TYPE <- "combined"
    arguments$LIK_CONFIG$error <- "combined"
    simulation_model <- do.call(nm_model, arguments)
    simulation_parameters <- list(
      theta = stats::setNames(simulation_model$THETAS$Value, c("KA", "CL", "V")),
      omega = stats::setNames(
        simulation_model$OMEGAS$Value, c("IIV_KA", "IIV_CL", "IIV_V")
      ),
      sigma = stats::setNames(
        simulation_model$SIGMAS$Value,
        c("proportional_sd", "additive_sd")
      ),
      error = simulation_model$ERROR,
      note = paste(
        "OMEGA entries are variances; SIGMA uses this model's standard-deviation",
        "parameterization. Approximate IIV CV values are 47%, 36%, and 32%;",
        "residual SD is 15% proportional plus 0.2 concentration units additive."
      )
    )
  }
  simulated <- nm_simulate(
    simulation_model, design, random_effects = TRUE, residual = TRUE,
    seed = as.integer(seed)
  )
  design$DV <- simulated$DV
  eta_columns <- grep("^ETA[0-9]+$", names(simulated), value = TRUE)
  if (length(eta_columns)) {
    truth <- unique(simulated[c("ID", ".ID_INDEX", eta_columns)])
    attr(design, "simulation_eta") <- as.data.frame(truth)
  }
  if (!is.null(simulation_parameters)) {
    observed <- simulated$EVID == 0L & simulated$MDV == 0L
    population <- nm_simulate(
      simulation_model, design, random_effects = FALSE, residual = FALSE,
      seed = as.integer(seed)
    )
    simulation_parameters$realized <- list(
      residual_sd = stats::sd(
        simulated$DV[observed] - simulated$IPRED[observed], na.rm = TRUE
      ),
      individual_population_rmse = sqrt(mean(
        (simulated$IPRED[observed] - population$IPRED[observed])^2,
        na.rm = TRUE
      ))
    )
    attr(design, "simulation_parameters") <- simulation_parameters
  }
  attr(design, "name") <- switch(
    as.character(example), sparse = "Sparse oral PK example",
    rich = "Rich oral PK example", "Theophylline-style example"
  )
  design
}

.liber_simulation_dataset <- function(data, model, event) {
  default_subjects <- if (is.null(data)) 1L else {
    source_data <- if (inherits(data, "nm_dataset")) data else nm_dataset(data)
    length(unique(source_data$.ID_INDEX))
  }
  n_subjects <- max(1L, min(10000L, as.integer(event$nSubjects %||% default_subjects)))
  if (isTRUE(event$useDesign)) {
    days <- max(1, min(365, as.numeric(event$days %||% 1)))
    observations_per_day <- max(3L, min(48L, as.integer(event$obsPerDay %||% 8L)))
    amount <- max(0, as.numeric(event$doseAmt %||% 320))
    dose_compartment <- max(1L, as.integer(event$doseCmt %||% model$DOSECMP))
    interval <- max(0.01, as.numeric(event$doseII %||% 12))
    mode <- as.character(event$doseMode %||% "single")
    dose_times <- switch(
      mode,
      `repeat` = seq(0, by = interval, length.out = max(1L, as.integer(event$doseN %||% 3L))),
      steady_state = 0,
      0
    )
    dose_amounts <- rep(amount, length(dose_times))
    dose_table <- trimws(as.character(event$doseTable %||% ""))
    if (nzchar(dose_table)) {
      rows <- strsplit(dose_table, "[\r\n;]+")[[1L]]
      values <- lapply(rows[nzchar(trimws(rows))], function(row) {
        suppressWarnings(as.numeric(strsplit(trimws(row), "[ ,\t]+")[[1L]]))
      })
      if (length(values) && all(vapply(values, function(x) length(x) %in% c(1L, 2L) &&
                                        all(is.finite(x)), logical(1)))) {
        if (all(lengths(values) == 1L)) {
          dose_amounts <- vapply(values, `[[`, numeric(1), 1L)
          dose_times <- if (identical(mode, "single")) 0 else
            seq(0, by = interval, length.out = length(dose_amounts))
        } else if (all(lengths(values) == 2L)) {
          dose_times <- vapply(values, `[[`, numeric(1), 1L)
          dose_amounts <- vapply(values, `[[`, numeric(1), 2L)
        } else {
          .nm_stop("Dose-table rows must consistently contain AMT or TIME AMT.")
        }
      } else if (length(values)) {
        .nm_stop("Dose table must contain finite AMT or TIME AMT values.")
      }
    }
    observation_times <- seq(0, days * 24, length.out = days * observations_per_day + 1L)
    blocks <- lapply(seq_len(n_subjects), function(id) {
      doses <- data.frame(
        ID = id, TIME = dose_times, EVID = 1L, AMT = dose_amounts, RATE = 0,
        II = if (identical(mode, "steady_state")) interval else 0,
        SS = if (identical(mode, "steady_state")) 1L else 0L,
        CMT = dose_compartment, DV = NA_real_, MDV = 1L
      )
      observations <- data.frame(
        ID = id, TIME = observation_times, EVID = 0L, AMT = 0, RATE = 0,
        II = 0, SS = 0L, CMT = model$OBSCMP, DV = 0, MDV = 0L
      )
      rbind(doses, observations)
    })
    frame <- do.call(rbind, blocks)
    frame <- frame[order(frame$ID, frame$TIME, -frame$EVID), , drop = FALSE]
    rownames(frame) <- NULL
    dataset <- nm_dataset(frame)
    attr(dataset, "name") <- "Custom simulation design"
    return(dataset)
  }
  if (is.null(data)) .nm_stop("Load a dataset or enable a custom simulation design.")
  dataset <- if (inherits(data, "nm_dataset")) data else nm_dataset(data)
  source <- as.data.frame(dataset)
  source[grep("^\\.", names(source), value = TRUE)] <- NULL
  source_ids <- unique(source$ID)
  selected <- sample(source_ids, n_subjects, replace = n_subjects > length(source_ids))
  blocks <- lapply(seq_along(selected), function(index) {
    block <- source[source$ID == selected[[index]], , drop = FALSE]
    block$ID <- index
    block
  })
  result <- nm_dataset(do.call(rbind, blocks))
  attr(result, "name") <- attr(dataset, "name", exact = TRUE) %||% "Resampled simulation design"
  result
}
