# +---------------------------------------------------------------------------+
# | REFERENCE CODE -- ARCHIVAL. NOTHING IN THIS PACKAGE SOURCES THIS FILE.     |
# |                                                                           |
# | This is the pipeline that produced data-frozen/, preserved as it ran. It   |
# | is here to be READ, not executed: it expects the research tree, a twelve-  |
# | worker fleet, and inputs this package does not ship. The exhibit layer     |
# | rebuilds every number from the frozen snapshot instead.                    |
# |                                                                           |
# | Only this banner was added. Every code line below is byte-identical to     |
# | the archival original; reference-code/README.md records the digests.       |
# +---------------------------------------------------------------------------+

primary_scalar <- function(x, name, default = NA_real_) {
  if (inherits(x, "error") || is.null(x) || is.null(x[[name]]) ||
      length(x[[name]]) != 1L) {
    default
  } else {
    x[[name]]
  }
}

primary_condition_hash <- function(condition) {
  canonical <- jsonlite::toJSON(
    as.list(condition),
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null"
  )
  digest::digest(canonical, algo = "sha256", serialize = FALSE)
}

primary_declared_truth_event <- function(condition, threshold) {
  declared_h <- as.numeric(condition$truth_h)
  declared_event <- as.integer(condition$truth_event)
  threshold <- as.numeric(threshold)
  if (length(declared_h) != 1L || !is.finite(declared_h) ||
      length(declared_event) != 1L || is.na(declared_event) ||
      !declared_event %in% c(0L, 1L) ||
      length(threshold) != 1L || !is.finite(threshold)) {
    stop("Invalid frozen truth-event declaration", call. = FALSE)
  }
  expected_event <- as.integer(declared_h > threshold)
  if (!identical(declared_event, expected_event)) {
    stop(
      "Frozen truth-event mismatch under the strict threshold rule",
      call. = FALSE
    )
  }
  declared_event
}

primary_make_scenario_truth <- function(condition) {
  scenario <- construct_registered_binary_dgp(condition)
  truth <- truth_binary_h(scenario$patterns, scenario$probability)
  if (abs(truth$scale$H - condition$truth_h) > 1e-10 ||
      abs(min(truth$pair$denominator) -
            condition$minimum_pair_denominator) > 1e-10) {
    stop("Frozen condition truth mismatch", call. = FALSE)
  }
  list(scenario = scenario, truth = truth)
}

primary_draw_summary <- function(x, threshold = 0.30) {
  defined <- is.finite(x)
  if (!any(defined)) {
    return(list(
      mean = NA_real_, median = NA_real_, q025 = NA_real_,
      q975 = NA_real_, defined_fraction = 0,
      probability = NA_real_
    ))
  }
  quantile <- stats::quantile(
    x[defined], c(0.025, 0.5, 0.975),
    type = 8, names = FALSE
  )
  list(
    mean = mean(x[defined]),
    median = quantile[2L],
    q025 = quantile[1L],
    q975 = quantile[3L],
    defined_fraction = mean(defined),
    probability = mean(x[defined] > threshold)
  )
}

primary_granular_output <- function(condition, replication, truth,
                                    empirical, posterior) {
  empirical_ok <- inherits(empirical, "bm_empirical_h")
  posterior_ok <- inherits(posterior, "bm_posterior_h")

  pair_truth <- truth$pair
  pair_truth$coefficient_id <- paste(
    pair_truth$item_i, pair_truth$item_j, sep = "::"
  )
  pair_summary <- if (posterior_ok) posterior$summaries$pair else NULL
  pair_empirical <- if (empirical_ok) {
    stats::setNames(
      empirical$pair$H_ij,
      paste(empirical$pair$item_i, empirical$pair$item_j, sep = "::")
    )
  } else {
    numeric()
  }
  pair <- data.frame(
    condition_id = condition$condition_id,
    role = condition$role,
    replication = replication,
    grain = "pair",
    coefficient_id = pair_truth$coefficient_id,
    truth_H = pair_truth$H,
    empirical_H = unname(pair_empirical[pair_truth$coefficient_id]),
    bb_median = if (posterior_ok) pair_summary$median else NA_real_,
    bb_lower = if (posterior_ok) pair_summary$q025 else NA_real_,
    bb_upper = if (posterior_ok) pair_summary$q975 else NA_real_,
    bb_defined_fraction = if (posterior_ok) {
      pair_summary$defined_fraction
    } else {
      0
    },
    stringsAsFactors = FALSE
  )

  item_truth <- truth$item
  item_summary <- if (posterior_ok) posterior$summaries$item else NULL
  item_empirical <- if (empirical_ok) {
    stats::setNames(empirical$item$H_i, empirical$item$item)
  } else {
    numeric()
  }
  item <- data.frame(
    condition_id = condition$condition_id,
    role = condition$role,
    replication = replication,
    grain = "item",
    coefficient_id = item_truth$item,
    truth_H = item_truth$H,
    empirical_H = unname(item_empirical[item_truth$item]),
    bb_median = if (posterior_ok) item_summary$median else NA_real_,
    bb_lower = if (posterior_ok) item_summary$q025 else NA_real_,
    bb_upper = if (posterior_ok) item_summary$q975 else NA_real_,
    bb_defined_fraction = if (posterior_ok) {
      item_summary$defined_fraction
    } else {
      0
    },
    stringsAsFactors = FALSE
  )

  scale_summary <- if (posterior_ok) posterior$summaries$scale else NULL
  scale <- data.frame(
    condition_id = condition$condition_id,
    role = condition$role,
    replication = replication,
    grain = "scale",
    coefficient_id = "scale_H",
    truth_H = truth$scale$H,
    empirical_H = if (empirical_ok) empirical$scale$H else NA_real_,
    bb_median = if (posterior_ok) scale_summary$median else NA_real_,
    bb_lower = if (posterior_ok) scale_summary$q025 else NA_real_,
    bb_upper = if (posterior_ok) scale_summary$q975 else NA_real_,
    bb_defined_fraction = if (posterior_ok) {
      scale_summary$defined_fraction
    } else {
      0
    },
    stringsAsFactors = FALSE
  )
  out <- rbind(pair, item, scale)
  out$bb_covered <- with(
    out,
    is.finite(bb_lower) & is.finite(bb_upper) &
      bb_lower <= truth_H & truth_H <= bb_upper
  )
  out$lower_tail_miss <- with(
    out, is.finite(bb_upper) & truth_H > bb_upper
  )
  out$upper_tail_miss <- with(
    out, is.finite(bb_lower) & truth_H < bb_lower
  )
  out
}

primary_run_replication <- function(
    condition, seed_row, scenario_truth, control,
    protocol_manifest_sha256, bootstrap_oracle_checks = 0L) {
  replication <- as.integer(seed_row$replication)
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  data <- sample_binary_joint(
    scenario_truth$scenario,
    n = as.integer(condition$n),
    seed = as.integer(seed_row$data_seed)
  )
  total_start <- proc.time()[["elapsed"]]

  empirical <- tryCatch(
    suppressWarnings(bayesmokken::mokken_h(data, warn = FALSE)),
    error = identity
  )
  posterior_start <- proc.time()[["elapsed"]]
  posterior <- tryCatch(
    suppressWarnings(bayesmokken::bayes_mokken_h(
      data,
      draws = as.integer(control$bb_draws),
      seed = as.integer(seed_row$bb_seed),
      batch_size = as.integer(control$bb_batch_size),
      threshold = control$threshold,
      item_threshold = control$threshold,
      pair_threshold = 0,
      warn = FALSE
    )),
    error = identity
  )
  posterior_seconds <- proc.time()[["elapsed"]] - posterior_start

  validation_due <- if (condition$role == "core") {
    replication <= as.integer(control$validation_core_first)
  } else {
    replication <= as.integer(control$validation_stress_first)
  }
  validation <- NULL
  validation_seconds <- 0
  if (validation_due && inherits(posterior, "bm_posterior_h")) {
    validation_start <- proc.time()[["elapsed"]]
    validation <- tryCatch(
      suppressWarnings(bayesmokken::bayes_mokken_h(
        data,
        draws = as.integer(control$validation_draws),
        seed = as.integer(seed_row$bb_seed),
        batch_size = as.integer(control$bb_batch_size),
        threshold = control$threshold,
        item_threshold = control$threshold,
        pair_threshold = 0,
        warn = FALSE
      )),
      error = identity
    )
    validation_seconds <- proc.time()[["elapsed"]] - validation_start
  }

  delta_start <- proc.time()[["elapsed"]]
  delta <- mokken_delta_scale(data, conf_level = control$confidence_level)
  delta_seconds <- proc.time()[["elapsed"]] - delta_start

  bootstrap_start <- proc.time()[["elapsed"]]
  bootstrap <- tryCatch(
    primary_nonparametric_bootstrap_scale(
      data,
      draws = as.integer(control$bootstrap_draws),
      seed = as.integer(seed_row$bootstrap_seed),
      conf_level = control$confidence_level,
      minimum_defined_fraction =
        control$minimum_defined_draw_fraction,
      batch_size = as.integer(control$bootstrap_batch_size),
      oracle_checks = bootstrap_oracle_checks
    ),
    error = identity
  )
  bootstrap_seconds <- proc.time()[["elapsed"]] - bootstrap_start

  empirical_ok <- inherits(empirical, "bm_empirical_h")
  posterior_ok <- inherits(posterior, "bm_posterior_h")
  validation_ok <- inherits(validation, "bm_posterior_h")
  scale_summary <- if (posterior_ok) posterior$summaries$scale else NULL
  defined_fraction <- if (posterior_ok) {
    scale_summary$defined_fraction
  } else {
    0
  }
  replication_status <- if (!empirical_ok || !posterior_ok) {
    "PACKAGE_ERROR"
  } else if (!is.finite(empirical$scale$H)) {
    "UNDEFINED_DENOMINATOR"
  } else if (defined_fraction <
               control$minimum_defined_draw_fraction) {
    "LOW_DEFINED_FRACTION"
  } else {
    "OK"
  }
  error_class <- if (!empirical_ok) {
    paste0("EMPIRICAL:", class(empirical)[1L])
  } else if (!posterior_ok) {
    paste0("POSTERIOR:", class(posterior)[1L])
  } else if (!is.finite(empirical$scale$H)) {
    "EMPIRICAL_UNDEFINED_DENOMINATOR"
  } else if (defined_fraction <
               control$minimum_defined_draw_fraction) {
    "POSTERIOR_LOW_DEFINED_FRACTION"
  } else {
    NA_character_
  }

  prefix_identical <- probability_difference <-
    endpoint_difference <- NA
  if (validation_due && validation_ok && posterior_ok) {
    n_primary <- as.integer(control$bb_draws)
    prefix_identical <- identical(
      posterior$draws$scale,
      validation$draws$scale[seq_len(n_primary)]
    ) && identical(
      posterior$draws$item,
      validation$draws$item[seq_len(n_primary), , drop = FALSE]
    ) && identical(
      posterior$draws$pair,
      validation$draws$pair[seq_len(n_primary), , drop = FALSE]
    )
    validation_summary <- validation$summaries$scale
    probability_difference <- abs(
      posterior$summaries$threshold_probability$
        probability_given_defined -
        validation$summaries$threshold_probability$
          probability_given_defined
    )
    endpoint_difference <- max(abs(c(
      scale_summary$q025 - validation_summary$q025,
      scale_summary$q975 - validation_summary$q975
    )))
  }

  truth_h <- scenario_truth$truth$scale$H
  scale_row <- data.frame(
    protocol_version = "paperA-primary-v1.1",
    protocol_manifest_sha256 = protocol_manifest_sha256,
    condition_id = condition$condition_id,
    role = condition$role,
    regularity_class = condition$regularity_class,
    family = condition$family,
    n = as.integer(condition$n),
    j = as.integer(condition$j),
    replication = replication,
    condition_hash = primary_condition_hash(condition),
    data_seed = as.integer(seed_row$data_seed),
    bb_seed = as.integer(seed_row$bb_seed),
    bootstrap_seed = as.integer(seed_row$bootstrap_seed),
    truth_H = truth_h,
    truth_event = primary_declared_truth_event(
      condition, control$threshold
    ),
    minimum_pair_denominator = min(
      scenario_truth$truth$pair$denominator
    ),
    replication_status = replication_status,
    error_class = error_class,
    empirical_H = if (empirical_ok) empirical$scale$H else NA_real_,
    bb_mean = if (posterior_ok) scale_summary$mean else NA_real_,
    bb_median = if (posterior_ok) scale_summary$median else NA_real_,
    bb_lower = if (posterior_ok) scale_summary$q025 else NA_real_,
    bb_upper = if (posterior_ok) scale_summary$q975 else NA_real_,
    bb_defined_fraction = defined_fraction,
    bb_probability_gt_threshold = if (posterior_ok) {
      posterior$summaries$threshold_probability$
        probability_given_defined
    } else {
      NA_real_
    },
    bb_probability_mcse = if (posterior_ok) {
      posterior$mc_diagnostics$probability_mcse
    } else {
      NA_real_
    },
    bb_covered = if (posterior_ok &&
                       all(is.finite(c(
                         scale_summary$q025, scale_summary$q975
                       )))) {
      scale_summary$q025 <= truth_h && truth_h <= scale_summary$q975
    } else {
      FALSE
    },
    bb_lower_tail_miss = if (posterior_ok &&
                               is.finite(scale_summary$q975)) {
      truth_h > scale_summary$q975
    } else {
      FALSE
    },
    bb_upper_tail_miss = if (posterior_ok &&
                               is.finite(scale_summary$q025)) {
      truth_h < scale_summary$q025
    } else {
      FALSE
    },
    delta_status = primary_scalar(delta, "status", NA_character_),
    delta_reason = primary_scalar(delta, "reason", NA_character_),
    delta_estimate = primary_scalar(delta, "estimate"),
    delta_lower = primary_scalar(delta, "lower"),
    delta_upper = primary_scalar(delta, "upper"),
    delta_covered = if (identical(delta$status, "OK")) {
      delta$lower <= truth_h && truth_h <= delta$upper
    } else {
      FALSE
    },
    bootstrap_status = if (inherits(bootstrap, "error")) {
      "PACKAGE_ERROR"
    } else {
      primary_scalar(bootstrap, "status", NA_character_)
    },
    bootstrap_reason = if (inherits(bootstrap, "error")) {
      paste0("BOOTSTRAP:", class(bootstrap)[1L])
    } else {
      primary_scalar(bootstrap, "reason", NA_character_)
    },
    bootstrap_estimate = primary_scalar(bootstrap, "estimate"),
    bootstrap_lower = primary_scalar(bootstrap, "lower"),
    bootstrap_upper = primary_scalar(bootstrap, "upper"),
    bootstrap_valid_fraction = primary_scalar(
      bootstrap, "valid_fraction", 0
    ),
    bootstrap_covered = if (identical(bootstrap$status, "OK")) {
      bootstrap$lower <= truth_h && truth_h <= bootstrap$upper
    } else {
      FALSE
    },
    bootstrap_oracle_max_error = primary_scalar(
      bootstrap, "maximum_oracle_error"
    ),
    validation_due = validation_due,
    validation_status = if (!validation_due) {
      "NOT_SCHEDULED"
    } else if (validation_ok) {
      "OK"
    } else {
      paste0("ERROR:", class(validation)[1L])
    },
    validation_prefix_identical = prefix_identical,
    validation_probability_difference = probability_difference,
    validation_endpoint_max_difference = endpoint_difference,
    posterior_seconds = posterior_seconds,
    validation_seconds = validation_seconds,
    delta_seconds = delta_seconds,
    bootstrap_seconds = bootstrap_seconds,
    total_seconds = proc.time()[["elapsed"]] - total_start,
    peak_rss_mb = NA_real_,
    memory_metric_status = "SCHEDULED_SEPARATE_PROFILE_SUBSET",
    stringsAsFactors = FALSE
  )
  granular <- primary_granular_output(
    condition, replication, scenario_truth$truth, empirical, posterior
  )
  list(scale = scale_row, granular = granular)
}

primary_control_from_config <- function(config) {
  list(
    threshold = config$event$threshold,
    confidence_level = config$methods$bayesian_bootstrap$confidence_level,
    bb_draws = config$methods$bayesian_bootstrap$draws,
    bb_batch_size = config$methods$bayesian_bootstrap$batch_size,
    validation_draws = config$methods$validation_bb$draws,
    validation_core_first = 20L,
    validation_stress_first = 10L,
    bootstrap_draws = config$methods$nonparametric_bootstrap$draws,
    bootstrap_batch_size = 250L,
    minimum_defined_draw_fraction =
      config$methods$bayesian_bootstrap$minimum_defined_draw_fraction
  )
}
