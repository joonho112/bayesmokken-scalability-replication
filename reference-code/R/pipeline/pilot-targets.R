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

make_pilot_scenario <- function(specification) {
  if (specification$family == "beta_binomial") {
    beta_binomial_joint(
      specification$id,
      specification$j,
      specification$marginal,
      specification$pair_h
    )
  } else if (specification$family == "normal_logistic_monotone") {
    latent_monotone_joint(
      specification$id,
      unlist(specification$intercept),
      unlist(specification$slope),
      specification$integration_bound,
      specification$integration_rel_tol
    )
  } else {
    stop("Unknown family: ", specification$family)
  }
}

pilot_scalar <- function(x, name, default = NA_real_) {
  if (is.null(x) || is.null(x[[name]]) || length(x[[name]]) != 1L) {
    default
  } else {
    x[[name]]
  }
}

run_pilot_replication <- function(specification, seed_row, config) {
  scenario <- make_pilot_scenario(specification)
  truth <- truth_binary_h(scenario$patterns, scenario$probability)
  data <- sample_binary_joint(
    scenario,
    n = specification$n,
    seed = seed_row$data_seed
  )
  start_total <- proc.time()[["elapsed"]]

  empirical <- tryCatch(
    suppressWarnings(bayesmokken::mokken_h(data, warn = FALSE)),
    error = identity
  )
  posterior_start <- proc.time()[["elapsed"]]
  posterior <- tryCatch(
    suppressWarnings(bayesmokken::bayes_mokken_h(
      data,
      draws = config$bb_draws,
      seed = seed_row$bb_seed,
      batch_size = config$bb_batch_size,
      threshold = config$threshold,
      item_threshold = config$threshold,
      pair_threshold = 0,
      warn = FALSE
    )),
    error = identity
  )
  posterior_seconds <- proc.time()[["elapsed"]] - posterior_start

  delta_start <- proc.time()[["elapsed"]]
  delta <- mokken_delta_scale(data, conf_level = config$confidence_level)
  delta_seconds <- proc.time()[["elapsed"]] - delta_start

  bootstrap_start <- proc.time()[["elapsed"]]
  bootstrap <- nonparametric_bootstrap_scale(
    data,
    draws = config$bootstrap_draws,
    seed = seed_row$bootstrap_seed,
    conf_level = config$confidence_level
  )
  bootstrap_seconds <- proc.time()[["elapsed"]] - bootstrap_start
  mael <- mael_scale_audit(data)

  empirical_ok <- inherits(empirical, "bm_empirical_h")
  posterior_ok <- inherits(posterior, "bm_posterior_h")
  empirical_h <- if (empirical_ok) empirical$scale$H else NA_real_
  posterior_summary <- if (posterior_ok) posterior$summaries$scale else NULL
  posterior_probability <- if (posterior_ok) {
    posterior$summaries$threshold_probability$probability_given_defined
  } else {
    NA_real_
  }
  posterior_defined <- if (posterior_ok) {
    posterior$summaries$scale$defined_fraction
  } else {
    0
  }
  replication_status <- if (!empirical_ok || !posterior_ok) {
    "ERROR"
  } else if (!is.finite(empirical_h) || posterior_defined < 0.80) {
    "UNDEFINED_OR_LOW_DEFINED"
  } else {
    "OK"
  }
  error_class <- if (!empirical_ok) {
    paste0("EMPIRICAL:", class(empirical)[1L])
  } else if (!posterior_ok) {
    paste0("POSTERIOR:", class(posterior)[1L])
  } else if (!is.finite(empirical_h)) {
    "EMPIRICAL_UNDEFINED_DENOMINATOR"
  } else if (posterior_defined < 0.80) {
    "POSTERIOR_FEWER_THAN_80_PERCENT_DEFINED"
  } else {
    NA_character_
  }

  data.frame(
    scenario_id = specification$id,
    family = specification$family,
    boundary_class = specification$boundary_class,
    replication = seed_row$replication,
    n = specification$n,
    j = specification$j,
    data_seed = seed_row$data_seed,
    bb_seed = seed_row$bb_seed,
    bootstrap_seed = seed_row$bootstrap_seed,
    truth_H = truth$scale$H,
    truth_event = as.integer(specification$threshold_relation == "above"),
    replication_status = replication_status,
    error_class = error_class,
    empirical_H = empirical_h,
    bb_mean = if (posterior_ok) posterior_summary$mean else NA_real_,
    bb_median = if (posterior_ok) posterior_summary$median else NA_real_,
    bb_lower = if (posterior_ok) posterior_summary$q025 else NA_real_,
    bb_upper = if (posterior_ok) posterior_summary$q975 else NA_real_,
    bb_defined_fraction = posterior_defined,
    bb_probability_gt_threshold = posterior_probability,
    bb_covered = if (posterior_ok &&
                       all(is.finite(c(posterior_summary$q025,
                                       posterior_summary$q975)))) {
      posterior_summary$q025 <= truth$scale$H &&
        truth$scale$H <= posterior_summary$q975
    } else {
      NA
    },
    bb_probability_mcse = if (posterior_ok) {
      posterior$mc_diagnostics$probability_mcse
    } else {
      NA_real_
    },
    delta_status = pilot_scalar(delta, "status", NA_character_),
    delta_reason = pilot_scalar(delta, "reason", NA_character_),
    delta_estimate = pilot_scalar(delta, "estimate"),
    delta_lower = pilot_scalar(delta, "lower"),
    delta_upper = pilot_scalar(delta, "upper"),
    delta_covered = if (identical(delta$status, "OK")) {
      delta$lower <= truth$scale$H && truth$scale$H <= delta$upper
    } else {
      NA
    },
    bootstrap_status = pilot_scalar(bootstrap, "status", NA_character_),
    bootstrap_reason = pilot_scalar(bootstrap, "reason", NA_character_),
    bootstrap_estimate = pilot_scalar(bootstrap, "estimate"),
    bootstrap_lower = pilot_scalar(bootstrap, "lower"),
    bootstrap_upper = pilot_scalar(bootstrap, "upper"),
    bootstrap_valid_fraction =
      pilot_scalar(bootstrap, "valid_fraction", 0),
    bootstrap_covered = if (identical(bootstrap$status, "OK")) {
      bootstrap$lower <= truth$scale$H &&
        truth$scale$H <= bootstrap$upper
    } else {
      NA
    },
    mael_status = pilot_scalar(mael, "status", NA_character_),
    mael_reason = pilot_scalar(mael, "reason", NA_character_),
    posterior_seconds = posterior_seconds,
    delta_seconds = delta_seconds,
    bootstrap_seconds = bootstrap_seconds,
    total_seconds = proc.time()[["elapsed"]] - start_total,
    peak_memory_mb = NA_real_,
    memory_metric_status = "UNAVAILABLE_NO_PEAK_PROFILER",
    stringsAsFactors = FALSE
  )
}

if (requireNamespace("targets", quietly = TRUE)) {
  pipeline <- list(
    targets::tar_target(
      binary_pilot_config_file,
      "config/binary-pilot.yml",
      format = "file"
    ),
    targets::tar_target(
      binary_pilot_seed_file,
      "config/binary-pilot-seed-map.csv",
      format = "file"
    ),
    targets::tar_target(
      binary_pilot_config,
      yaml::read_yaml(binary_pilot_config_file)
    ),
    targets::tar_target(
      binary_pilot_seed_map,
      utils::read.csv(binary_pilot_seed_file)
    )
  )
  assign("paper_a_pipeline", pipeline, envir = .GlobalEnv)
}
