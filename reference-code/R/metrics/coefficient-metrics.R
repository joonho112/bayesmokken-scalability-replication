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

condition_method_metrics <- function(data, method, conf_level = 0.95) {
  mapping <- list(
    bb = list(
      estimate = "bb_median", lower = "bb_lower", upper = "bb_upper",
      covered = "bb_covered", status = "replication_status",
      seconds = "posterior_seconds"
    ),
    delta = list(
      estimate = "delta_estimate", lower = "delta_lower",
      upper = "delta_upper", covered = "delta_covered",
      status = "delta_status", seconds = "delta_seconds"
    ),
    bootstrap = list(
      estimate = "bootstrap_estimate", lower = "bootstrap_lower",
      upper = "bootstrap_upper", covered = "bootstrap_covered",
      status = "bootstrap_status", seconds = "bootstrap_seconds"
    )
  )
  fields <- mapping[[method]]
  estimate <- data[[fields$estimate]]
  lower <- data[[fields$lower]]
  upper <- data[[fields$upper]]
  covered <- as.logical(data[[fields$covered]])
  status <- data[[fields$status]]
  defined <- status == "OK" & is.finite(estimate) &
    is.finite(lower) & is.finite(upper)
  truth <- data$truth_H
  coverage <- coverage_mc_summary(
    covered = covered,
    total_replications = nrow(data),
    conf_level = conf_level
  )
  data.frame(
    scenario_id = data$scenario_id[1L],
    family = data$family[1L],
    boundary_class = data$boundary_class[1L],
    n = data$n[1L],
    j = data$j[1L],
    truth_H = truth[1L],
    method = method,
    replications = nrow(data),
    defined_replications = sum(defined),
    defined_fraction = mean(defined),
    numerical_failure_rate = 1 - mean(defined),
    bias_defined = if (any(defined)) {
      mean(estimate[defined] - truth[defined])
    } else {
      NA_real_
    },
    rmse_defined = if (any(defined)) {
      sqrt(mean((estimate[defined] - truth[defined])^2))
    } else {
      NA_real_
    },
    coverage_all_replications = coverage$coverage,
    coverage_successes = coverage$successes,
    coverage_mcse = coverage$mcse,
    coverage_wilson_lower = coverage$lower,
    coverage_wilson_upper = coverage$upper,
    coverage_given_defined = if (any(defined)) {
      mean(covered[defined], na.rm = TRUE)
    } else {
      NA_real_
    },
    mean_interval_length_defined = if (any(defined)) {
      mean(upper[defined] - lower[defined])
    } else {
      NA_real_
    },
    median_seconds = stats::median(data[[fields$seconds]], na.rm = TRUE),
    peak_memory_mb = NA_real_,
    memory_metric_status = "UNAVAILABLE_NO_PEAK_PROFILER",
    stringsAsFactors = FALSE
  )
}

all_condition_metrics <- function(results, conf_level = 0.95) {
  scenarios <- unique(results$scenario_id)
  do.call(rbind, lapply(scenarios, function(id) {
    data <- results[results$scenario_id == id, , drop = FALSE]
    do.call(rbind, lapply(
      c("bb", "delta", "bootstrap"),
      function(method) condition_method_metrics(
        data, method, conf_level = conf_level
      )
    ))
  }))
}
