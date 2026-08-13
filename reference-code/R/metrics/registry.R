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

paper_a_metric_registry <- function() {
  data.frame(
    metric_id = c(
      "bias_defined", "rmse_defined", "coverage_all",
      "coverage_given_defined", "mean_interval_length_defined",
      "defined_fraction", "numerical_failure_rate",
      "brier_frozen_mixture", "ece_frozen_bins",
      "calibration_intercept", "calibration_slope",
      "probability_mcse", "elapsed_seconds", "peak_rss_mb"
    ),
    unit = c(
      "H", "H", "proportion", "proportion", "H",
      "proportion", "proportion", "score", "score",
      "log_odds", "unitless", "probability", "seconds", "MiB"
    ),
    lower_is_better = c(
      FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE,
      TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE
    ),
    denominator = c(
      "defined estimates", "defined estimates", "all frozen replications",
      "defined intervals", "defined intervals",
      "all frozen replications", "all frozen replications",
      "declared scenario mixture and all defined probability rows",
      "same mixture by frozen bins", "same mixture defined rows",
      "same mixture defined rows", "posterior defined draws",
      "one full method call", "externally polled child process"
    ),
    stringsAsFactors = FALSE
  )
}

validate_metric_registry <- function(registry = paper_a_metric_registry()) {
  stopifnot(
    !anyDuplicated(registry$metric_id),
    all(nzchar(registry$unit)),
    all(nzchar(registry$denominator)),
    is.logical(registry$lower_is_better)
  )
  invisible(registry)
}
