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

wilson_interval <- function(successes, trials, conf_level = 0.95) {
  if (trials <= 0) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  p <- successes / trials
  denominator <- 1 + z^2 / trials
  center <- (p + z^2 / (2 * trials)) / denominator
  half <- z * sqrt(
    p * (1 - p) / trials + z^2 / (4 * trials^2)
  ) / denominator
  c(lower = max(0, center - half), upper = min(1, center + half))
}

coverage_mc_summary <- function(covered, total_replications,
                                conf_level = 0.95) {
  successes <- sum(covered %in% TRUE)
  interval <- wilson_interval(successes, total_replications, conf_level)
  list(
    successes = successes,
    trials = total_replications,
    coverage = successes / total_replications,
    mcse = sqrt(
      (successes / total_replications) *
        (1 - successes / total_replications) /
        total_replications
    ),
    lower = interval[["lower"]],
    upper = interval[["upper"]]
  )
}
