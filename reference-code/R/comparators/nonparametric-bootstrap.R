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

nonparametric_bootstrap_scale <- function(data, draws, seed,
                                          conf_level = 0.95) {
  set.seed(as.integer(seed))
  estimates <- rep(NA_real_, draws)
  errors <- character(draws)
  for (b in seq_len(draws)) {
    index <- sample.int(nrow(data), nrow(data), replace = TRUE)
    result <- tryCatch(
      bayesmokken::mokken_h(data[index, , drop = FALSE], warn = FALSE),
      error = identity
    )
    if (inherits(result, "error")) {
      errors[b] <- class(result)[1L]
    } else {
      estimates[b] <- result$scale$H
      if (is.na(estimates[b])) {
        errors[b] <- "UNDEFINED_DENOMINATOR"
      }
    }
  }
  valid <- is.finite(estimates)
  valid_fraction <- mean(valid)
  if (valid_fraction < 0.80) {
    return(list(
      status = "UNSUPPORTED",
      reason = "FEWER_THAN_80_PERCENT_DEFINED_BOOTSTRAPS",
      estimate = NA_real_,
      lower = NA_real_,
      upper = NA_real_,
      valid_fraction = valid_fraction,
      failure_counts = table(errors[nzchar(errors)])
    ))
  }
  alpha <- (1 - conf_level) / 2
  interval <- stats::quantile(
    estimates[valid],
    c(alpha, 1 - alpha),
    names = FALSE,
    type = 8
  )
  list(
    status = "OK",
    reason = NA_character_,
    method = "respondent_nonparametric_percentile_bootstrap",
    estimate = bayesmokken::mokken_h(data, warn = FALSE)$scale$H,
    lower = interval[1L],
    upper = interval[2L],
    valid_fraction = valid_fraction,
    failure_counts = table(errors[nzchar(errors)]),
    draws = draws,
    seed = as.integer(seed)
  )
}
