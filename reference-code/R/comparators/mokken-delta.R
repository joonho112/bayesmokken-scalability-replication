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

mokken_delta_scale <- function(data, conf_level = 0.95) {
  if (!requireNamespace("mokken", quietly = TRUE)) {
    return(list(
      status = "UNSUPPORTED",
      reason = "MOKKEN_NOT_INSTALLED"
    ))
  }
  tryCatch({
    invisible(utils::capture.output(
      reference <- suppressWarnings(mokken::coefH(data))
    ))
    estimate <- as.numeric(reference$H[[1L]])
    standard_error <- as.numeric(gsub("[()]", "", reference$H[[2L]]))
    if (!is.finite(estimate) || !is.finite(standard_error) || estimate >= 1) {
      return(list(
        status = "UNSUPPORTED",
        reason = "NONFINITE_OR_UPPER_BOUNDARY"
      ))
    }
    z <- stats::qnorm(1 - (1 - conf_level) / 2)
    transformed <- log1p(-estimate)
    transformed_se <- standard_error / (1 - estimate)
    lower <- 1 - exp(transformed + z * transformed_se)
    upper <- 1 - exp(transformed - z * transformed_se)
    list(
      status = "OK",
      reason = NA_character_,
      method = "mokken_coefH_delta_log_one_minus_H",
      package_version = as.character(utils::packageVersion("mokken")),
      estimate = estimate,
      standard_error = standard_error,
      lower = lower,
      upper = upper,
      conf_level = conf_level
    )
  }, error = function(error) {
    list(
      status = "UNSUPPORTED",
      reason = paste0("COEFH_ERROR:", class(error)[1L])
    )
  })
}
