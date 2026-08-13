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

calibration_row_weights <- function(data, mixture) {
  declared <- mixture$included_scenarios
  declared_ids <- vapply(declared, `[[`, character(1), "id")
  declared_weights <- vapply(declared, `[[`, numeric(1), "weight")
  weights <- rep(NA_real_, nrow(data))
  for (i in seq_along(declared_ids)) {
    keep <- data$scenario_id == declared_ids[i]
    weights[keep] <- declared_weights[i] / sum(keep)
  }
  weights
}

probability_calibration_metrics <- function(data, mixture) {
  probability <- data$bb_probability_gt_threshold
  outcome <- data$truth_event
  weight <- calibration_row_weights(data, mixture)
  defined <- is.finite(probability) & !is.na(outcome) & is.finite(weight)
  defined_weight <- sum(weight[defined])
  normalized_weight <- weight[defined] / defined_weight
  p <- probability[defined]
  y <- outcome[defined]

  brier <- sum(normalized_weight * (p - y)^2)
  breaks <- unlist(mixture$reliability_bins$breaks)
  bin <- cut(
    p,
    breaks = breaks,
    right = isTRUE(mixture$reliability_bins$right_closed),
    include.lowest = isTRUE(mixture$reliability_bins$include_lowest)
  )
  reliability <- do.call(rbind, lapply(levels(bin), function(level) {
    keep <- bin == level
    if (!any(keep)) {
      return(data.frame(
        bin = level, n = 0L, weight = 0,
        mean_probability = NA_real_, observed_frequency = NA_real_,
        absolute_gap = NA_real_
      ))
    }
    local_weight <- normalized_weight[keep]
    local_weight <- local_weight / sum(local_weight)
    mean_probability <- sum(local_weight * p[keep])
    observed_frequency <- sum(local_weight * y[keep])
    data.frame(
      bin = level,
      n = sum(keep),
      weight = sum(normalized_weight[keep]),
      mean_probability = mean_probability,
      observed_frequency = observed_frequency,
      absolute_gap = abs(mean_probability - observed_frequency)
    )
  }))
  ece <- sum(reliability$weight * reliability$absolute_gap, na.rm = TRUE)

  clip <- unlist(mixture$calibration_model$probability_clip)
  transformed <- stats::qlogis(pmin(pmax(p, clip[1L]), clip[2L]))
  model <- suppressWarnings(stats::glm(
    y ~ transformed,
    family = stats::binomial(),
    weights = normalized_weight * length(y)
  ))
  coefficients <- stats::coef(model)
  list(
    metrics = data.frame(
      brier = brier,
      ece = ece,
      calibration_intercept = unname(coefficients[1L]),
      calibration_slope = unname(coefficients[2L]),
      defined_replications = sum(defined),
      total_replications = nrow(data),
      defined_fraction = mean(defined),
      defined_mixture_weight = defined_weight
    ),
    reliability = reliability
  )
}

bootstrap_calibration_metrics <- function(data, mixture, replications, seed) {
  set.seed(as.integer(seed))
  scenario_ids <- vapply(
    mixture$included_scenarios, `[[`, character(1), "id"
  )
  out <- matrix(
    NA_real_, nrow = replications, ncol = 4L,
    dimnames = list(
      NULL,
      c("brier", "ece", "calibration_intercept", "calibration_slope")
    )
  )
  for (b in seq_len(replications)) {
    sampled <- do.call(rbind, lapply(scenario_ids, function(id) {
      block <- data[data$scenario_id == id, , drop = FALSE]
      block[sample.int(nrow(block), nrow(block), replace = TRUE), ,
            drop = FALSE]
    }))
    metrics <- probability_calibration_metrics(sampled, mixture)$metrics
    out[b, ] <- unlist(metrics[1L, colnames(out)])
  }
  out
}
