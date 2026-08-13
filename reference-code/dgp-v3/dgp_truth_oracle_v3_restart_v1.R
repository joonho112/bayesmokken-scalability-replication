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

# Paper A v2, Phase 6, Steps 6.1--6.8
# Fixed-binary fixed-scale H population truth oracle.
#
# This module computes design truth only. It does not call interval candidates,
# generate Monte Carlo replications, score methods, or select procedures.

p6_stop <- function(...) {
  stop(sprintf(...), call. = FALSE)
}

p6_truth_oracle_contract_v1 <- function() {
  list(
    schema_version = "paperA-v2-fixed-binary-scale-H-truth-oracle-v1",
    estimand_version = "paperA-v2-fixed-binary-scale-H-v1",
    item_set_policy = "fixed_before_generation_no_selection",
    response_scale = "binary_0_1",
    respondent_sampling = "iid_complete_response_vectors",
    scale_aggregation = "ratio_of_pair_sums_not_mean_pair_H",
    denominator_zero_tolerance = 64 * .Machine$double.eps,
    marginal_tie_zero_tolerance = 64 * .Machine$double.eps
  )
}

p6_pair_index <- function(j) {
  if (length(j) != 1L || !is.finite(j) || j < 2L ||
      j != as.integer(j)) {
    p6_stop("`j` must be a single integer of at least two.")
  }
  t(utils::combn(seq_len(as.integer(j)), 2L))
}

p6_validate_moments <- function(marginal, joint,
                                probability_tolerance = 5e-13) {
  if (!is.numeric(marginal) || length(marginal) < 2L ||
      any(!is.finite(marginal))) {
    p6_stop("`marginal` must be a finite numeric vector of length >= 2.")
  }
  j <- length(marginal)
  if (any(marginal < -probability_tolerance |
          marginal > 1 + probability_tolerance)) {
    p6_stop("Marginal probabilities fall outside [0,1].")
  }
  if (!is.matrix(joint) || !is.numeric(joint) ||
      !identical(dim(joint), c(j, j)) || any(!is.finite(joint))) {
    p6_stop("`joint` must be a finite numeric J x J matrix.")
  }
  if (max(abs(joint - t(joint))) > probability_tolerance) {
    p6_stop("`joint` must be symmetric.")
  }
  if (max(abs(diag(joint) - marginal)) > probability_tolerance) {
    p6_stop("The joint diagonal must equal the binary-item margins.")
  }
  pair <- p6_pair_index(j)
  i <- pair[, 1L]
  k <- pair[, 2L]
  lower_frechet <- pmax(0, marginal[i] + marginal[k] - 1)
  upper_frechet <- pmin(marginal[i], marginal[k])
  observed <- joint[cbind(i, k)]
  if (any(observed < lower_frechet - probability_tolerance |
          observed > upper_frechet + probability_tolerance)) {
    p6_stop("At least one pair moment violates binary Frechet bounds.")
  }
  invisible(TRUE)
}

p6_scale_h_from_moments <- function(
  marginal,
  joint,
  denominator_zero_tolerance =
    p6_truth_oracle_contract_v1()$denominator_zero_tolerance,
  marginal_tie_zero_tolerance =
    p6_truth_oracle_contract_v1()$marginal_tie_zero_tolerance
) {
  p6_validate_moments(marginal, joint)
  j <- length(marginal)
  pair_index <- p6_pair_index(j)
  i <- pair_index[, 1L]
  k <- pair_index[, 2L]
  pair_joint <- joint[cbind(i, k)]
  numerator <- pair_joint - marginal[i] * marginal[k]
  denominator <- pmin(marginal[i], marginal[k]) -
    marginal[i] * marginal[k]
  a <- sum(numerator)
  b <- sum(denominator)
  gap <- abs(marginal[i] - marginal[k])
  boundary <- marginal <= denominator_zero_tolerance |
    marginal >= 1 - denominator_zero_tolerance

  status <- "OK"
  if (b <= denominator_zero_tolerance) {
    status <- "UNDEFINED_SCALE_DENOMINATOR"
  } else if (any(boundary)) {
    status <- "NONREGULAR_ITEM_MARGIN_BOUNDARY"
  } else if (any(gap <= marginal_tie_zero_tolerance)) {
    status <- "NONREGULAR_MARGINAL_TIE"
  }

  pair <- data.frame(
    pair_id = sprintf("pair_%03d", seq_len(nrow(pair_index))),
    index_i = i,
    index_j = k,
    marginal_i = marginal[i],
    marginal_j = marginal[k],
    joint_11 = pair_joint,
    covariance = numerator,
    maximum_covariance = denominator,
    H_ij = ifelse(
      denominator <= denominator_zero_tolerance,
      NA_real_,
      numerator / denominator
    ),
    marginal_order_gap = gap,
    stringsAsFactors = FALSE
  )

  list(
    schema_version = "paperA-v2-fixed-binary-scale-H-truth-v1",
    oracle_contract = "paperA-v2-fixed-binary-scale-H-truth-oracle-v1",
    estimand_version = "paperA-v2-fixed-binary-scale-H-v1",
    status = status,
    J = j,
    marginal = as.numeric(marginal),
    joint = joint,
    pair = pair,
    A = a,
    B = b,
    H = if (b <= denominator_zero_tolerance) NA_real_ else a / b,
    minimum_pair_denominator = min(denominator),
    normalized_scale_denominator = b / nrow(pair_index),
    minimum_marginal_order_gap = min(gap),
    minimum_item_margin = min(marginal),
    maximum_item_margin = max(marginal),
    fixed_scale = TRUE,
    item_selection_performed = FALSE
  )
}

p6_truth_from_finite_mixture <- function(
  weights,
  conditional_probability
) {
  if (!is.numeric(weights) || length(weights) < 1L ||
      any(!is.finite(weights)) || any(weights <= 0)) {
    p6_stop("`weights` must contain finite positive class masses.")
  }
  weights <- weights / sum(weights)
  if (!is.matrix(conditional_probability) ||
      !is.numeric(conditional_probability) ||
      nrow(conditional_probability) != length(weights) ||
      ncol(conditional_probability) < 2L ||
      any(!is.finite(conditional_probability)) ||
      any(conditional_probability <= 0 |
          conditional_probability >= 1)) {
    p6_stop(
      "`conditional_probability` must be an interior K x J matrix."
    )
  }
  marginal <- colSums(conditional_probability * weights)
  weighted_probability <- conditional_probability * weights
  joint <- crossprod(conditional_probability, weighted_probability)
  diag(joint) <- marginal
  truth <- p6_scale_h_from_moments(marginal, joint)
  truth$oracle_route <- "analytic_finite_mixture_pair_moments"
  truth$mixture_classes <- length(weights)
  truth
}

p6_truth_from_margin_covariance <- function(marginal, covariance) {
  j <- length(marginal)
  if (!is.matrix(covariance) || !is.numeric(covariance) ||
      !identical(dim(covariance), c(j, j)) ||
      any(!is.finite(covariance))) {
    p6_stop("`covariance` must be a finite J x J matrix.")
  }
  covariance <- (covariance + t(covariance)) / 2
  joint <- outer(marginal, marginal) + covariance
  diag(joint) <- marginal
  truth <- p6_scale_h_from_moments(marginal, joint)
  truth$oracle_route <- "analytic_margin_covariance_pair_moments"
  truth
}

p6_integrate_normal <- function(fun, rel_tolerance, subdivisions) {
  result <- stats::integrate(
    function(theta) fun(theta) * stats::dnorm(theta),
    lower = -Inf,
    upper = Inf,
    rel.tol = rel_tolerance,
    subdivisions = as.integer(subdivisions),
    stop.on.error = TRUE
  )
  list(value = result$value, absolute_error = result$abs.error)
}

p6_truth_from_normal_logistic <- function(
  intercept,
  slope,
  signal,
  rel_tolerance = 1e-11,
  subdivisions = 500L
) {
  if (!is.numeric(intercept) || !is.numeric(slope) ||
      length(intercept) < 2L ||
      length(intercept) != length(slope) ||
      any(!is.finite(intercept)) || any(!is.finite(slope)) ||
      any(slope <= 0)) {
    p6_stop("Latent-logistic intercepts must be finite and slopes positive.")
  }
  if (length(signal) != 1L || !is.finite(signal) || signal < 0) {
    p6_stop("`signal` must be a finite nonnegative scalar.")
  }
  if (length(rel_tolerance) != 1L || !is.finite(rel_tolerance) ||
      rel_tolerance <= 0) {
    p6_stop("`rel_tolerance` must be positive.")
  }
  j <- length(intercept)
  response_probability <- function(theta, item) {
    stats::plogis(intercept[item] + signal * slope[item] * theta)
  }
  marginal_result <- lapply(seq_len(j), function(item) {
    p6_integrate_normal(
      function(theta) response_probability(theta, item),
      rel_tolerance,
      subdivisions
    )
  })
  marginal <- vapply(marginal_result, `[[`, numeric(1), "value")
  integration_error <- vapply(
    marginal_result,
    `[[`,
    numeric(1),
    "absolute_error"
  )

  joint <- matrix(0, nrow = j, ncol = j)
  diag(joint) <- marginal
  pair <- p6_pair_index(j)
  pair_error <- numeric(nrow(pair))
  for (r in seq_len(nrow(pair))) {
    i <- pair[r, 1L]
    k <- pair[r, 2L]
    result <- p6_integrate_normal(
      function(theta) {
        response_probability(theta, i) *
          response_probability(theta, k)
      },
      rel_tolerance,
      subdivisions
    )
    joint[i, k] <- result$value
    joint[k, i] <- result$value
    pair_error[r] <- result$absolute_error
  }
  truth <- p6_scale_h_from_moments(marginal, joint)
  truth$oracle_route <- "adaptive_normal_quadrature_pair_moments"
  truth$quadrature_relative_tolerance <- rel_tolerance
  truth$quadrature_subdivisions <- as.integer(subdivisions)
  truth$maximum_reported_quadrature_error <- max(
    c(integration_error, pair_error)
  )
  truth
}

p6_numeric_target_h <- function(
  truth_at_signal,
  target_h,
  initial_upper = 1,
  maximum_upper = 64,
  root_tolerance = 1e-9,
  residual_tolerance = 2e-8
) {
  if (length(target_h) != 1L || !is.finite(target_h) ||
      target_h <= 0 || target_h >= 1) {
    p6_stop("`target_h` must lie strictly between zero and one.")
  }
  if (!is.function(truth_at_signal)) {
    p6_stop("`truth_at_signal` must be a function.")
  }
  evaluate <- function(signal) {
    truth <- truth_at_signal(signal)
    if (!is.list(truth) || !is.finite(truth$H)) {
      p6_stop("Target-H constructor returned a non-finite truth value.")
    }
    truth$H - target_h
  }

  lower <- 0
  upper <- initial_upper
  lower_value <- evaluate(lower)
  upper_value <- evaluate(upper)
  history <- data.frame(
    lower = lower,
    upper = upper,
    f_lower = lower_value,
    f_upper = upper_value,
    stringsAsFactors = FALSE
  )
  while (lower_value * upper_value > 0 && upper < maximum_upper) {
    upper <- min(maximum_upper, upper * 2)
    upper_value <- evaluate(upper)
    history <- rbind(
      history,
      data.frame(
        lower = lower,
        upper = upper,
        f_lower = lower_value,
        f_upper = upper_value,
        stringsAsFactors = FALSE
      )
    )
  }
  if (lower_value * upper_value > 0) {
    return(list(
      status = "TARGET_NOT_BRACKETED",
      target_h = target_h,
      bracket_lower = lower,
      bracket_upper = upper,
      f_lower = lower_value,
      f_upper = upper_value,
      root_tolerance = root_tolerance,
      residual_tolerance = residual_tolerance,
      iterations = 0L,
      signal = NA_real_,
      achieved_h = NA_real_,
      residual = NA_real_,
      bracket_history = history,
      truth = NULL
    ))
  }

  root <- stats::uniroot(
    evaluate,
    interval = c(lower, upper),
    tol = root_tolerance
  )
  truth <- truth_at_signal(root$root)
  residual <- truth$H - target_h
  status <- if (abs(residual) <= residual_tolerance) {
    "TARGET_SOLVED"
  } else {
    "TARGET_RESIDUAL_EXCEEDS_TOLERANCE"
  }
  list(
    status = status,
    target_h = target_h,
    bracket_lower = lower,
    bracket_upper = upper,
    f_lower = lower_value,
    f_upper = upper_value,
    root_tolerance = root_tolerance,
    residual_tolerance = residual_tolerance,
    iterations = as.integer(root$iter),
    signal = root$root,
    achieved_h = truth$H,
    residual = residual,
    bracket_history = history,
    truth = truth
  )
}

p6_independent_pair_loop_truth <- function(weights, conditional_probability) {
  weights <- weights / sum(weights)
  j <- ncol(conditional_probability)
  marginal <- vapply(seq_len(j), function(item) {
    sum(weights * conditional_probability[, item])
  }, numeric(1))
  joint <- matrix(0, j, j)
  diag(joint) <- marginal
  pair <- p6_pair_index(j)
  for (r in seq_len(nrow(pair))) {
    i <- pair[r, 1L]
    k <- pair[r, 2L]
    value <- sum(
      weights *
        conditional_probability[, i] *
        conditional_probability[, k]
    )
    joint[i, k] <- value
    joint[k, i] <- value
  }
  truth <- p6_scale_h_from_moments(marginal, joint)
  truth$oracle_route <- "independent_explicit_pair_loop"
  truth
}
