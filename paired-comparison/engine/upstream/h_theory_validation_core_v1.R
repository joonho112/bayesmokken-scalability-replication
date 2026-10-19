# Paper A v2, Phase 3, Steps 3.9--3.11
# Independent research implementation of analytic IF quantities and numerical
# oracles for the frozen fixed-binary-scale Mokken H estimand.
#
# This file deliberately does not source or modify the bayesmokken package.

tv_default_config <- function() {
  list(
    probability_sum_tol = 1e-12,
    direction_sum_tol = 1e-12,
    tie_zero_tol = 64 * .Machine$double.eps,
    tie_warning_tol = 1e-8,
    margin_boundary_zero_tol = 64 * .Machine$double.eps,
    margin_boundary_warning_tol = 1e-8,
    denominator_zero_tol = 64 * .Machine$double.eps,
    denominator_warning_tol = 1e-8,
    finite_difference_requested_step = 1e-3,
    finite_difference_safety_fraction = 0.20,
    finite_difference_min_step = 1e-8,
    finite_difference_abs_tol = 5e-9,
    finite_difference_rel_tol = 5e-8,
    second_finite_difference_abs_tol = 2e-6,
    second_finite_difference_rel_tol = 2e-5,
    influence_centering_tol = 5e-13,
    influence_spread_zero_tol = 1e-12,
    se_identity_tol = 5e-14,
    jackknife_identity_tol = 5e-13,
    jackknife_spread_zero_tol = 1e-12
  )
}

tv_stop <- function(message) {
  stop(message, call. = FALSE)
}

tv_validate_binary_matrix <- function(x) {
  if (is.data.frame(x)) {
    x <- as.matrix(x)
  }
  if (!is.matrix(x) || !is.numeric(x)) {
    tv_stop("`x` must be a numeric matrix.")
  }
  if (nrow(x) < 1L || ncol(x) < 2L) {
    tv_stop("`x` must contain at least one row and two binary items.")
  }
  if (any(!is.finite(x)) || any(!(x %in% c(0, 1)))) {
    tv_stop("`x` must contain only finite binary values 0 and 1.")
  }
  storage.mode(x) <- "double"
  if (is.null(colnames(x))) {
    colnames(x) <- paste0("item", seq_len(ncol(x)))
  }
  x
}

tv_validate_probability <- function(prob, n, config = tv_default_config()) {
  if (!is.numeric(prob) || length(prob) != n || any(!is.finite(prob))) {
    tv_stop("`prob` must be a finite numeric vector with one value per row.")
  }
  if (any(prob < 0)) {
    tv_stop("`prob` must be nonnegative.")
  }
  prob_sum <- sum(prob)
  if (abs(prob_sum - 1) > config$probability_sum_tol) {
    tv_stop(sprintf(
      "`prob` must sum to one within %.17g; observed %.17g.",
      config$probability_sum_tol, prob_sum
    ))
  }
  if (prob_sum <= 0) {
    tv_stop("`prob` has zero total mass.")
  }
  prob / prob_sum
}

tv_pair_index <- function(j) {
  t(utils::combn(seq_len(j), 2L))
}

tv_binary_support <- function(j) {
  if (length(j) != 1L || !is.finite(j) || j < 2L || j != as.integer(j)) {
    tv_stop("`j` must be an integer of at least two.")
  }
  support <- as.matrix(
    expand.grid(
      rep(list(c(0, 1)), as.integer(j)),
      KEEP.OUT.ATTRS = FALSE,
      stringsAsFactors = FALSE
    )
  )
  storage.mode(support) <- "double"
  colnames(support) <- paste0("item", seq_len(j))
  support
}

tv_product_probability <- function(support, marginal) {
  support <- tv_validate_binary_matrix(support)
  if (length(marginal) != ncol(support) ||
      any(!is.finite(marginal)) ||
      any(marginal <= 0 | marginal >= 1)) {
    tv_stop("`marginal` must contain one finite interior probability per item.")
  }
  factors <- sweep(support, 2L, marginal, `*`) +
    sweep(1 - support, 2L, 1 - marginal, `*`)
  apply(factors, 1L, prod)
}

tv_mixture_probability <- function(support, mixing, low, high) {
  if (length(mixing) != 1L || !is.finite(mixing) ||
      mixing <= 0 || mixing >= 1) {
    tv_stop("`mixing` must be strictly between zero and one.")
  }
  mixing * tv_product_probability(support, low) +
    (1 - mixing) * tv_product_probability(support, high)
}

tv_distribution_state <- function(x, prob, config = tv_default_config()) {
  x <- tv_validate_binary_matrix(x)
  prob <- tv_validate_probability(prob, nrow(x), config)
  j <- ncol(x)
  pair_index <- tv_pair_index(j)

  marginal <- colSums(x * prob)
  item_margin_boundary <-
    marginal <= config$margin_boundary_zero_tol |
    marginal >= 1 - config$margin_boundary_zero_tol
  item_margin_warning <-
    !item_margin_boundary &
    (marginal <= config$margin_boundary_warning_tol |
       marginal >= 1 - config$margin_boundary_warning_tol)
  joint <- crossprod(x, x * prob)
  covariance <- joint - outer(marginal, marginal)

  i <- pair_index[, 1L]
  k <- pair_index[, 2L]
  gap <- abs(marginal[i] - marginal[k])
  exact_tie <- gap <= config$tie_zero_tol
  near_tie <- !exact_tie & gap <= config$tie_warning_tol
  lower <- ifelse(marginal[i] < marginal[k], i, k)
  upper <- ifelse(marginal[i] < marginal[k], k, i)
  lower[exact_tie] <- NA_integer_
  upper[exact_tie] <- NA_integer_

  pair_covariance <- covariance[cbind(i, k)]
  pair_denominator <- pmin(marginal[i], marginal[k]) -
    marginal[i] * marginal[k]
  pair_denominator_zero <-
    pair_denominator <= config$denominator_zero_tol
  pair_denominator_warning <-
    !pair_denominator_zero &
    pair_denominator <= config$denominator_warning_tol
  pair_h <- ifelse(
    pair_denominator_zero,
    NA_real_,
    pair_covariance / pair_denominator
  )

  a <- sum(pair_covariance)
  b <- sum(pair_denominator)
  if (b < -config$denominator_zero_tol) {
    tv_stop("Scale denominator is materially negative.")
  }
  scale_denominator_zero <- b <= config$denominator_zero_tol
  scale_denominator_warning <-
    !scale_denominator_zero & b <= config$denominator_warning_tol
  h <- if (scale_denominator_zero) NA_real_ else a / b

  status <- "OK"
  if (scale_denominator_zero) {
    status <- "UNDEFINED_SCALE_DENOMINATOR"
  } else if (any(exact_tie)) {
    status <- "NONREGULAR_MARGINAL_TIE"
  } else if (any(item_margin_boundary)) {
    status <- "NONREGULAR_ITEM_MARGIN_BOUNDARY"
  }

  warnings <- character()
  if (any(near_tie)) {
    warnings <- c(warnings, "NEAR_MARGINAL_TIE_WARNING")
  }
  if (any(item_margin_warning)) {
    warnings <- c(warnings, "NEAR_ITEM_MARGIN_BOUNDARY_WARNING")
  }
  if (scale_denominator_warning) {
    warnings <- c(warnings, "SMALL_SCALE_DENOMINATOR_WARNING")
  }
  if (any(pair_denominator_zero)) {
    warnings <- c(warnings, "PAIR_DENOMINATOR_ZERO_PRESENT")
  } else if (any(pair_denominator_warning)) {
    warnings <- c(warnings, "SMALL_PAIR_DENOMINATOR_WARNING")
  }

  pair <- data.frame(
    pair_id = seq_len(nrow(pair_index)),
    item_i = colnames(x)[i],
    item_j = colnames(x)[k],
    index_i = i,
    index_j = k,
    lower_index = lower,
    upper_index = upper,
    p_i = marginal[i],
    p_j = marginal[k],
    marginal_gap = gap,
    exact_tie = exact_tie,
    near_tie = near_tie,
    covariance = pair_covariance,
    denominator = pair_denominator,
    denominator_zero = pair_denominator_zero,
    denominator_warning = pair_denominator_warning,
    H_ij = pair_h,
    stringsAsFactors = FALSE
  )

  list(
    status = status,
    warnings = unique(warnings),
    x = x,
    prob = prob,
    marginal = marginal,
    item_margin_boundary = item_margin_boundary,
    item_margin_warning = item_margin_warning,
    joint = joint,
    covariance = covariance,
    pair = pair,
    active_order = if (any(exact_tie)) {
      rep(NA_integer_, j)
    } else {
      order(marginal)
    },
    A = a,
    B = b,
    H = h,
    minimum_marginal_gap = min(gap),
    minimum_support_mass = min(prob),
    scale_denominator_zero = scale_denominator_zero,
    scale_denominator_warning = scale_denominator_warning,
    config = config
  )
}

tv_direction_state <- function(x, prob, direction,
                               config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  if (!is.numeric(direction) ||
      length(direction) != length(state$prob) ||
      any(!is.finite(direction))) {
    tv_stop("`direction` must be finite and have one value per support row.")
  }
  if (abs(sum(direction)) > config$direction_sum_tol) {
    tv_stop(sprintf(
      "Signed direction must sum to zero within %.17g.",
      config$direction_sum_tol
    ))
  }

  x <- state$x
  dp <- colSums(x * direction)
  dm <- crossprod(x, x * direction)
  pair <- state$pair
  d_covariance <- numeric(nrow(pair))
  d_denominator <- numeric(nrow(pair))
  derivative_kind <- rep("ordinary_linear", nrow(pair))

  for (r in seq_len(nrow(pair))) {
    i <- pair$index_i[r]
    j <- pair$index_j[r]
    d_covariance[r] <- dm[i, j] -
      state$marginal[j] * dp[i] -
      state$marginal[i] * dp[j]
    if (pair$exact_tie[r]) {
      p <- state$marginal[i]
      d_denominator[r] <- min(dp[i], dp[j]) -
        p * (dp[i] + dp[j])
      derivative_kind[r] <- "directional_nonlinear_tie"
    } else {
      lower <- pair$lower_index[r]
      upper <- pair$upper_index[r]
      d_denominator[r] <-
        (1 - state$marginal[upper]) * dp[lower] -
        state$marginal[lower] * dp[upper]
    }
  }

  d_a <- sum(d_covariance)
  d_b <- sum(d_denominator)
  d_h <- if (state$scale_denominator_zero) {
    NA_real_
  } else {
    (d_a - state$H * d_b) / state$B
  }
  d_pair_h <- ifelse(
    pair$denominator_zero,
    NA_real_,
    (d_covariance - pair$H_ij * d_denominator) / pair$denominator
  )

  pair$d_covariance <- d_covariance
  pair$d_denominator <- d_denominator
  pair$d_H_ij <- d_pair_h
  pair$derivative_kind <- derivative_kind

  list(
    status = state$status,
    ordinary_linear_derivative_available =
      identical(state$status, "OK"),
    state = state,
    direction = direction,
    dp = dp,
    dm = dm,
    pair = pair,
    dA = d_a,
    dB = d_b,
    dH = d_h
  )
}

tv_scale_if_state <- function(x, prob,
                              config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  if (!identical(state$status, "OK")) {
    return(list(
      status = state$status,
      warnings = state$warnings,
      state = state,
      if_A = rep(NA_real_, nrow(state$x)),
      if_B = rep(NA_real_, nrow(state$x)),
      if_H = rep(NA_real_, nrow(state$x)),
      centering_error_A = NA_real_,
      centering_error_B = NA_real_,
      centering_error_H = NA_real_
    ))
  }

  x <- state$x
  centered <- sweep(x, 2L, state$marginal, `-`)
  pair <- state$pair
  pair_if_a <- matrix(
    0,
    nrow = nrow(x),
    ncol = nrow(pair)
  )
  pair_if_b <- pair_if_a

  for (r in seq_len(nrow(pair))) {
    i <- pair$index_i[r]
    j <- pair$index_j[r]
    lower <- pair$lower_index[r]
    upper <- pair$upper_index[r]
    pair_if_a[, r] <-
      centered[, i] * centered[, j] - pair$covariance[r]
    pair_if_b[, r] <-
      (1 - state$marginal[upper]) * centered[, lower] -
      state$marginal[lower] * centered[, upper]
  }

  if_a <- rowSums(pair_if_a)
  if_b <- rowSums(pair_if_b)
  if_h <- (if_a - state$H * if_b) / state$B

  list(
    status = "OK",
    warnings = state$warnings,
    state = state,
    pair_if_A = pair_if_a,
    pair_if_B = pair_if_b,
    if_A = if_a,
    if_B = if_b,
    if_H = if_h,
    centering_error_A = abs(sum(state$prob * if_a)),
    centering_error_B = abs(sum(state$prob * if_b)),
    centering_error_H = abs(sum(state$prob * if_h))
  )
}

tv_analytic_se <- function(x, config = tv_default_config()) {
  x <- tv_validate_binary_matrix(x)
  n <- nrow(x)
  convention <- "sample_variance_IF_over_n_n_minus_1_v1"
  strict_convention <- "empirical_second_moment_IF_over_n_v1"
  if (n < 2L) {
    return(list(
      status = "INSUFFICIENT_RESPONDENTS",
      warnings = character(),
      n = n,
      H = NA_real_,
      A = NA_real_,
      B = NA_real_,
      standard_error = NA_real_,
      variance_estimate = NA_real_,
      strict_plugin_standard_error = NA_real_,
      strict_plugin_variance_estimate = NA_real_,
      convention = convention,
      strict_plugin_convention = strict_convention,
      if_values = rep(NA_real_, n)
    ))
  }

  if_state <- tv_scale_if_state(
    x,
    rep(1 / n, n),
    config
  )
  if (!identical(if_state$status, "OK")) {
    return(list(
      status = if_state$status,
      warnings = if_state$warnings,
      n = n,
      H = if_state$state$H,
      A = if_state$state$A,
      B = if_state$state$B,
      standard_error = NA_real_,
      variance_estimate = NA_real_,
      strict_plugin_standard_error = NA_real_,
      strict_plugin_variance_estimate = NA_real_,
      convention = convention,
      strict_plugin_convention = strict_convention,
      if_values = if_state$if_H,
      if_centering_error = if_state$centering_error_H
    ))
  }

  if_values <- if_state$if_H
  centered <- if_values - mean(if_values)
  variance_estimate <- sum(centered^2) / (n * (n - 1))
  strict_variance_estimate <- sum(if_values^2) / n^2
  degenerate <- sqrt(sum(centered^2)) <=
    config$influence_spread_zero_tol

  list(
    status = if (degenerate) "DEGENERATE_IF_VARIANCE" else "OK",
    warnings = if_state$warnings,
    n = n,
    H = if_state$state$H,
    A = if_state$state$A,
    B = if_state$state$B,
    minimum_marginal_gap = if_state$state$minimum_marginal_gap,
    standard_error = sqrt(variance_estimate),
    variance_estimate = variance_estimate,
    strict_plugin_standard_error = sqrt(strict_variance_estimate),
    strict_plugin_variance_estimate = strict_variance_estimate,
    convention = convention,
    strict_plugin_convention = strict_convention,
    if_values = if_values,
    if_centering_error = if_state$centering_error_H
  )
}

tv_jackknife_acceleration <- function(x, config = tv_default_config()) {
  x <- tv_validate_binary_matrix(x)
  n <- nrow(x)
  convention <- "respondent_delete_one_BCa_acceleration_v1"

  empty_result <- function(status, full_state = NULL,
                           failure_indices = integer(),
                           failure_reasons = character(),
                           delete_values = rep(NA_real_, n),
                           warnings = character()) {
    list(
      status = status,
      warnings = warnings,
      n = n,
      acceleration = NA_real_,
      convention = convention,
      full_state = full_state,
      delete_values = delete_values,
      failure_indices = failure_indices,
      failure_reasons = failure_reasons,
      jackknife_center = NA_real_,
      jackknife_spread_sum_squares = NA_real_
    )
  }

  if (n < 3L) {
    return(empty_result("INSUFFICIENT_RESPONDENTS"))
  }

  full_state <- tv_distribution_state(x, rep(1 / n, n), config)
  if (identical(full_state$status, "UNDEFINED_SCALE_DENOMINATOR")) {
    return(empty_result(
      "UNDEFINED_SCALE_DENOMINATOR",
      full_state = full_state,
      warnings = full_state$warnings
    ))
  }
  if (identical(full_state$status, "NONREGULAR_MARGINAL_TIE")) {
    return(empty_result(
      "NONREGULAR_MARGINAL_TIE",
      full_state = full_state,
      warnings = full_state$warnings
    ))
  }
  if (identical(full_state$status, "NONREGULAR_ITEM_MARGIN_BOUNDARY")) {
    return(empty_result(
      "NONREGULAR_ITEM_MARGIN_BOUNDARY",
      full_state = full_state,
      warnings = full_state$warnings
    ))
  }

  delete_values <- rep(NA_real_, n)
  failure_index <- integer()
  failure_reason <- character()
  delete_warnings <- character()

  for (r in seq_len(n)) {
    delete_state <- tv_distribution_state(
      x[-r, , drop = FALSE],
      rep(1 / (n - 1), n - 1),
      config
    )
    delete_warnings <- c(delete_warnings, delete_state$warnings)
    if (identical(delete_state$status, "UNDEFINED_SCALE_DENOMINATOR")) {
      failure_index <- c(failure_index, r)
      failure_reason <- c(
        failure_reason,
        "DELETE_UNDEFINED_SCALE_DENOMINATOR"
      )
      next
    }
    if (identical(delete_state$status, "NONREGULAR_MARGINAL_TIE")) {
      failure_index <- c(failure_index, r)
      failure_reason <- c(
        failure_reason,
        "DELETE_NONREGULAR_MARGINAL_TIE"
      )
      next
    }
    if (identical(
      delete_state$status,
      "NONREGULAR_ITEM_MARGIN_BOUNDARY"
    )) {
      failure_index <- c(failure_index, r)
      failure_reason <- c(
        failure_reason,
        "DELETE_NONREGULAR_ITEM_MARGIN_BOUNDARY"
      )
      next
    }
    if (!identical(delete_state$active_order, full_state$active_order)) {
      failure_index <- c(failure_index, r)
      failure_reason <- c(
        failure_reason,
        "DELETE_ACTIVE_CELL_CHANGE"
      )
      next
    }
    delete_values[r] <- delete_state$H
  }

  if (length(failure_index) > 0L) {
    status_priority <- c(
      "DELETE_UNDEFINED_SCALE_DENOMINATOR",
      "DELETE_NONREGULAR_MARGINAL_TIE",
      "DELETE_NONREGULAR_ITEM_MARGIN_BOUNDARY",
      "DELETE_ACTIVE_CELL_CHANGE"
    )
    selected <- status_priority[
      status_priority %in% unique(failure_reason)
    ][1L]
    return(empty_result(
      selected,
      full_state = full_state,
      failure_indices = failure_index,
      failure_reasons = failure_reason,
      delete_values = delete_values,
      warnings = unique(c(full_state$warnings, delete_warnings))
    ))
  }

  jackknife_center <- mean(delete_values)
  influence_proxy <- jackknife_center - delete_values
  spread <- sum(influence_proxy^2)
  if (!is.finite(spread) ||
      sqrt(spread) <= config$jackknife_spread_zero_tol) {
    result <- empty_result(
      "ZERO_JACKKNIFE_SPREAD",
      full_state = full_state,
      delete_values = delete_values,
      warnings = unique(c(full_state$warnings, delete_warnings))
    )
    result$jackknife_center <- jackknife_center
    result$jackknife_spread_sum_squares <- spread
    return(result)
  }

  acceleration <- sum(influence_proxy^3) /
    (6 * spread^(3 / 2))
  if (!is.finite(acceleration)) {
    return(empty_result(
      "NONFINITE_ACCELERATION",
      full_state = full_state,
      delete_values = delete_values,
      warnings = unique(c(full_state$warnings, delete_warnings))
    ))
  }

  list(
    status = "OK",
    warnings = unique(c(full_state$warnings, delete_warnings)),
    n = n,
    acceleration = acceleration,
    convention = convention,
    full_state = full_state,
    delete_values = delete_values,
    failure_indices = integer(),
    failure_reasons = character(),
    jackknife_center = jackknife_center,
    jackknife_spread_sum_squares = spread
  )
}

tv_same_active_cell <- function(reference, candidate) {
  identical(candidate$status, "OK") &&
    identical(candidate$active_order, reference$active_order) &&
    candidate$B > reference$config$denominator_zero_tol
}

tv_safe_fd_step <- function(x, prob, direction,
                            config = tv_default_config(),
                            requested_step =
                              config$finite_difference_requested_step) {
  state <- tv_distribution_state(x, prob, config)
  if (!identical(state$status, "OK")) {
    tv_stop("Finite-difference oracle requires a regular reference state.")
  }
  direction_state <- tv_direction_state(x, prob, direction, config)
  direction <- direction_state$direction
  nonzero <- abs(direction) > 0
  probability_bound <- if (any(nonzero)) {
    min(state$prob[nonzero] / abs(direction[nonzero]))
  } else {
    Inf
  }

  sorted <- state$active_order
  adjacent_gap <- diff(state$marginal[sorted])
  adjacent_direction <- diff(direction_state$dp[sorted])
  order_bound <- if (any(abs(adjacent_direction) > 0)) {
    min(
      adjacent_gap[abs(adjacent_direction) > 0] /
        abs(adjacent_direction[abs(adjacent_direction) > 0])
    )
  } else {
    Inf
  }

  denominator_bound <- if (abs(direction_state$dB) > 0) {
    state$B / abs(direction_state$dB)
  } else {
    Inf
  }

  raw_bound <- min(
    requested_step,
    config$finite_difference_safety_fraction * probability_bound,
    config$finite_difference_safety_fraction * order_bound,
    config$finite_difference_safety_fraction * denominator_bound
  )
  if (!is.finite(raw_bound) || raw_bound <= 0) {
    raw_bound <- requested_step
  }
  step <- min(requested_step, raw_bound)

  for (iteration in seq_len(60L)) {
    plus_prob <- state$prob + step * direction
    minus_prob <- state$prob - step * direction
    endpoints_nonnegative <-
      all(plus_prob >= -config$probability_sum_tol) &&
      all(minus_prob >= -config$probability_sum_tol)
    endpoints_regular <- FALSE
    if (endpoints_nonnegative) {
      plus_prob[plus_prob < 0] <- 0
      minus_prob[minus_prob < 0] <- 0
      plus <- tv_distribution_state(x, plus_prob, config)
      minus <- tv_distribution_state(x, minus_prob, config)
      endpoints_regular <-
        tv_same_active_cell(state, plus) &&
        tv_same_active_cell(state, minus)
    }
    if (endpoints_nonnegative && endpoints_regular) {
      return(list(
        step = step,
        requested_step = requested_step,
        probability_bound = probability_bound,
        order_bound = order_bound,
        denominator_bound = denominator_bound,
        backtracking_iterations = iteration - 1L
      ))
    }
    step <- step / 2
    if (step < config$finite_difference_min_step) {
      tv_stop("Could not find a safe finite-difference step.")
    }
  }
  tv_stop("Finite-difference step backtracking did not converge.")
}

tv_direct_values <- function(x, prob, pair_id = 1L,
                             config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  if (pair_id < 1L || pair_id > nrow(state$pair)) {
    tv_stop("`pair_id` is out of range.")
  }
  pair <- state$pair[pair_id, , drop = FALSE]
  c(
    pair_C = pair$covariance,
    pair_D = pair$denominator,
    pair_H = pair$H_ij,
    scale_A = state$A,
    scale_B = state$B,
    scale_H = state$H
  )
}

tv_fd_oracle <- function(x, prob, direction, pair_id = 1L,
                         config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  analytic <- tv_direction_state(x, prob, direction, config)
  if (!identical(state$status, "OK")) {
    tv_stop("Finite-difference oracle is only defined on a regular cell.")
  }
  pair <- analytic$pair[pair_id, , drop = FALSE]
  if (pair$denominator_zero) {
    tv_stop("Selected pair has a zero denominator.")
  }
  safe <- tv_safe_fd_step(x, prob, direction, config)

  central <- function(step) {
    plus <- tv_direct_values(
      x,
      state$prob + step * direction,
      pair_id,
      config
    )
    minus <- tv_direct_values(
      x,
      state$prob - step * direction,
      pair_id,
      config
    )
    (plus - minus) / (2 * step)
  }
  coarse <- central(safe$step)
  fine <- central(safe$step / 2)
  richardson <- (4 * fine - coarse) / 3
  analytic_values <- c(
    pair_C = pair$d_covariance,
    pair_D = pair$d_denominator,
    pair_H = pair$d_H_ij,
    scale_A = analytic$dA,
    scale_B = analytic$dB,
    scale_H = analytic$dH
  )

  data.frame(
    target = names(analytic_values),
    analytic = unname(analytic_values),
    finite_difference = unname(richardson),
    coarse_central = unname(coarse),
    fine_central = unname(fine),
    absolute_error = abs(unname(richardson - analytic_values)),
    tolerance = config$finite_difference_abs_tol +
      config$finite_difference_rel_tol * abs(unname(analytic_values)),
    pass = abs(unname(richardson - analytic_values)) <=
      config$finite_difference_abs_tol +
      config$finite_difference_rel_tol * abs(unname(analytic_values)),
    step = safe$step,
    requested_step = safe$requested_step,
    probability_bound = safe$probability_bound,
    order_bound = safe$order_bound,
    denominator_bound = safe$denominator_bound,
    backtracking_iterations = safe$backtracking_iterations,
    stringsAsFactors = FALSE
  )
}

tv_if_fd_oracle <- function(x, prob, support_index,
                            config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  if_state <- tv_scale_if_state(x, prob, config)
  if (!identical(if_state$status, "OK")) {
    tv_stop("Influence-function oracle requires a regular reference state.")
  }
  if (support_index < 1L || support_index > nrow(state$x)) {
    tv_stop("`support_index` is out of range.")
  }
  direction <- -state$prob
  direction[support_index] <- direction[support_index] + 1
  safe <- tv_safe_fd_step(x, prob, direction, config)

  central_h <- function(step) {
    plus <- tv_distribution_state(
      x,
      state$prob + step * direction,
      config
    )$H
    minus <- tv_distribution_state(
      x,
      state$prob - step * direction,
      config
    )$H
    (plus - minus) / (2 * step)
  }
  coarse <- central_h(safe$step)
  fine <- central_h(safe$step / 2)
  richardson <- (4 * fine - coarse) / 3
  analytic <- if_state$if_H[support_index]
  tolerance <- config$finite_difference_abs_tol +
    config$finite_difference_rel_tol * abs(analytic)

  data.frame(
    target = "quotient_IF_H",
    support_index = support_index,
    analytic = analytic,
    finite_difference = richardson,
    coarse_central = coarse,
    fine_central = fine,
    absolute_error = abs(richardson - analytic),
    tolerance = tolerance,
    pass = abs(richardson - analytic) <= tolerance,
    step = safe$step,
    requested_step = safe$requested_step,
    probability_bound = safe$probability_bound,
    order_bound = safe$order_bound,
    denominator_bound = safe$denominator_bound,
    backtracking_iterations = safe$backtracking_iterations,
    stringsAsFactors = FALSE
  )
}

tv_hessian_state <- function(x, prob, direction_q, direction_r = direction_q,
                             config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  if (!identical(state$status, "OK")) {
    return(list(
      status = state$status,
      state = state,
      d2A = NA_real_,
      d2B = NA_real_,
      d2H = NA_real_
    ))
  }
  q_state <- tv_direction_state(x, prob, direction_q, config)
  r_state <- tv_direction_state(x, prob, direction_r, config)
  pair <- state$pair
  d2_pair_a <- numeric(nrow(pair))
  d2_pair_b <- numeric(nrow(pair))

  for (index in seq_len(nrow(pair))) {
    i <- pair$index_i[index]
    j <- pair$index_j[index]
    lower <- pair$lower_index[index]
    upper <- pair$upper_index[index]
    d2_pair_a[index] <- -(
      q_state$dp[i] * r_state$dp[j] +
        r_state$dp[i] * q_state$dp[j]
    )
    d2_pair_b[index] <- -(
      q_state$dp[lower] * r_state$dp[upper] +
        r_state$dp[lower] * q_state$dp[upper]
    )
  }

  d2_a <- sum(d2_pair_a)
  d2_b <- sum(d2_pair_b)
  d2_h <- d2_a / state$B -
    (
      q_state$dA * r_state$dB +
        r_state$dA * q_state$dB +
        state$A * d2_b
    ) / state$B^2 +
    2 * state$A * q_state$dB * r_state$dB / state$B^3

  list(
    status = "OK",
    state = state,
    direction_q = direction_q,
    direction_r = direction_r,
    q_state = q_state,
    r_state = r_state,
    pair_d2A = d2_pair_a,
    pair_d2B = d2_pair_b,
    d2A = d2_a,
    d2B = d2_b,
    d2H = d2_h
  )
}

tv_second_fd_oracle <- function(x, prob, direction,
                                config = tv_default_config()) {
  state <- tv_distribution_state(x, prob, config)
  analytic <- tv_hessian_state(
    x,
    prob,
    direction,
    direction,
    config
  )
  if (!identical(analytic$status, "OK")) {
    tv_stop("Second-derivative oracle requires a regular reference state.")
  }
  safe <- tv_safe_fd_step(x, prob, direction, config)

  values <- function(candidate_prob) {
    candidate <- tv_distribution_state(x, candidate_prob, config)
    c(
      scale_A_second = candidate$A,
      scale_B_second = candidate$B,
      scale_H_second = candidate$H
    )
  }
  center <- values(state$prob)
  second_central <- function(step) {
    plus <- values(state$prob + step * direction)
    minus <- values(state$prob - step * direction)
    (plus - 2 * center + minus) / step^2
  }
  coarse <- second_central(safe$step)
  fine <- second_central(safe$step / 2)
  richardson <- (4 * fine - coarse) / 3
  analytic_values <- c(
    scale_A_second = analytic$d2A,
    scale_B_second = analytic$d2B,
    scale_H_second = analytic$d2H
  )

  data.frame(
    target = names(analytic_values),
    analytic = unname(analytic_values),
    finite_difference = unname(richardson),
    coarse_central = unname(coarse),
    fine_central = unname(fine),
    absolute_error = abs(unname(richardson - analytic_values)),
    tolerance = config$second_finite_difference_abs_tol +
      config$second_finite_difference_rel_tol *
        abs(unname(analytic_values)),
    pass = abs(unname(richardson - analytic_values)) <=
      config$second_finite_difference_abs_tol +
      config$second_finite_difference_rel_tol *
        abs(unname(analytic_values)),
    step = safe$step,
    requested_step = safe$requested_step,
    probability_bound = safe$probability_bound,
    order_bound = safe$order_bound,
    denominator_bound = safe$denominator_bound,
    backtracking_iterations = safe$backtracking_iterations,
    stringsAsFactors = FALSE
  )
}
