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
# Reference specifications and samplers for the new DGP corpus.
#
# Source dgp_truth_oracle_v1.R before this file. Constructors calculate
# population design truth only. The samplers are reference entry points for
# later phases and are intentionally not called by Phase 6 validation.

p6_require_truth_oracle <- function() {
  required <- c(
    "p6_scale_h_from_moments",
    "p6_truth_from_finite_mixture",
    "p6_truth_from_normal_logistic",
    "p6_numeric_target_h"
  )
  missing <- required[!vapply(required, exists, logical(1), mode = "function")]
  if (length(missing)) {
    p6_stop(
      "Source dgp_truth_oracle_v1.R first; missing: %s",
      paste(missing, collapse = ", ")
    )
  }
  invisible(TRUE)
}

p6_validate_design_request <- function(subfamily_id, j, target_h) {
  if (!is.character(subfamily_id) || length(subfamily_id) != 1L ||
      !nzchar(subfamily_id)) {
    p6_stop("`subfamily_id` must be one non-empty string.")
  }
  p6_pair_index(j)
  if (length(target_h) != 1L || !is.finite(target_h) ||
      target_h <= 0 || target_h >= 1) {
    p6_stop("`target_h` must lie strictly between zero and one.")
  }
  invisible(TRUE)
}

p6_item_ids <- function(j) {
  sprintf("item_%02d", seq_len(j))
}

p6_zigzag <- function(values) {
  n <- length(values)
  index <- integer()
  left <- 1L
  right <- n
  take_left <- TRUE
  while (left <= right) {
    if (take_left) {
      index <- c(index, left)
      left <- left + 1L
    } else {
      index <- c(index, right)
      right <- right - 1L
    }
    take_left <- !take_left
  }
  values[index]
}

p6_base_spec <- function(family_id, subfamily_id, mechanism, j, target_h) {
  list(
    schema_version = "paperA-v2-dgp-specification-v1",
    family_id = family_id,
    subfamily_id = subfamily_id,
    mechanism = mechanism,
    J = as.integer(j),
    target_H = target_h,
    item_ids = p6_item_ids(j),
    fixed_scale = TRUE,
    item_selection_performed = FALSE,
    response_scale = "binary_0_1",
    respondent_sampling = "iid_complete_response_vectors",
    estimand_version = "paperA-v2-fixed-binary-scale-H-v1",
    truth_oracle_contract =
      "paperA-v2-fixed-binary-scale-H-truth-oracle-v1"
  )
}

p6_lmci_profile <- function(subfamily_id, j) {
  allowed <- sprintf("DGP-LMCI-v1-SF%02d", 1:4)
  if (!(subfamily_id %in% allowed)) {
    p6_stop("Unknown LMCI subfamily: %s", subfamily_id)
  }
  if (subfamily_id == allowed[1L]) {
    return(list(
      profile = "ordered_moderate_location_and_slope_fan",
      intercept = seq(-1.10, 1.10, length.out = j),
      slope = seq(0.75, 1.35, length.out = j)
    ))
  }
  if (subfamily_id == allowed[2L]) {
    return(list(
      profile = "lower_margin_skew_and_reverse_slope_fan",
      intercept = seq(-2.20, 0.40, length.out = j),
      slope = seq(1.55, 0.65, length.out = j)
    ))
  }
  if (subfamily_id == allowed[3L]) {
    return(list(
      profile = "zigzag_location_and_alternating_quality",
      intercept = p6_zigzag(seq(-1.75, 1.35, length.out = j)),
      slope = p6_zigzag(seq(0.60, 1.70, length.out = j))
    ))
  }
  list(
    profile = "offset_location_and_reverse_quality_fan",
    intercept = p6_zigzag(seq(-1.45, 1.55, length.out = j)),
    slope = seq(1.45, 0.70, length.out = j)
  )
}

p6_make_lmci_spec <- function(
  subfamily_id,
  j,
  target_h,
  domain_variant = c("base", "near_pair_denominator"),
  quadrature_relative_tolerance = 1e-11,
  root_tolerance = 1e-9
) {
  p6_require_truth_oracle()
  p6_validate_design_request(subfamily_id, j, target_h)
  domain_variant <- match.arg(domain_variant)
  profile <- p6_lmci_profile(subfamily_id, j)
  if (identical(domain_variant, "near_pair_denominator")) {
    profile$profile <- paste0(
      profile$profile,
      "__near_pair_denominator_item_01"
    )
    profile$intercept[1L] <- stats::qlogis(1e-6)
    profile$slope[1L] <- 0.01
  }
  truth_at_signal <- function(signal) {
    p6_truth_from_normal_logistic(
      profile$intercept,
      profile$slope,
      signal,
      rel_tolerance = quadrature_relative_tolerance,
      subdivisions = 500L
    )
  }
  calibration <- p6_numeric_target_h(
    truth_at_signal,
    target_h,
    initial_upper = 1,
    maximum_upper = 64,
    root_tolerance = root_tolerance,
    residual_tolerance = 2e-8
  )
  if (!identical(calibration$status, "TARGET_SOLVED")) {
    p6_stop(
      "LMCI target-H calibration failed for %s: %s",
      subfamily_id,
      calibration$status
    )
  }
  spec <- p6_base_spec(
    "DGP-LMCI-v1",
    subfamily_id,
    "normal_latent_monotone_logistic_conditional_independence",
    j,
    target_h
  )
  spec$parameters <- list(
    profile = profile$profile,
    domain_variant = domain_variant,
    latent_distribution = "standard_normal",
    intercept = profile$intercept,
    positive_slope = profile$slope,
    signal = calibration$signal
  )
  spec$calibration <- calibration[names(calibration) != "truth"]
  spec$truth <- calibration$truth
  spec$truth$target_H <- target_h
  spec$truth$target_residual <- calibration$residual
  spec$monotone_item_response <- all(profile$slope > 0) &&
    calibration$signal > 0
  spec$simulation_law <-
    "theta~N(0,1); Y_j|theta independent Bernoulli(logit^-1(b_j+s*a_j*theta))"
  spec
}

p6_hmtc_profile <- function(subfamily_id, j) {
  allowed <- sprintf("DGP-HMTC-v1-SF%02d", 1:4)
  if (!(subfamily_id %in% allowed)) {
    p6_stop("Unknown HMTC subfamily: %s", subfamily_id)
  }
  if (subfamily_id == allowed[1L]) {
    return(list(
      profile = "wide_ordered_margins",
      marginal = seq(0.18, 0.82, length.out = j),
      class_probability = 0.45
    ))
  }
  if (subfamily_id == allowed[2L]) {
    return(list(
      profile = "lower_skew_ordered_margins",
      marginal = seq(0.055, 0.60, length.out = j),
      class_probability = 0.30
    ))
  }
  if (subfamily_id == allowed[3L]) {
    return(list(
      profile = "zigzag_wide_margin_fan",
      marginal = p6_zigzag(seq(0.16, 0.84, length.out = j)),
      class_probability = 0.55
    ))
  }
  list(
    profile = "upper_skew_reverse_margin_fan",
    marginal = rev(seq(0.10, 0.74, length.out = j)),
    class_probability = 0.38
  )
}

p6_make_hmtc_spec <- function(
  subfamily_id,
  j,
  target_h,
  domain_variant = c(
    "base",
    "near_pair_denominator",
    "near_scale_denominator"
  )
) {
  p6_require_truth_oracle()
  p6_validate_design_request(subfamily_id, j, target_h)
  domain_variant <- match.arg(domain_variant)
  profile <- p6_hmtc_profile(subfamily_id, j)
  if (identical(domain_variant, "near_pair_denominator")) {
    profile$profile <- paste0(
      profile$profile,
      "__near_pair_denominator_item_01"
    )
    profile$marginal[1L] <- 1e-6
  } else if (identical(domain_variant, "near_scale_denominator")) {
    profile$profile <- paste0(
      profile$profile,
      "__near_scale_denominator_all_items"
    )
    profile$marginal <- seq(1e-6, 5e-6, length.out = j)
    profile$class_probability <- 2e-6
  }
  q <- profile$marginal
  pi <- profile$class_probability
  capacity <- pmin(q / pi, (1 - q) / (1 - pi))
  loading <- 0.92 * capacity
  pair <- p6_pair_index(j)
  denominator <- pmin(q[pair[, 1L]], q[pair[, 2L]]) -
    q[pair[, 1L]] * q[pair[, 2L]]
  b <- sum(denominator)
  signal_sum <- sum(
    loading[pair[, 1L]] * loading[pair[, 2L]]
  )
  lambda <- sqrt(target_h * b / (pi * (1 - pi) * signal_sum))
  lambda_max <- min(
    q / (pi * loading),
    (1 - q) / ((1 - pi) * loading)
  )
  conditional <- rbind(
    q - lambda * pi * loading,
    q + lambda * (1 - pi) * loading
  )
  if (lambda >= lambda_max ||
      any(conditional <= 0 | conditional >= 1)) {
    p6_stop(
      "HMTC target is outside the interior feasibility region for %s.",
      subfamily_id
    )
  }
  truth <- p6_truth_from_finite_mixture(
    c(1 - pi, pi),
    conditional
  )
  residual <- truth$H - target_h
  spec <- p6_base_spec(
    "DGP-HMTC-v1",
    subfamily_id,
    "two_class_heterogeneous_margin_exact_target_H",
    j,
    target_h
  )
  spec$parameters <- list(
    profile = profile$profile,
    domain_variant = domain_variant,
    class_probability = pi,
    marginal = q,
    loading = loading,
    signal = lambda,
    conditional_probability = conditional
  )
  spec$calibration <- list(
    status = if (abs(residual) <= 5e-13) {
      "TARGET_SOLVED_CLOSED_FORM"
    } else {
      "TARGET_RESIDUAL_EXCEEDS_TOLERANCE"
    },
    method = "closed_form_scale_H_numerator_identity",
    target_h = target_h,
    bracket_lower = 0,
    bracket_upper = lambda_max,
    root_tolerance = 0,
    residual_tolerance = 5e-13,
    iterations = 0L,
    signal = lambda,
    achieved_h = truth$H,
    residual = residual
  )
  spec$truth <- truth
  spec$truth$target_H <- target_h
  spec$truth$target_residual <- residual
  spec$simulation_law <-
    "L~Bernoulli(pi); Y_j|L independent Bernoulli(q_j+lambda*d_j*(L-pi))"
  spec
}

p6_aqne_profile <- function(subfamily_id, j) {
  allowed <- sprintf("DGP-AQNE-v1-SF%02d", 1:4)
  if (!(subfamily_id %in% allowed)) {
    p6_stop("Unknown AQNE subfamily: %s", subfamily_id)
  }
  if (subfamily_id == allowed[1L]) {
    return(list(
      profile = "front_loaded_item_quality",
      class_location = c(-1.45, -0.20, 1.15),
      class_weight = c(0.25, 0.50, 0.25),
      intercept = seq(-1.25, 1.05, length.out = j),
      quality = seq(1.80, 0.60, length.out = j)
    ))
  }
  if (subfamily_id == allowed[2L]) {
    return(list(
      profile = "alternating_item_quality",
      class_location = c(-1.90, -0.45, 0.45, 1.55),
      class_weight = c(0.15, 0.35, 0.30, 0.20),
      intercept = seq(-1.80, 0.80, length.out = j),
      quality = p6_zigzag(seq(0.55, 1.90, length.out = j))
    ))
  }
  if (subfamily_id == allowed[3L]) {
    return(list(
      profile = "tail_loaded_item_quality_and_upper_class_skew",
      class_location = c(-1.25, 0.05, 1.95),
      class_weight = c(0.35, 0.40, 0.25),
      intercept = p6_zigzag(seq(-2.00, 0.95, length.out = j)),
      quality = seq(0.50, 2.05, length.out = j)
    ))
  }
  list(
    profile = "middle_loaded_quality_and_lower_class_skew",
    class_location = c(-1.65, -0.55, 0.75, 1.65),
    class_weight = c(0.30, 0.30, 0.25, 0.15),
    intercept = rev(seq(-1.55, 1.10, length.out = j)),
    quality = 0.70 + 1.05 * sin(pi * seq_len(j) / (j + 1))
  )
}

p6_aqne_conditional_probability <- function(profile, signal) {
  linear_predictor <- outer(
    profile$class_location,
    signal * profile$quality
  )
  linear_predictor <- sweep(
    linear_predictor,
    2L,
    profile$intercept,
    `+`
  )
  stats::plogis(linear_predictor)
}

p6_make_aqne_spec <- function(
  subfamily_id,
  j,
  target_h,
  domain_variant = c("base", "near_pair_denominator"),
  root_tolerance = 1e-10
) {
  p6_require_truth_oracle()
  p6_validate_design_request(subfamily_id, j, target_h)
  domain_variant <- match.arg(domain_variant)
  profile <- p6_aqne_profile(subfamily_id, j)
  if (identical(domain_variant, "near_pair_denominator")) {
    profile$profile <- paste0(
      profile$profile,
      "__near_pair_denominator_item_01"
    )
    profile$intercept[1L] <- stats::qlogis(1e-6)
    profile$quality[1L] <- 0.01
  }
  truth_at_signal <- function(signal) {
    p6_truth_from_finite_mixture(
      profile$class_weight,
      p6_aqne_conditional_probability(profile, signal)
    )
  }
  calibration <- p6_numeric_target_h(
    truth_at_signal,
    target_h,
    initial_upper = 1,
    maximum_upper = 64,
    root_tolerance = root_tolerance,
    residual_tolerance = 5e-10
  )
  if (!identical(calibration$status, "TARGET_SOLVED")) {
    p6_stop(
      "AQNE target-H calibration failed for %s: %s",
      subfamily_id,
      calibration$status
    )
  }
  conditional <- p6_aqne_conditional_probability(
    profile,
    calibration$signal
  )
  spec <- p6_base_spec(
    "DGP-AQNE-v1",
    subfamily_id,
    "finite_latent_class_asymmetric_quality_nonexchangeable_items",
    j,
    target_h
  )
  spec$parameters <- list(
    profile = profile$profile,
    domain_variant = domain_variant,
    class_location = profile$class_location,
    class_weight = profile$class_weight,
    intercept = profile$intercept,
    item_quality = profile$quality,
    signal = calibration$signal,
    conditional_probability = conditional
  )
  spec$calibration <- calibration[names(calibration) != "truth"]
  spec$truth <- calibration$truth
  spec$truth$target_H <- target_h
  spec$truth$target_residual <- calibration$residual
  spec$nonexchangeable_items <-
    length(unique(round(spec$truth$marginal, 12L))) == j &&
    length(unique(round(profile$quality, 12L))) == j
  spec$simulation_law <-
    "C~categorical(w); Y_j|C independent Bernoulli(logit^-1(b_j+s*a_j*z_C))"
  spec
}

p6_cldm_profile <- function(subfamily_id, j) {
  allowed <- sprintf("DGP-CLDM-v1-SF%02d", 1:4)
  if (!(subfamily_id %in% allowed)) {
    p6_stop("Unknown CLDM subfamily: %s", subfamily_id)
  }
  if (subfamily_id == allowed[1L]) {
    block <- ceiling(seq_len(j) / 2)
    loading <- matrix(0, j, max(block))
    loading[cbind(seq_len(j), block)] <- rep(c(1.00, 0.85), length.out = j)
    return(list(
      profile = "adjacent_pair_residual_factors",
      marginal = seq(0.24, 0.76, length.out = j),
      class_probability = 0.45,
      local_loading = loading,
      default_local_strength = 0.012
    ))
  }
  if (subfamily_id == allowed[2L]) {
    block <- ceiling(seq_len(j) / 3)
    loading <- matrix(0, j, max(block))
    loading[cbind(seq_len(j), block)] <- rep(
      c(0.75, 1.00, 0.85),
      length.out = j
    )
    return(list(
      profile = "contiguous_triple_residual_factors",
      marginal = seq(0.12, 0.68, length.out = j),
      class_probability = 0.35,
      local_loading = loading,
      default_local_strength = 0.018
    ))
  }
  if (subfamily_id == allowed[3L]) {
    block <- ifelse(seq_len(j) <= ceiling(j / 2), 1L, 2L)
    loading <- matrix(0, j, 2L)
    loading[cbind(seq_len(j), block)] <- seq(0.65, 1.00, length.out = j)
    return(list(
      profile = "two_contiguous_cluster_residual_factors",
      marginal = p6_zigzag(seq(0.18, 0.82, length.out = j)),
      class_probability = 0.55,
      local_loading = loading,
      default_local_strength = 0.022
    ))
  }
  block <- rep(1:2, length.out = j)
  loading <- matrix(0, j, 2L)
  loading[cbind(seq_len(j), block)] <- seq(1.00, 0.70, length.out = j)
  list(
    profile = "interleaved_residual_factors",
    marginal = rev(p6_zigzag(seq(0.16, 0.78, length.out = j))),
    class_probability = 0.42,
    local_loading = loading,
    default_local_strength = 0.015
  )
}

p6_make_cldm_spec <- function(
  subfamily_id,
  j,
  target_h,
  local_strength = NULL,
  domain_variant = c("base", "near_pair_denominator")
) {
  p6_require_truth_oracle()
  p6_validate_design_request(subfamily_id, j, target_h)
  domain_variant <- match.arg(domain_variant)
  profile <- p6_cldm_profile(subfamily_id, j)
  if (identical(domain_variant, "near_pair_denominator")) {
    profile$profile <- paste0(
      profile$profile,
      "__near_pair_denominator_item_01"
    )
    profile$marginal[1L] <- 1e-6
    profile$local_loading[1L, ] <- 0
  }
  if (is.null(local_strength)) {
    local_strength <- profile$default_local_strength
  }
  if (length(local_strength) != 1L || !is.finite(local_strength) ||
      local_strength < 0) {
    p6_stop("`local_strength` must be finite and nonnegative.")
  }
  q <- profile$marginal
  pi <- profile$class_probability
  capacity <- pmin(q / pi, (1 - q) / (1 - pi))
  global_loading <- 0.82 * capacity
  local_loading <- profile$local_loading
  pair <- p6_pair_index(j)
  denominator <- pmin(q[pair[, 1L]], q[pair[, 2L]]) -
    q[pair[, 1L]] * q[pair[, 2L]]
  b <- sum(denominator)
  global_sum <- sum(
    global_loading[pair[, 1L]] *
      global_loading[pair[, 2L]]
  )
  local_kernel <- tcrossprod(local_loading)
  local_sum <- sum(local_kernel[cbind(pair[, 1L], pair[, 2L])])
  local_numerator <- local_strength^2 * local_sum
  target_numerator <- target_h * b
  remaining_numerator <- target_numerator - local_numerator
  if (remaining_numerator <= 0) {
    p6_stop(
      "Local-dependence contribution exhausts the target numerator for %s.",
      subfamily_id
    )
  }
  global_signal <- sqrt(
    remaining_numerator /
      (pi * (1 - pi) * global_sum)
  )
  local_absolute_shift <- local_strength * rowSums(abs(local_loading))
  minimum_conditional <- q -
    global_signal * pi * global_loading -
    local_absolute_shift
  maximum_conditional <- q +
    global_signal * (1 - pi) * global_loading +
    local_absolute_shift
  if (any(minimum_conditional <= 0 | maximum_conditional >= 1)) {
    p6_stop(
      "CLDM probabilities leave the interior feasibility region for %s.",
      subfamily_id
    )
  }

  covariance <- global_signal^2 * pi * (1 - pi) *
    outer(global_loading, global_loading) +
    local_strength^2 * local_kernel
  diag(covariance) <- 0
  truth <- p6_truth_from_margin_covariance(q, covariance)
  residual <- truth$H - target_h
  spec <- p6_base_spec(
    "DGP-CLDM-v1",
    subfamily_id,
    "global_latent_class_plus_controlled_local_residual_factors",
    j,
    target_h
  )
  spec$parameters <- list(
    profile = profile$profile,
    domain_variant = domain_variant,
    class_probability = pi,
    marginal = q,
    global_loading = global_loading,
    global_signal = global_signal,
    local_loading = local_loading,
    local_strength = local_strength,
    local_pair_numerator_share = local_numerator / target_numerator,
    minimum_conditional_probability = min(minimum_conditional),
    maximum_conditional_probability = max(maximum_conditional)
  )
  spec$calibration <- list(
    status = if (abs(residual) <= 5e-13) {
      "TARGET_SOLVED_CLOSED_FORM"
    } else {
      "TARGET_RESIDUAL_EXCEEDS_TOLERANCE"
    },
    method = "closed_form_global_signal_after_fixed_local_component",
    target_h = target_h,
    bracket_lower = 0,
    bracket_upper = min(
      q / (pi * global_loading),
      (1 - q) / ((1 - pi) * global_loading)
    ),
    root_tolerance = 0,
    residual_tolerance = 5e-13,
    iterations = 0L,
    signal = global_signal,
    achieved_h = truth$H,
    residual = residual
  )
  spec$truth <- truth
  spec$truth$target_H <- target_h
  spec$truth$target_residual <- residual
  spec$claim_boundary_label <-
    "IN_SCOPE_FIXED_H__AUXILIARY_CONDITIONAL_INDEPENDENCE_VIOLATED"
  spec$primary_regular_gate_eligible <-
    identical(domain_variant, "base") && local_strength <= 0.025
  spec$stress_only <- !spec$primary_regular_gate_eligible
  spec$simulation_law <-
    paste0(
      "L~Bernoulli(pi), U_k iid Rademacher; ",
      "Y_j|(L,U) independent Bernoulli(",
      "q_j+lambda*d_j*(L-pi)+eta*sum_k l_jk*U_k)"
    )
  spec
}

p6_condition_id <- function(subfamily_id, n, j, target_h) {
  if (length(n) != 1L || !is.finite(n) ||
      n < 2L || n != as.integer(n)) {
    p6_stop("`n` must be one integer of at least two.")
  }
  sprintf(
    "%s__N%04d__J%02d__H%04d",
    subfamily_id,
    as.integer(n),
    as.integer(j),
    as.integer(round(10000 * target_h))
  )
}

p6_with_scalar_seed <- function(seed, code) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed != floor(seed) || seed < 1 ||
      seed > .Machine$integer.max) {
    p6_stop(
      "`seed` must be one finite integer in [1, %d].",
      .Machine$integer.max
    )
  }
  previous_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    previous_seed <- get(
      ".Random.seed",
      envir = .GlobalEnv,
      inherits = FALSE
    )
  }
  on.exit({
    do.call(RNGkind, as.list(previous_kind))
    if (had_seed) {
      assign(".Random.seed", previous_seed, envir = .GlobalEnv)
    } else if (exists(
      ".Random.seed",
      envir = .GlobalEnv,
      inherits = FALSE
    )) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  set.seed(as.integer(seed))
  force(code)
}

p6_sample_lmci <- function(spec, n, seed) {
  p6_with_scalar_seed(seed, {
    theta <- stats::rnorm(n)
    linear <- outer(
      theta,
      spec$parameters$signal * spec$parameters$positive_slope
    )
    linear <- sweep(linear, 2L, spec$parameters$intercept, `+`)
    out <- matrix(
      stats::rbinom(n * spec$J, 1L, as.vector(stats::plogis(linear))),
      nrow = n,
      ncol = spec$J
    )
    colnames(out) <- spec$item_ids
    out
  })
}

p6_sample_hmtc <- function(spec, n, seed) {
  p6_with_scalar_seed(seed, {
    latent_class <- stats::rbinom(
      n,
      1L,
      spec$parameters$class_probability
    ) + 1L
    probability <- spec$parameters$conditional_probability[
      latent_class,
      ,
      drop = FALSE
    ]
    out <- matrix(
      stats::rbinom(n * spec$J, 1L, as.vector(probability)),
      nrow = n,
      ncol = spec$J
    )
    colnames(out) <- spec$item_ids
    out
  })
}

p6_sample_aqne <- function(spec, n, seed) {
  p6_with_scalar_seed(seed, {
    latent_class <- sample.int(
      length(spec$parameters$class_weight),
      n,
      replace = TRUE,
      prob = spec$parameters$class_weight
    )
    probability <- spec$parameters$conditional_probability[
      latent_class,
      ,
      drop = FALSE
    ]
    out <- matrix(
      stats::rbinom(n * spec$J, 1L, as.vector(probability)),
      nrow = n,
      ncol = spec$J
    )
    colnames(out) <- spec$item_ids
    out
  })
}

p6_sample_cldm <- function(spec, n, seed) {
  p6_with_scalar_seed(seed, {
    latent_class <- stats::rbinom(
      n,
      1L,
      spec$parameters$class_probability
    )
    local_factor <- matrix(
      sample(
        c(-1, 1),
        n * ncol(spec$parameters$local_loading),
        replace = TRUE
      ),
      nrow = n
    )
    probability <- outer(
      latent_class - spec$parameters$class_probability,
      spec$parameters$global_signal * spec$parameters$global_loading
    )
    probability <- probability +
      spec$parameters$local_strength *
        local_factor %*% t(spec$parameters$local_loading)
    probability <- sweep(
      probability,
      2L,
      spec$parameters$marginal,
      `+`
    )
    if (any(probability <= 0 | probability >= 1)) {
      p6_stop("CLDM generated conditional probabilities outside (0,1).")
    }
    out <- matrix(
      stats::rbinom(n * spec$J, 1L, as.vector(probability)),
      nrow = n,
      ncol = spec$J
    )
    colnames(out) <- spec$item_ids
    out
  })
}
