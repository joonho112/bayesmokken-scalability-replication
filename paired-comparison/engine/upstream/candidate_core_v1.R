# Paper A v2 Phase 4: common interval-candidate contract and core candidates.
#
# Scope:
#   * raw equal-tail Bayesian-bootstrap (BB) confidence-interval candidate;
#   * basic/reflected BB confidence-interval candidate;
#   * BCa-BB confidence-interval candidate using the Phase 3 respondent
#     delete-one acceleration.
#
# These objects are development candidates, not posterior credible intervals,
# and Phase 4 does not select any candidate.

v2_candidate_schema_version <- function() {
  "paperA-v2-candidate-result-v1"
}

v2_candidate_estimand_id <- function() {
  "paperA-v2-fixed-binary-scale-H-v1"
}

v2_candidate_success_statuses <- function() {
  c(
    "OK",
    "OK_WITH_UNDEFINED_DRAWS",
    "OK_ENDPOINTS_CLIPPED",
    "OK_WITH_UNDEFINED_DRAWS_AND_ENDPOINTS_CLIPPED"
  )
}

v2_canonical_equal_tail_probabilities <- function(
    level,
    significant_digits = 15L) {
  valid_level <- is.numeric(level) &&
    length(level) == 1L &&
    is.finite(level) &&
    level > 0 &&
    level < 1
  valid_digits <- is.numeric(significant_digits) &&
    length(significant_digits) == 1L &&
    is.finite(significant_digits) &&
    significant_digits >= 1L &&
    significant_digits <= 22L &&
    significant_digits == as.integer(significant_digits)
  if (!valid_level) {
    stop(
      "`level` must be one finite number strictly between zero and one.",
      call. = FALSE
    )
  }
  if (!valid_digits) {
    stop(
      "`significant_digits` must be an integer from 1 through 22.",
      call. = FALSE
    )
  }
  probabilities <- signif(
    c((1 - level) / 2, (1 + level) / 2),
    digits = as.integer(significant_digits)
  )
  if (any(!is.finite(probabilities)) ||
      any(probabilities < 0 | probabilities > 1) ||
      probabilities[1L] >= probabilities[2L]) {
    stop(
      "Canonical equal-tail probabilities are invalid at this level.",
      call. = FALSE
    )
  }
  probabilities
}

v2_endpoint_policy_none <- function() {
  list(
    policy_id = "NONE",
    applied = FALSE,
    lower_bound = NA_real_,
    upper_bound = NA_real_
  )
}

v2_endpoint_policy_declared_bounds <- function(lower_bound, upper_bound) {
  if (!is.numeric(lower_bound) || length(lower_bound) != 1L ||
      !is.finite(lower_bound) ||
      !is.numeric(upper_bound) || length(upper_bound) != 1L ||
      !is.finite(upper_bound) ||
      lower_bound >= upper_bound) {
    return(list(
      policy_id = "INVALID_DECLARED_BOUNDS",
      applied = FALSE,
      lower_bound = suppressWarnings(as.numeric(lower_bound)[1L]),
      upper_bound = suppressWarnings(as.numeric(upper_bound)[1L])
    ))
  }
  list(
    policy_id = "CLIP_TO_DECLARED_BOUNDS",
    applied = FALSE,
    lower_bound = as.numeric(lower_bound),
    upper_bound = as.numeric(upper_bound)
  )
}

v2_candidate_undefined_draw_reasons <- function(draws) {
  if (!is.numeric(draws)) {
    return(character())
  }
  reason <- rep("", length(draws))
  reason[is.na(draws) & !is.nan(draws)] <- "NA"
  reason[is.nan(draws)] <- "NaN"
  reason[is.infinite(draws) & draws > 0] <- "POSITIVE_INFINITY"
  reason[is.infinite(draws) & draws < 0] <- "NEGATIVE_INFINITY"
  reason
}

v2_new_candidate_context <- function(
    bb_draws,
    point_estimate,
    level = 0.95,
    estimand_id = v2_candidate_estimand_id(),
    point_status = "OK",
    minimum_defined_draws = 20L,
    endpoint_clipping = v2_endpoint_policy_none()) {
  status <- "OK"

  if (!is.character(estimand_id) || length(estimand_id) != 1L ||
      is.na(estimand_id) || !nzchar(estimand_id)) {
    status <- "INVALID_ESTIMAND_ID"
    estimand_id <- if (length(estimand_id)) {
      as.character(estimand_id)[1L]
    } else {
      NA_character_
    }
  }

  if (!is.character(point_status) || length(point_status) != 1L ||
      is.na(point_status) || !nzchar(point_status)) {
    status <- "INVALID_POINT_STATUS"
    point_status <- "INVALID_POINT_STATUS"
  } else if (!identical(point_status, "OK")) {
    status <- point_status
  }

  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) ||
      level <= 0 || level >= 1) {
    status <- "INVALID_LEVEL"
    level <- suppressWarnings(as.numeric(level)[1L])
  }

  if (!is.numeric(point_estimate) || length(point_estimate) != 1L) {
    if (identical(status, "OK")) {
      status <- "INVALID_POINT_ESTIMATE"
    }
    point_estimate <- suppressWarnings(as.numeric(point_estimate)[1L])
  } else if (!is.finite(point_estimate)) {
    if (identical(status, "OK")) {
      status <- "UNDEFINED_POINT_ESTIMATE"
    }
  }

  valid_minimum <- is.numeric(minimum_defined_draws) &&
    length(minimum_defined_draws) == 1L &&
    is.finite(minimum_defined_draws) &&
    minimum_defined_draws >= 2 &&
    minimum_defined_draws == as.integer(minimum_defined_draws)
  if (!valid_minimum) {
    if (identical(status, "OK")) {
      status <- "INVALID_MINIMUM_DEFINED_DRAWS"
    }
    minimum_defined_draws <- NA_integer_
  } else {
    minimum_defined_draws <- as.integer(minimum_defined_draws)
  }

  if (!is.numeric(bb_draws) || is.matrix(bb_draws) ||
      is.data.frame(bb_draws)) {
    if (identical(status, "OK")) {
      status <- "INVALID_DRAW_VECTOR"
    }
    total_draws <- if (is.atomic(bb_draws)) length(bb_draws) else 0L
    defined <- rep(FALSE, total_draws)
    draws <- rep(NA_real_, total_draws)
  } else {
    draws <- as.numeric(bb_draws)
    total_draws <- length(draws)
    defined <- is.finite(draws)
  }

  defined_draws <- sum(defined)
  if (identical(status, "OK") && defined_draws == 0L) {
    status <- "NO_DEFINED_DRAWS"
  } else if (identical(status, "OK") &&
             defined_draws < minimum_defined_draws) {
    status <- "INSUFFICIENT_DEFINED_DRAWS"
  }

  endpoint_policy_valid <- is.list(endpoint_clipping) &&
    identical(
      sort(names(endpoint_clipping)),
      sort(c("policy_id", "applied", "lower_bound", "upper_bound"))
    ) &&
    endpoint_clipping$policy_id %in%
      c("NONE", "CLIP_TO_DECLARED_BOUNDS") &&
    isFALSE(endpoint_clipping$applied)
  if (!endpoint_policy_valid && identical(status, "OK")) {
    status <- "INVALID_ENDPOINT_CLIPPING_POLICY"
  }
  if (!endpoint_policy_valid) {
    endpoint_clipping <- v2_endpoint_policy_none()
  }

  undefined_reasons <- v2_candidate_undefined_draw_reasons(draws)
  undefined_indices <- which(!defined)

  structure(
    list(
      status = status,
      bb_draws = draws,
      defined = defined,
      point_estimate = point_estimate,
      level = level,
      estimand_id = estimand_id,
      point_status = point_status,
      minimum_defined_draws = minimum_defined_draws,
      endpoint_clipping = endpoint_clipping,
      defined_draws = as.integer(defined_draws),
      total_draws = as.integer(total_draws),
      undefined_draw_indices = as.integer(undefined_indices),
      undefined_draw_reasons = undefined_reasons[undefined_indices],
      draw_filter_policy =
        "FINITE_ONLY_WITH_EXPLICIT_DEFINED_COUNTS_AND_STATUS"
    ),
    class = "paperA_v2_candidate_context"
  )
}

v2_candidate_failure_result <- function(
    context,
    method_id,
    method_family,
    status,
    interpretation,
    diagnostics = list()) {
  v2_new_candidate_result(
    method_id = method_id,
    method_family = method_family,
    status = status,
    lower = NA_real_,
    upper = NA_real_,
    context = context,
    diagnostics = diagnostics,
    interpretation = interpretation,
    endpoint_clipping = context$endpoint_clipping
  )
}

v2_new_candidate_result <- function(
    method_id,
    method_family,
    status,
    lower,
    upper,
    context,
    diagnostics,
    interpretation,
    endpoint_clipping) {
  result <- list(
    schema_version = v2_candidate_schema_version(),
    method_id = as.character(method_id)[1L],
    method_family = as.character(method_family)[1L],
    status = as.character(status)[1L],
    lower = as.numeric(lower)[1L],
    upper = as.numeric(upper)[1L],
    level = as.numeric(context$level)[1L],
    point_estimate = as.numeric(context$point_estimate)[1L],
    estimand_id = as.character(context$estimand_id)[1L],
    defined_draws = as.integer(context$defined_draws),
    total_draws = as.integer(context$total_draws),
    diagnostics = diagnostics,
    interpretation = as.character(interpretation)[1L],
    endpoint_clipping = endpoint_clipping,
    selection_status = "NOT_SELECTED_PHASE4"
  )
  structure(result, class = "paperA_v2_interval_candidate")
}

v2_candidate_base_diagnostics <- function(context) {
  list(
    minimum_defined_draws = context$minimum_defined_draws,
    undefined_draw_indices = context$undefined_draw_indices,
    undefined_draw_reasons = context$undefined_draw_reasons,
    draw_filter_policy = context$draw_filter_policy,
    point_status = context$point_status,
    quantile_type = 8L
  )
}

v2_apply_endpoint_policy <- function(lower, upper, policy) {
  output_policy <- policy
  raw <- c(lower = lower, upper = upper)
  if (identical(policy$policy_id, "NONE")) {
    return(list(
      status_suffix = "",
      lower = lower,
      upper = upper,
      policy = output_policy,
      raw = raw
    ))
  }
  if (!identical(policy$policy_id, "CLIP_TO_DECLARED_BOUNDS") ||
      !is.finite(policy$lower_bound) ||
      !is.finite(policy$upper_bound) ||
      policy$lower_bound >= policy$upper_bound) {
    return(list(
      status_suffix = "INVALID_ENDPOINT_CLIPPING_POLICY",
      lower = NA_real_,
      upper = NA_real_,
      policy = v2_endpoint_policy_none(),
      raw = raw
    ))
  }
  clipped_lower <- max(lower, policy$lower_bound)
  clipped_upper <- min(upper, policy$upper_bound)
  applied <- !isTRUE(all.equal(clipped_lower, lower, tolerance = 0)) ||
    !isTRUE(all.equal(clipped_upper, upper, tolerance = 0))
  output_policy$applied <- applied
  list(
    status_suffix = if (applied) "ENDPOINTS_CLIPPED" else "",
    lower = clipped_lower,
    upper = clipped_upper,
    policy = output_policy,
    raw = raw
  )
}

v2_finalize_candidate_result <- function(
    context,
    method_id,
    method_family,
    lower,
    upper,
    interpretation,
    diagnostics = list()) {
  if (!is.finite(lower) || !is.finite(upper)) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "NONFINITE_INTERVAL_ENDPOINT",
      interpretation,
      c(v2_candidate_base_diagnostics(context), diagnostics)
    ))
  }
  if (lower > upper) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "INVALID_INTERVAL_ORDER",
      interpretation,
      c(v2_candidate_base_diagnostics(context), diagnostics)
    ))
  }

  endpoint_result <- v2_apply_endpoint_policy(
    lower,
    upper,
    context$endpoint_clipping
  )
  if (identical(
    endpoint_result$status_suffix,
    "INVALID_ENDPOINT_CLIPPING_POLICY"
  )) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "INVALID_ENDPOINT_CLIPPING_POLICY",
      interpretation,
      c(v2_candidate_base_diagnostics(context), diagnostics)
    ))
  }
  if (endpoint_result$lower > endpoint_result$upper) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "CLIPPED_INTERVAL_EMPTY",
      interpretation,
      c(
        v2_candidate_base_diagnostics(context),
        diagnostics,
        list(raw_endpoints = endpoint_result$raw)
      )
    ))
  }

  has_undefined <- context$defined_draws < context$total_draws
  if (isTRUE(endpoint_result$policy$applied)) {
    status <- if (has_undefined) {
      "OK_WITH_UNDEFINED_DRAWS_AND_ENDPOINTS_CLIPPED"
    } else {
      "OK_ENDPOINTS_CLIPPED"
    }
  } else {
    status <- if (has_undefined) "OK_WITH_UNDEFINED_DRAWS" else "OK"
  }

  v2_new_candidate_result(
    method_id = method_id,
    method_family = method_family,
    status = status,
    lower = endpoint_result$lower,
    upper = endpoint_result$upper,
    context = context,
    diagnostics = c(
      v2_candidate_base_diagnostics(context),
      diagnostics,
      list(raw_endpoints_before_optional_clipping = endpoint_result$raw)
    ),
    interpretation = interpretation,
    endpoint_clipping = endpoint_result$policy
  )
}

v2_raw_equal_tail_bb <- function(context) {
  method_id <- "raw_equal_tail_bb_v1"
  method_family <- "bayesian_bootstrap_equal_tail"
  interpretation <- paste(
    "BB-based confidence-interval candidate from equal-tail quantiles of",
    "the conditional Bayesian-bootstrap draw distribution;",
    "not a posterior credible interval."
  )
  if (!inherits(context, "paperA_v2_candidate_context")) {
    fallback <- v2_new_candidate_context(
      numeric(),
      NA_real_,
      estimand_id = v2_candidate_estimand_id()
    )
    return(v2_candidate_failure_result(
      fallback,
      method_id,
      method_family,
      "INVALID_CANDIDATE_CONTEXT",
      interpretation
    ))
  }
  if (!identical(context$status, "OK")) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      context$status,
      interpretation,
      v2_candidate_base_diagnostics(context)
    ))
  }
  probabilities <- v2_canonical_equal_tail_probabilities(
    context$level
  )
  endpoints <- stats::quantile(
    context$bb_draws[context$defined],
    probs = probabilities,
    names = FALSE,
    type = 8
  )
  v2_finalize_candidate_result(
    context,
    method_id,
    method_family,
    endpoints[1L],
    endpoints[2L],
    interpretation,
    diagnostics = list(
      endpoint_identity =
        "L=q(alpha/2);U=q(1-alpha/2)",
      requested_probabilities = probabilities
    )
  )
}

v2_basic_reflected_bb <- function(context) {
  method_id <- "basic_reflected_bb_v1"
  method_family <- "bayesian_bootstrap_reflection"
  interpretation <- paste(
    "BB-based confidence-interval candidate obtained by reflecting",
    "equal-tail BB quantiles about the empirical point estimate;",
    "not a posterior credible interval."
  )
  if (!inherits(context, "paperA_v2_candidate_context")) {
    fallback <- v2_new_candidate_context(
      numeric(),
      NA_real_,
      estimand_id = v2_candidate_estimand_id()
    )
    return(v2_candidate_failure_result(
      fallback,
      method_id,
      method_family,
      "INVALID_CANDIDATE_CONTEXT",
      interpretation
    ))
  }
  if (!identical(context$status, "OK")) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      context$status,
      interpretation,
      v2_candidate_base_diagnostics(context)
    ))
  }
  probabilities <- v2_canonical_equal_tail_probabilities(
    context$level
  )
  quantiles <- stats::quantile(
    context$bb_draws[context$defined],
    probs = probabilities,
    names = FALSE,
    type = 8
  )
  lower <- 2 * context$point_estimate - quantiles[2L]
  upper <- 2 * context$point_estimate - quantiles[1L]
  v2_finalize_candidate_result(
    context,
    method_id,
    method_family,
    lower,
    upper,
    interpretation,
    diagnostics = list(
      endpoint_identity =
        "L=2*H_hat-q(1-alpha/2);U=2*H_hat-q(alpha/2)",
      source_equal_tail_quantiles = quantiles,
      requested_probabilities = probabilities
    )
  )
}

v2_phase3_jackknife_acceleration <- function(
    respondent_data,
    phase3_theory_core_file,
    config = NULL) {
  if (!is.character(phase3_theory_core_file) ||
      length(phase3_theory_core_file) != 1L ||
      is.na(phase3_theory_core_file) ||
      !file.exists(phase3_theory_core_file)) {
    return(list(
      status = "PHASE3_THEORY_CORE_UNAVAILABLE",
      acceleration = NA_real_,
      convention = "respondent_delete_one_BCa_acceleration_v1",
      source_file = phase3_theory_core_file
    ))
  }
  theory_environment <- new.env(parent = globalenv())
  source_result <- try(
    sys.source(phase3_theory_core_file, envir = theory_environment),
    silent = TRUE
  )
  if (inherits(source_result, "try-error") ||
      !exists(
        "tv_jackknife_acceleration",
        envir = theory_environment,
        inherits = FALSE
      )) {
    return(list(
      status = "PHASE3_ACCELERATION_FUNCTION_UNAVAILABLE",
      acceleration = NA_real_,
      convention = "respondent_delete_one_BCa_acceleration_v1",
      source_file = normalizePath(
        phase3_theory_core_file,
        winslash = "/",
        mustWork = FALSE
      )
    ))
  }
  if (is.null(config)) {
    config <- get(
      "tv_default_config",
      envir = theory_environment,
      inherits = FALSE
    )()
  }
  acceleration_result <- try(
    get(
      "tv_jackknife_acceleration",
      envir = theory_environment,
      inherits = FALSE
    )(respondent_data, config),
    silent = TRUE
  )
  if (inherits(acceleration_result, "try-error")) {
    return(list(
      status = "RESPONDENT_JACKKNIFE_EXECUTION_ERROR",
      acceleration = NA_real_,
      convention = "respondent_delete_one_BCa_acceleration_v1",
      source_file = normalizePath(
        phase3_theory_core_file,
        winslash = "/",
        mustWork = TRUE
      ),
      error_message = as.character(acceleration_result)
    ))
  }
  acceleration_result$source_file <- normalizePath(
    phase3_theory_core_file,
    winslash = "/",
    mustWork = TRUE
  )
  acceleration_result
}

v2_bca_bb <- function(
    context,
    respondent_data = NULL,
    phase3_theory_core_file = NULL,
    acceleration_result = NULL,
    z0_tie_convention = c("strict_less", "midrank"),
    adjustment_denominator_tolerance = sqrt(.Machine$double.eps)) {
  method_id <- "bca_bb_respondent_jackknife_v1"
  method_family <- "bayesian_bootstrap_bca"
  interpretation <- paste(
    "BCa-adjusted BB-based confidence-interval candidate using a",
    "respondent delete-one jackknife acceleration;",
    "not a posterior credible interval."
  )
  if (!inherits(context, "paperA_v2_candidate_context")) {
    fallback <- v2_new_candidate_context(
      numeric(),
      NA_real_,
      estimand_id = v2_candidate_estimand_id()
    )
    return(v2_candidate_failure_result(
      fallback,
      method_id,
      method_family,
      "INVALID_CANDIDATE_CONTEXT",
      interpretation
    ))
  }
  if (!identical(context$status, "OK")) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      context$status,
      interpretation,
      v2_candidate_base_diagnostics(context)
    ))
  }

  z0_tie_convention <- match.arg(z0_tie_convention)
  if (!is.numeric(adjustment_denominator_tolerance) ||
      length(adjustment_denominator_tolerance) != 1L ||
      !is.finite(adjustment_denominator_tolerance) ||
      adjustment_denominator_tolerance <= 0) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "INVALID_BCA_ADJUSTMENT_TOLERANCE",
      interpretation,
      v2_candidate_base_diagnostics(context)
    ))
  }

  acceleration_source <- "PRECOMPUTED_PHASE3_RESULT"
  if (is.null(acceleration_result)) {
    acceleration_source <- "PHASE3_THEORY_CORE_RESPONDENT_JACKKNIFE"
    acceleration_result <- v2_phase3_jackknife_acceleration(
      respondent_data,
      phase3_theory_core_file
    )
  }
  required_acceleration_fields <- c("status", "acceleration", "convention")
  if (!is.list(acceleration_result) ||
      !all(required_acceleration_fields %in% names(acceleration_result))) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "INVALID_BCA_ACCELERATION_RESULT",
      interpretation,
      c(
        v2_candidate_base_diagnostics(context),
        list(acceleration_source = acceleration_source)
      )
    ))
  }
  acceleration_diagnostics <- list(
    acceleration_source = acceleration_source,
    acceleration_status = acceleration_result$status,
    acceleration = acceleration_result$acceleration,
    acceleration_convention = acceleration_result$convention,
    acceleration_warning_codes =
      acceleration_result$warnings %||% character(),
    acceleration_failure_indices =
      acceleration_result$failure_indices %||% integer(),
    acceleration_failure_reasons =
      acceleration_result$failure_reasons %||% character(),
    acceleration_source_file =
      acceleration_result$source_file %||% NA_character_
  )
  if (!identical(
    acceleration_result$convention,
    "respondent_delete_one_BCa_acceleration_v1"
  )) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "BCA_ACCELERATION_CONVENTION_MISMATCH",
      interpretation,
      c(v2_candidate_base_diagnostics(context), acceleration_diagnostics)
    ))
  }
  if (!identical(acceleration_result$status, "OK")) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      paste0("BCA_ACCELERATION_", acceleration_result$status),
      interpretation,
      c(v2_candidate_base_diagnostics(context), acceleration_diagnostics)
    ))
  }
  acceleration <- acceleration_result$acceleration
  if (!is.numeric(acceleration) || length(acceleration) != 1L ||
      !is.finite(acceleration)) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "BCA_ACCELERATION_NONFINITE",
      interpretation,
      c(v2_candidate_base_diagnostics(context), acceleration_diagnostics)
    ))
  }

  draws <- context$bb_draws[context$defined]
  less_count <- sum(draws < context$point_estimate)
  equal_count <- sum(draws == context$point_estimate)
  z0_probability <- if (identical(z0_tie_convention, "strict_less")) {
    less_count / length(draws)
  } else {
    (less_count + 0.5 * equal_count) / length(draws)
  }
  z0_convention <- if (identical(z0_tie_convention, "strict_less")) {
    "Phi^-1(B_defined^-1 * sum(draw < H_hat)); no continuity correction"
  } else {
    paste(
      "Phi^-1(B_defined^-1 * [sum(draw < H_hat)",
      "+ 0.5*sum(draw == H_hat)]); no continuity correction"
    )
  }
  if (!is.finite(z0_probability) ||
      z0_probability <= 0 || z0_probability >= 1) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "BCA_Z0_PROPORTION_EXTREME",
      interpretation,
      c(
        v2_candidate_base_diagnostics(context),
        acceleration_diagnostics,
        list(
          z0_tie_convention = z0_tie_convention,
          z0_convention = z0_convention,
          less_count = less_count,
          equal_count = equal_count,
          z0_probability = z0_probability,
          z0_guard = "REQUIRE_STRICTLY_BETWEEN_ZERO_AND_ONE"
        )
      )
    ))
  }
  z0 <- stats::qnorm(z0_probability)
  nominal_probabilities <- v2_canonical_equal_tail_probabilities(
    context$level
  )
  nominal_z <- stats::qnorm(nominal_probabilities)
  adjustment_denominators <-
    1 - acceleration * (z0 + nominal_z)
  if (any(!is.finite(adjustment_denominators)) ||
      any(abs(adjustment_denominators) <=
            adjustment_denominator_tolerance)) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "BCA_ADJUSTMENT_DENOMINATOR_SINGULAR",
      interpretation,
      c(
        v2_candidate_base_diagnostics(context),
        acceleration_diagnostics,
        list(
          z0_tie_convention = z0_tie_convention,
          z0_convention = z0_convention,
          z0_probability = z0_probability,
          z0 = z0,
          nominal_probabilities = nominal_probabilities,
          adjustment_denominators = adjustment_denominators,
          adjustment_denominator_tolerance =
            adjustment_denominator_tolerance
        )
      )
    ))
  }
  adjusted_z <- z0 + (z0 + nominal_z) / adjustment_denominators
  adjusted_probabilities <- stats::pnorm(adjusted_z)
  if (any(!is.finite(adjusted_probabilities)) ||
      any(adjusted_probabilities <= 0) ||
      any(adjusted_probabilities >= 1) ||
      adjusted_probabilities[1L] >= adjusted_probabilities[2L]) {
    return(v2_candidate_failure_result(
      context,
      method_id,
      method_family,
      "BCA_ADJUSTED_PROBABILITIES_INVALID",
      interpretation,
      c(
        v2_candidate_base_diagnostics(context),
        acceleration_diagnostics,
        list(
          z0_tie_convention = z0_tie_convention,
          z0_convention = z0_convention,
          z0_probability = z0_probability,
          z0 = z0,
          nominal_probabilities = nominal_probabilities,
          adjustment_denominators = adjustment_denominators,
          adjusted_probabilities = adjusted_probabilities
        )
      )
    ))
  }

  endpoints <- stats::quantile(
    draws,
    probs = adjusted_probabilities,
    names = FALSE,
    type = 8
  )
  v2_finalize_candidate_result(
    context,
    method_id,
    method_family,
    endpoints[1L],
    endpoints[2L],
    interpretation,
    diagnostics = c(
      acceleration_diagnostics,
      list(
        z0_tie_convention = z0_tie_convention,
        z0_convention = z0_convention,
        less_count = less_count,
        equal_count = equal_count,
        z0_probability = z0_probability,
        z0 = z0,
        nominal_probabilities = nominal_probabilities,
        adjustment_denominators = adjustment_denominators,
        adjustment_denominator_tolerance =
          adjustment_denominator_tolerance,
        adjusted_probabilities = adjusted_probabilities,
        endpoint_identity =
          "L=q(Phi[z0+(z0+z_alpha/2)/(1-a*(z0+z_alpha/2))]); analogous U"
      )
    )
  )
}

v2_candidate_result_schema_check <- function(result) {
  required <- c(
    "schema_version",
    "method_id",
    "method_family",
    "status",
    "lower",
    "upper",
    "level",
    "point_estimate",
    "estimand_id",
    "defined_draws",
    "total_draws",
    "diagnostics",
    "interpretation",
    "endpoint_clipping",
    "selection_status"
  )
  missing <- setdiff(required, names(result))
  correct_order <- identical(names(result), required)
  clipping_names <- c(
    "policy_id", "applied", "lower_bound", "upper_bound"
  )
  checks <- c(
    inherits(result, "paperA_v2_interval_candidate"),
    length(missing) == 0L,
    correct_order,
    identical(
      result$schema_version,
      v2_candidate_schema_version()
    ),
    is.character(result$method_id) && length(result$method_id) == 1L,
    is.character(result$method_family) &&
      length(result$method_family) == 1L,
    is.character(result$status) && length(result$status) == 1L,
    is.numeric(result$lower) && length(result$lower) == 1L,
    is.numeric(result$upper) && length(result$upper) == 1L,
    is.numeric(result$level) && length(result$level) == 1L,
    is.numeric(result$point_estimate) &&
      length(result$point_estimate) == 1L,
    is.character(result$estimand_id) &&
      length(result$estimand_id) == 1L,
    is.integer(result$defined_draws) &&
      length(result$defined_draws) == 1L,
    is.integer(result$total_draws) &&
      length(result$total_draws) == 1L,
    is.list(result$diagnostics),
    is.character(result$interpretation) &&
      length(result$interpretation) == 1L &&
      grepl("not a posterior credible interval", result$interpretation),
    is.list(result$endpoint_clipping) &&
      identical(names(result$endpoint_clipping), clipping_names),
    identical(result$selection_status, "NOT_SELECTED_PHASE4")
  )
  list(
    pass = all(checks),
    checks = checks,
    missing_fields = missing,
    field_order_correct = correct_order
  )
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}
