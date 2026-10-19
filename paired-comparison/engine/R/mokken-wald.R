# Mokken 3.1.2 analytic comparators for the fixed binary scale.
# Source method-interface.R first. This module does not draw randomness.
# The package's nice.output=FALSE, ci=TRUE branch uses unassigned gHij/gHi/gH.
# Use its valid unrounded H/se.H return, then apply the documented WB/RP algebra.
v4_mokken_intervals <- function(X, point = v4_h_state(X)$H) {
  elapsed <- function() unname(proc.time()[['elapsed']])
  started <- elapsed()
  X <- v4_validate_X(X)
  state <- v4_h_state(X)
  if (missing(point)) point <- state$H
  point <- as.numeric(point)
  if (length(point) != 1L) stop('point must be a scalar common H estimate')
  preflight_seconds <- elapsed() - started

  backend_started <- elapsed()
  backend <- v4_capture(mokken::coefH(
    X, se = TRUE, ci = FALSE, nice.output = FALSE, results = FALSE
  ))
  backend_seconds <- elapsed() - backend_started
  versions <- list(
    R = as.character(getRversion()),
    mokken = tryCatch(as.character(utils::packageVersion('mokken')),
                      error = function(e) NA_character_)
  )
  backend_status <- if (nzchar(backend$error_message)) 'PACKAGE_ERROR' else 'OK'
  common <- list(
    package_versions = versions, denominator_mass = state$B,
    n = nrow(X), J = ncol(X), near_zero_denominator = state$near_zero,
    common_point_status = state$status, backend_status = backend_status,
    backend_call = 'mokken::coefH(X,se=TRUE,ci=FALSE,nice.output=FALSE,results=FALSE)',
    backend_H = NA_real_, analytic_se = NA_real_, point_parity_abs_error = NA_real_,
    point_parity_tolerance = 1e-12,
    point_parity_rule = 'RELATIVE_SCALE_DIAGNOSTIC_NO_ADDED_INTERVAL_REFUSAL',
    point_parity_absolute_tolerance = NA_real_,
    point_parity_within_tolerance = NA, confidence_level = 0.95
  )
  make_result <- function(method_id, lower = NA_real_, upper = NA_real_,
                          status = 'OK', warnings = backend$warnings,
                          error_message = '', endpoint_seconds = 0,
                          extra = list()) {
    v4_result(
      method_id = method_id, point_estimate = point, lower = lower, upper = upper,
      status = status, warnings = warnings, error_message = error_message,
      runtime_seconds = preflight_seconds + backend_seconds + endpoint_seconds,
      extra = c(common, list(component_runtime = list(
        input_and_common_state_seconds = preflight_seconds,
        package_coefH_seconds = backend_seconds,
        endpoint_seconds = endpoint_seconds
      )), extra)
    )
  }
  fail_both <- function(status, error_message) list(
    wald = make_result('V4-MOKKEN-WALD-v1', status = status,
                       error_message = error_message),
    rp = make_result('V4-MOKKEN-RP-v1', status = status,
                     error_message = error_message)
  )

  # Evaluate the backend even for an undefined common point so its genuine
  # warnings/error survive; functional undefinedness remains the primary status.
  if (!is.finite(point)) {
    return(fail_both('UNDEFINED_POINT_ESTIMATE', backend$error_message))
  }
  if (nzchar(backend$error_message)) {
    return(fail_both('PACKAGE_ERROR', backend$error_message))
  }
  extracted <- v4_capture({
    H <- as.numeric(backend$value$H)
    SE <- as.numeric(backend$value$se.H)
    if (length(H) != 1L || length(SE) != 1L ||
        !is.finite(H) || !is.finite(SE) || SE < 0) {
      stop('coefH did not return one finite H and one nonnegative finite se.H')
    }
    list(H = H, SE = SE)
  })
  backend$warnings <- c(backend$warnings, extracted$warnings)
  if (nzchar(extracted$error_message)) {
    return(fail_both('NUMERIC_ERROR', extracted$error_message))
  }
  H <- extracted$value$H
  SE <- extracted$value$SE
  common$backend_H <- H
  common$analytic_se <- SE
  common$point_parity_abs_error <- abs(H - point)
  # H has no finite universal lower bound; an absolute tolerance creates an
  # extra refusal for valid large negative H. Parity is an arithmetic diagnostic
  # rather than a policy that discards the actual package interval.
  common$point_parity_absolute_tolerance <-
    common$point_parity_tolerance * max(1, abs(H), abs(point))
  common$point_parity_within_tolerance <-
    common$point_parity_abs_error <= common$point_parity_absolute_tolerance
  if (!common$point_parity_within_tolerance)
    backend$warnings <- c(backend$warnings,
      'Package H differs from common H beyond the scale-aware parity tolerance; package interval retained')
  z <- stats::qnorm(0.975)

  wald_started <- elapsed()
  wald_endpoints <- v4_capture(c(lower = H - z * SE, upper = H + z * SE))
  wald_seconds <- elapsed() - wald_started
  wald <- if (nzchar(wald_endpoints$error_message)) {
    make_result('V4-MOKKEN-WALD-v1', status = 'NUMERIC_ERROR',
                warnings = c(backend$warnings, wald_endpoints$warnings),
                error_message = wald_endpoints$error_message,
                endpoint_seconds = wald_seconds)
  } else {
    make_result('V4-MOKKEN-WALD-v1',
                lower = wald_endpoints$value[['lower']],
                upper = wald_endpoints$value[['upper']],
                warnings = c(backend$warnings, wald_endpoints$warnings),
                endpoint_seconds = wald_seconds)
  }

  rp_started <- elapsed()
  rp_endpoints <- v4_capture({
    gH <- log(1 - H)
    transformed_se <- SE / (1 - H)
    c(lower = 1 - exp(gH + z * transformed_se),
      upper = 1 - exp(gH - z * transformed_se))
  })
  rp_seconds <- elapsed() - rp_started
  rp_warnings <- c(backend$warnings, rp_endpoints$warnings)
  raw_rp <- if (is.null(rp_endpoints$value)) c(lower = NA_real_, upper = NA_real_) else
    rp_endpoints$value
  rp_extra <- list(raw_transform_lower = unname(raw_rp[['lower']]),
                   raw_transform_upper = unname(raw_rp[['upper']]))
  rp <- if (!(H < 1)) {
    make_result('V4-MOKKEN-RP-v1', status = 'RP_TRANSFORM_UNDEFINED',
                warnings = rp_warnings,
                error_message = 'RP log transform requires package H < 1',
                endpoint_seconds = rp_seconds, extra = rp_extra)
  } else if (nzchar(rp_endpoints$error_message)) {
    make_result('V4-MOKKEN-RP-v1', status = 'NUMERIC_ERROR', warnings = rp_warnings,
                error_message = rp_endpoints$error_message,
                endpoint_seconds = rp_seconds, extra = rp_extra)
  } else {
    make_result('V4-MOKKEN-RP-v1', lower = raw_rp[['lower']],
                upper = raw_rp[['upper']], warnings = rp_warnings,
                endpoint_seconds = rp_seconds, extra = rp_extra)
  }
  list(wald = wald, rp = rp)
}
