# Ordinary nonparametric bootstrap BCa from supplied H draws. This file and
# function do not generate resamples, seeds, or any other random quantities.
# Source method-interface.R first. The endpoint calculation is delegated to
# boot::boot.ci; diagnostics below do not replace or screen that calculation.
v4_npb_bca <- function(X, draws, point = v4_h_state(X)$H, delete_one = NULL) {
  started <- proc.time()[[3L]]
  point_value <- NA_real_
  total <- defined <- 0L
  warnings <- character()
  diagnostic <- list(
    package_versions = list(boot = NA_character_),
    n = NA_integer_, J = NA_integer_, denominator_mass = NA_real_,
    defined_fraction = NA_real_, undefined_draws = 0L,
    confidence_level = 0.95,
    interval_backend = "boot::boot.ci(type='bca')",
    interpolation = "boot:::norm.inter",
    tie_convention = "strict_less",
    finite_draws_less_than_point = NA_integer_,
    finite_draws_equal_to_point = NA_integer_,
    z0 = NA_real_, acceleration = NA_real_,
    adjusted_alpha = c(lower = NA_real_, upper = NA_real_),
    order_statistics = c(lower = NA_real_, upper = NA_real_),
    unrounded_order_statistics = c(lower = NA_real_, upper = NA_real_),
    extreme_order_statistic_flags = c(lower = NA, upper = NA),
    delete_one_source = if (is.null(delete_one)) "v4_delete_one_H" else "supplied",
    delete_one_direct_recheck = NA,
    defined_delete_one = NA_integer_, total_delete_one = NA_integer_,
    influence_sum_squares = NA_real_,
    constant_finite_draws = NA, nonfinite_delete_one = NA,
    infinite_z0 = NA, degenerate_acceleration = NA,
    bca_failure_reason = "", backend_constant_refusal = FALSE,
    backend_output = character(),
    component_runtime = list(delete_one_seconds = 0, backend_seconds = 0)
  )
  finish <- function(status = "OK", error_message = "",
                     lower = NA_real_, upper = NA_real_) {
    v4_result(
      "V4-NPB-BCA-BOOT-v1", point_value, lower, upper, status,
      defined_draws = defined, total_draws = total, warnings = warnings,
      error_message = error_message,
      runtime_seconds = proc.time()[[3L]] - started, extra = diagnostic
    )
  }

  input <- v4_capture({
    if (!is.numeric(draws) || !is.null(dim(draws)))
      stop("draws must be a numeric vector of supplied bootstrap H values")
    as.numeric(draws)
  })
  warnings <- c(warnings, input$warnings)
  if (nzchar(input$error_message)) {
    diagnostic$bca_failure_reason <- "INVALID_DRAW_INPUT"
    return(finish("NUMERIC_ERROR", input$error_message))
  }
  draws <- input$value
  total <- length(draws)
  finite <- draws[is.finite(draws)]
  defined <- length(finite)
  diagnostic$defined_fraction <- if (total > 0L) defined / total else NA_real_
  diagnostic$undefined_draws <- total - defined
  diagnostic$constant_finite_draws <-
    if (defined > 0L) all(finite == finite[[1L]]) else NA

  input <- v4_capture({
    X <- v4_validate_X(X)
    state <- v4_h_state(X)
    point_value <- as.numeric(point)
    if (length(point_value) != 1L)
      stop("point must be a scalar H estimate")
    diagnostic$n <- nrow(X)
    diagnostic$J <- ncol(X)
    diagnostic$denominator_mass <- state$B
    NULL
  })
  warnings <- c(warnings, input$warnings)
  if (nzchar(input$error_message)) {
    point_value <- NA_real_
    diagnostic$bca_failure_reason <- "INVALID_FUNCTIONAL_INPUT"
    return(finish("NUMERIC_ERROR", input$error_message))
  }
  package <- v4_capture({
    if (!requireNamespace("boot", quietly = TRUE))
      stop("The boot package is required for the ordinary-bootstrap BCa method")
    as.character(utils::packageVersion("boot"))
  })
  warnings <- c(warnings, package$warnings)
  if (nzchar(package$error_message)) {
    diagnostic$bca_failure_reason <- "BOOT_PACKAGE_UNAVAILABLE"
    return(finish("PACKAGE_ERROR", package$error_message))
  }
  diagnostic$package_versions$boot <- package$value

  if (!is.finite(point_value)) {
    diagnostic$bca_failure_reason <- "UNDEFINED_POINT"
    return(finish("UNDEFINED_POINT_ESTIMATE", "The point H estimate is nonfinite"))
  }
  diagnostic$finite_draws_less_than_point <- sum(finite < point_value)
  diagnostic$finite_draws_equal_to_point <- sum(finite == point_value)
  diagnostic$z0 <- stats::qnorm(
    diagnostic$finite_draws_less_than_point / defined
  )
  diagnostic$infinite_z0 <- is.infinite(diagnostic$z0)

  jack_started <- proc.time()[[3L]]
  jack <- v4_capture({
    if (is.null(delete_one)) delete_one <- v4_delete_one_H(X)
    if (!is.numeric(delete_one) || !is.null(dim(delete_one)) ||
        length(delete_one) != nrow(X))
      stop("delete_one must contain one numeric H estimate for each respondent")
    diagnostic$delete_one_direct_recheck <-
      isTRUE(attr(delete_one, "direct_recheck"))
    as.numeric(delete_one)
  })
  diagnostic$component_runtime$delete_one_seconds <-
    proc.time()[[3L]] - jack_started
  warnings <- c(warnings, jack$warnings)
  if (nzchar(jack$error_message)) {
    diagnostic$bca_failure_reason <- "INVALID_DELETE_ONE_INPUT"
    return(finish("BCA_ERROR", jack$error_message))
  }
  delete_one <- jack$value
  diagnostic$total_delete_one <- length(delete_one)
  diagnostic$defined_delete_one <- sum(is.finite(delete_one))
  diagnostic$nonfinite_delete_one <- any(!is.finite(delete_one))
  # Do not remove nonfinite jackknife values: the actual BCa routine must
  # preserve the resulting acceleration failure.
  L <- (nrow(X) - 1) * (mean(delete_one) - delete_one)
  diagnostic$influence_sum_squares <- sum(L^2)
  diagnostic$acceleration <- sum(L^3) / (6 * sum(L^2)^1.5)
  diagnostic$degenerate_acceleration <-
    is.finite(diagnostic$influence_sum_squares) &&
    diagnostic$influence_sum_squares == 0
  if (is.finite(diagnostic$z0) && is.finite(diagnostic$acceleration)) {
    zalpha <- stats::qnorm(c(0.025, 0.975))
    diagnostic$adjusted_alpha <- stats::setNames(
      stats::pnorm(diagnostic$z0 + (diagnostic$z0 + zalpha) /
        (1 - diagnostic$acceleration * (diagnostic$z0 + zalpha))),
      c("lower", "upper")
    )
    diagnostic$unrounded_order_statistics <-
      (defined + 1) * diagnostic$adjusted_alpha
    diagnostic$extreme_order_statistic_flags <-
      !(diagnostic$unrounded_order_statistics > 1 &
          diagnostic$unrounded_order_statistics < defined)
  }

  # boot::boot would generate random indices even for an already supplied
  # draw vector. Assemble its ordinary/frequency result structure instead.
  # The BCa path uses the supplied t0, t, R and L; no empinf or resampling
  # routine is called. The statistic records the direct binary functional.
  boot_object <- structure(list(
    t0 = point_value, t = matrix(draws, ncol = 1L), R = total,
    data = X, sim = "ordinary", stype = "f", strata = rep(1L, nrow(X)),
    weights = rep(1 / nrow(X), nrow(X)), L = L,
    statistic = function(data, frequencies)
      v4_h_state(data, frequencies)$H,
    call = quote(boot::boot(data = X, statistic = supplied_frequency_H,
                           R = supplied_draw_count, sim = "ordinary", stype = "f"))
  ), class = "boot", boot_type = "boot")
  backend_started <- proc.time()[[3L]]
  # boot.ci prints its constant-draw refusal and returns NULL; preserve that
  # message alongside its actual warning and error conditions.
  diagnostic$backend_output <- utils::capture.output(
    backend <- v4_capture(boot::boot.ci(
      boot_object, conf = 0.95, type = "bca", L = L
    ))
  )
  diagnostic$component_runtime$backend_seconds <-
    proc.time()[[3L]] - backend_started
  diagnostic$backend_constant_refusal <-
    any(grepl("All values of t are equal", diagnostic$backend_output,
              fixed = TRUE))
  warnings <- c(warnings, backend$warnings)
  if (nzchar(backend$error_message)) {
    diagnostic$bca_failure_reason <-
      if (grepl("estimated adjustment 'w' is infinite", backend$error_message,
                fixed = TRUE)) "INFINITE_Z0" else
      if (diagnostic$nonfinite_delete_one) "NONFINITE_DELETE_ONE" else
      if (diagnostic$degenerate_acceleration) "DEGENERATE_ACCELERATION" else
        "BOOT_BACKEND_ERROR"
    return(finish("BCA_ERROR", backend$error_message))
  }
  if (is.null(backend$value) || is.null(backend$value$bca)) {
    diagnostic$bca_failure_reason <-
      if (defined == 0L) "NO_DEFINED_BOOTSTRAP_DRAWS" else
      if (diagnostic$backend_constant_refusal) "CONSTANT_BOOTSTRAP" else "NO_BCA_RESULT"
    return(finish("BCA_ERROR", paste(diagnostic$backend_output, collapse = "\n")))
  }
  ci <- backend$value$bca
  diagnostic$order_statistics <-
    stats::setNames(as.numeric(ci[1L, 2L:3L]), c("lower", "upper"))
  lower <- as.numeric(ci[1L, 4L])
  upper <- as.numeric(ci[1L, 5L])
  if (!is.finite(lower) || !is.finite(upper) || lower > upper) {
    diagnostic$bca_failure_reason <- "NONFINITE_OR_REVERSED_ENDPOINT"
    return(finish("NONFINITE_OR_REVERSED_INTERVAL", lower = lower, upper = upper))
  }
  finish(if (defined < total) "OK_WITH_UNDEFINED_DRAWS" else "OK",
         lower = lower, upper = upper)
}
