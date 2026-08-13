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

primary_nonparametric_bootstrap_scale <- function(
    data, draws, seed, conf_level = 0.95,
    minimum_defined_fraction = 0.95,
    batch_size = 250L, oracle_checks = 0L) {
  stopifnot(
    is.data.frame(data) || is.matrix(data),
    nrow(data) >= 1L,
    draws >= 2L,
    minimum_defined_fraction >= 0,
    minimum_defined_fraction <= 1
  )
  x <- as.matrix(data)
  storage.mode(x) <- "double"
  grouping <- bayesmokken:::bm_group_patterns(x)
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  set.seed(as.integer(seed))
  count_matrix <- t(stats::rmultinom(
    n = as.integer(draws),
    size = nrow(x),
    prob = grouping$counts / sum(grouping$counts)
  ))
  weight_matrix <- count_matrix / nrow(x)
  pair_index <- utils::combn(seq_len(ncol(x)), 2L)
  incidence <- matrix(
    0, nrow = ncol(pair_index), ncol = ncol(x)
  )
  for (pair in seq_len(ncol(pair_index))) {
    incidence[pair, pair_index[, pair]] <- 1
  }
  scale <- rep(NA_real_, draws)
  starts <- seq.int(1L, draws, by = as.integer(batch_size))
  for (start in starts) {
    finish <- min(start + batch_size - 1L, draws)
    evaluated <- bayesmokken:::.bm_evaluate_grouped_draw_batch(
      grouping$patterns,
      weight_matrix[start:finish, , drop = FALSE],
      pair_index,
      incidence,
      zero_tol = 64 * .Machine$double.eps,
      eta = sqrt(.Machine$double.eps)
    )
    scale[start:finish] <- evaluated$scale
  }

  oracle_checks <- min(as.integer(oracle_checks), draws)
  oracle_error <- numeric(oracle_checks)
  if (oracle_checks > 0L) {
    pattern_data <- as.data.frame(grouping$patterns)
    for (draw in seq_len(oracle_checks)) {
      direct <- bayesmokken::mokken_h(
        pattern_data,
        weights = count_matrix[draw, ],
        warn = FALSE
      )
      oracle_error[draw] <- abs(scale[draw] - direct$scale$H)
    }
    if (any(oracle_error > 1e-12, na.rm = TRUE)) {
      stop("Grouped bootstrap path disagrees with public deterministic core",
           call. = FALSE)
    }
  }

  valid <- is.finite(scale)
  valid_fraction <- mean(valid)
  if (valid_fraction < minimum_defined_fraction) {
    return(list(
      status = "LOW_DEFINED_FRACTION",
      reason = "BELOW_FROZEN_MINIMUM_DEFINED_FRACTION",
      estimate = NA_real_,
      lower = NA_real_,
      upper = NA_real_,
      valid_fraction = valid_fraction,
      defined_draws = sum(valid),
      total_draws = length(scale),
      draws = as.integer(draws),
      seed = as.integer(seed),
      maximum_oracle_error = if (length(oracle_error)) {
        max(oracle_error, na.rm = TRUE)
      } else {
        NA_real_
      }
    ))
  }
  alpha <- (1 - conf_level) / 2
  interval <- stats::quantile(
    scale[valid], c(alpha, 1 - alpha),
    names = FALSE, type = 8
  )
  list(
    status = "OK",
    reason = NA_character_,
    method = "respondent_multinomial_grouped_percentile_bootstrap",
    estimate = bayesmokken::mokken_h(data, warn = FALSE)$scale$H,
    lower = interval[1L],
    upper = interval[2L],
    valid_fraction = valid_fraction,
    defined_draws = sum(valid),
    total_draws = length(scale),
    draws = as.integer(draws),
    seed = as.integer(seed),
    maximum_oracle_error = if (length(oracle_error)) {
      max(oracle_error, na.rm = TRUE)
    } else {
      NA_real_
    }
  )
}
