# Paper A v2 Phase 7 training-only simulation engine.
#
# Scientific authority is imported from frozen Phase 3--6 modules.  This file
# adds only Phase 7 orchestration, a frozen NPB-percentile wrapper, typed raw
# records, and deterministic shard execution.  It must never read or write a
# held-out-validation or untouched-test evidence root.

options(stringsAsFactors = FALSE, digits = 17, scipen = 100)

p7_engine_schema <- "paperA-v2-phase07-training-engine-v1"
p7_evidence_state <- "V2_TRAINING_ONLY"
p7_primary_methods <- c(
  "CMP-RAW-BB-EQUAL-TAIL-v1",
  "CMP-BASIC-BB-v1",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",
  "CMP-BCA-BB-v1",
  "CMP-DELTA-IF-WALD-v1",
  "CMP-NPB-PERCENTILE-v1"
)
p7_success_statuses <- c("OK", "OK_WITH_UNDEFINED_DRAWS")
p7_thresholds <- c(0.20, 0.30, 0.40)

p7_find_project_root <- function(start = getwd()) {
  current <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      current,
      "log",
      "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not locate the paper-A project root.", call. = FALSE)
    }
    current <- parent
  }
}

p7_paths <- function(project_root = p7_find_project_root()) {
  v2 <- file.path(project_root, "codebase", "research", "v2")
  run_root <- file.path(v2, "evaluation-runs", "phase07-training")
  list(
    project_root = project_root,
    v2 = v2,
    run_root = run_root,
    engine = file.path(run_root, "engine"),
    artifacts = file.path(run_root, "engine", "artifacts"),
    raw = file.path(run_root, "raw"),
    shards = file.path(run_root, "raw", "shards"),
    allocation = file.path(
      v2, "evaluation-charter", "protocol", "registries",
      "cell-evidence-allocation-v1.csv"
    ),
    design = file.path(
      v2, "evaluation-charter", "dgp", "registries",
      "design-cell-registry-v1.csv"
    ),
    dgp_truth = file.path(
      v2, "evaluation-charter", "dgp", "R",
      "dgp_truth_oracle_v1.R"
    ),
    dgp_generators = file.path(
      v2, "evaluation-charter", "dgp", "R",
      "dgp_generators_v1.R"
    ),
    protocol_core = file.path(
      v2, "evaluation-charter", "protocol", "R",
      "evaluation_protocol_core_v1.R"
    ),
    phase3_theory = file.path(
      v2, "theory-validation", "R",
      "h_theory_validation_core_v1.R"
    ),
    phase4_core = file.path(
      v2, "candidates", "core", "R", "candidate_core_v1.R"
    ),
    phase4_studentized = file.path(
      v2, "candidates", "studentized", "R",
      "studentized_candidates_v1.R"
    ),
    phase5_adapter = file.path(
      v2, "software-validation", "contracts", "R",
      "phase05_contract_adapter_v1.R"
    ),
    experimental_common = file.path(
      v2, "candidates", "experimental", "R",
      "experimental_candidate_common_v1.R"
    ),
    experimental_nested = file.path(
      v2, "candidates", "experimental", "R",
      "nested_prepivot_double_bb_v1.R"
    )
  )
}

p7_sha256 <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

p7_read_csv <- function(path, expected_double_columns = character()) {
  value <- utils::read.csv(
    path,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = ""
  )
  if (!is.character(expected_double_columns) ||
      anyNA(expected_double_columns) ||
      anyDuplicated(expected_double_columns)) {
    stop(
      "expected_double_columns must be a unique character vector.",
      call. = FALSE
    )
  }
  missing_columns <- setdiff(expected_double_columns, names(value))
  if (length(missing_columns)) {
    stop(
      "Declared double column(s) absent from CSV: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  for (column in expected_double_columns) {
    observed <- value[[column]]
    if (is.double(observed)) next
    if (is.logical(observed) && all(is.na(observed))) {
      value[[column]] <- as.double(observed)
      next
    }
    stop(
      "Declared double column has prohibited inferred type: ",
      column, " [", typeof(observed), "]",
      call. = FALSE
    )
  }
  value
}

p7_contract_double_columns <- function(contract, table_id) {
  registry <- contract$double_columns_by_table
  if (is.null(registry) ||
      is.null(registry[[table_id]])) {
    stop(
      "Missing frozen double-column contract for table: ",
      table_id,
      call. = FALSE
    )
  }
  columns <- unname(as.character(registry[[table_id]]))
  if (!length(columns) || anyNA(columns) || anyDuplicated(columns)) {
    stop(
      "Invalid frozen double-column contract for table: ",
      table_id,
      call. = FALSE
    )
  }
  columns
}

p7_declared_double_storage_exact <- function(value, columns) {
  identical(intersect(columns, names(value)), columns) &&
    all(vapply(columns, function(column) {
      is.double(value[[column]])
    }, logical(1)))
}

p7_double_columns_roundtrip_exact <- function(original, readback) {
  double_columns <- names(original)[vapply(
    original, is.double, logical(1)
  )]
  all(vapply(double_columns, function(column) {
    identical(original[[column]], readback[[column]])
  }, logical(1)))
}

p7_write_csv_atomic <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  # R's write.table/write.csv path otherwise formats doubles through
  # as.character with roughly 15 significant digits.  Decimal 17g strings are
  # also not read back exactly by base R for every binary64 value.  C99
  # hexadecimal floating-point tokens are parsed natively by read.csv and
  # preserve every finite double, signed zero, infinity, and NaN exactly.
  serialized <- value
  double_columns <- names(serialized)[vapply(
    serialized, is.double, logical(1)
  )]
  for (column in double_columns) {
    original <- serialized[[column]]
    encoded <- rep(NA_character_, length(original))
    encoded[is.nan(original)] <- "NaN"
    defined <- !is.na(original)
    encoded[defined] <- sprintf("%a", original[defined])
    serialized[[column]] <- encoded
  }
  utils::write.csv(serialized, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    stop("Atomic CSV rename failed: ", path, call. = FALSE)
  }
  invisible(path)
}

p7_write_json_atomic <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  cat("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    stop("Atomic JSON rename failed: ", path, call. = FALSE)
  }
  invisible(path)
}

p7_load_authorities <- function(paths = p7_paths()) {
  required <- unname(unlist(paths[c(
    "dgp_truth", "dgp_generators", "protocol_core", "phase3_theory",
    "phase4_core", "phase4_studentized", "phase5_adapter",
    "experimental_common", "experimental_nested"
  )]))
  stopifnot(all(file.exists(required)))

  dgp <- new.env(parent = globalenv())
  sys.source(paths$dgp_truth, envir = dgp)
  sys.source(paths$dgp_generators, envir = dgp)
  # The frozen helper calls `exists` through vapply without an explicit
  # environment; under sys.source into an isolated authority environment that
  # lookup may incorrectly start in the caller.  Replace only this orchestration
  # guard with an environment-explicit equivalent; scientific functions remain
  # byte-identical frozen authorities.
  dgp$p6_require_truth_oracle <- local({
    authority_environment <- dgp
    function() {
      required <- c(
        "p6_scale_h_from_moments",
        "p6_truth_from_finite_mixture",
        "p6_truth_from_normal_logistic",
        "p6_numeric_target_h"
      )
      missing <- required[!vapply(required, function(name) {
        exists(
          name,
          envir = authority_environment,
          inherits = FALSE,
          mode = "function"
        )
      }, logical(1))]
      if (length(missing)) {
        stop(
          "Missing frozen DGP truth-oracle function(s): ",
          paste(missing, collapse = ", "),
          call. = FALSE
        )
      }
      invisible(TRUE)
    }
  })

  protocol <- new.env(parent = globalenv())
  sys.source(paths$protocol_core, envir = protocol)

  theory <- new.env(parent = globalenv())
  sys.source(paths$phase3_theory, envir = theory)

  core <- new.env(parent = globalenv())
  sys.source(paths$phase4_core, envir = core)

  studentized <- new.env(parent = globalenv())
  sys.source(paths$phase4_studentized, envir = studentized)

  adapter <- new.env(parent = globalenv())
  sys.source(paths$phase5_adapter, envir = adapter)

  experimental <- new.env(parent = globalenv())
  sys.source(paths$experimental_common, envir = experimental)
  sys.source(paths$experimental_nested, envir = experimental)

  list(
    dgp = dgp,
    protocol = protocol,
    theory = theory,
    core = core,
    studentized = studentized,
    adapter = adapter,
    experimental = experimental
  )
}

p7_training_cells <- function(paths = p7_paths()) {
  allocation <- p7_read_csv(paths$allocation)
  design <- p7_read_csv(paths$design)
  allocation <- allocation[
    allocation$evidence_state == p7_evidence_state, ,
    drop = FALSE
  ]
  if (nrow(allocation) != 32L ||
      sum(allocation$replications) != 13500L ||
      !identical(as.integer(allocation$cell_ordinal), 0:31)) {
    stop("Frozen training allocation is not the expected 32/13,500/0:31.")
  }
  design_index <- match(allocation$cell_id, design$cell_id)
  if (anyNA(design_index)) stop("A training design cell is missing.")
  design <- design[design_index, , drop = FALSE]
  if (any(design$partition_assignment != "UNASSIGNED_STEP_6_9")) {
    stop("Unexpected mutable partition field in DGP registry.")
  }
  data.frame(
    allocation,
    domain_variant = design$domain_variant,
    stress_reason = design$stress_reason,
    local_strength = design$local_strength,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

p7_make_spec <- function(cell, authority) {
  family <- as.character(cell$family_id)
  subfamily <- as.character(cell$subfamily_id)
  j <- as.integer(cell$j)
  target <- as.double(cell$target_h)
  variant <- as.character(cell$domain_variant)
  if (identical(family, "DGP-LMCI-v1")) {
    return(authority$dgp$p6_make_lmci_spec(
      subfamily, j, target, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-HMTC-v1")) {
    return(authority$dgp$p6_make_hmtc_spec(
      subfamily, j, target, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-AQNE-v1")) {
    return(authority$dgp$p6_make_aqne_spec(
      subfamily, j, target, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-CLDM-v1")) {
    return(authority$dgp$p6_make_cldm_spec(
      subfamily, j, target,
      local_strength = as.double(cell$local_strength),
      domain_variant = variant
    ))
  }
  stop("Unknown DGP family: ", family, call. = FALSE)
}

p7_sample_data <- function(spec, n, seed, authority) {
  switch(
    spec$family_id,
    "DGP-LMCI-v1" = authority$dgp$p6_sample_lmci(spec, n, seed),
    "DGP-HMTC-v1" = authority$dgp$p6_sample_hmtc(spec, n, seed),
    "DGP-AQNE-v1" = authority$dgp$p6_sample_aqne(spec, n, seed),
    "DGP-CLDM-v1" = authority$dgp$p6_sample_cldm(spec, n, seed),
    stop("No reference sampler for ", spec$family_id, call. = FALSE)
  )
}

p7_seed <- function(cell_ordinal, replication_id, method_slot,
                    rng_domain, protocol) {
  rank <- protocol$p6_global_rng_rank(
    cell_ordinal = as.integer(cell_ordinal),
    replication_id = as.integer(replication_id),
    method_slot = as.integer(method_slot),
    rng_domain = rng_domain
  )
  list(
    rank = as.double(rank),
    scalar = protocol$p6_scalar_seed_from_rank(rank)
  )
}

p7_dirichlet_weights <- function(n, b, seed, authority) {
  authority$dgp$p6_with_scalar_seed(seed, {
    # Draw-major layout is part of the frozen prefix contract: row 1 consumes
    # the first n exponentials, row 2 the next n, and so on.  Consequently the
    # first 2,000 rows are byte-identical whether B is 2,000, 4,000, or 8,000.
    exponential <- matrix(
      stats::rexp(as.integer(n * b)),
      nrow = b,
      ncol = n,
      byrow = TRUE
    )
    exponential / rowSums(exponential)
  })
}

p7_dirichlet_weights_reference <- function(n, b, seed, authority) {
  authority$dgp$p6_with_scalar_seed(seed, {
    output <- matrix(NA_real_, nrow = b, ncol = n)
    for (draw in seq_len(b)) {
      exponential <- stats::rexp(n)
      output[draw, ] <- exponential / sum(exponential)
    }
    output
  })
}

p7_npb_counts_reference <- function(indices, n) {
  counts <- matrix(0L, nrow = nrow(indices), ncol = n)
  for (draw in seq_len(nrow(indices))) {
    counts[draw, ] <- tabulate(indices[draw, ], nbins = n)
  }
  counts
}

p7_npb_counts_vectorized <- function(indices, n) {
  b <- nrow(indices)
  addressed <- indices + (row(indices) - 1L) * n
  matrix(
    tabulate(as.vector(addressed), nbins = as.integer(b * n)),
    nrow = b,
    ncol = n,
    byrow = TRUE
  )
}

p7_npb_weights <- function(n, b, seed, authority) {
  authority$dgp$p6_with_scalar_seed(seed, {
    indices <- matrix(
      sample.int(n, as.integer(n * b), replace = TRUE),
      nrow = b,
      ncol = n,
      byrow = TRUE
    )
    p7_npb_counts_vectorized(indices, n) / n
  })
}

p7_npb_weights_reference <- function(n, b, seed, authority) {
  authority$dgp$p6_with_scalar_seed(seed, {
    indices <- matrix(
      sample.int(n, as.integer(n * b), replace = TRUE),
      nrow = b,
      ncol = n,
      byrow = TRUE
    )
    p7_npb_counts_reference(indices, n) / n
  })
}

# Exact fixed-scale H from respondent weights, vectorized over rows.  The
# numerator identity uses the total score:
# sum_{j<k} Cov(Y_j,Y_k) =
# [E(S^2)-sum(p_j)-{sum(p_j)^2-sum(p_j^2)}]/2.
p7_h_draws <- function(x, weight_matrix,
                       denominator_tolerance = 64 * .Machine$double.eps) {
  storage.mode(x) <- "double"
  marginal <- weight_matrix %*% x
  score_squared <- rowSums(x)^2
  expected_score_squared <- as.vector(weight_matrix %*% score_squared)
  marginal_sum <- rowSums(marginal)
  numerator <- (
    expected_score_squared - marginal_sum -
      (marginal_sum^2 - rowSums(marginal^2))
  ) / 2
  sorted <- t(apply(marginal, 1L, sort))
  j <- ncol(marginal)
  minimum_sum <- as.vector(
    sorted %*% rev(seq.int(0, j - 1L))
  )
  denominator <- minimum_sum -
    (marginal_sum^2 - rowSums(marginal^2)) / 2
  h <- numerator / denominator
  h[
    !is.finite(h) | !is.finite(denominator) |
      denominator <= denominator_tolerance
  ] <- NA_real_
  list(H = h, A = numerator, B = denominator, marginal = marginal)
}

p7_skewness <- function(value) {
  value <- value[is.finite(value)]
  if (length(value) < 3L) return(NA_real_)
  centered <- value - mean(value)
  spread <- mean(centered^2)
  if (!is.finite(spread) || spread <= 0) return(NA_real_)
  mean(centered^3) / spread^(3 / 2)
}

p7_interval_record <- function(cell, replication_id, method_id, status,
                               lower, upper, point_estimate,
                               defined_draws, total_draws,
                               runtime_seconds, bb_draws) {
  interval_defined <- is.finite(lower) && is.finite(upper) && lower <= upper
  data.frame(
    schema_version = "paperA-v2-phase07-interval-endpoint-v1",
    evidence_state = p7_evidence_state,
    cell_ordinal = as.integer(cell$cell_ordinal),
    cell_id = as.character(cell$cell_id),
    family_id = as.character(cell$family_id),
    subfamily_id = as.character(cell$subfamily_id),
    evaluation_domain = as.character(cell$evaluation_domain),
    primary_regular_gate_eligible =
      as.logical(cell$primary_regular_gate_eligible),
    n = as.integer(cell$n),
    j = as.integer(cell$j),
    target_h = as.double(cell$target_h),
    truth_h = as.double(cell$truth_h),
    replication_id = as.integer(replication_id),
    method_id = as.character(method_id),
    status = as.character(status),
    lower = as.double(lower),
    upper = as.double(upper),
    point_estimate = as.double(point_estimate),
    defined_draws = as.integer(defined_draws),
    total_draws = as.integer(total_draws),
    interval_defined = interval_defined,
    interval_length = if (interval_defined) upper - lower else NA_real_,
    runtime_seconds = as.double(runtime_seconds),
    bb_draws = as.integer(bb_draws),
    stringsAsFactors = FALSE
  )
}

p7_result_record <- function(cell, replication_id, method_id, result,
                             runtime_seconds, bb_draws) {
  p7_interval_record(
    cell, replication_id, method_id, result$status,
    result$lower, result$upper, result$point_estimate,
    result$defined_draws, result$total_draws,
    runtime_seconds, bb_draws
  )
}

p7_npb_percentile_result <- function(draws, point, level = 0.95) {
  finite <- draws[is.finite(draws)]
  total <- length(draws)
  if (!is.finite(point)) {
    return(list(
      status = "UNDEFINED_POINT_ESTIMATE",
      lower = NA_real_, upper = NA_real_, point_estimate = point,
      defined_draws = length(finite), total_draws = total
    ))
  }
  if (length(finite) < max(100L, ceiling(0.90 * total))) {
    return(list(
      status = "INSUFFICIENT_DEFINED_NPB_DRAWS",
      lower = NA_real_, upper = NA_real_, point_estimate = point,
      defined_draws = length(finite), total_draws = total
    ))
  }
  endpoints <- stats::quantile(
    finite, c((1 - level) / 2, (1 + level) / 2),
    names = FALSE, type = 8L, na.rm = FALSE
  )
  list(
    status = if (length(finite) == total) {
      "OK"
    } else {
      "OK_WITH_UNDEFINED_DRAWS"
    },
    lower = endpoints[1L],
    upper = endpoints[2L],
    point_estimate = point,
    defined_draws = length(finite),
    total_draws = total
  )
}

p7_if_wald_result <- function(if_state, n, level = 0.95) {
  point <- if_state$state$H
  if (!identical(if_state$status, "OK")) {
    return(list(
      status = if_state$status, lower = NA_real_, upper = NA_real_,
      point_estimate = point, defined_draws = 0L, total_draws = 0L,
      standard_error = NA_real_
    ))
  }
  centered <- if_state$if_H - mean(if_state$if_H)
  standard_error <- sqrt(sum(centered^2) / (n * (n - 1)))
  if (!is.finite(standard_error) || standard_error <= 0) {
    return(list(
      status = "DEGENERATE_IF_VARIANCE",
      lower = NA_real_, upper = NA_real_,
      point_estimate = point, defined_draws = 0L, total_draws = 0L,
      standard_error = standard_error
    ))
  }
  critical <- stats::qnorm((1 + level) / 2)
  list(
    status = "OK",
    lower = point - critical * standard_error,
    upper = point + critical * standard_error,
    point_estimate = point,
    defined_draws = 0L,
    total_draws = 0L,
    standard_error = standard_error
  )
}

p7_compute_replication <- function(cell, replication_id, spec, authority,
                                   primary_bb_draws = 2000L) {
  started <- proc.time()[["elapsed"]]
  cell$truth_h <- spec$truth$H
  dgp_seed <- p7_seed(
    cell$cell_ordinal, replication_id, 0L, "DGP_DATA",
    authority$protocol
  )
  bb_seed <- p7_seed(
    cell$cell_ordinal, replication_id, 0L, "BB_OUTER",
    authority$protocol
  )
  npb_seed <- p7_seed(
    cell$cell_ordinal, replication_id, 1L, "AUXILIARY",
    authority$protocol
  )

  x <- p7_sample_data(spec, as.integer(cell$n), dgp_seed$scalar, authority)
  n <- nrow(x)
  bb_weights <- p7_dirichlet_weights(
    n, primary_bb_draws, bb_seed$scalar, authority
  )
  bb_started <- proc.time()[["elapsed"]]
  bb_state <- p7_h_draws(x, bb_weights)
  bb_runtime <- proc.time()[["elapsed"]] - bb_started

  root_probability <- rep(1 / n, n)
  if_state <- authority$theory$tv_scale_if_state(
    x, root_probability, authority$theory$tv_default_config()
  )
  point <- if_state$state$H
  point_functional_status <- if (
    is.finite(point) &&
      is.finite(if_state$state$B) &&
      if_state$state$B > 64 * .Machine$double.eps
  ) "OK" else if_state$status

  core_context <- authority$core$v2_new_candidate_context(
    bb_draws = bb_state$H,
    point_estimate = point,
    level = 0.95,
    point_status = point_functional_status,
    minimum_defined_draws = 100L,
    endpoint_clipping = authority$core$v2_endpoint_policy_none()
  )

  raw_started <- proc.time()[["elapsed"]]
  raw <- authority$core$v2_raw_equal_tail_bb(core_context)
  raw_runtime <- proc.time()[["elapsed"]] - raw_started + bb_runtime

  basic_started <- proc.time()[["elapsed"]]
  basic <- authority$core$v2_basic_reflected_bb(core_context)
  basic_runtime <- proc.time()[["elapsed"]] - basic_started + bb_runtime

  student_started <- proc.time()[["elapsed"]]
  student <- authority$adapter$sv_contract_studentized_adapter_v1(
    x = x,
    bb_weights = bb_weights,
    level = 0.95,
    method_id = "analytic_studentized_bb_v1",
    config = authority$studentized$st_default_config(),
    studentized_environment = authority$studentized
  )
  student_runtime <- proc.time()[["elapsed"]] - student_started

  acceleration_started <- proc.time()[["elapsed"]]
  acceleration <- authority$theory$tv_jackknife_acceleration(
    x, authority$theory$tv_default_config()
  )
  bca <- authority$core$v2_bca_bb(
    core_context,
    acceleration_result = acceleration,
    z0_tie_convention = "strict_less"
  )
  bca_runtime <- proc.time()[["elapsed"]] - acceleration_started + bb_runtime

  if_started <- proc.time()[["elapsed"]]
  wald <- p7_if_wald_result(if_state, n, 0.95)
  if_runtime <- proc.time()[["elapsed"]] - if_started

  npb_started <- proc.time()[["elapsed"]]
  npb_weights <- p7_npb_weights(
    n, primary_bb_draws, npb_seed$scalar, authority
  )
  npb_state <- p7_h_draws(x, npb_weights)
  npb <- p7_npb_percentile_result(npb_state$H, point, 0.95)
  npb_runtime <- proc.time()[["elapsed"]] - npb_started

  interval <- rbind(
    p7_result_record(
      cell, replication_id, p7_primary_methods[1L], raw,
      raw_runtime, primary_bb_draws
    ),
    p7_result_record(
      cell, replication_id, p7_primary_methods[2L], basic,
      basic_runtime, primary_bb_draws
    ),
    p7_result_record(
      cell, replication_id, p7_primary_methods[3L], student,
      student_runtime, primary_bb_draws
    ),
    p7_result_record(
      cell, replication_id, p7_primary_methods[4L], bca,
      bca_runtime, primary_bb_draws
    ),
    p7_interval_record(
      cell, replication_id, p7_primary_methods[5L], wald$status,
      wald$lower, wald$upper, wald$point_estimate,
      0L, 0L, if_runtime, 0L
    ),
    p7_interval_record(
      cell, replication_id, p7_primary_methods[6L], npb$status,
      npb$lower, npb$upper, npb$point_estimate,
      npb$defined_draws, npb$total_draws,
      npb_runtime, primary_bb_draws
    )
  )

  root_state <- if_state$state
  if_values <- if_state$if_H
  if_se <- wald$standard_error
  feature <- data.frame(
    schema_version = "paperA-v2-phase07-replication-feature-v1",
    evidence_state = p7_evidence_state,
    cell_ordinal = as.integer(cell$cell_ordinal),
    cell_id = as.character(cell$cell_id),
    family_id = as.character(cell$family_id),
    subfamily_id = as.character(cell$subfamily_id),
    evaluation_domain = as.character(cell$evaluation_domain),
    primary_regular_gate_eligible =
      as.logical(cell$primary_regular_gate_eligible),
    n = as.integer(cell$n),
    j = as.integer(cell$j),
    target_h = as.double(cell$target_h),
    truth_h = as.double(spec$truth$H),
    replication_id = as.integer(replication_id),
    dgp_global_rng_rank = dgp_seed$rank,
    dgp_scalar_seed = dgp_seed$scalar,
    bb_outer_global_rng_rank = bb_seed$rank,
    bb_outer_scalar_seed = bb_seed$scalar,
    npb_global_rng_rank = npb_seed$rank,
    npb_scalar_seed = npb_seed$scalar,
    point_status = as.character(if_state$status),
    point_estimate = as.double(point),
    scale_numerator = as.double(root_state$A),
    scale_denominator = as.double(root_state$B),
    normalized_scale_denominator =
      as.double(root_state$B / choose(ncol(x), 2L)),
    minimum_pair_denominator =
      as.double(min(root_state$pair$denominator)),
    minimum_marginal_gap =
      as.double(root_state$minimum_marginal_gap),
    minimum_item_margin =
      as.double(min(c(root_state$marginal, 1 - root_state$marginal))),
    maximum_item_margin =
      as.double(max(root_state$marginal)),
    if_se = as.double(if_se),
    if_skewness = as.double(p7_skewness(if_values)),
    bb_defined_draws = as.integer(sum(is.finite(bb_state$H))),
    npb_defined_draws = as.integer(sum(is.finite(npb_state$H))),
    elapsed_seconds = as.double(proc.time()[["elapsed"]] - started),
    stringsAsFactors = FALSE
  )

  threshold <- do.call(rbind, lapply(p7_thresholds, function(cutoff) {
    finite <- is.finite(bb_state$H)
    defined <- sum(finite)
    data.frame(
      schema_version = "paperA-v2-phase07-threshold-score-v1",
      evidence_state = p7_evidence_state,
      cell_ordinal = as.integer(cell$cell_ordinal),
      cell_id = as.character(cell$cell_id),
      family_id = as.character(cell$family_id),
      subfamily_id = as.character(cell$subfamily_id),
      evaluation_domain = as.character(cell$evaluation_domain),
      n = as.integer(cell$n),
      j = as.integer(cell$j),
      target_h = as.double(cell$target_h),
      truth_h = as.double(spec$truth$H),
      replication_id = as.integer(replication_id),
      threshold = as.double(cutoff),
      event_truth = as.integer(spec$truth$H > cutoff),
      raw_score = if (defined >= max(100L, ceiling(
        0.90 * primary_bb_draws
      ))) {
        mean(bb_state$H[finite] > cutoff)
      } else {
        NA_real_
      },
      score_status = if (defined == primary_bb_draws) {
        "OK"
      } else if (defined >= max(100L, ceiling(
        0.90 * primary_bb_draws
      ))) {
        "OK_WITH_UNDEFINED_DRAWS"
      } else {
        "INSUFFICIENT_DEFINED_BB_DRAWS"
      },
      defined_draws = as.integer(defined),
      total_draws = as.integer(primary_bb_draws),
      bb_draws = as.integer(primary_bb_draws),
      stringsAsFactors = FALSE
    )
  }))

  list(feature = feature, interval = interval, threshold = threshold)
}

p7_nested_prototype <- function(cell, replication_id, spec, authority) {
  dgp_seed <- p7_seed(
    cell$cell_ordinal, replication_id, 0L, "DGP_DATA",
    authority$protocol
  )
  inner_seed <- p7_seed(
    cell$cell_ordinal, replication_id, 2L, "BB_INNER",
    authority$protocol
  )
  x <- p7_sample_data(spec, as.integer(cell$n), dgp_seed$scalar, authority)
  started <- proc.time()[["elapsed"]]
  result <- authority$experimental$experimental_nested_prepivot_double_bb(
    x = x,
    level = 0.95,
    outer_draws = 200L,
    inner_draws = 100L,
    master_seed = inner_seed$scalar,
    rng_namespace = "paperA-v2-phase07-training-nested-prototype-v1",
    replicate_id = sprintf(
      "C%03d-R%06d", cell$cell_ordinal, replication_id
    ),
    retain_draws = FALSE
  )
  elapsed <- proc.time()[["elapsed"]] - started
  data.frame(
    schema_version = "paperA-v2-phase07-nested-prototype-v1",
    evidence_state = p7_evidence_state,
    cell_ordinal = as.integer(cell$cell_ordinal),
    cell_id = as.character(cell$cell_id),
    family_id = as.character(cell$family_id),
    subfamily_id = as.character(cell$subfamily_id),
    evaluation_domain = as.character(cell$evaluation_domain),
    n = as.integer(cell$n),
    j = as.integer(cell$j),
    target_h = as.double(cell$target_h),
    truth_h = as.double(spec$truth$H),
    replication_id = as.integer(replication_id),
    method_id = "NESTED-PREPIVOT-BB-PROTOTYPE-v1",
    status = as.character(result$status),
    lower = as.double(result$lower),
    upper = as.double(result$upper),
    point_estimate = as.double(result$point_estimate),
    defined_draws = as.integer(result$defined_draws),
    total_draws = as.integer(result$total_draws),
    interval_defined =
      is.finite(result$lower) && is.finite(result$upper) &&
      result$lower <= result$upper,
    interval_length = if (
      is.finite(result$lower) && is.finite(result$upper) &&
        result$lower <= result$upper
    ) result$upper - result$lower else NA_real_,
    outer_draws = 200L,
    inner_draws = 100L,
    bb_inner_global_rng_rank = inner_seed$rank,
    bb_inner_scalar_seed = inner_seed$scalar,
    runtime_seconds = as.double(elapsed),
    stringsAsFactors = FALSE
  )
}
