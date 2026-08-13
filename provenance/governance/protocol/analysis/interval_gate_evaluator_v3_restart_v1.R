# Prospective Paper A minimal-change v3 untouched-test interval gate.
#
# Pure functions only: no path construction, result reader, launcher, method
# selection, or acceptance tuning. The selected primary is supplied by the
# v2 public semantics lock and cannot be reselected here.

p9e_alpha <- 0.05
p9e_equivalence_lower <- 0.925
p9e_equivalence_upper <- 0.975
p9e_catastrophic_lower_min <- 0.90
p9e_failure_rate_max <- 0.01
p9e_failure_upper_max <- 0.02
p9e_efficiency_ratio_max <- 1.10
p9e_expected_regular_cells <- 22L
p9e_expected_families <- 4L
p9e_locked_primary_id <- "P7-FS-WIDTH-RAW-G025-v1"
p9e_locked_regular_cell_ids <- c(
  "DGP-LMCI-v1-SF04__N0060__J03__H1500",
  "DGP-LMCI-v1-SF04__N0120__J05__H2500",
  "DGP-LMCI-v1-SF04__N0250__J05__H2950",
  "DGP-LMCI-v1-SF04__N0250__J10__H2800",
  "DGP-LMCI-v1-SF04__N0500__J10__H3050",
  "DGP-LMCI-v1-SF04__N0500__J20__H4500",
  "DGP-HMTC-v1-SF04__N0060__J03__H1500",
  "DGP-HMTC-v1-SF04__N0120__J05__H2500",
  "DGP-HMTC-v1-SF04__N0250__J05__H2950",
  "DGP-HMTC-v1-SF04__N0250__J10__H2800",
  "DGP-HMTC-v1-SF04__N0500__J10__H3050",
  "DGP-HMTC-v1-SF04__N0500__J20__H4500",
  "DGP-AQNE-v1-SF04__N0060__J03__H1500",
  "DGP-AQNE-v1-SF04__N0120__J05__H2500",
  "DGP-AQNE-v1-SF04__N0250__J05__H2950",
  "DGP-AQNE-v1-SF04__N0250__J10__H2800",
  "DGP-AQNE-v1-SF04__N0500__J10__H3050",
  "DGP-AQNE-v1-SF04__N0500__J20__H4500",
  "DGP-CLDM-v1-SF04__N0060__J03__H1500",
  "DGP-CLDM-v1-SF04__N0120__J05__H2500",
  "DGP-CLDM-v1-SF04__N0250__J05__H2950",
  "DGP-CLDM-v1-SF04__N0250__J10__H2800"
)
p9e_locked_regular_family <- c(
  rep("DGP-LMCI-v1", 6L),
  rep("DGP-HMTC-v1", 6L),
  rep("DGP-AQNE-v1", 6L),
  rep("DGP-CLDM-v1", 4L)
)
names(p9e_locked_regular_family) <- p9e_locked_regular_cell_ids
p9e_locked_stress_inventory <- data.frame(
  method_id = p9e_locked_primary_id,
  family_id = c(
    rep("DGP-LMCI-v1", 2L), rep("DGP-HMTC-v1", 2L),
    rep("DGP-AQNE-v1", 2L), rep("DGP-CLDM-v1", 4L)
  ),
  cell_id = c(
    "DGP-LMCI-v1-SF04__N0060__J20__H3000",
    "DGP-LMCI-v1-SF04__N0120__J03__H3200",
    "DGP-HMTC-v1-SF04__N0060__J20__H3000",
    "DGP-HMTC-v1-SF04__N0120__J03__H3200",
    "DGP-AQNE-v1-SF04__N0060__J20__H3000",
    "DGP-AQNE-v1-SF04__N0120__J03__H3200",
    "DGP-CLDM-v1-SF04__N0060__J20__H3000",
    "DGP-CLDM-v1-SF04__N0120__J03__H3200",
    "DGP-CLDM-v1-SF04__N0500__J10__H3050",
    "DGP-CLDM-v1-SF04__N0500__J20__H4500"
  ),
  subfamily_id = c(
    rep("DGP-LMCI-v1-SF04", 2L),
    rep("DGP-HMTC-v1-SF04", 2L),
    rep("DGP-AQNE-v1-SF04", 2L),
    rep("DGP-CLDM-v1-SF04", 4L)
  ),
  parent_stratum_id = c(
    "STRATUM-STRESS-v1", "STRATUM-NEAR-DENOMINATOR-v1",
    "STRATUM-STRESS-v1", "STRATUM-NEAR-DENOMINATOR-v1",
    "STRATUM-STRESS-v1", "STRATUM-NEAR-DENOMINATOR-v1",
    "STRATUM-STRESS-v1", "STRATUM-NEAR-DENOMINATOR-v1",
    "STRATUM-STRESS-v1", "STRATUM-STRESS-v1"
  ),
  stratum_subtype_id = c(
    "NONE", "STRATUM-NEAR-PAIR-DENOMINATOR-v1",
    "NONE", "STRATUM-NEAR-SCALE-DENOMINATOR-v1",
    "NONE", "STRATUM-NEAR-PAIR-DENOMINATOR-v1",
    "NONE", "STRATUM-NEAR-PAIR-DENOMINATOR-v1",
    "NONE", "NONE"
  ),
  evaluation_domain = "STRESS_DIAGNOSTIC",
  domain_variant = c(
    "base", "near_pair_denominator", "base",
    "near_scale_denominator", "base", "near_pair_denominator",
    "base", "near_pair_denominator", "base", "base"
  ),
  stress_reason = c(
    "LOW_N_HIGH_J", "PAIR_DENOMINATOR_BOUNDARY",
    "LOW_N_HIGH_J", "SCALE_DENOMINATOR_BOUNDARY",
    "LOW_N_HIGH_J", "PAIR_DENOMINATOR_BOUNDARY",
    "STRONG_LOCAL_DEPENDENCE",
    "PAIR_DENOMINATOR_BOUNDARY_AND_STRONG_LOCAL_DEPENDENCE",
    "STRONG_LOCAL_DEPENDENCE", "STRONG_LOCAL_DEPENDENCE"
  ),
  local_strength = c(
    NA_real_, NA_real_, NA_real_, NA_real_, NA_real_, NA_real_,
    0.035, 0.03, 0.03, 0.03
  ),
  scheduled_n = 2000L,
  stringsAsFactors = FALSE
)
p9e_required_comparators <- c(
  "CMP-RAW-BB-EQUAL-TAIL-v1",
  "CMP-BASIC-BB-v1",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",
  "CMP-BCA-BB-v1",
  "CMP-DELTA-IF-WALD-v1",
  "CMP-NPB-PERCENTILE-v1"
)
p9e_optional_comparators <- c(
  "CMP-NPB-BASIC-v1",
  "CMP-NPB-BCA-STANDARD-v1"
)
p9e_expected_interval_integrity_check_ids <- c(
  unlist(lapply(c(
    "PRIMARY_FEATURE",
    "PRIMARY_INTERVAL",
    "WORKER_RECEIPT"
  ), function(role) sprintf("WORKER_%02d_%s", 1:12, role))),
  c(
    "LAUNCH_MANIFEST",
    "RAW_CONTRACT",
    "PUBLIC_LOCK",
    "INTERVAL_SUMMARIZER",
    "INTERVAL_GATE_EVALUATOR",
    "V3_AUTHORITY_RECEIPT",
    "ANALYSIS_FINALIZER",
    "METHOD_LOCK"
  )
)

p9e_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

p9e_assert <- function(ok, code, detail) {
  if (!isTRUE(ok)) p9e_stop(code, detail)
  invisible(TRUE)
}

p9e_wilson_one_sided_lower <- function(successes, trials, alpha) {
  p9e_assert(
    length(successes) == 1L && length(trials) == 1L &&
      is.finite(successes) && is.finite(trials) &&
      trials > 0 && successes >= 0 && successes <= trials &&
      is.finite(alpha) && alpha > 0 && alpha < 1,
    "WILSON_INPUT",
    "Invalid one-sided Wilson input."
  )
  estimate <- successes / trials
  z <- qnorm(1 - alpha)
  denominator <- 1 + z^2 / trials
  centre <- (
    estimate + z^2 / (2 * trials)
  ) / denominator
  half <- z * sqrt(
    estimate * (1 - estimate) / trials +
      z^2 / (4 * trials^2)
  ) / denominator
  max(0, centre - half)
}

p9e_clopper_pearson_upper <- function(failures, trials, alpha) {
  p9e_assert(
    length(failures) == 1L && length(trials) == 1L &&
      is.finite(failures) && is.finite(trials) &&
      trials > 0 && failures >= 0 && failures <= trials &&
      is.finite(alpha) && alpha > 0 && alpha < 1,
    "CLOPPER_PEARSON_INPUT",
    "Invalid one-sided Clopper-Pearson input."
  )
  if (failures == trials) return(1)
  qbeta(1 - alpha, failures + 1, trials - failures)
}

p9e_family_equivalence <- function(estimate, mcse) {
  p9e_assert(
    is.finite(estimate) && is.finite(mcse) && mcse > 0,
    "FAMILY_TOST_INPUT",
    "Family coverage and MCSE must be finite."
  )
  p_lower <- pnorm(
    (estimate - p9e_equivalence_lower) / mcse,
    lower.tail = FALSE
  )
  p_upper <- pnorm(
    (p9e_equivalence_upper - estimate) / mcse,
    lower.tail = FALSE
  )
  c(
    p_lower = p_lower,
    p_upper = p_upper,
    p_equivalence = max(p_lower, p_upper)
  )
}

p9e_required_columns <- function(value, required, label) {
  missing <- setdiff(required, names(value))
  p9e_assert(
    !length(missing),
    "INPUT_SCHEMA",
    paste(label, paste(missing, collapse = ","), sep = ":")
  )
}

p9e_is_sha256 <- function(value) {
  is.character(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    grepl("^[0-9a-f]{64}$", value)
}

p9e_validate_interval_integrity_evidence <- function(value) {
  p9e_assert(
    is.list(value) && !is.logical(value),
    "INTERVAL_INTEGRITY_EVIDENCE",
    "Structured hash-bound interval-only evidence is required."
  )
  required <- c(
    "schema_version", "status", "evidence_scope",
    "primary_replication_keys", "interval_endpoint_rows",
    "prefix_audit_keys", "prefix_primary_replay_interval_rows",
    "regular_primary_keys", "stress_primary_keys",
    "regular_cells", "stress_cells", "hash_checks",
    "threshold_files_excluded_from_interval_integrity",
    "threshold_metric_rows_consumed",
    "threshold_score_values_used_for_selection_or_interval_gate"
  )
  p9e_assert(
    !length(setdiff(required, names(value))),
    "INTERVAL_INTEGRITY_EVIDENCE",
    "Interval-only evidence fields are incomplete."
  )
  checks <- value$hash_checks
  p9e_required_columns(
    checks,
    c(
      "check_id", "evidence_scope", "expected_sha256",
      "observed_sha256", "pass"
    ),
    "interval_integrity_hash_checks"
  )
  valid <- identical(
    value$schema_version,
    "paperA-v3-confirmatory-restart-interval-only-integrity-evidence-v1"
  ) &&
    identical(value$status, "PASS") &&
    identical(value$evidence_scope, "INTERVAL_ONLY") &&
    identical(as.integer(value$primary_replication_keys), 108000L) &&
    identical(as.integer(value$interval_endpoint_rows), 648000L) &&
    identical(as.integer(value$prefix_audit_keys), 0L) &&
    identical(
      as.integer(value$prefix_primary_replay_interval_rows),
      0L
    ) &&
    identical(as.integer(value$regular_primary_keys), 88000L) &&
    identical(as.integer(value$stress_primary_keys), 20000L) &&
    identical(as.integer(value$regular_cells), 22L) &&
    identical(as.integer(value$stress_cells), 10L) &&
    nrow(checks) == length(p9e_expected_interval_integrity_check_ids) &&
    !anyDuplicated(checks$check_id) &&
    identical(
      sort(as.character(checks$check_id), method = "radix"),
      sort(
        p9e_expected_interval_integrity_check_ids,
        method = "radix"
      )
    ) &&
    all(checks$evidence_scope == "INTERVAL_ONLY") &&
    all(vapply(checks$expected_sha256, p9e_is_sha256, logical(1L))) &&
    all(vapply(checks$observed_sha256, p9e_is_sha256, logical(1L))) &&
    all(checks$expected_sha256 == checks$observed_sha256) &&
    all(checks$pass) &&
    isTRUE(value$threshold_files_excluded_from_interval_integrity) &&
    identical(as.integer(value$threshold_metric_rows_consumed), 0L) &&
    isFALSE(
      value$threshold_score_values_used_for_selection_or_interval_gate
    )
  p9e_assert(
    valid,
    "INTERVAL_INTEGRITY_EVIDENCE",
    "Hash-bound interval-only evidence failed closed."
  )
  TRUE
}

p9e_validate_stress_evidence <- function(
    stress_evidence,
    reported_stress_cells) {
  p9e_assert(
    is.data.frame(stress_evidence) && !is.logical(stress_evidence),
    "STRESS_EVIDENCE",
    "Structured ten-cell stress evidence is required."
  )
  metadata_fields <- c(
    "method_id", "family_id", "cell_id", "subfamily_id",
    "parent_stratum_id", "stratum_subtype_id", "evaluation_domain",
    "domain_variant", "stress_reason", "local_strength", "scheduled_n"
  )
  metric_fields <- c(
    "primary_regular_gate_eligible", "covered_n", "defined_n",
    "numerical_failure_n", "total_undefined_n",
    "unconditional_coverage", "conditional_mean_length"
  )
  fields <- c(metadata_fields, metric_fields)
  p9e_required_columns(stress_evidence, fields, "stress_evidence")
  p9e_required_columns(
    reported_stress_cells,
    fields,
    "reported_method_stress_cells"
  )
  expected_methods <- c(
    p9e_locked_primary_id,
    p9e_required_comparators
  )
  observed <- stress_evidence[
    order(
      stress_evidence$method_id,
      stress_evidence$cell_id,
      method = "radix"
    ),
    fields,
    drop = FALSE
  ]
  expected <- reported_stress_cells[
    order(
      reported_stress_cells$method_id,
      reported_stress_cells$cell_id,
      method = "radix"
    ),
    fields,
    drop = FALSE
  ]
  authority <- do.call(rbind, lapply(expected_methods, function(method_id) {
    value <- p9e_locked_stress_inventory
    value$method_id <- method_id
    value
  }))
  authority <- authority[
    order(
      authority$method_id,
      authority$cell_id,
      method = "radix"
    ),
    metadata_fields,
    drop = FALSE
  ]
  frame_exact <- function(left, right) {
    comparison_fields <- intersect(names(left), names(right))
    nrow(left) == nrow(right) &&
      all(vapply(comparison_fields, function(field) {
        identical(
          as.character(left[[field]]),
          as.character(right[[field]])
        )
      }, logical(1L)))
  }
  observed_metadata <- observed[, metadata_fields, drop = FALSE]
  method_cell_key <- paste(
    observed$method_id,
    observed$cell_id,
    sep = "::"
  )
  integer_metric_fields <- c(
    "scheduled_n", "covered_n", "defined_n",
    "numerical_failure_n", "total_undefined_n"
  )
  metric_counts_valid <- all(vapply(
    integer_metric_fields,
    function(field) {
      all(is.finite(observed[[field]])) &&
        all(observed[[field]] == floor(observed[[field]])) &&
        all(observed[[field]] >= 0) &&
        all(observed[[field]] <= observed$scheduled_n)
    },
    logical(1L)
  )) &&
    all(observed$scheduled_n == 2000L) &&
    all(observed$covered_n <= observed$defined_n) &&
    all(observed$numerical_failure_n <= observed$total_undefined_n) &&
    all(
      observed$total_undefined_n ==
        observed$scheduled_n - observed$defined_n
    ) &&
    all(
      abs(
        observed$unconditional_coverage -
          observed$covered_n / observed$scheduled_n
      ) <= 1e-15
    ) &&
    all(
      (
        observed$defined_n == 0L &
          is.na(observed$conditional_mean_length)
      ) |
        (
          observed$defined_n > 0L &
            is.finite(observed$conditional_mean_length) &
            observed$conditional_mean_length >= 0
        )
    )
  method_grid_exact <-
    setequal(observed$method_id, expected_methods) &&
    all(vapply(expected_methods, function(method_id) {
      dat <- observed[
        observed$method_id == method_id,
        ,
        drop = FALSE
      ]
      nrow(dat) == 10L &&
        setequal(dat$cell_id, p9e_locked_stress_inventory$cell_id)
    }, logical(1L)))
  exact <- nrow(observed) == 70L &&
    nrow(expected) == 70L &&
    nrow(authority) == 70L &&
    !anyDuplicated(method_cell_key) &&
    !anyDuplicated(paste(
      expected$method_id,
      expected$cell_id,
      sep = "::"
    )) &&
    all(observed$evaluation_domain == "STRESS_DIAGNOSTIC") &&
    all(expected$evaluation_domain == "STRESS_DIAGNOSTIC") &&
    all(!observed$primary_regular_gate_eligible) &&
    method_grid_exact &&
    metric_counts_valid &&
    frame_exact(observed, expected) &&
    frame_exact(observed_metadata, authority)
  p9e_assert(
    exact,
    "STRESS_EVIDENCE",
    paste(
      "Stress evidence must contain all seven reported interval methods",
      "by all ten locked cells, with exact design metadata and cell metrics."
    )
  )
  TRUE
}

p9e_evaluate_interval_gate <- function(
    selected_primary_id,
    primary_cell_metrics,
    primary_family_metrics,
    efficiency_metrics,
    interval_integrity_evidence,
    stress_evidence) {
  p9e_assert(
    is.character(selected_primary_id) &&
      length(selected_primary_id) == 1L &&
      identical(selected_primary_id, p9e_locked_primary_id),
    "PRIMARY_LOCK",
    "The v2-validation-selected primary ID is invalid."
  )
  p9e_required_columns(
    primary_cell_metrics,
    c(
      "method_id", "family_id", "cell_id", "evaluation_domain",
      "scheduled_n", "covered_n", "numerical_failure_n",
      "total_undefined_n"
    ),
    "primary_cell_metrics"
  )
  interval_integrity_pass <-
    p9e_validate_interval_integrity_evidence(
      interval_integrity_evidence
    )
  p9e_required_columns(
    primary_family_metrics,
    c(
      "method_id", "family_id",
      "family_macro_unconditional_coverage",
      "family_macro_coverage_mcse"
    ),
    "primary_family_metrics"
  )
  p9e_required_columns(
    efficiency_metrics,
    c(
      "primary_method_id", "comparator_id", "family_id",
      "comparator_same_gate_eligible", "distinct_from_primary",
      "log_length_ratio", "log_length_ratio_mcse"
    ),
    "efficiency_metrics"
  )

  cells <- primary_cell_metrics[
    primary_cell_metrics$method_id == selected_primary_id &
      primary_cell_metrics$evaluation_domain == "PRIMARY_REGULAR",
    ,
    drop = FALSE
  ]
  stress_cells <- primary_cell_metrics[
    primary_cell_metrics$method_id == selected_primary_id &
      primary_cell_metrics$evaluation_domain == "STRESS_DIAGNOSTIC",
    ,
    drop = FALSE
  ]
  reported_stress_cells <- primary_cell_metrics[
    primary_cell_metrics$method_id %in% c(
      p9e_locked_primary_id,
      p9e_required_comparators
    ) &
      primary_cell_metrics$evaluation_domain == "STRESS_DIAGNOSTIC",
    ,
    drop = FALSE
  ]
  stress_reporting_pass <- p9e_validate_stress_evidence(
    stress_evidence,
    reported_stress_cells
  )
  regular_stress_separation_pass <-
    nrow(stress_cells) == 10L &&
    !anyDuplicated(stress_cells$cell_id) &&
    !length(intersect(cells$cell_id, stress_cells$cell_id)) &&
    all(cells$evaluation_domain == "PRIMARY_REGULAR") &&
    all(stress_cells$evaluation_domain == "STRESS_DIAGNOSTIC")
  p9e_assert(
    nrow(cells) == p9e_expected_regular_cells &&
      !anyDuplicated(cells$cell_id) &&
      length(unique(cells$family_id)) == p9e_expected_families &&
      setequal(cells$cell_id, p9e_locked_regular_cell_ids) &&
      all(
        as.character(cells$family_id) ==
          unname(p9e_locked_regular_family[cells$cell_id])
      ),
    "PRIMARY_CELL_COMPLETENESS",
    "Expected exactly 22 distinct primary regular cells in four families."
  )
  p9e_assert(
    all(is.finite(cells$scheduled_n)) &&
      all(cells$scheduled_n == 4000L) &&
      identical(sum(as.integer(cells$scheduled_n)), 88000L) &&
      all(stress_cells$scheduled_n == 2000L) &&
      identical(sum(as.integer(stress_cells$scheduled_n)), 20000L) &&
      all(vapply(
        c(
          "covered_n",
          "numerical_failure_n",
          "total_undefined_n"
        ),
        function(field) {
          all(is.finite(cells[[field]])) &&
            all(cells[[field]] >= 0) &&
            all(cells[[field]] == floor(cells[[field]])) &&
            all(cells[[field]] <= cells$scheduled_n)
        },
        logical(1L)
      )),
    "PRIMARY_CELL_COUNT_CONTRACT",
    paste(
      "The frozen SF04 schedule requires 4,000 keys in every regular",
      "cell and 2,000 keys in every stress cell; event counts must be",
      "exact bounded integers."
    )
  )
  alpha_cell <- p9e_alpha / p9e_expected_regular_cells
  cells$unconditional_coverage <-
    cells$covered_n / cells$scheduled_n
  cells$coverage_wilson_lower <- mapply(
    p9e_wilson_one_sided_lower,
    cells$covered_n,
    cells$scheduled_n,
    MoreArgs = list(alpha = alpha_cell)
  )
  cells$catastrophic_pass <-
    cells$coverage_wilson_lower >= p9e_catastrophic_lower_min
  cells$numerical_failure_rate <-
    cells$numerical_failure_n / cells$scheduled_n
  cells$numerical_failure_cp_upper <- mapply(
    p9e_clopper_pearson_upper,
    cells$numerical_failure_n,
    cells$scheduled_n,
    MoreArgs = list(alpha = alpha_cell)
  )
  cells$numerical_failure_pass <-
    cells$numerical_failure_rate <= p9e_failure_rate_max &
    cells$numerical_failure_cp_upper <= p9e_failure_upper_max
  cells$total_undefined_rate <-
    cells$total_undefined_n / cells$scheduled_n
  cells$total_undefined_cp_upper <- mapply(
    p9e_clopper_pearson_upper,
    cells$total_undefined_n,
    cells$scheduled_n,
    MoreArgs = list(alpha = alpha_cell)
  )
  cells$total_undefined_pass <-
    cells$total_undefined_rate <= p9e_failure_rate_max &
    cells$total_undefined_cp_upper <= p9e_failure_upper_max

  families <- primary_family_metrics[
    primary_family_metrics$method_id == selected_primary_id,
    ,
    drop = FALSE
  ]
  p9e_assert(
    nrow(families) == p9e_expected_families &&
      !anyDuplicated(families$family_id),
    "PRIMARY_FAMILY_COMPLETENESS",
    "Expected exactly four primary regular family rows."
  )
  recomputed_family <- do.call(rbind, lapply(
    sort(unique(cells$family_id), method = "radix"),
    function(family_id) {
      dat <- cells[cells$family_id == family_id, , drop = FALSE]
      coverage <- dat$covered_n / dat$scheduled_n
      data.frame(
        family_id = family_id,
        family_macro_unconditional_coverage = mean(coverage),
        family_macro_coverage_mcse = sqrt(sum(
          coverage * (1 - coverage) / dat$scheduled_n
        )) / nrow(dat),
        stringsAsFactors = FALSE
      )
    }
  ))
  family_match <- match(families$family_id, recomputed_family$family_id)
  p9e_assert(
    all(abs(
      families$family_macro_unconditional_coverage -
        recomputed_family$family_macro_unconditional_coverage[family_match]
    ) <= 1e-15) &&
      all(abs(
        families$family_macro_coverage_mcse -
          recomputed_family$family_macro_coverage_mcse[family_match]
      ) <= 1e-15),
    "FAMILY_METRIC_RECOMPUTATION_MISMATCH",
    paste(
      "Supplied family macro/MCSE differs from exact recomputation",
      "from the 22 scheduled/covered cell counts."
    )
  )
  families$family_macro_unconditional_coverage <-
    recomputed_family$family_macro_unconditional_coverage[family_match]
  families$family_macro_coverage_mcse <-
    recomputed_family$family_macro_coverage_mcse[family_match]
  valid_tost <- is.finite(
    families$family_macro_unconditional_coverage
  ) &
    is.finite(families$family_macro_coverage_mcse) &
    families$family_macro_coverage_mcse > 0
  tost <- matrix(
    1,
    nrow = nrow(families),
    ncol = 3L,
    dimnames = list(
      NULL,
      c("p_lower", "p_upper", "p_equivalence")
    )
  )
  if (any(valid_tost)) {
    tost[valid_tost, ] <- t(vapply(
      which(valid_tost),
      function(ii) p9e_family_equivalence(
        families$family_macro_unconditional_coverage[[ii]],
        families$family_macro_coverage_mcse[[ii]]
      ),
      numeric(3L)
    ))
  }
  families$p_lower <- tost[, "p_lower"]
  families$p_upper <- tost[, "p_upper"]
  families$p_equivalence <- tost[, "p_equivalence"]
  families$p_equivalence_holm <- p.adjust(
    families$p_equivalence,
    method = "holm"
  )
  families$coverage_equivalence_pass <-
    families$p_equivalence_holm <= p9e_alpha

  family_ids <- sort(unique(cells$family_id), method = "radix")
  efficiency_scope <- efficiency_metrics[
    efficiency_metrics$primary_method_id == selected_primary_id,
    ,
    drop = FALSE
  ]
  observed_comparators <- unique(efficiency_scope$comparator_id)
  comparison_key <- paste(
    efficiency_scope$comparator_id,
    efficiency_scope$family_id,
    sep = "::"
  )
  allowed_comparators <- c(
    p9e_required_comparators,
    p9e_optional_comparators
  )
  comparator_grid_complete <-
    all(p9e_required_comparators %in% observed_comparators) &&
    all(observed_comparators %in% allowed_comparators) &&
    !anyDuplicated(comparison_key) &&
    all(vapply(observed_comparators, function(comparator_id) {
      dat <- efficiency_scope[
        efficiency_scope$comparator_id == comparator_id,
        ,
        drop = FALSE
      ]
      nrow(dat) == p9e_expected_families &&
        setequal(dat$family_id, family_ids) &&
        length(unique(dat$comparator_same_gate_eligible)) == 1L &&
        length(unique(dat$distinct_from_primary)) == 1L &&
        identical(
          unique(dat$distinct_from_primary),
          comparator_id != selected_primary_id
        )
    }, logical(1L)))
  distinct_eligible <- efficiency_scope[
    efficiency_scope$comparator_same_gate_eligible &
      efficiency_scope$distinct_from_primary,
    ,
    drop = FALSE
  ]
  eligible_ids <- unique(distinct_eligible$comparator_id)
  eligible_family_complete <-
    length(eligible_ids) >= 1L &&
    all(vapply(eligible_ids, function(comparator_id) {
      dat <- distinct_eligible[
        distinct_eligible$comparator_id == comparator_id,
        ,
        drop = FALSE
      ]
      nrow(dat) == p9e_expected_families &&
        !anyDuplicated(dat$family_id) &&
        setequal(dat$family_id, family_ids)
    }, logical(1L)))
  efficiency_input_valid <- nrow(distinct_eligible) > 0L &&
    all(is.finite(distinct_eligible$log_length_ratio)) &&
    all(is.finite(distinct_eligible$log_length_ratio_mcse)) &&
    all(distinct_eligible$log_length_ratio_mcse > 0)
  efficiency_reference_pass <- comparator_grid_complete &&
    eligible_family_complete
  if (
    comparator_grid_complete &&
      eligible_family_complete &&
      efficiency_input_valid
  ) {
    distinct_eligible$p_noninferiority <- pnorm(
      (
        distinct_eligible$log_length_ratio -
          log(p9e_efficiency_ratio_max)
      ) / distinct_eligible$log_length_ratio_mcse
    )
    distinct_eligible$p_noninferiority_holm <- p.adjust(
      distinct_eligible$p_noninferiority,
      method = "holm"
    )
    distinct_eligible$efficiency_noninferiority_pass <-
      distinct_eligible$p_noninferiority_holm <= p9e_alpha
    efficiency_pass <- all(
      distinct_eligible$efficiency_noninferiority_pass
    )
  } else {
    distinct_eligible$p_noninferiority <- rep(
      NA_real_,
      nrow(distinct_eligible)
    )
    distinct_eligible$p_noninferiority_holm <- rep(
      NA_real_,
      nrow(distinct_eligible)
    )
    distinct_eligible$efficiency_noninferiority_pass <- rep(
      FALSE,
      nrow(distinct_eligible)
    )
    efficiency_pass <- FALSE
  }

  criterion <- data.frame(
    criterion_id = c(
      "ACC-INTEGRITY-001",
      "ACC-TEST-COV-001",
      "ACC-TEST-CAT-001",
      "ACC-TEST-FAIL-001",
      "ACC-TEST-DEFINED-001",
      "ACC-TEST-EFF-001",
      "ACC-TEST-EFF-002",
      "ACC-STRESS-001",
      "ACC-STRESS-002"
    ),
    pass = c(
      interval_integrity_pass && comparator_grid_complete,
      all(families$coverage_equivalence_pass),
      all(cells$catastrophic_pass),
      all(cells$numerical_failure_pass),
      all(cells$total_undefined_pass),
      efficiency_pass,
      efficiency_reference_pass,
      stress_reporting_pass,
      regular_stress_separation_pass
    ),
    blocking = TRUE,
    stringsAsFactors = FALSE
  )
  final_pass <- all(criterion$pass)
  list(
    schema_version =
      "paperA-v2-phase09-interval-gate-evaluator-output-v1",
    status = if (final_pass) "PASS" else "FAIL",
    gate_id = if (final_pass) {
      "G-V3.1 INTERVAL_POSITIVE"
    } else {
      "G-V3.1 INTERVAL_NOT_POSITIVE"
    },
    selected_primary_id = selected_primary_id,
    criterion = criterion,
    cell_evidence = cells,
    family_evidence = families,
    efficiency_evidence = distinct_eligible,
    efficiency_comparator_grid_complete = comparator_grid_complete,
    efficiency_eligible_family_complete = eligible_family_complete,
    interval_only_integrity_evidence = interval_integrity_evidence,
    stress_evidence = stress_evidence,
    no_reselection_performed = TRUE,
    acceptance_threshold_modified = FALSE,
    threshold_score_used_in_interval_gate = FALSE,
    fail_consequence = if (final_pass) {
      "PROCEED_TO_LOCKED_POSITIVE_CLAIM_INTERPRETATION"
    } else {
      "CLOSE_PAPER_A_V3_POSITIVE_BRANCH_AND_TRANSFER_TO_DEVELOPMENT"
    }
  )
}
