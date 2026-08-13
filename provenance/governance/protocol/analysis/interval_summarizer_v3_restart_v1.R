# Prospective untouched-test interval summarizer, frozen in Phase 8.
#
# It contains no default result path. A caller must first pass the independent
# v3 authority receipt and then supply the parsed endpoint table, test allocation,
# raw contract, and public semantics lock explicitly.

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

p9s_expected_cells <- 32L
p9s_expected_regular_cells <- 22L
p9s_expected_stress_cells <- 10L
p9s_expected_replication_keys <- 108000L
p9s_required_comparators <- c(
  "CMP-RAW-BB-EQUAL-TAIL-v1",
  "CMP-BASIC-BB-v1",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",
  "CMP-BCA-BB-v1",
  "CMP-DELTA-IF-WALD-v1",
  "CMP-NPB-PERCENTILE-v1"
)
p9s_optional_comparators <- c(
  "CMP-NPB-BASIC-v1",
  "CMP-NPB-BCA-STANDARD-v1"
)

p9s_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

p9s_assert <- function(ok, code, detail) {
  if (!isTRUE(ok)) p9s_stop(code, detail)
  invisible(TRUE)
}

p9s_sha256 <- function(path) {
  p9s_assert(file.exists(path), "LOCKED_FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

p9s_load_bound_public_lock <- function(
    public_lock_path,
    gv28_authorization,
    summarizer_path) {
  p9s_assert(
    is.list(gv28_authorization) &&
      identical(gv28_authorization$status, "PASS") &&
      is.list(gv28_authorization$locks),
    "GV28_AUTHORIZATION_REQUIRED",
    "The exact pinned v3 authorization must be supplied."
  )
  expected_public <- gv28_authorization$locks$
    public_semantics_lock_sha256
  expected_analysis <- gv28_authorization$locks$
    test_analysis_code_lock_sha256
  p9s_assert(
    is.character(expected_public) &&
      length(expected_public) == 1L &&
      grepl("^[0-9a-f]{64}$", expected_public) &&
      is.character(expected_analysis) &&
      length(expected_analysis) == 1L &&
      grepl("^[0-9a-f]{64}$", expected_analysis),
    "GV28_LOCK_VALUE_INVALID",
    "Public-semantics and analysis-code hashes must be lowercase SHA-256."
  )
  p9s_assert(
    identical(p9s_sha256(public_lock_path), expected_public),
    "PUBLIC_LOCK_HASH_DRIFT",
    public_lock_path
  )
  p9s_assert(
    identical(p9s_sha256(summarizer_path), expected_analysis),
    "ANALYSIS_CODE_HASH_DRIFT",
    summarizer_path
  )
  p9s_assert(
    requireNamespace("jsonlite", quietly = TRUE),
    "MISSING_PACKAGE",
    "jsonlite"
  )
  jsonlite::read_json(public_lock_path, simplifyVector = TRUE)
}

p9s_parse_integer <- function(value, label) {
  blank <- !nzchar(value)
  p9s_assert(
    all(blank | grepl("^-?[0-9]+$", value)),
    "INTEGER_TOKEN",
    label
  )
  output <- rep(NA_integer_, length(value))
  output[!blank] <- as.integer(value[!blank])
  p9s_assert(
    all(blank | !is.na(output)),
    "INTEGER_RANGE",
    label
  )
  output
}

p9s_parse_double <- function(value, label) {
  blank <- !nzchar(value)
  valid_hex <- grepl(
    "^[+-]?0[xX][0-9a-fA-F]+([.][0-9a-fA-F]*)?[pP][+-][0-9]+$",
    value
  )
  p9s_assert(
    all(blank | valid_hex),
    "C99_BINARY64_TOKEN",
    label
  )
  output <- rep(NA_real_, length(value))
  output[!blank] <- suppressWarnings(as.numeric(value[!blank]))
  p9s_assert(
    all(blank | is.finite(output)),
    "BINARY64_PARSE",
    label
  )
  output
}

p9s_parse_logical <- function(value, label) {
  text <- toupper(trimws(value))
  output <- rep(NA, length(text))
  output[text %in% c("TRUE", "T", "1")] <- TRUE
  output[text %in% c("FALSE", "F", "0")] <- FALSE
  p9s_assert(!anyNA(output), "LOGICAL_TOKEN", label)
  output
}

p9s_endpoint_columns <- c(
  "schema_version", "evidence_state", "cell_ordinal", "cell_id",
  "family_id", "subfamily_id", "evaluation_domain",
  "primary_regular_gate_eligible", "n", "j", "target_h", "truth_h",
  "replication_id", "method_id", "status", "lower", "upper",
  "point_estimate", "defined_draws", "total_draws", "interval_defined",
  "interval_length", "runtime_seconds", "bb_draws"
)

p9s_read_endpoint_csv_typed <- function(path) {
  p9s_assert(file.exists(path), "ENDPOINT_FILE_MISSING", path)
  data <- read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    colClasses = "character",
    na.strings = character(),
    quote = "\"",
    comment.char = ""
  )
  p9s_assert(
    identical(names(data), p9s_endpoint_columns),
    "ENDPOINT_COLUMN_CONTRACT",
    paste(p9s_endpoint_columns, collapse = ",")
  )
  for (field in c(
    "cell_ordinal", "n", "j", "replication_id",
    "defined_draws", "total_draws", "bb_draws"
  )) {
    data[[field]] <- p9s_parse_integer(data[[field]], field)
  }
  for (field in c(
    "target_h", "truth_h", "lower", "upper", "point_estimate",
    "interval_length", "runtime_seconds"
  )) {
    data[[field]] <- p9s_parse_double(data[[field]], field)
  }
  data$primary_regular_gate_eligible <- p9s_parse_logical(
    data$primary_regular_gate_eligible,
    "primary_regular_gate_eligible"
  )
  data$interval_defined <- p9s_parse_logical(
    data$interval_defined,
    "interval_defined"
  )
  data
}

p9s_validate_truth_h <- function(endpoints, test_allocation, index) {
  p9s_assert(
    "truth_h" %in% names(test_allocation) &&
      all(is.finite(test_allocation$truth_h)),
    "TEST_TRUTH_AUTHORITY_MISSING",
    "The launch-locked SF04 truth_h registry is required."
  )
  expected <- as.numeric(test_allocation$truth_h[index])
  p9s_assert(
    all(is.finite(endpoints$truth_h)) &&
      identical(as.double(endpoints$truth_h), as.double(expected)),
    "TEST_TRUTH_H_MISMATCH",
    "Endpoint truth_h differs from the launch-locked DGP truth oracle."
  )
  invisible(TRUE)
}

p9s_validate_endpoint_input <- function(
    endpoints,
    allocation,
    contract,
    public_lock) {
  p9s_assert(
    identical(names(endpoints), p9s_endpoint_columns),
    "ENDPOINT_COLUMN_CONTRACT",
    "Endpoint columns changed."
  )
  p9s_assert(
    all(endpoints$evidence_state == "UNTOUCHED_TEST") &&
      length(unique(endpoints$schema_version)) == 1L &&
      identical(
        unique(endpoints$schema_version),
        "paperA-v3-confirmatory-restart-interval-endpoint-v1"
      ),
    "TEST_EVIDENCE_CONTRACT",
    "Only the frozen untouched-test endpoint schema is accepted."
  )
  test_allocation <- allocation[
    allocation$evidence_state == "UNTOUCHED_TEST",
    ,
    drop = FALSE
  ]
  test_allocation <- test_allocation[
    order(test_allocation$cell_ordinal),
    ,
    drop = FALSE
  ]
  p9s_assert(
    nrow(test_allocation) == p9s_expected_cells &&
      identical(as.integer(test_allocation$cell_ordinal), 96:127) &&
      sum(test_allocation$evaluation_domain == "PRIMARY_REGULAR") ==
        p9s_expected_regular_cells &&
      sum(test_allocation$evaluation_domain == "STRESS_DIAGNOSTIC") ==
        p9s_expected_stress_cells,
    "TEST_ALLOCATION",
    "Expected 32 cells at ordinals 96:127 (22 regular, 10 stress)."
  )
  p9s_assert(
    setequal(unique(endpoints$cell_id), test_allocation$cell_id),
    "TEST_CELL_SET",
    "Endpoint cells differ from the untouched allocation."
  )
  index <- match(endpoints$cell_id, test_allocation$cell_id)
  for (field in c(
    "cell_ordinal", "family_id", "subfamily_id", "evaluation_domain",
    "n", "j", "primary_regular_gate_eligible"
  )) {
    p9s_assert(
      all(as.character(endpoints[[field]]) ==
        as.character(test_allocation[[field]][index])),
      "TEST_CELL_METADATA",
      field
    )
  }
  p9s_assert(
    all(abs(
      endpoints$target_h -
        as.numeric(test_allocation$target_h[index])
    ) <= 1e-15),
    "TEST_TARGET_H",
    "target_h differs from allocation."
  )
  p9s_validate_truth_h(endpoints, test_allocation, index)
  key <- paste(
    endpoints$cell_id,
    endpoints$replication_id,
    endpoints$method_id,
    sep = "::"
  )
  p9s_assert(
    !anyDuplicated(key),
    "TEST_DUPLICATE_ENDPOINT",
    "Duplicate cell/replication/method endpoint."
  )
  observed_methods <- unique(endpoints$method_id)
  p9s_assert(
    all(p9s_required_comparators %in% observed_methods) &&
      all(observed_methods %in% c(
        p9s_required_comparators,
        p9s_optional_comparators
      )),
    "TEST_METHOD_SET",
    "Required comparator missing or undeclared method present."
  )
  replication_key <- paste(
    endpoints$cell_id,
    endpoints$replication_id,
    sep = "::"
  )
  p9s_assert(
    length(unique(replication_key)) == p9s_expected_replication_keys,
    "TEST_REPLICATION_KEYS",
    "Expected exactly 108,000 untouched-test replication keys."
  )
  for (method_id in observed_methods) {
    method <- endpoints[endpoints$method_id == method_id, , drop = FALSE]
    method_key <- paste(
      method$cell_id, method$replication_id, sep = "::"
    )
    p9s_assert(
      length(unique(method_key)) == p9s_expected_replication_keys,
      "TEST_METHOD_COMPLETENESS",
      method_id
    )
    for (cell_id in test_allocation$cell_id) {
      expected_ids <- seq_len(as.integer(
        test_allocation$replications[
          test_allocation$cell_id == cell_id
        ]
      ))
      observed_ids <- sort(unique(
        method$replication_id[method$cell_id == cell_id]
      ))
      p9s_assert(
        identical(as.integer(observed_ids), as.integer(expected_ids)),
        "TEST_CELL_REPLICATION_SCHEDULE",
        paste(method_id, cell_id, sep = "::")
      )
    }
  }
  geometry <- is.finite(endpoints$lower) &
    is.finite(endpoints$upper) &
    endpoints$lower <= endpoints$upper
  expected_length <- endpoints$upper - endpoints$lower
  length_tolerance <- 16 * .Machine$double.eps *
    pmax(1, abs(expected_length))
  p9s_assert(
    all(endpoints$interval_defined == geometry),
    "TEST_INTERVAL_DEFINED_FLAG",
    "interval_defined must exactly equal finite ordered endpoint geometry."
  )
  p9s_assert(
    all(
      (geometry &
        is.finite(endpoints$interval_length) &
        abs(endpoints$interval_length - expected_length) <=
          length_tolerance) |
        (!geometry & is.na(endpoints$interval_length))
    ),
    "TEST_INTERVAL_LENGTH_GEOMETRY",
    "Stored length must equal upper-lower, or be absent for invalid geometry."
  )
  p9s_assert(
    identical(
      contract$schema_version,
      "paperA-v3-confirmatory-restart-raw-data-contract-v1"
    ) &&
      identical(
        contract$evidence_stage %||% contract$evidence_state,
        "UNTOUCHED_TEST"
      ) &&
      identical(
        as.integer(
          contract$scope$scheduled_replication_keys %||%
            contract$scope$replication_keys
        ),
        p9s_expected_replication_keys
      ),
    "TEST_RAW_CONTRACT",
    "Untouched-test raw contract is not the frozen 108,000-key contract."
  )
  expected_base <- c(
    "P7-FS-WIDTH-RAW-G025-v1" =
      "CMP-RAW-BB-EQUAL-TAIL-v1",
    "P7-FS-WIDTH-BASIC-G100-v1" =
      "CMP-BASIC-BB-v1"
  )
  expected_gamma <- c(
    "P7-FS-WIDTH-RAW-G025-v1" = 0.25,
    "P7-FS-WIDTH-BASIC-G100-v1" = 1.00
  )
  candidate_id <- public_lock$primary_interval$candidate_id
  p9s_assert(
    identical(
      public_lock$schema_version,
      "paperA-v2-phase08-public-method-semantics-lock-v1"
    ) &&
      identical(public_lock$status, "PASS") &&
      is.character(candidate_id) &&
      length(candidate_id) == 1L &&
      !is.na(candidate_id) &&
      candidate_id %in% c(
        "P7-FS-WIDTH-RAW-G025-v1",
        "P7-FS-WIDTH-BASIC-G100-v1"
      ) &&
      identical(
        public_lock$primary_interval$base_method_id,
        unname(expected_base[[candidate_id]])
      ) &&
      identical(
        as.numeric(public_lock$primary_interval$fixed_gamma),
        unname(expected_gamma[[candidate_id]])
      ) &&
      identical(
        as.numeric(public_lock$primary_interval$interval_level),
        0.95
      ) &&
      identical(
        public_lock$primary_interval$endpoint_clipping,
        "NONE"
      ) &&
      identical(
        public_lock$primary_interval$per_replication_method_cascade,
        "FORBIDDEN"
      ) &&
      isFALSE(public_lock$primary_interval$reselect_in_test) &&
      isFALSE(
        public_lock$threshold_score$
          validation_or_test_refit_allowed
      ) &&
      isFALSE(
        public_lock$threshold_score$
          posterior_probability_claim_allowed
      ) &&
      isFALSE(public_lock$method_modification_after_lock_allowed) &&
      isFALSE(public_lock$acceptance_modification_after_lock_allowed),
    "PUBLIC_METHOD_LOCK",
    "Public method semantics differ from the frozen candidate contract."
  )
  invisible(test_allocation)
}

p9s_derive_primary <- function(endpoints, public_lock) {
  interval <- public_lock$primary_interval
  base <- endpoints[
    endpoints$method_id == interval$base_method_id,
    ,
    drop = FALSE
  ]
  p9s_assert(
    nrow(base) == p9s_expected_replication_keys,
    "PRIMARY_BASE_COMPLETENESS",
    interval$base_method_id
  )
  gamma <- as.numeric(interval$fixed_gamma)
  multiplier <- 1 + gamma / sqrt(base$n)
  midpoint <- (base$lower + base$upper) / 2
  half_width <- (base$upper - base$lower) / 2
  valid <- base$interval_defined &
    is.finite(midpoint) &
    is.finite(half_width) &
    half_width >= 0
  base$lower[valid] <- midpoint[valid] -
    multiplier[valid] * half_width[valid]
  base$upper[valid] <- midpoint[valid] +
    multiplier[valid] * half_width[valid]
  base$interval_length[valid] <-
    base$upper[valid] - base$lower[valid]
  base$method_id <- interval$candidate_id
  base
}

p9s_status_category <- function(status, contract) {
  success <- as.character(contract$status_taxonomy$success_exact)
  structural <- as.character(
    contract$status_taxonomy$structural_undefined_exact
  )
  ifelse(
    status %in% success,
    "SUCCESS",
    ifelse(
      status %in% structural,
      "STRUCTURAL_UNDEFINED",
      "NUMERICAL_FAILURE"
    )
  )
}

p9s_endpoint_state <- function(endpoints, contract) {
  category <- p9s_status_category(endpoints$status, contract)
  geometry <- is.finite(endpoints$lower) &
    is.finite(endpoints$upper) &
    endpoints$lower <= endpoints$upper
  defined <- category == "SUCCESS" & geometry
  list(
    category = category,
    geometry = geometry,
    defined = defined,
    interval_length = ifelse(
      geometry,
      endpoints$upper - endpoints$lower,
      NA_real_
    ),
    numerical_failure = category == "NUMERICAL_FAILURE" |
      (category == "SUCCESS" & !geometry),
    total_undefined = !defined
  )
}

p9s_cell_metrics <- function(endpoints, contract) {
  state <- p9s_endpoint_state(endpoints, contract)
  defined <- state$defined
  covered <- defined &
    endpoints$truth_h >= endpoints$lower &
    endpoints$truth_h <= endpoints$upper
  key <- interaction(
    endpoints$method_id,
    endpoints$family_id,
    endpoints$cell_id,
    drop = TRUE,
    lex.order = TRUE
  )
  rows <- lapply(split(seq_len(nrow(endpoints)), key), function(index) {
    dat <- endpoints[index, , drop = FALSE]
    dat_defined <- defined[index]
    data.frame(
      method_id = dat$method_id[[1L]],
      family_id = dat$family_id[[1L]],
      cell_id = dat$cell_id[[1L]],
      subfamily_id = dat$subfamily_id[[1L]],
      parent_stratum_id = dat$parent_stratum_id[[1L]],
      stratum_subtype_id = dat$stratum_subtype_id[[1L]],
      evaluation_domain = dat$evaluation_domain[[1L]],
      domain_variant = dat$domain_variant[[1L]],
      stress_reason = dat$stress_reason[[1L]],
      local_strength = dat$local_strength[[1L]],
      primary_regular_gate_eligible =
        dat$primary_regular_gate_eligible[[1L]],
      scheduled_n = nrow(dat),
      covered_n = sum(covered[index]),
      defined_n = sum(dat_defined),
      numerical_failure_n = sum(state$numerical_failure[index]),
      total_undefined_n = sum(state$total_undefined[index]),
      unconditional_coverage = mean(covered[index]),
      conditional_mean_length = if (any(dat_defined)) {
        mean(state$interval_length[index][dat_defined])
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )
  })
  output <- do.call(rbind, rows)
  output[order(
    output$method_id, output$family_id, output$cell_id
  ), , drop = FALSE]
}

p9s_family_metrics <- function(cell_metrics) {
  regular <- cell_metrics[
    cell_metrics$evaluation_domain == "PRIMARY_REGULAR" &
      cell_metrics$primary_regular_gate_eligible,
    ,
    drop = FALSE
  ]
  key <- interaction(
    regular$method_id,
    regular$family_id,
    drop = TRUE,
    lex.order = TRUE
  )
  rows <- lapply(split(seq_len(nrow(regular)), key), function(index) {
    dat <- regular[index, , drop = FALSE]
    coverage <- dat$unconditional_coverage
    trials <- dat$scheduled_n
    data.frame(
      method_id = dat$method_id[[1L]],
      family_id = dat$family_id[[1L]],
      cells = nrow(dat),
      family_macro_unconditional_coverage = mean(coverage),
      family_macro_coverage_mcse = sqrt(sum(
        coverage * (1 - coverage) / trials
      )) / nrow(dat),
      family_equal_cell_conditional_mean_length =
        mean(dat$conditional_mean_length),
      stringsAsFactors = FALSE
    )
  })
  output <- do.call(rbind, rows)
  output[order(output$method_id, output$family_id), , drop = FALSE]
}

p9s_gate_eligibility <- function(cell_metrics, family_metrics) {
  methods <- unique(cell_metrics$method_id)
  rows <- lapply(methods, function(method_id) {
    cells <- cell_metrics[
      cell_metrics$method_id == method_id &
        cell_metrics$evaluation_domain == "PRIMARY_REGULAR" &
        cell_metrics$primary_regular_gate_eligible,
      ,
      drop = FALSE
    ]
    families <- family_metrics[
      family_metrics$method_id == method_id,
      ,
      drop = FALSE
    ]
    if (
      nrow(cells) != p9s_expected_regular_cells ||
        anyDuplicated(cells$cell_id) ||
        nrow(families) != 4L ||
        anyDuplicated(families$family_id) ||
        !setequal(unique(cells$family_id), families$family_id)
    ) {
      return(data.frame(
        method_id = method_id,
        coverage_pass = FALSE,
        catastrophic_pass = FALSE,
        numerical_failure_pass = FALSE,
        total_undefined_pass = FALSE,
        same_gate_eligible = FALSE,
        stringsAsFactors = FALSE
      ))
    }
    valid_family_input <- all(
      is.finite(families$family_macro_unconditional_coverage) &
        is.finite(families$family_macro_coverage_mcse) &
        families$family_macro_coverage_mcse > 0
    )
    coverage_pass <- FALSE
    if (valid_family_input) {
      equivalence <- t(vapply(
        seq_len(nrow(families)),
        function(ii) p9e_family_equivalence(
          families$family_macro_unconditional_coverage[[ii]],
          families$family_macro_coverage_mcse[[ii]]
        ),
        numeric(3L)
      ))
      coverage_pass <- all(
        p.adjust(
          equivalence[, "p_equivalence"],
          method = "holm"
        ) <= 0.05
      )
    }
    alpha_cell <- 0.05 / p9s_expected_regular_cells
    catastrophic_pass <- all(vapply(
      seq_len(nrow(cells)),
      function(ii) p9e_wilson_one_sided_lower(
        cells$covered_n[[ii]],
        cells$scheduled_n[[ii]],
        alpha_cell
      ) >= 0.90,
      logical(1L)
    ))
    numerical_failure_pass <- all(vapply(
      seq_len(nrow(cells)),
      function(ii) {
        rate <- cells$numerical_failure_n[[ii]] /
          cells$scheduled_n[[ii]]
        upper <- p9e_clopper_pearson_upper(
          cells$numerical_failure_n[[ii]],
          cells$scheduled_n[[ii]],
          alpha_cell
        )
        rate <= 0.01 && upper <= 0.02
      },
      logical(1L)
    ))
    total_undefined_pass <- all(vapply(
      seq_len(nrow(cells)),
      function(ii) {
        rate <- cells$total_undefined_n[[ii]] /
          cells$scheduled_n[[ii]]
        upper <- p9e_clopper_pearson_upper(
          cells$total_undefined_n[[ii]],
          cells$scheduled_n[[ii]],
          alpha_cell
        )
        rate <= 0.01 && upper <= 0.02
      },
      logical(1L)
    ))
    data.frame(
      method_id = method_id,
      coverage_pass = coverage_pass,
      catastrophic_pass = catastrophic_pass,
      numerical_failure_pass = numerical_failure_pass,
      total_undefined_pass = total_undefined_pass,
      same_gate_eligible = coverage_pass &&
        catastrophic_pass &&
        numerical_failure_pass &&
        total_undefined_pass,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

p9s_efficiency_metrics <- function(
    endpoints,
    primary_id,
    comparator_ids,
    eligibility,
    contract) {
  endpoint_state <- p9s_endpoint_state(endpoints, contract)
  endpoints$.p9_defined <- endpoint_state$defined
  endpoints$.p9_interval_length <- endpoint_state$interval_length
  primary <- endpoints[endpoints$method_id == primary_id, , drop = FALSE]
  rows <- list()
  kk <- 1L
  for (comparator_id in comparator_ids) {
    comparator_eligible <- eligibility$same_gate_eligible[
      eligibility$method_id == comparator_id
    ]
    if (!length(comparator_eligible)) comparator_eligible <- FALSE
    comparator <- endpoints[
      endpoints$method_id == comparator_id,
      ,
      drop = FALSE
    ]
    for (family_id in sort(unique(primary$family_id), method = "radix")) {
      a <- primary[
        primary$family_id == family_id &
          primary$evaluation_domain == "PRIMARY_REGULAR",
        c(
          "cell_id", "replication_id",
          ".p9_defined", ".p9_interval_length"
        ),
        drop = FALSE
      ]
      b <- comparator[
        comparator$family_id == family_id &
          comparator$evaluation_domain == "PRIMARY_REGULAR",
        c(
          "cell_id", "replication_id",
          ".p9_defined", ".p9_interval_length"
        ),
        drop = FALSE
      ]
      names(a)[3:4] <- c("defined_primary", "length_primary")
      names(b)[3:4] <- c("defined_comparator", "length_comparator")
      paired <- merge(
        a, b,
        by = c("cell_id", "replication_id"),
        all = FALSE,
        sort = FALSE
      )
      paired <- paired[
        paired$defined_primary &
          paired$defined_comparator &
          is.finite(paired$length_primary) &
          is.finite(paired$length_comparator) &
          paired$length_primary >= 0 &
          paired$length_comparator >= 0,
        ,
        drop = FALSE
      ]
      cell_ids <- sort(unique(a$cell_id), method = "radix")
      cell_result <- lapply(cell_ids, function(cell_id) {
        dat <- paired[paired$cell_id == cell_id, , drop = FALSE]
        if (nrow(dat) < 2L) {
          return(c(
            mean_primary = NA_real_,
            mean_comparator = NA_real_,
            var_mean_primary = NA_real_,
            var_mean_comparator = NA_real_,
            cov_means = NA_real_
          ))
        }
        c(
          mean_primary = mean(dat$length_primary),
          mean_comparator = mean(dat$length_comparator),
          var_mean_primary = var(dat$length_primary) / nrow(dat),
          var_mean_comparator = var(dat$length_comparator) / nrow(dat),
          cov_means = cov(
            dat$length_primary,
            dat$length_comparator
          ) / nrow(dat)
        )
      })
      cell_result <- do.call(rbind, cell_result)
      family_primary <- mean(cell_result[, "mean_primary"])
      family_comparator <- mean(cell_result[, "mean_comparator"])
      cells_count <- nrow(cell_result)
      variance_primary <- sum(
        cell_result[, "var_mean_primary"]
      ) / cells_count^2
      variance_comparator <- sum(
        cell_result[, "var_mean_comparator"]
      ) / cells_count^2
      covariance <- sum(
        cell_result[, "cov_means"]
      ) / cells_count^2
      log_ratio <- log(family_primary / family_comparator)
      log_variance <- variance_primary / family_primary^2 +
        variance_comparator / family_comparator^2 -
        2 * covariance / (family_primary * family_comparator)
      rows[[kk]] <- data.frame(
        primary_method_id = primary_id,
        comparator_id = comparator_id,
        family_id = family_id,
        comparator_same_gate_eligible =
          isTRUE(comparator_eligible),
        distinct_from_primary = comparator_id != primary_id,
        jointly_defined_n = nrow(paired),
        primary_family_mean_length = family_primary,
        comparator_family_mean_length = family_comparator,
        log_length_ratio = log_ratio,
        log_length_ratio_mcse = sqrt(max(0, log_variance)),
        paired_delta_mcse = TRUE,
        stringsAsFactors = FALSE
      )
      kk <- kk + 1L
    }
  }
  do.call(rbind, rows)
}

p9s_summarize <- function(
    endpoints,
    allocation,
    contract,
    public_lock_path,
    gv28_authorization,
    summarizer_path) {
  public_lock <- p9s_load_bound_public_lock(
    public_lock_path,
    gv28_authorization,
    summarizer_path
  )
  test_allocation <- p9s_validate_endpoint_input(
    endpoints, allocation, contract, public_lock
  )
  primary <- p9s_derive_primary(endpoints, public_lock)
  analysis_endpoints <- rbind(endpoints, primary)
  allocation_index <- match(
    analysis_endpoints$cell_id,
    test_allocation$cell_id
  )
  p9s_assert(
    !anyNA(allocation_index) &&
      all(c(
        "parent_stratum_id", "stratum_subtype_id",
        "domain_variant", "stress_reason", "local_strength"
      ) %in% names(test_allocation)),
    "TEST_DESIGN_METADATA",
    paste(
      "Frozen parent stratum, subtype, domain variant, stress reason,",
      "and local strength metadata are required."
    )
  )
  for (field in c(
    "parent_stratum_id", "stratum_subtype_id",
    "domain_variant", "stress_reason", "local_strength"
  )) {
    analysis_endpoints[[field]] <-
      test_allocation[[field]][allocation_index]
  }
  cells <- p9s_cell_metrics(analysis_endpoints, contract)
  families <- p9s_family_metrics(cells)
  eligibility <- p9s_gate_eligibility(cells, families)
  efficiency <- p9s_efficiency_metrics(
    analysis_endpoints,
    public_lock$primary_interval$candidate_id,
    unique(endpoints$method_id),
    eligibility,
    contract
  )
  list(
    schema_version =
      "paperA-v3-confirmatory-restart-interval-summarizer-output-v1",
    selected_primary_id =
      public_lock$primary_interval$candidate_id,
    required_comparators = p9s_required_comparators,
    optional_comparators_present = intersect(
      unique(endpoints$method_id),
      p9s_optional_comparators
    ),
    cell_metrics = cells,
    family_metrics = families,
    same_gate_eligibility = eligibility,
    efficiency_metrics = efficiency,
    no_reselection_performed = TRUE,
    stress_rows_pooled_with_regular = FALSE
  )
}
