#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3t_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3t_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3t_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3t_sha256 <- function(path) {
  if (!file.exists(path)) v3t_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3t_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3t_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

project_root <- v3t_find_project_root()
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
artifact_root <- file.path(v3_root, "protocol", "artifacts")
launch_path <- file.path(
  artifact_root, "v3-restart-test-launch-manifest-v1.csv"
)
contract_path <- file.path(
  artifact_root, "v3-restart-raw-data-contract-v1.json"
)
method_lock_path <- file.path(
  artifact_root, "v3-restart-method-and-acceptance-lock-v1.json"
)
build_receipt_path <- file.path(
  artifact_root, "v3-restart-protocol-build-receipt-v1.json"
)
public_lock_path <- file.path(
  project_root, "codebase", "research", "v2", "evaluation-runs",
  "phase08-validation", "protocol", "artifacts",
  "phase08-public-method-semantics-lock-v1.json"
)
summarizer_path <- file.path(
  v3_root, "protocol", "analysis",
  "interval_summarizer_v3_restart_v1.R"
)
evaluator_path <- file.path(
  v3_root, "protocol", "analysis",
  "interval_gate_evaluator_v3_restart_v1.R"
)
protocol_core_path <- file.path(
  v3_root, "protocol", "R",
  "evaluation_protocol_core_v3_restart_v1.R"
)
generator_path <- file.path(
  v3_root, "dgp", "R", "dgp_generators_v3_restart_v1.R"
)
truth_path <- file.path(
  v3_root, "dgp", "R", "dgp_truth_oracle_v3_restart_v1.R"
)
engine_scripts <- file.path(
  v3_root,
  c(
    "protocol/engine/run_fresh_test_worker_v3_restart_v1.R",
    "protocol/engine/launch_fresh_test_v3_restart_v1.R",
    "protocol/analysis/finalize_fresh_test_v3_restart_v1.R",
    "protocol/analysis/independently_validate_fresh_test_v3_restart_v1.R"
  )
)
required <- c(
  launch_path, contract_path, method_lock_path, build_receipt_path,
  public_lock_path, summarizer_path, evaluator_path, protocol_core_path,
  generator_path, truth_path, engine_scripts
)
if (!all(file.exists(required))) {
  v3t_stop(
    "REQUIRED_FILES",
    paste(required[!file.exists(required)], collapse = ",")
  )
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
contract <- jsonlite::read_json(contract_path, simplifyVector = TRUE)
method_lock <- jsonlite::read_json(
  method_lock_path, simplifyVector = TRUE
)
build_receipt <- jsonlite::read_json(
  build_receipt_path, simplifyVector = TRUE
)

checks <- list()
add_check <- function(check_id, pass, detail) {
  checks[[length(checks) + 1L]] <<- data.frame(
    check_id = check_id,
    status = if (isTRUE(pass)) "PASS" else "FAIL",
    detail = as.character(detail),
    stringsAsFactors = FALSE
  )
}
expect_error <- function(code, pattern = NULL) {
  observed <- tryCatch(
    {
      force(code)
      NULL
    },
    error = function(error) conditionMessage(error)
  )
  !is.null(observed) &&
    (is.null(pattern) || grepl(pattern, observed, fixed = TRUE))
}

add_check(
  "DESIGN_32_22_10",
  nrow(launch) == 32L &&
    sum(launch$evaluation_domain == "PRIMARY_REGULAR") == 22L &&
    sum(launch$evaluation_domain == "STRESS_DIAGNOSTIC") == 10L,
  "Fresh design has 32 cells split 22 regular and 10 stress."
)
add_check(
  "FRESH_SF04_ONLY",
  all(grepl("-SF04__", launch$cell_id, fixed = TRUE)) &&
    all(grepl("-SF04$", launch$subfamily_id)),
  "No SF01-SF03 cell enters the fresh allocation."
)
add_check(
  "ORDINAL_NAMESPACE_96_127",
  identical(as.integer(launch$cell_ordinal), 96:127),
  "Fresh cell ordinals are disjoint from v2 0:95."
)
add_check(
  "SCHEDULE_108000",
  sum(launch$replications) == 108000L &&
    all(launch$primary_bb_draws == 2000L),
  "Replication and BB budgets are unchanged."
)
add_check(
  "METHOD_LOCK_UNCHANGED",
  identical(method_lock$status, "FROZEN_NO_SCIENTIFIC_CHANGE") &&
    identical(
      method_lock$selected_candidate_id,
      "P7-FS-WIDTH-RAW-G025-v1"
    ) &&
    identical(as.numeric(method_lock$fixed_gamma), 0.25) &&
    isFALSE(method_lock$acceptance_threshold_modified) &&
    isFALSE(method_lock$weighting_modified) &&
    isFALSE(method_lock$comparator_set_modified),
  "Selected interval, gamma, criteria, weights, and comparators are frozen."
)
add_check(
  "ZERO_OUTCOME_PROTOCOL_BUILD",
  identical(as.integer(build_receipt$outcome_rows_read), 0L) &&
    identical(as.integer(build_receipt$existing_v2_r02_files_read), 0L) &&
    identical(
      as.integer(build_receipt$fresh_performance_outcomes_generated), 0L
    ),
  "Protocol build used no performance outcomes."
)
add_check(
  "TRUTH_RESIDUAL_BOUND",
  is.finite(build_receipt$maximum_absolute_truth_residual) &&
    build_receipt$maximum_absolute_truth_residual <= 1e-9,
  sprintf(
    "Maximum absolute truth residual %.3g.",
    build_receipt$maximum_absolute_truth_residual
  )
)

source(protocol_core_path, local = globalenv())
v2_rank_max <- (
  96 * 4000 * 16 * 4
) - 1
v3_rank_min <- min(launch$first_dgp_global_rng_rank)
v3_rank_max <- max(launch$last_npb_global_rng_rank)
add_check(
  "SEED_NAMESPACE_DISJOINT",
  v3_rank_min > v2_rank_max &&
    v3_rank_max < 128 * 4000 * 16 * 4,
  sprintf("v2 max %.0f; v3 range %.0f:%.0f.", v2_rank_max, v3_rank_min, v3_rank_max)
)
add_check(
  "SEED_INTEGER_RANGE",
  max(
    launch$last_dgp_scalar_seed,
    launch$last_bb_scalar_seed,
    launch$last_npb_scalar_seed
  ) < .Machine$integer.max,
  "All injective scalar seeds fit the R integer range."
)

parse_pass <- vapply(engine_scripts, function(path) {
  !inherits(try(parse(file = path), silent = TRUE), "try-error")
}, logical(1L))
add_check(
  "EXECUTABLE_PARSE",
  all(parse_pass),
  paste(basename(engine_scripts), parse_pass, collapse = "; ")
)

source(truth_path, local = globalenv())
source(generator_path, local = globalenv())
profile_names <- c(
  p6_lmci_profile("DGP-LMCI-v1-SF04", 10L)$profile,
  p6_hmtc_profile("DGP-HMTC-v1-SF04", 10L)$profile,
  p6_aqne_profile("DGP-AQNE-v1-SF04", 10L)$profile,
  p6_cldm_profile("DGP-CLDM-v1-SF04", 10L)$profile
)
add_check(
  "SF04_PROFILES_DISTINCT",
  length(unique(profile_names)) == 4L,
  paste(profile_names, collapse = ";")
)

key_rows <- do.call(rbind, lapply(seq_len(nrow(launch)), function(index) {
  row <- launch[index, , drop = FALSE]
  data.frame(
    schema_version =
      "paperA-v3-confirmatory-restart-interval-endpoint-v1",
    evidence_state = "UNTOUCHED_TEST",
    cell_ordinal = as.integer(row$cell_ordinal),
    cell_id = as.character(row$cell_id),
    family_id = as.character(row$family_id),
    subfamily_id = as.character(row$subfamily_id),
    evaluation_domain = as.character(row$evaluation_domain),
    primary_regular_gate_eligible =
      as.logical(row$primary_regular_gate_eligible),
    n = as.integer(row$n),
    j = as.integer(row$j),
    target_h = as.double(row$target_h),
    truth_h = as.double(row$truth_h),
    replication_id = seq_len(as.integer(row$replications)),
    stringsAsFactors = FALSE
  )
}))
method_ids <- c(
  "CMP-RAW-BB-EQUAL-TAIL-v1",
  "CMP-BASIC-BB-v1",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",
  "CMP-BCA-BB-v1",
  "CMP-DELTA-IF-WALD-v1",
  "CMP-NPB-PERCENTILE-v1"
)
method_half_width <- c(0.10, 0.11, 0.105, 0.108, 0.115, 0.112)
make_endpoints <- function(method_id, half_width) {
  value <- key_rows
  hard_miss <- value$replication_id %% 100L %in% 1:5
  soft_miss <- value$replication_id %% 100L == 6L
  method_phase <- match(method_id, method_ids)
  width <- half_width * (
    1 + 0.08 * sin((value$replication_id + 3 * method_phase) / 7)
  )
  midpoint <- value$truth_h
  midpoint[hard_miss] <- value$truth_h[hard_miss] +
    1.5 * width[hard_miss]
  if (identical(method_id, "CMP-RAW-BB-EQUAL-TAIL-v1")) {
    midpoint[soft_miss] <- value$truth_h[soft_miss] +
      width[soft_miss] * (
        1 + 0.125 / sqrt(value$n[soft_miss])
      )
  }
  value$method_id <- method_id
  value$status <- "OK"
  value$lower <- midpoint - width
  value$upper <- midpoint + width
  value$point_estimate <- midpoint
  uses_draws <- method_id != "CMP-DELTA-IF-WALD-v1"
  value$defined_draws <- if (uses_draws) 2000L else 0L
  value$total_draws <- if (uses_draws) 2000L else 0L
  value$interval_defined <- TRUE
  value$interval_length <- value$upper - value$lower
  value$runtime_seconds <- 0.01
  value$bb_draws <- if (uses_draws) 2000L else 0L
  value
}
endpoints <- do.call(rbind, Map(
  make_endpoints, method_ids, method_half_width
))
endpoints <- endpoints[
  order(
    endpoints$cell_ordinal,
    endpoints$replication_id,
    match(endpoints$method_id, method_ids),
    method = "radix"
  ),
  ,
  drop = FALSE
]

analysis_runtime <- new.env(parent = globalenv())
sys.source(evaluator_path, envir = analysis_runtime)
sys.source(summarizer_path, envir = analysis_runtime)
authorization <- list(
  status = "PASS",
  locks = list(
    public_semantics_lock_sha256 = v3t_sha256(public_lock_path),
    test_analysis_code_lock_sha256 = v3t_sha256(summarizer_path)
  )
)
summary <- analysis_runtime$p9s_summarize(
  endpoints = endpoints,
  allocation = launch,
  contract = contract,
  public_lock_path = public_lock_path,
  gv28_authorization = authorization,
  summarizer_path = summarizer_path
)
stress <- summary$cell_metrics[
  summary$cell_metrics$evaluation_domain == "STRESS_DIAGNOSTIC",
  c(
    "method_id", "family_id", "cell_id", "subfamily_id",
    "parent_stratum_id", "stratum_subtype_id", "evaluation_domain",
    "domain_variant", "stress_reason", "local_strength", "scheduled_n",
    "primary_regular_gate_eligible", "covered_n", "defined_n",
    "numerical_failure_n", "total_undefined_n",
    "unconditional_coverage", "conditional_mean_length"
  ),
  drop = FALSE
]
dummy_sha <- paste(rep("a", 64L), collapse = "")
integrity_checks <- data.frame(
  check_id = analysis_runtime$p9e_expected_interval_integrity_check_ids,
  evidence_scope = "INTERVAL_ONLY",
  expected_sha256 = dummy_sha,
  observed_sha256 = dummy_sha,
  pass = TRUE,
  stringsAsFactors = FALSE
)
integrity <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-interval-only-integrity-evidence-v1",
  status = "PASS",
  evidence_scope = "INTERVAL_ONLY",
  primary_replication_keys = 108000L,
  interval_endpoint_rows = 648000L,
  prefix_audit_keys = 0L,
  prefix_primary_replay_interval_rows = 0L,
  regular_primary_keys = 88000L,
  stress_primary_keys = 20000L,
  regular_cells = 22L,
  stress_cells = 10L,
  hash_checks = integrity_checks,
  threshold_files_excluded_from_interval_integrity = TRUE,
  threshold_metric_rows_consumed = 0L,
  threshold_score_values_used_for_selection_or_interval_gate = FALSE
)
gate <- analysis_runtime$p9e_evaluate_interval_gate(
  summary$selected_primary_id,
  summary$cell_metrics,
  summary$family_metrics,
  summary$efficiency_metrics,
  integrity,
  stress
)
utils::write.csv(
  gate$criterion,
  file.path(
    artifact_root,
    "v3-restart-cleanroom-synthetic-gate-criteria-v1.csv"
  ),
  row.names = FALSE,
  na = ""
)
utils::write.csv(
  gate$family_evidence,
  file.path(
    artifact_root,
    "v3-restart-cleanroom-synthetic-family-evidence-v1.csv"
  ),
  row.names = FALSE,
  na = ""
)
utils::write.csv(
  gate$efficiency_evidence,
  file.path(
    artifact_root,
    "v3-restart-cleanroom-synthetic-efficiency-evidence-v1.csv"
  ),
  row.names = FALSE,
  na = ""
)
add_check(
  "SYNTHETIC_FULL_PIPELINE_PASS",
  identical(gate$status, "PASS") &&
    identical(gate$gate_id, "G-V3.1 INTERVAL_POSITIVE") &&
    all(gate$criterion$pass),
  paste(gate$gate_id, sum(gate$criterion$pass), "of", nrow(gate$criterion))
)
add_check(
  "SELECTED_DERIVED_NO_RESELECTION",
  identical(
    summary$selected_primary_id,
    "P7-FS-WIDTH-RAW-G025-v1"
  ) &&
    isTRUE(summary$no_reselection_performed) &&
    isTRUE(gate$no_reselection_performed),
  "Selected candidate is derived from the locked raw base only."
)

bad_integrity <- integrity
bad_integrity$hash_checks$observed_sha256[[1L]] <-
  paste(rep("b", 64L), collapse = "")
add_check(
  "NEGATIVE_HASH_TAMPER_FAILS",
  expect_error(
    analysis_runtime$p9e_evaluate_interval_gate(
      summary$selected_primary_id,
      summary$cell_metrics,
      summary$family_metrics,
      summary$efficiency_metrics,
      bad_integrity,
      stress
    ),
    "Hash-bound interval-only evidence failed closed."
  ),
  "One changed integrity hash is rejected."
)
bad_threshold <- integrity
bad_threshold$threshold_score_values_used_for_selection_or_interval_gate <-
  TRUE
add_check(
  "NEGATIVE_THRESHOLD_INTERFERENCE_FAILS",
  expect_error(
    analysis_runtime$p9e_evaluate_interval_gate(
      summary$selected_primary_id,
      summary$cell_metrics,
      summary$family_metrics,
      summary$efficiency_metrics,
      bad_threshold,
      stress
    ),
    "Hash-bound interval-only evidence failed closed."
  ),
  "Any threshold-score gate use is rejected."
)
add_check(
  "NEGATIVE_RESELECTION_FAILS",
  expect_error(
    analysis_runtime$p9e_evaluate_interval_gate(
      "CMP-RAW-BB-EQUAL-TAIL-v1",
      summary$cell_metrics,
      summary$family_metrics,
      summary$efficiency_metrics,
      integrity,
      stress
    ),
    "v2-validation-selected primary ID is invalid."
  ),
  "A different primary ID is rejected."
)

old_evaluator_path <- file.path(
  project_root, "codebase", "research", "v2", "evaluation-runs",
  "phase08-validation", "protocol", "test-analysis-code",
  "phase09_interval_gate_evaluator_locked_v1.R"
)
old_evaluator <- new.env(parent = globalenv())
sys.source(old_evaluator_path, envir = old_evaluator)
constants <- c(
  "p9e_alpha", "p9e_equivalence_lower", "p9e_equivalence_upper",
  "p9e_catastrophic_lower_min", "p9e_failure_rate_max",
  "p9e_failure_upper_max", "p9e_efficiency_ratio_max",
  "p9e_expected_regular_cells", "p9e_expected_families",
  "p9e_locked_primary_id"
)
constant_match <- all(vapply(constants, function(name) {
  identical(old_evaluator[[name]], analysis_runtime[[name]])
}, logical(1L)))
add_check(
  "SCIENTIFIC_GATE_CONSTANTS_BYTE_VALUE_IDENTICAL",
  constant_match,
  paste(constants, collapse = ",")
)

checks_frame <- do.call(rbind, checks)
overall <- if (all(checks_frame$status == "PASS")) "PASS" else "FAIL"
checks_path <- file.path(
  artifact_root, "v3-restart-cleanroom-checks-v1.csv"
)
utils::write.csv(
  checks_frame, checks_path, row.names = FALSE, na = ""
)
receipt <- list(
  schema_version = "paperA-v3-restart-cleanroom-receipt-v1",
  status = overall,
  checks_passed = sum(checks_frame$status == "PASS"),
  checks_total = nrow(checks_frame),
  synthetic_replication_keys = nrow(key_rows),
  synthetic_interval_rows = nrow(endpoints),
  actual_fresh_test_outcomes_generated = 0L,
  existing_v2_r02_files_read = 0L,
  selected_method_changed = FALSE,
  acceptance_criteria_changed = FALSE,
  checks_sha256 = v3t_sha256(checks_path)
)
receipt_path <- file.path(
  artifact_root, "v3-restart-cleanroom-receipt-v1.json"
)
v3t_write_json(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = overall,
  checks_passed = receipt$checks_passed,
  checks_total = receipt$checks_total,
  receipt = receipt_path,
  receipt_sha256 = v3t_sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
if (!identical(overall, "PASS")) quit(save = "no", status = 1L)
