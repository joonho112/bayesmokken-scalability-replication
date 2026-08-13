#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3i2_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3i2_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3i2_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3i2_sha256 <- function(path) {
  if (!file.exists(path)) v3i2_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3i2_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3i2_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3i2_write_csv <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(value, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3i2_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

v3i2_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3i2_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

v3i2_df_exact <- function(observed, expected) {
  if (!is.data.frame(observed) || !is.data.frame(expected)) return(FALSE)
  row.names(observed) <- seq_len(nrow(observed))
  row.names(expected) <- seq_len(nrow(expected))
  identical(observed, expected)
}

arguments <- commandArgs(trailingOnly = TRUE)
authority_argument <- v3i2_argument(arguments, "authority")
addendum_argument <- v3i2_argument(arguments, "validation-addendum")
finalizer_repair_addendum_argument <- v3i2_argument(
  arguments, "finalizer-repair-addendum"
)
output_root_argument <- v3i2_argument(arguments, "output-root")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3i2_stop("SCRIPT_PATH", "Cannot identify validator script.")
}
script_path <- normalizePath(
  gsub(
    "~+~", " ",
    sub("^--file=", "", script_argument[[1L]]),
    fixed = TRUE
  ),
  winslash = "/",
  mustWork = TRUE
)
project_root <- v3i2_find_project_root(dirname(script_path))

authority_path <- normalizePath(
  authority_argument, winslash = "/", mustWork = TRUE
)
addendum_path <- normalizePath(
  addendum_argument, winslash = "/", mustWork = TRUE
)
authority_sha <- v3i2_sha256(authority_path)
addendum_sha <- v3i2_sha256(addendum_path)
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
addendum <- jsonlite::read_json(addendum_path, simplifyVector = FALSE)
finalizer_repair_addendum_path <- normalizePath(
  finalizer_repair_addendum_argument,
  winslash = "/",
  mustWork = TRUE
)
finalizer_repair_addendum_sha <- v3i2_sha256(
  finalizer_repair_addendum_path
)
finalizer_repair_addendum <- jsonlite::read_json(
  finalizer_repair_addendum_path, simplifyVector = FALSE
)
preoutcome_validator_path <- file.path(
  project_root,
  addendum$replacement_validator$project_relative_path
)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !is.list(authority$locks) ||
    !identical(addendum$status, "RELEASED_PRE_OUTCOME") ||
    !identical(
      addendum$gate_id,
      "G-V3.0A INDEPENDENT_VALIDATOR_ROWNAME_REPAIR"
    ) ||
    !identical(addendum$original_authority_sha256, authority_sha) ||
    !identical(
      addendum$replacement_validator$sha256,
      v3i2_sha256(preoutcome_validator_path)
    ) ||
    !identical(
      addendum$replacement_validator$project_relative_path,
      paste0(
        "codebase/research/v3/confirmatory-restart/",
        "protocol/analysis/",
        "independently_validate_fresh_test_v3_restart_v2.R"
      )
    ) ||
    !identical(
      as.integer(addendum$outcome_boundary$worker_output_files_present),
      0L
    ) ||
    !identical(
      as.integer(addendum$outcome_boundary$scientific_outcome_rows_read),
      0L
    )
) {
  v3i2_stop(
    "VALIDATION_ADDENDUM",
    "The pre-outcome validator replacement addendum is invalid."
  )
}

lock_path <- function(lock_id) {
  lock <- authority$locks[[lock_id]]
  if (
    !is.list(lock) ||
      !all(c("project_relative_path", "sha256") %in% names(lock))
  ) {
    v3i2_stop("LOCK_RECORD", lock_id)
  }
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3i2_sha256(path), lock$sha256)) {
    v3i2_stop("LOCK_DRIFT", lock_id)
  }
  path
}

launch_path <- lock_path("launch_manifest")
contract_path <- lock_path("raw_contract")
public_lock_path <- lock_path("public_semantics_lock")
summarizer_path <- lock_path("summarizer")
evaluator_path <- lock_path("evaluator")
lock_path("finalizer")
lock_path("worker")
lock_path("launcher")

repair_validator_path <- file.path(
  project_root,
  finalizer_repair_addendum$independent_validator$
    project_relative_path
)
replacement_finalizer_path <- file.path(
  project_root,
  finalizer_repair_addendum$replacement_finalizer$
    project_relative_path
)
local_import_receipt_path <- file.path(
  project_root,
  finalizer_repair_addendum$local_import_receipt$
    project_relative_path
)
truth_diagnostic_receipt_path <- file.path(
  project_root,
  finalizer_repair_addendum$truth_diagnostic_receipt$
    project_relative_path
)
truth_diagnostic_receipt <- jsonlite::read_json(
  truth_diagnostic_receipt_path, simplifyVector = FALSE
)
if (
  !identical(
    finalizer_repair_addendum$status,
    "RELEASED_POSTRAW_PREGATE"
  ) ||
    !identical(
      finalizer_repair_addendum$gate_id,
      "G-V3.0I FINALIZER_TRUTH_CANONICALIZATION_REPAIR_RELEASED"
    ) ||
    !identical(
      finalizer_repair_addendum$original_authority_sha256,
      authority_sha
    ) ||
    !identical(
      normalizePath(repair_validator_path),
      script_path
    ) ||
    !identical(
      finalizer_repair_addendum$independent_validator$sha256,
      v3i2_sha256(script_path)
    ) ||
    !identical(
      finalizer_repair_addendum$replacement_finalizer$sha256,
      v3i2_sha256(replacement_finalizer_path)
    ) ||
    !identical(
      finalizer_repair_addendum$local_import_receipt$sha256,
      v3i2_sha256(local_import_receipt_path)
    ) ||
    !identical(
      finalizer_repair_addendum$truth_diagnostic_receipt$sha256,
      v3i2_sha256(truth_diagnostic_receipt_path)
    ) ||
    !identical(
      finalizer_repair_addendum$independent_validator$
        preoutcome_addendum_sha256,
      addendum_sha
    ) ||
    !identical(
      truth_diagnostic_receipt$status,
      "PASS_DEFECT_CONFIRMED"
    ) ||
    !isTRUE(
      truth_diagnostic_receipt$
        all_cells_within_worker_tolerance_1e12
    ) ||
    !identical(
      finalizer_repair_addendum$repair_contract$truth_h_handling,
      paste0(
        "VERIFY_WITHIN_1E12_THEN_CANONICALIZE_",
        "TO_LAUNCH_LOCK_IN_MEMORY"
      )
    ) ||
    isTRUE(
      finalizer_repair_addendum$repair_contract$
        scientific_method_changed
    ) ||
    isTRUE(
      finalizer_repair_addendum$repair_contract$
        acceptance_criteria_changed
    )
) {
  v3i2_stop(
    "FINALIZER_REPAIR_ADDENDUM",
    "Post-raw pre-gate finalizer repair authority is invalid."
  )
}

output_root <- normalizePath(
  output_root_argument, winslash = "/", mustWork = TRUE
)
expected_output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
if (!identical(output_root, expected_output_root)) {
  v3i2_stop("OUTPUT_ROOT", "Output root is not the released fresh root.")
}

final_root <- file.path(output_root, "final")
gate_result_path <- file.path(
  final_root, "interval-gate-result-v1.json"
)
result_lock_path <- file.path(final_root, "result-lock-v1.json")
gate_result <- jsonlite::read_json(
  gate_result_path, simplifyVector = FALSE
)
result_lock <- jsonlite::read_json(
  result_lock_path, simplifyVector = FALSE
)
if (
  !identical(result_lock$status, "LOCKED") ||
    !identical(
      result_lock$gate_result_sha256,
      v3i2_sha256(gate_result_path)
    ) ||
    !identical(result_lock$authority_receipt_sha256, authority_sha)
) {
  v3i2_stop("RESULT_LOCK", "Primary result lock is invalid.")
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
contract <- jsonlite::read_json(contract_path, simplifyVector = TRUE)
endpoint_rows <- vector("list", 12L)
endpoint_hash_pass <- logical(12L)
for (worker_id in seq_len(12L)) {
  worker_root <- file.path(
    output_root, sprintf("worker-%02d", worker_id)
  )
  receipt <- jsonlite::read_json(
    file.path(worker_root, "terminal-receipt-v1.json"),
    simplifyVector = FALSE
  )
  endpoint_path <- file.path(
    worker_root, receipt$files$interval_endpoints$filename
  )
  endpoint_hash_pass[[worker_id]] <- identical(
    v3i2_sha256(endpoint_path),
    receipt$files$interval_endpoints$sha256
  )
  if (!endpoint_hash_pass[[worker_id]]) {
    v3i2_stop("ENDPOINT_HASH", as.character(worker_id))
  }
  endpoint_rows[[worker_id]] <- utils::read.csv(
    endpoint_path, stringsAsFactors = FALSE, check.names = FALSE,
    na.strings = ""
  )
}
endpoints <- do.call(rbind, endpoint_rows)
if (
  nrow(endpoints) != 648000L ||
    anyDuplicated(endpoints[c("cell_id", "replication_id", "method_id")])
) {
  v3i2_stop("ENDPOINT_KEYS", "Independent endpoint key audit failed.")
}
launch_truth_index <- match(endpoints$cell_id, launch$cell_id)
if (anyNA(launch_truth_index)) {
  v3i2_stop(
    "TRUTH_CANONICALIZATION_CELL",
    "Endpoint cell is absent from the launch manifest."
  )
}
launch_locked_truth <- as.double(
  launch$truth_h[launch_truth_index]
)
truth_difference <- as.double(endpoints$truth_h) - launch_locked_truth
if (
  any(!is.finite(truth_difference)) ||
    max(abs(truth_difference)) > 1e-12
) {
  v3i2_stop(
    "TRUTH_CANONICALIZATION_RESIDUAL",
    "Endpoint truth differs beyond the frozen worker tolerance."
  )
}
truth_canonicalization_rows <- sum(truth_difference != 0)
truth_canonicalization_max_abs <- max(abs(truth_difference))
endpoints$truth_h <- launch_locked_truth
if (!identical(as.double(endpoints$truth_h), launch_locked_truth)) {
  v3i2_stop(
    "TRUTH_CANONICALIZATION_EXACT",
    "Independent in-memory truth does not equal the launch lock."
  )
}

analysis_runtime <- new.env(parent = globalenv())
sys.source(evaluator_path, envir = analysis_runtime)
sys.source(summarizer_path, envir = analysis_runtime)
authorization <- list(
  status = "PASS",
  locks = list(
    public_semantics_lock_sha256 =
      authority$locks$public_semantics_lock$sha256,
    test_analysis_code_lock_sha256 =
      authority$locks$summarizer$sha256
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
stress_evidence <- summary$cell_metrics[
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
integrity_checks <- utils::read.csv(
  file.path(final_root, "interval_integrity_checks-v1.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = ""
)
if (
  !all(integrity_checks$pass) ||
    !all(
      integrity_checks$expected_sha256 ==
        integrity_checks$observed_sha256
    )
) {
  v3i2_stop("INTEGRITY_CHECKS", "Primary integrity checks failed.")
}
integrity_evidence <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-interval-only-integrity-evidence-v1",
  status = "PASS",
  evidence_scope = "INTERVAL_ONLY",
  primary_replication_keys = 108000L,
  interval_endpoint_rows = nrow(endpoints),
  prefix_audit_keys = 0L,
  prefix_primary_replay_interval_rows = 0L,
  regular_primary_keys = sum(
    launch$replications[
      launch$evaluation_domain == "PRIMARY_REGULAR"
    ]
  ),
  stress_primary_keys = sum(
    launch$replications[
      launch$evaluation_domain == "STRESS_DIAGNOSTIC"
    ]
  ),
  regular_cells = sum(
    launch$evaluation_domain == "PRIMARY_REGULAR"
  ),
  stress_cells = sum(
    launch$evaluation_domain == "STRESS_DIAGNOSTIC"
  ),
  hash_checks = integrity_checks,
  threshold_files_excluded_from_interval_integrity = TRUE,
  threshold_metric_rows_consumed = 0L,
  threshold_score_values_used_for_selection_or_interval_gate = FALSE
)
gate <- analysis_runtime$p9e_evaluate_interval_gate(
  selected_primary_id = summary$selected_primary_id,
  primary_cell_metrics = summary$cell_metrics,
  primary_family_metrics = summary$family_metrics,
  efficiency_metrics = summary$efficiency_metrics,
  interval_integrity_evidence = integrity_evidence,
  stress_evidence = stress_evidence
)

primary_cell <- utils::read.csv(
  file.path(final_root, "cell_metrics-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)
primary_family <- utils::read.csv(
  file.path(final_root, "family_metrics-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)
primary_eligibility <- utils::read.csv(
  file.path(final_root, "same_gate_eligibility-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)
primary_efficiency <- utils::read.csv(
  file.path(final_root, "efficiency_metrics-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)
primary_criteria <- utils::read.csv(
  file.path(final_root, "gate_criteria-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)

checks <- data.frame(
  check_id = c(
    "ORIGINAL_AUTHORITY_AND_CODE_LOCKS",
    "PREOUTCOME_VALIDATOR_ADDENDUM",
    "POSTRAW_PREGATE_FINALIZER_REPAIR_ADDENDUM",
    "ENDPOINT_TRUTH_CANONICALIZATION",
    "WORKER_ENDPOINT_HASHES",
    "ENDPOINT_ROWS_648000",
    "ENDPOINT_KEYS_UNIQUE",
    "CELL_METRICS_EXACT_EXCEPT_ROW_NAMES",
    "FAMILY_METRICS_EXACT_EXCEPT_ROW_NAMES",
    "ELIGIBILITY_EXACT_EXCEPT_ROW_NAMES",
    "EFFICIENCY_EXACT_EXCEPT_ROW_NAMES",
    "GATE_CRITERIA_EXACT_EXCEPT_ROW_NAMES",
    "GATE_STATUS_AND_ID_EXACT",
    "NO_V2_R02_OR_THRESHOLD_GATE_USE"
  ),
  status = c(
    "PASS",
    "PASS",
    "PASS",
    if (
      truth_canonicalization_max_abs <= 1e-12 &&
        identical(as.double(endpoints$truth_h), launch_locked_truth)
    ) "PASS" else "FAIL",
    if (all(endpoint_hash_pass)) "PASS" else "FAIL",
    if (nrow(endpoints) == 648000L) "PASS" else "FAIL",
    if (!anyDuplicated(
      endpoints[c("cell_id", "replication_id", "method_id")]
    )) "PASS" else "FAIL",
    if (v3i2_df_exact(primary_cell, summary$cell_metrics)) {
      "PASS"
    } else "FAIL",
    if (v3i2_df_exact(primary_family, summary$family_metrics)) {
      "PASS"
    } else "FAIL",
    if (v3i2_df_exact(
      primary_eligibility,
      summary$same_gate_eligibility
    )) "PASS" else "FAIL",
    if (v3i2_df_exact(
      primary_efficiency,
      summary$efficiency_metrics
    )) "PASS" else "FAIL",
    if (v3i2_df_exact(primary_criteria, gate$criterion)) {
      "PASS"
    } else "FAIL",
    if (
      identical(gate$status, gate_result$status) &&
        identical(gate$gate_id, gate_result$gate_id)
    ) "PASS" else "FAIL",
    if (
      identical(as.integer(gate_result$v2_r02_files_read), 0L) &&
        isFALSE(result_lock$v2_r02_outputs_used) &&
        isFALSE(gate$threshold_score_used_in_interval_gate) &&
        identical(
          as.integer(gate_result$threshold_metric_rows_consumed), 0L
        )
    ) "PASS" else "FAIL"
  ),
  stringsAsFactors = FALSE
)
overall <- if (all(checks$status == "PASS")) "PASS" else "FAIL"
checks_path <- file.path(
  final_root, "independent-validation-checks-v2.csv"
)
v3i2_write_csv(checks, checks_path)
receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-independent-validation-receipt-v2",
  status = overall,
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  checks_passed = sum(checks$status == "PASS"),
  checks_total = nrow(checks),
  endpoints_recomputed_from_worker_files = TRUE,
  table_values_columns_and_order_compared_exactly = TRUE,
  nonsemantic_row_name_attribute_ignored = TRUE,
  existing_v2_r02_files_read = 0L,
  threshold_metric_rows_consumed = 0L,
  method_reselection_performed = FALSE,
  acceptance_threshold_modified = FALSE,
  authority_receipt_sha256 = authority_sha,
  validation_addendum_sha256 = addendum_sha,
  finalizer_repair_addendum_sha256 =
    finalizer_repair_addendum_sha,
  truth_h_canonicalization =
    "LAUNCH_LOCK_IN_MEMORY_AFTER_1E12_RESIDUAL_CHECK",
  truth_h_rows_canonicalized = truth_canonicalization_rows,
  maximum_absolute_truth_h_residual_before_canonicalization =
    truth_canonicalization_max_abs,
  primary_result_lock_sha256 = v3i2_sha256(result_lock_path),
  checks_sha256 = v3i2_sha256(checks_path)
)
receipt_path <- file.path(
  final_root, "independent-validation-receipt-v2.json"
)
v3i2_write_json(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = overall,
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  checks_passed = receipt$checks_passed,
  checks_total = receipt$checks_total,
  receipt = receipt_path,
  receipt_sha256 = v3i2_sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
if (!identical(overall, "PASS")) quit(save = "no", status = 1L)
