#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3i_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3i_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3i_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3i_sha256 <- function(path) {
  if (!file.exists(path)) v3i_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3i_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3i_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3i_write_csv <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(value, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3i_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

v3i_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3i_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

arguments <- commandArgs(trailingOnly = TRUE)
authority_argument <- v3i_argument(arguments, "authority")
output_root_argument <- v3i_argument(arguments, "output-root")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3i_stop("SCRIPT_PATH", "Cannot identify validator script.")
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
project_root <- v3i_find_project_root(dirname(script_path))

authority_path <- normalizePath(
  authority_argument, winslash = "/", mustWork = TRUE
)
authority_sha <- v3i_sha256(authority_path)
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !is.list(authority$locks)
) {
  v3i_stop("AUTHORITY_STATE", "Authority receipt is not released.")
}
lock_path <- function(lock_id) {
  lock <- authority$locks[[lock_id]]
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3i_sha256(path), lock$sha256)) {
    v3i_stop("LOCK_DRIFT", lock_id)
  }
  path
}
validator_lock_path <- lock_path("independent_validator")
launch_path <- lock_path("launch_manifest")
contract_path <- lock_path("raw_contract")
public_lock_path <- lock_path("public_semantics_lock")
summarizer_path <- lock_path("summarizer")
evaluator_path <- lock_path("evaluator")
if (!identical(script_path, normalizePath(validator_lock_path))) {
  v3i_stop("VALIDATOR_PATH", "Validator is not authority-bound.")
}

output_root <- normalizePath(
  output_root_argument, winslash = "/", mustWork = TRUE
)
expected_output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
if (!identical(output_root, expected_output_root)) {
  v3i_stop("OUTPUT_ROOT", "Output root is not the released fresh root.")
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
      v3i_sha256(gate_result_path)
    ) ||
    !identical(result_lock$authority_receipt_sha256, authority_sha)
) {
  v3i_stop("RESULT_LOCK", "Primary result lock is invalid.")
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
contract <- jsonlite::read_json(contract_path, simplifyVector = TRUE)
endpoint_rows <- vector("list", 12L)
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
  if (!identical(
    v3i_sha256(endpoint_path),
    receipt$files$interval_endpoints$sha256
  )) {
    v3i_stop("ENDPOINT_HASH", as.character(worker_id))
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
  v3i_stop("ENDPOINT_KEYS", "Independent endpoint key audit failed.")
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
  v3i_stop("INTEGRITY_CHECKS", "Primary integrity checks failed.")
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
primary_criteria <- utils::read.csv(
  file.path(final_root, "gate_criteria-v1.csv"),
  stringsAsFactors = FALSE, check.names = FALSE, na.strings = ""
)
checks <- data.frame(
  check_id = c(
    "AUTHORITY_AND_CODE_LOCKS",
    "ENDPOINT_ROWS_648000",
    "ENDPOINT_KEYS_UNIQUE",
    "CELL_METRICS_EXACT",
    "FAMILY_METRICS_EXACT",
    "GATE_CRITERIA_EXACT",
    "GATE_STATUS_EXACT",
    "GATE_ID_EXACT",
    "NO_V2_R02_USE",
    "NO_THRESHOLD_GATE_USE"
  ),
  status = c(
    "PASS",
    if (nrow(endpoints) == 648000L) "PASS" else "FAIL",
    if (!anyDuplicated(
      endpoints[c("cell_id", "replication_id", "method_id")]
    )) "PASS" else "FAIL",
    if (identical(primary_cell, summary$cell_metrics)) {
      "PASS"
    } else "FAIL",
    if (identical(primary_family, summary$family_metrics)) {
      "PASS"
    } else "FAIL",
    if (identical(primary_criteria, gate$criterion)) {
      "PASS"
    } else "FAIL",
    if (identical(gate$status, gate_result$status)) {
      "PASS"
    } else "FAIL",
    if (identical(gate$gate_id, gate_result$gate_id)) {
      "PASS"
    } else "FAIL",
    if (
      identical(as.integer(gate_result$v2_r02_files_read), 0L) &&
        isFALSE(result_lock$v2_r02_outputs_used)
    ) "PASS" else "FAIL",
    if (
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
  final_root, "independent-validation-checks-v1.csv"
)
v3i_write_csv(checks, checks_path)
receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-independent-validation-receipt-v1",
  status = overall,
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  checks_passed = sum(checks$status == "PASS"),
  checks_total = nrow(checks),
  endpoints_recomputed_from_worker_files = TRUE,
  existing_v2_r02_files_read = 0L,
  threshold_metric_rows_consumed = 0L,
  method_reselection_performed = FALSE,
  acceptance_threshold_modified = FALSE,
  authority_receipt_sha256 = authority_sha,
  primary_result_lock_sha256 = v3i_sha256(result_lock_path),
  checks_sha256 = v3i_sha256(checks_path)
)
receipt_path <- file.path(
  final_root, "independent-validation-receipt-v1.json"
)
v3i_write_json(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = overall,
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  checks_passed = receipt$checks_passed,
  checks_total = receipt$checks_total,
  receipt = receipt_path,
  receipt_sha256 = v3i_sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
if (!identical(overall, "PASS")) quit(save = "no", status = 1L)
