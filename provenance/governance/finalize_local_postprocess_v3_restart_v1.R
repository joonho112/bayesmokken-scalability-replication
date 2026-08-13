#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

stop_completion <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

sha256 <- function(path) {
  if (!file.exists(path)) stop_completion("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      stop_completion("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

write_json_atomic <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    stop_completion("ATOMIC_RENAME", path)
  }
}

project_root <- find_project_root()
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
artifact_root <- file.path(v3_root, "governance", "artifacts")
output_root <- file.path(
  v3_root, "evaluation-runs", "fresh-untouched-test-v1"
)
final_root <- file.path(output_root, "final")

paths <- list(
  authority = file.path(
    artifact_root, "v3-fresh-test-authority-release-v1.json"
  ),
  transfer_authority = file.path(
    artifact_root, "v3-postcompute-raw-transfer-authority-v3.json"
  ),
  transfer_receipt = file.path(
    artifact_root, "v3-aws-raw-transfer-receipt-v1.json"
  ),
  import_receipt = file.path(
    artifact_root, "v3-local-raw-import-receipt-v1.json"
  ),
  truth_diagnostic = file.path(
    artifact_root, "v3-truth-serialization-diagnostic-receipt-v1.json"
  ),
  repair_addendum = file.path(
    artifact_root, "v3-finalizer-postraw-pregate-addendum-v2.json"
  ),
  gate = file.path(final_root, "interval-gate-result-v1.json"),
  result_lock = file.path(final_root, "result-lock-v1.json"),
  validation = file.path(
    final_root, "independent-validation-receipt-v2.json"
  ),
  criteria = file.path(final_root, "gate_criteria-v1.csv"),
  integrity = file.path(
    final_root, "interval_integrity_checks-v1.csv"
  ),
  validation_checks = file.path(
    final_root, "independent-validation-checks-v2.csv"
  ),
  raw_manifest = file.path(
    artifact_root, "v3-aws-raw-transfer-manifest-v1.tsv"
  ),
  raw_bundle = file.path(
    artifact_root, "v3-aws-raw-transfer-bundle-v1.tar.gz"
  )
)
if (!all(vapply(paths, file.exists, logical(1L)))) {
  stop_completion("INPUT_FILES", "Completion evidence is incomplete.")
}

authority <- jsonlite::read_json(paths$authority, simplifyVector = TRUE)
transfer <- jsonlite::read_json(
  paths$transfer_receipt, simplifyVector = TRUE
)
import <- jsonlite::read_json(
  paths$import_receipt, simplifyVector = TRUE
)
diagnostic <- jsonlite::read_json(
  paths$truth_diagnostic, simplifyVector = TRUE
)
repair <- jsonlite::read_json(
  paths$repair_addendum, simplifyVector = TRUE
)
gate <- jsonlite::read_json(paths$gate, simplifyVector = TRUE)
result_lock <- jsonlite::read_json(
  paths$result_lock, simplifyVector = TRUE
)
validation <- jsonlite::read_json(
  paths$validation, simplifyVector = TRUE
)
criteria <- utils::read.csv(
  paths$criteria, stringsAsFactors = FALSE, check.names = FALSE
)
integrity <- utils::read.csv(
  paths$integrity, stringsAsFactors = FALSE, check.names = FALSE
)
validation_checks <- utils::read.csv(
  paths$validation_checks,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

if (
  !identical(authority$status, "RELEASED") ||
    !identical(transfer$status, "PASS") ||
    !identical(import$status, "PASS") ||
    !identical(diagnostic$status, "PASS_DEFECT_CONFIRMED") ||
    !identical(repair$status, "RELEASED_POSTRAW_PREGATE") ||
    !identical(gate$status, "PASS") ||
    !identical(gate$gate_id, "G-V3.1 INTERVAL_POSITIVE") ||
    !identical(gate$criteria_passed, 9L) ||
    !identical(gate$criteria_total, 9L) ||
    !identical(result_lock$status, "LOCKED") ||
    !identical(result_lock$scientific_gate_status, "PASS") ||
    !isTRUE(result_lock$paper_a_positive_branch_authorized) ||
    !identical(validation$status, "PASS") ||
    !identical(validation$checks_passed, 14L) ||
    !identical(validation$checks_total, 14L) ||
    !all(criteria$pass) ||
    nrow(criteria) != 9L ||
    !all(integrity$pass) ||
    !all(integrity$expected_sha256 == integrity$observed_sha256) ||
    !all(validation_checks$status == "PASS") ||
    nrow(validation_checks) != 14L ||
    isTRUE(gate$threshold_score_used_in_interval_gate) ||
    !identical(gate$threshold_metric_rows_consumed, 0L) ||
    !identical(gate$v2_r02_files_read, 0L) ||
    !identical(validation$existing_v2_r02_files_read, 0L) ||
    isTRUE(result_lock$method_changed_from_v2_validation) ||
    isTRUE(result_lock$acceptance_changed_from_v2_validation)
) {
  stop_completion("FINAL_STATE", "Scientific or validation gate failed.")
}
if (
  !identical(
    result_lock$gate_result_sha256, sha256(paths$gate)
  ) ||
    !identical(
      validation$primary_result_lock_sha256,
      sha256(paths$result_lock)
    ) ||
    !identical(
      gate$analysis_finalizer_repair_addendum_sha256,
      sha256(paths$repair_addendum)
    ) ||
    !identical(
      validation$finalizer_repair_addendum_sha256,
      sha256(paths$repair_addendum)
    )
) {
  stop_completion("FINAL_HASH_CHAIN", "Final hash chain failed.")
}

raw_manifest <- utils::read.delim(
  paths$raw_manifest, stringsAsFactors = FALSE, check.names = FALSE
)
raw <- grepl(
  paste0(
    "^codebase/research/v3/confirmatory-restart/",
    "evaluation-runs/fresh-untouched-test-v1/"
  ),
  raw_manifest$project_relative_path
)
raw_paths <- file.path(
  project_root, raw_manifest$project_relative_path[raw]
)
if (
  sum(raw) != 61L ||
    !all(file.exists(raw_paths)) ||
    !identical(
      unname(tools::sha256sum(raw_paths)),
      raw_manifest$sha256[raw]
    ) ||
    !identical(
      as.numeric(file.info(raw_paths)$size),
      as.numeric(raw_manifest$bytes[raw])
    )
) {
  stop_completion("RAW_RECHECK", "Imported raw data changed.")
}

output_records <- gate$output_files
for (role in names(output_records)) {
  record <- output_records[[role]]
  path <- file.path(final_root, record$filename)
  value <- utils::read.csv(
    path, stringsAsFactors = FALSE, check.names = FALSE
  )
  if (
    !identical(nrow(value), as.integer(record$rows)) ||
      !identical(sha256(path), record$sha256)
  ) {
    stop_completion("FINAL_OUTPUT_RECORD", role)
  }
}

receipt_path <- file.path(
  artifact_root, "v3-local-postprocess-completion-receipt-v1.json"
)
if (file.exists(receipt_path)) {
  stop_completion("RECEIPT_EXISTS", receipt_path)
}
receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-local-postprocess-completion-v1",
  status = "PASS",
  gate_id = "G-V3.2 LOCAL_POSTPROCESS_VALIDATED",
  completed_at_utc = format(
    Sys.time(), tz = "UTC", usetz = TRUE,
    format = "%Y-%m-%dT%H:%M:%SZ"
  ),
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  criteria_passed = gate$criteria_passed,
  criteria_total = gate$criteria_total,
  selected_primary_id = gate$selected_primary_id,
  independent_validation_status = validation$status,
  independent_validation_checks_passed = validation$checks_passed,
  independent_validation_checks_total = validation$checks_total,
  paper_a_positive_branch_authorized =
    result_lock$paper_a_positive_branch_authorized,
  phase11_authorized = result_lock$phase11_authorized,
  phase12_authorized = result_lock$phase12_authorized,
  raw_replication_keys = transfer$generated_replication_keys,
  raw_interval_endpoint_rows = transfer$interval_endpoint_rows,
  raw_threshold_score_rows = transfer$threshold_score_rows,
  raw_files_reverified_after_postprocess = sum(raw),
  raw_transfer_bundle_sha256 = sha256(paths$raw_bundle),
  raw_transfer_manifest_sha256 = sha256(paths$raw_manifest),
  original_authority_sha256 = sha256(paths$authority),
  transfer_authority_sha256 = sha256(paths$transfer_authority),
  local_import_receipt_sha256 = sha256(paths$import_receipt),
  truth_diagnostic_receipt_sha256 = sha256(paths$truth_diagnostic),
  finalizer_repair_addendum_sha256 = sha256(paths$repair_addendum),
  gate_result_sha256 = sha256(paths$gate),
  result_lock_sha256 = sha256(paths$result_lock),
  independent_validation_receipt_sha256 = sha256(paths$validation),
  truth_h_rows_canonicalized =
    gate$truth_h_rows_canonicalized,
  maximum_absolute_truth_h_residual_before_canonicalization =
    gate$maximum_absolute_truth_h_residual_before_canonicalization,
  raw_files_modified = FALSE,
  method_reselection_performed = FALSE,
  acceptance_criteria_modified = FALSE,
  threshold_metric_rows_consumed = 0L,
  v2_r02_files_read = 0L,
  gcp_accessed = FALSE,
  confidence_assessment = "READY_TO_SHARE_INTERVAL_RESULT",
  threshold_branch = "DEFER_TO_FUTURE_PAPER",
  next_action =
    "WRITE_QMD_HTML_LOG_AND_PACKAGE_LOCAL_POSTPROCESS_EVIDENCE"
)
write_json_atomic(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = receipt$status,
  gate_id = receipt$gate_id,
  scientific_gate_status = receipt$scientific_gate_status,
  scientific_gate_id = receipt$scientific_gate_id,
  criteria = paste0(
    receipt$criteria_passed, "/", receipt$criteria_total
  ),
  validation_checks = paste0(
    receipt$independent_validation_checks_passed, "/",
    receipt$independent_validation_checks_total
  ),
  receipt_sha256 = sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
