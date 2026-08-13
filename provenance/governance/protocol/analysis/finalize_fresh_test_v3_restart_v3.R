#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3f_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3f_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3f_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3f_sha256 <- function(path) {
  if (!file.exists(path)) v3f_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3f_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3f_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3f_write_csv_c99 <- function(value, path) {
  serialized <- value
  double_columns <- names(serialized)[vapply(
    serialized, is.double, logical(1L)
  )]
  for (column in double_columns) {
    original <- serialized[[column]]
    encoded <- rep(NA_character_, length(original))
    encoded[is.nan(original)] <- "NaN"
    defined <- !is.na(original)
    encoded[defined] <- sprintf("%a", original[defined])
    serialized[[column]] <- encoded
  }
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(serialized, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3f_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

v3f_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3f_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

arguments <- commandArgs(trailingOnly = TRUE)
authority_argument <- v3f_argument(arguments, "authority")
repair_addendum_argument <- v3f_argument(
  arguments, "repair-addendum"
)
output_root_argument <- v3f_argument(arguments, "output-root")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3f_stop("SCRIPT_PATH", "Cannot identify finalizer script.")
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
project_root <- v3f_find_project_root(dirname(script_path))

release_token <- Sys.getenv("PAPERA_V3_FRESH_TEST_ACCESS", unset = "")
released_authority_sha <- Sys.getenv(
  "PAPERA_V3_AUTHORITY_SHA256", unset = ""
)
if (
  !identical(release_token, "G_V3_FRESH_TEST_RELEASED") ||
    !grepl("^[0-9a-f]{64}$", released_authority_sha)
) {
  v3f_stop("RELEASE_TOKEN", "Fresh-test authority is not released.")
}
authority_path <- normalizePath(
  authority_argument, winslash = "/", mustWork = TRUE
)
if (!identical(v3f_sha256(authority_path), released_authority_sha)) {
  v3f_stop("AUTHORITY_HASH", "Authority receipt hash drift.")
}
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
repair_addendum_path <- normalizePath(
  repair_addendum_argument, winslash = "/", mustWork = TRUE
)
repair_addendum_sha <- v3f_sha256(repair_addendum_path)
repair_addendum <- jsonlite::read_json(
  repair_addendum_path, simplifyVector = FALSE
)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !is.list(authority$locks)
) {
  v3f_stop("AUTHORITY_STATE", "Authority receipt is not executable.")
}

lock_path <- function(lock_id) {
  lock <- authority$locks[[lock_id]]
  if (
    !is.list(lock) ||
      !all(c("project_relative_path", "sha256") %in% names(lock))
  ) {
    v3f_stop("LOCK_RECORD", lock_id)
  }
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3f_sha256(path), lock$sha256)) {
    v3f_stop("LOCK_DRIFT", lock_id)
  }
  path
}

finalizer_lock_path <- lock_path("finalizer")
launch_path <- lock_path("launch_manifest")
contract_path <- lock_path("raw_contract")
method_lock_path <- lock_path("method_lock")
public_lock_path <- lock_path("public_semantics_lock")
summarizer_path <- lock_path("summarizer")
evaluator_path <- lock_path("evaluator")
lock_path("worker")
lock_path("launcher")
lock_path("independent_validator")
local_import_receipt_path <- file.path(
  project_root,
  repair_addendum$local_import_receipt$project_relative_path
)
truth_diagnostic_receipt_path <- file.path(
  project_root,
  repair_addendum$truth_diagnostic_receipt$project_relative_path
)
truth_diagnostic_receipt <- jsonlite::read_json(
  truth_diagnostic_receipt_path, simplifyVector = FALSE
)
replacement_finalizer_path <- file.path(
  project_root,
  repair_addendum$replacement_finalizer$project_relative_path
)
if (
  !identical(
    repair_addendum$status,
    "RELEASED_POSTRAW_PREGATE"
  ) ||
    !identical(
      repair_addendum$gate_id,
      "G-V3.0I FINALIZER_TRUTH_CANONICALIZATION_REPAIR_RELEASED"
    ) ||
    !identical(
      repair_addendum$original_authority_sha256,
      released_authority_sha
    ) ||
    !identical(
      repair_addendum$original_finalizer$sha256,
      v3f_sha256(finalizer_lock_path)
    ) ||
    !identical(
      normalizePath(replacement_finalizer_path),
      script_path
    ) ||
    !identical(
      repair_addendum$replacement_finalizer$sha256,
      v3f_sha256(script_path)
    ) ||
    !identical(
      repair_addendum$local_import_receipt$sha256,
      v3f_sha256(local_import_receipt_path)
    ) ||
    !identical(
      repair_addendum$truth_diagnostic_receipt$sha256,
      v3f_sha256(truth_diagnostic_receipt_path)
    ) ||
    !identical(
      truth_diagnostic_receipt$status,
      "PASS_DEFECT_CONFIRMED"
    ) ||
    !identical(
      as.integer(truth_diagnostic_receipt$cells_checked),
      32L
    ) ||
    !isTRUE(
      truth_diagnostic_receipt$
        all_cells_within_worker_tolerance_1e12
    ) ||
    !identical(
      repair_addendum$outcome_boundary$scientific_gate_status,
      "NOT_EVALUATED"
    ) ||
    !isFALSE(
      repair_addendum$outcome_boundary$
        coverage_or_efficiency_metrics_computed
    ) ||
    !identical(
      repair_addendum$repair_contract$receipt_hash_lookup,
      "POSITIONAL_ARRAY_INDEX_BY_WORKER_ID"
    ) ||
    !identical(
      repair_addendum$repair_contract$truth_h_handling,
      paste0(
        "VERIFY_WITHIN_1E12_THEN_CANONICALIZE_",
        "TO_LAUNCH_LOCK_IN_MEMORY"
      )
    ) ||
    isTRUE(
      repair_addendum$repair_contract$scientific_method_changed
    ) ||
    isTRUE(
      repair_addendum$repair_contract$acceptance_criteria_changed
    )
) {
  v3f_stop(
    "FINALIZER_REPAIR_ADDENDUM",
    "Post-compute pre-evaluation repair authority is invalid."
  )
}

expected_output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
provided_output_root <- normalizePath(
  output_root_argument, winslash = "/", mustWork = TRUE
)
if (!identical(provided_output_root, expected_output_root)) {
  v3f_stop("OUTPUT_ROOT", "Output root is not the released fresh root.")
}
launch_terminal_path <- file.path(
  expected_output_root, "launch-metadata",
  "launch-terminal-receipt-v1.json"
)
launch_terminal <- jsonlite::read_json(
  launch_terminal_path, simplifyVector = FALSE
)
if (
  !identical(launch_terminal$status, "PASS") ||
    !identical(
      launch_terminal$authority_receipt_sha256,
      released_authority_sha
    ) ||
    !identical(as.integer(launch_terminal$worker_receipts_passed), 12L)
) {
  v3f_stop("LAUNCH_TERMINAL", "Worker launch is not terminal PASS.")
}
expected_receipt_hashes <- unname(unlist(
  launch_terminal$worker_receipt_sha256,
  recursive = TRUE,
  use.names = FALSE
))
if (
  length(expected_receipt_hashes) != 12L ||
    any(!grepl("^[0-9a-f]{64}$", expected_receipt_hashes))
) {
  v3f_stop(
    "WORKER_RECEIPT_HASH_ARRAY",
    "Expected exactly 12 positional SHA-256 values."
  )
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
contract <- jsonlite::read_json(contract_path, simplifyVector = TRUE)
if (
  nrow(launch) != 32L ||
    !identical(as.integer(launch$cell_ordinal), 96:127) ||
    sum(launch$replications) != 108000L
) {
  v3f_stop("LAUNCH_CONTRACT", "Fresh launch schedule drifted.")
}

integrity_rows <- list()
feature_rows <- vector("list", 12L)
interval_rows <- vector("list", 12L)
for (worker_id in seq_len(12L)) {
  worker_root <- file.path(
    expected_output_root, sprintf("worker-%02d", worker_id)
  )
  receipt_path <- file.path(worker_root, "terminal-receipt-v1.json")
  expected_receipt_sha <- expected_receipt_hashes[[worker_id]]
  if (
    !is.character(expected_receipt_sha) ||
      length(expected_receipt_sha) != 1L ||
      !identical(v3f_sha256(receipt_path), expected_receipt_sha)
  ) {
    v3f_stop("WORKER_RECEIPT_HASH", as.character(worker_id))
  }
  receipt <- jsonlite::read_json(receipt_path, simplifyVector = FALSE)
  if (
    !identical(receipt$status, "PASS") ||
      !identical(as.integer(receipt$worker_id), worker_id) ||
      !identical(as.integer(receipt$owned_replication_keys), 9000L)
  ) {
    v3f_stop("WORKER_RECEIPT", as.character(worker_id))
  }
  feature_path <- file.path(
    worker_root, receipt$files$replication_features$filename
  )
  interval_path <- file.path(
    worker_root, receipt$files$interval_endpoints$filename
  )
  feature_sha <- v3f_sha256(feature_path)
  interval_sha <- v3f_sha256(interval_path)
  if (
    !identical(
      feature_sha, receipt$files$replication_features$sha256
    ) ||
      !identical(
        interval_sha, receipt$files$interval_endpoints$sha256
      )
  ) {
    v3f_stop("WORKER_DATA_HASH", as.character(worker_id))
  }
  integrity_rows[[length(integrity_rows) + 1L]] <- data.frame(
    check_id = sprintf("WORKER_%02d_PRIMARY_FEATURE", worker_id),
    evidence_scope = "INTERVAL_ONLY",
    expected_sha256 = receipt$files$replication_features$sha256,
    observed_sha256 = feature_sha,
    pass = TRUE,
    stringsAsFactors = FALSE
  )
  integrity_rows[[length(integrity_rows) + 1L]] <- data.frame(
    check_id = sprintf("WORKER_%02d_PRIMARY_INTERVAL", worker_id),
    evidence_scope = "INTERVAL_ONLY",
    expected_sha256 = receipt$files$interval_endpoints$sha256,
    observed_sha256 = interval_sha,
    pass = TRUE,
    stringsAsFactors = FALSE
  )
  integrity_rows[[length(integrity_rows) + 1L]] <- data.frame(
    check_id = sprintf("WORKER_%02d_WORKER_RECEIPT", worker_id),
    evidence_scope = "INTERVAL_ONLY",
    expected_sha256 = expected_receipt_sha,
    observed_sha256 = v3f_sha256(receipt_path),
    pass = TRUE,
    stringsAsFactors = FALSE
  )
  feature_rows[[worker_id]] <- utils::read.csv(
    feature_path, stringsAsFactors = FALSE, check.names = FALSE,
    na.strings = ""
  )
  interval_rows[[worker_id]] <- utils::read.csv(
    interval_path, stringsAsFactors = FALSE, check.names = FALSE,
    na.strings = ""
  )
}
feature <- do.call(rbind, feature_rows)
endpoints <- do.call(rbind, interval_rows)
if (
  nrow(feature) != 108000L ||
    nrow(endpoints) != 648000L ||
    anyDuplicated(feature[c("cell_id", "replication_id")]) ||
    anyDuplicated(endpoints[c("cell_id", "replication_id", "method_id")])
) {
  v3f_stop("CANONICAL_ROWS", "Canonical raw rows or keys drifted.")
}
launch_truth_index <- match(endpoints$cell_id, launch$cell_id)
if (anyNA(launch_truth_index)) {
  v3f_stop(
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
  v3f_stop(
    "TRUTH_CANONICALIZATION_RESIDUAL",
    "Endpoint truth differs beyond the frozen worker tolerance."
  )
}
truth_canonicalization_rows <- sum(truth_difference != 0)
truth_canonicalization_max_abs <- max(abs(truth_difference))
endpoints$truth_h <- launch_locked_truth
if (!identical(as.double(endpoints$truth_h), launch_locked_truth)) {
  v3f_stop(
    "TRUTH_CANONICALIZATION_EXACT",
    "In-memory truth does not exactly equal the launch lock."
  )
}
expected_methods <- c(
  "CMP-RAW-BB-EQUAL-TAIL-v1",
  "CMP-BASIC-BB-v1",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",
  "CMP-BCA-BB-v1",
  "CMP-DELTA-IF-WALD-v1",
  "CMP-NPB-PERCENTILE-v1"
)
if (
  !setequal(unique(endpoints$method_id), expected_methods) ||
    any(endpoints$evidence_state != "UNTOUCHED_TEST") ||
    any(
      endpoints$schema_version !=
        "paperA-v3-confirmatory-restart-interval-endpoint-v1"
    )
) {
  v3f_stop("ENDPOINT_SCHEMA", "Endpoint method/schema contract drifted.")
}

artifact_checks <- list(
  LAUNCH_MANIFEST = "launch_manifest",
  RAW_CONTRACT = "raw_contract",
  PUBLIC_LOCK = "public_semantics_lock",
  INTERVAL_SUMMARIZER = "summarizer",
  INTERVAL_GATE_EVALUATOR = "evaluator",
  V3_AUTHORITY_RECEIPT = NULL,
  ANALYSIS_FINALIZER = "finalizer",
  METHOD_LOCK = "method_lock"
)
for (check_id in names(artifact_checks)) {
  lock_id <- artifact_checks[[check_id]]
  if (is.null(lock_id)) {
    expected_sha <- released_authority_sha
    observed_sha <- v3f_sha256(authority_path)
  } else {
    expected_sha <- authority$locks[[lock_id]]$sha256
    observed_sha <- v3f_sha256(
      file.path(
        project_root,
        authority$locks[[lock_id]]$project_relative_path
      )
    )
  }
  integrity_rows[[length(integrity_rows) + 1L]] <- data.frame(
    check_id = check_id,
    evidence_scope = "INTERVAL_ONLY",
    expected_sha256 = expected_sha,
    observed_sha256 = observed_sha,
    pass = identical(expected_sha, observed_sha),
    stringsAsFactors = FALSE
  )
}
integrity_checks <- do.call(rbind, integrity_rows)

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
interval_integrity_evidence <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-interval-only-integrity-evidence-v1",
  status = "PASS",
  evidence_scope = "INTERVAL_ONLY",
  primary_replication_keys = nrow(feature),
  interval_endpoint_rows = nrow(endpoints),
  prefix_audit_keys = 0L,
  prefix_primary_replay_interval_rows = 0L,
  regular_primary_keys = sum(
    feature$evaluation_domain == "PRIMARY_REGULAR"
  ),
  stress_primary_keys = sum(
    feature$evaluation_domain == "STRESS_DIAGNOSTIC"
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
  interval_integrity_evidence = interval_integrity_evidence,
  stress_evidence = stress_evidence
)

final_root <- file.path(expected_output_root, "final")
if (file.exists(final_root) || dir.exists(final_root)) {
  v3f_stop("FINAL_ROOT_EXISTS", final_root)
}
dir.create(final_root, recursive = TRUE, showWarnings = FALSE)
tables <- list(
  cell_metrics = summary$cell_metrics,
  family_metrics = summary$family_metrics,
  same_gate_eligibility = summary$same_gate_eligibility,
  efficiency_metrics = summary$efficiency_metrics,
  stress_evidence = stress_evidence,
  interval_integrity_checks = integrity_checks,
  gate_criteria = gate$criterion
)
output_records <- list()
for (role in names(tables)) {
  path <- file.path(final_root, paste0(role, "-v1.csv"))
  v3f_write_csv_c99(tables[[role]], path)
  output_records[[role]] <- list(
    filename = basename(path),
    rows = nrow(tables[[role]]),
    sha256 = v3f_sha256(path)
  )
}
gate_summary <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-interval-gate-result-v1",
  status = gate$status,
  gate_id = gate$gate_id,
  selected_primary_id = gate$selected_primary_id,
  criteria_passed = sum(gate$criterion$pass),
  criteria_total = nrow(gate$criterion),
  no_reselection_performed = gate$no_reselection_performed,
  acceptance_threshold_modified = gate$acceptance_threshold_modified,
  threshold_score_used_in_interval_gate =
    gate$threshold_score_used_in_interval_gate,
  v2_r02_files_read = 0L,
  threshold_metric_rows_consumed = 0L,
  authority_receipt_sha256 = released_authority_sha,
  analysis_finalizer_repair_addendum_sha256 = repair_addendum_sha,
  analysis_finalizer_executed_sha256 = v3f_sha256(script_path),
  worker_receipt_hash_lookup =
    "POSITIONAL_ARRAY_INDEX_BY_WORKER_ID",
  truth_h_canonicalization =
    "LAUNCH_LOCK_IN_MEMORY_AFTER_1E12_RESIDUAL_CHECK",
  truth_h_rows_canonicalized = truth_canonicalization_rows,
  maximum_absolute_truth_h_residual_before_canonicalization =
    truth_canonicalization_max_abs,
  output_files = output_records
)
gate_summary_path <- file.path(
  final_root, "interval-gate-result-v1.json"
)
v3f_write_json(gate_summary, gate_summary_path)
result_lock <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-result-lock-v1",
  status = "LOCKED",
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  paper_a_positive_branch_authorized =
    identical(gate$status, "PASS"),
  phase11_authorized = identical(gate$status, "PASS"),
  phase12_authorized = identical(gate$status, "PASS"),
  selected_primary_id = gate$selected_primary_id,
  method_changed_from_v2_validation = FALSE,
  acceptance_changed_from_v2_validation = FALSE,
  fresh_sf04_test_used = TRUE,
  v2_r02_outputs_used = FALSE,
  threshold_branch = "DEFER_TO_FUTURE_PAPER",
  gate_result_sha256 = v3f_sha256(gate_summary_path),
  authority_receipt_sha256 = released_authority_sha,
  analysis_finalizer_repair_addendum_sha256 = repair_addendum_sha,
  analysis_finalizer_executed_sha256 = v3f_sha256(script_path),
  raw_transfer_bundle_sha256 =
    repair_addendum$local_import_receipt$bundle_sha256,
  truth_h_canonicalization =
    "LAUNCH_LOCK_IN_MEMORY_AFTER_1E12_RESIDUAL_CHECK",
  truth_h_rows_canonicalized = truth_canonicalization_rows,
  maximum_absolute_truth_h_residual_before_canonicalization =
    truth_canonicalization_max_abs
)
result_lock_path <- file.path(final_root, "result-lock-v1.json")
v3f_write_json(result_lock, result_lock_path)
cat(jsonlite::toJSON(list(
  status = "PASS",
  scientific_gate_status = gate$status,
  scientific_gate_id = gate$gate_id,
  criteria_passed = sum(gate$criterion$pass),
  criteria_total = nrow(gate$criterion),
  analysis_finalizer_repair_addendum_sha256 =
    repair_addendum_sha,
  result_lock = result_lock_path,
  result_lock_sha256 = v3f_sha256(result_lock_path)
), auto_unbox = TRUE, digits = NA), "\n")
