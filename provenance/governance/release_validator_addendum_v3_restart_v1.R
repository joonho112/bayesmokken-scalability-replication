#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3va_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3va_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3va_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3va_sha256 <- function(path) {
  if (!file.exists(path)) v3va_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3va_write_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3va_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

project_root <- v3va_find_project_root()
v3_relative <- "codebase/research/v3/confirmatory-restart"
governance_root <- file.path(project_root, v3_relative, "governance")
authority_path <- file.path(
  governance_root, "artifacts",
  "v3-fresh-test-authority-release-v1.json"
)
addendum_path <- file.path(
  governance_root, "artifacts",
  "v3-independent-validator-preoutcome-addendum-v1.json"
)
validator_relative <- paste0(
  v3_relative, "/protocol/analysis/",
  "independently_validate_fresh_test_v3_restart_v2.R"
)
validator_path <- file.path(project_root, validator_relative)
if (file.exists(addendum_path)) {
  v3va_stop(
    "ADDENDUM_ALREADY_EXISTS",
    "The validator addendum cannot be overwritten."
  )
}
if (
  !file.exists(authority_path) ||
    !file.exists(validator_path) ||
    inherits(try(parse(file = validator_path), silent = TRUE), "try-error")
) {
  v3va_stop("ADDENDUM_INPUT", "Authority or validator v2 is invalid.")
}
authority <- jsonlite::read_json(
  authority_path, simplifyVector = FALSE
)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY")
) {
  v3va_stop("AUTHORITY_STATE", "Original authority is not released.")
}

fresh_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
worker_files <- if (dir.exists(fresh_root)) {
  list.files(
    fresh_root,
    pattern = "^(terminal-receipt-v1[.]json|replication-features-v1[.]csv|interval-endpoints-v1[.]csv|threshold-scores-v1[.]csv)$",
    recursive = TRUE,
    full.names = TRUE
  )
} else {
  character()
}
if (length(worker_files)) {
  v3va_stop(
    "OUTCOME_BOUNDARY",
    "Worker output files already exist; pre-outcome addendum is forbidden."
  )
}

addendum <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-validator-preoutcome-addendum-v1",
  status = "RELEASED_PRE_OUTCOME",
  gate_id = "G-V3.0A INDEPENDENT_VALIDATOR_ROWNAME_REPAIR",
  original_authority_sha256 = v3va_sha256(authority_path),
  defect = list(
    affected_script =
      authority$locks$independent_validator$project_relative_path,
    affected_script_sha256 =
      authority$locks$independent_validator$sha256,
    scientific_computation_affected = FALSE,
    detail = paste(
      "Validator v1 compared data.frame row.names attributes after CSV",
      "round-trip even though the frozen writer intentionally omitted",
      "row names. Validator v2 compares columns, types, row order, and",
      "values exactly while ignoring only the nonsemantic row.names",
      "attribute."
    )
  ),
  replacement_validator = list(
    project_relative_path = validator_relative,
    sha256 = v3va_sha256(validator_path)
  ),
  outcome_boundary = list(
    worker_output_files_present = length(worker_files),
    scientific_outcome_rows_read = 0L,
    threshold_score_rows_read = 0L,
    v2_r02_files_read = 0L
  ),
  scientific_contract = list(
    summarizer_sha256 = authority$locks$summarizer$sha256,
    evaluator_sha256 = authority$locks$evaluator$sha256,
    finalizer_sha256 = authority$locks$finalizer$sha256,
    method_changed = FALSE,
    acceptance_criteria_changed = FALSE,
    test_reselection_allowed = FALSE
  ),
  execution_policy = list(
    validator_v1_execution_required = FALSE,
    validator_v2_execution_required = TRUE,
    result_recomputation_from_worker_endpoints_required = TRUE
  )
)
v3va_write_json(addendum, addendum_path)
cat(jsonlite::toJSON(list(
  status = addendum$status,
  gate_id = addendum$gate_id,
  addendum = addendum_path,
  addendum_sha256 = v3va_sha256(addendum_path),
  validator_v2_sha256 =
    addendum$replacement_validator$sha256,
  worker_output_files_present =
    addendum$outcome_boundary$worker_output_files_present
), auto_unbox = TRUE, digits = NA), "\n")
