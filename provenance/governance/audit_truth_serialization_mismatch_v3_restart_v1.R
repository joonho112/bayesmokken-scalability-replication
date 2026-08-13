#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

stop_audit <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

sha256 <- function(path) {
  if (!file.exists(path)) stop_audit("FILE_MISSING", path)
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
      stop_audit("PROJECT_ROOT", "Paper A project root not found.")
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
    stop_audit("ATOMIC_RENAME", path)
  }
}

write_csv_atomic <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(value, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    stop_audit("ATOMIC_RENAME", path)
  }
}

project_root <- find_project_root()
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
artifact_root <- file.path(v3_root, "governance", "artifacts")
authority_path <- file.path(
  artifact_root, "v3-fresh-test-authority-release-v1.json"
)
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY")
) {
  stop_audit("AUTHORITY", "Original authority is not released.")
}
launch_path <- file.path(
  project_root,
  authority$locks$launch_manifest$project_relative_path
)
if (!identical(sha256(launch_path), authority$locks$launch_manifest$sha256)) {
  stop_audit("LAUNCH_HASH", "Launch manifest drifted.")
}
output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
if (!dir.exists(output_root) || dir.exists(file.path(output_root, "final"))) {
  stop_audit(
    "EVIDENCE_BOUNDARY",
    "Raw output must exist and final output must be absent."
  )
}

cell_path <- file.path(
  artifact_root, "v3-truth-serialization-mismatch-by-cell-v1.csv"
)
receipt_path <- file.path(
  artifact_root, "v3-truth-serialization-diagnostic-receipt-v1.json"
)
if (file.exists(cell_path) || file.exists(receipt_path)) {
  stop_audit("OUTPUT_EXISTS", "Diagnostic artifacts cannot be overwritten.")
}

read_truth_columns <- function(path) {
  header <- names(utils::read.csv(
    path, nrows = 0L, stringsAsFactors = FALSE, check.names = FALSE
  ))
  required <- c("cell_id", "truth_h")
  if (!all(required %in% header)) {
    stop_audit("ENDPOINT_COLUMNS", path)
  }
  classes <- rep("NULL", length(header))
  classes[match("cell_id", header)] <- "character"
  classes[match("truth_h", header)] <- "character"
  value <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    colClasses = classes,
    na.strings = character(),
    quote = "\"",
    comment.char = ""
  )
  value$truth_h <- suppressWarnings(as.numeric(value$truth_h))
  if (any(!is.finite(value$truth_h))) {
    stop_audit("TRUTH_PARSE", path)
  }
  value
}

endpoint_paths <- file.path(
  output_root,
  sprintf("worker-%02d/interval-endpoints-v1.csv", seq_len(12L))
)
if (!all(file.exists(endpoint_paths))) {
  stop_audit("ENDPOINT_FILES", "Expected 12 endpoint files.")
}
truth_rows <- do.call(rbind, lapply(endpoint_paths, read_truth_columns))
if (nrow(truth_rows) != 648000L) {
  stop_audit("ENDPOINT_ROWS", as.character(nrow(truth_rows)))
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
if (
  nrow(launch) != 32L ||
    !identical(as.integer(launch$cell_ordinal), 96:127)
) {
  stop_audit("LAUNCH_ROWS", "Expected 32 SF04 cells.")
}

cell_rows <- lapply(launch$cell_id, function(cell_id) {
  observed <- unique(truth_rows$truth_h[truth_rows$cell_id == cell_id])
  if (length(observed) != 1L) {
    stop_audit("CELL_TRUTH_UNIQUE", cell_id)
  }
  expected <- launch$truth_h[launch$cell_id == cell_id]
  difference <- observed - expected
  data.frame(
    cell_id = cell_id,
    launch_truth_h = expected,
    launch_truth_h_c99 = sprintf("%a", expected),
    endpoint_truth_h = observed,
    endpoint_truth_h_c99 = sprintf("%a", observed),
    signed_difference = difference,
    absolute_difference = abs(difference),
    exact_binary_match = identical(
      as.double(observed), as.double(expected)
    ),
    within_worker_tolerance_1e12 = abs(difference) <= 1e-12,
    stringsAsFactors = FALSE
  )
})
by_cell <- do.call(rbind, cell_rows)
if (
  nrow(by_cell) != 32L ||
    !all(by_cell$within_worker_tolerance_1e12)
) {
  stop_audit(
    "TRUTH_RESIDUAL",
    "Endpoint truth exceeds the worker launch tolerance."
  )
}
write_csv_atomic(by_cell, cell_path)

receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-truth-serialization-diagnostic-v1",
  status = "PASS_DEFECT_CONFIRMED",
  gate_id = "G-V3.0H TRUTH_SERIALIZATION_DEFECT_CONFIRMED",
  original_authority_sha256 = sha256(authority_path),
  launch_manifest_sha256 = sha256(launch_path),
  endpoint_files = length(endpoint_paths),
  endpoint_rows_scanned = nrow(truth_rows),
  semantic_columns_read = c("cell_id", "truth_h"),
  other_scientific_outcome_columns_read = FALSE,
  cells_checked = nrow(by_cell),
  cells_exact_binary_match = sum(by_cell$exact_binary_match),
  cells_with_binary_mismatch = sum(!by_cell$exact_binary_match),
  maximum_absolute_truth_difference =
    max(by_cell$absolute_difference),
  all_cells_within_worker_tolerance_1e12 =
    all(by_cell$within_worker_tolerance_1e12),
  coverage_or_efficiency_metrics_computed = FALSE,
  scientific_gate_status = "NOT_EVALUATED",
  final_directory_present = FALSE,
  v2_r02_files_read = 0L,
  by_cell_file = list(
    project_relative_path = sub(
      paste0("^", project_root, "/"), "", cell_path
    ),
    sha256 = sha256(cell_path),
    rows = nrow(by_cell)
  ),
  diagnosed_repair =
    "CANONICALIZE_IN_MEMORY_TRUTH_H_TO_LAUNCH_LOCK_AFTER_TOLERANCE_CHECK"
)
write_json_atomic(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = receipt$status,
  cells_checked = receipt$cells_checked,
  cells_with_binary_mismatch = receipt$cells_with_binary_mismatch,
  maximum_absolute_truth_difference =
    receipt$maximum_absolute_truth_difference,
  receipt_sha256 = sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
