# +---------------------------------------------------------------------------+
# | REFERENCE CODE -- ARCHIVAL. NOTHING IN THIS PACKAGE SOURCES THIS FILE.     |
# |                                                                           |
# | This is the pipeline that produced data-frozen/, preserved as it ran. It   |
# | is here to be READ, not executed: it expects the research tree, a twelve-  |
# | worker fleet, and inputs this package does not ship. The exhibit layer     |
# | rebuilds every number from the frozen snapshot instead.                    |
# |                                                                           |
# | Only this banner was added. Every code line below is byte-identical to     |
# | the archival original; reference-code/README.md records the digests.       |
# +---------------------------------------------------------------------------+

#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(digest)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = FALSE)
script_path <- normalizePath(
  sub("^--file=", "", args[grep("^--file=", args)]),
  mustWork = TRUE
)
research_root <- normalizePath(file.path(dirname(script_path), ".."),
                               mustWork = TRUE)
paper_root <- normalizePath(file.path(research_root, "..", ".."),
                            mustWork = TRUE)
sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)
relative_to_paper <- function(path) {
  prefix <- paste0(paper_root, "/")
  sub(prefix, "", normalizePath(path, mustWork = TRUE), fixed = TRUE)
}

threshold <- 0.30
target_condition <- "pbs04_mod_j10_h30"
audit_root <- file.path(
  research_root, "results", "audit", "binary-primary-v1"
)
correction_root <- file.path(
  research_root, "results", "corrections", "strict-threshold-v1.1"
)
manifest_root <- file.path(research_root, "results", "manifest")
dir.create(correction_root, recursive = TRUE, showWarnings = FALSE)

base_path <- file.path(audit_root, "all-scale-adjudicated.rds")
output_path <- file.path(
  audit_root, "all-scale-adjudicated-v1.1.rds"
)
condition_path <- file.path(
  research_root, "config", "primary-condition-table-binary-v1.csv"
)
parent_lock_path <- file.path(
  manifest_root, "primary-results-lock-v1.json"
)
parent_inventory_path <- file.path(
  research_root, "results", "locked", "primary-results-v1",
  "source-checksums.csv"
)
mixture_summary_path <- file.path(
  research_root, "results", "derived",
  "binary-mixture-calibration-summary.csv"
)
required <- c(
  base_path, condition_path, parent_lock_path, parent_inventory_path,
  mixture_summary_path
)
stopifnot(all(file.exists(required)))

base <- readRDS(base_path)
condition <- read.csv(condition_path, stringsAsFactors = FALSE)
condition_index <- match(base$condition_id, condition$condition_id)
if (anyNA(condition_index)) {
  stop("Scale rows include an unregistered condition", call. = FALSE)
}
declared_event <- as.integer(condition$truth_event[condition_index])
declared_h <- as.numeric(condition$truth_h[condition_index])
strict_from_declared_h <- as.integer(declared_h > threshold)
if (!identical(declared_event, strict_from_declared_h)) {
  stop(
    "Frozen condition table violates the strict-threshold contract",
    call. = FALSE
  )
}

changed <- which(base$truth_event != declared_event)
if (length(changed) != 500L ||
    !all(base$condition_id[changed] == target_condition) ||
    !all(base$role[changed] == "stress") ||
    any(condition$mixture_member[
      match(target_condition, condition$condition_id)
    ])) {
  stop("Unexpected strict-threshold correction scope", call. = FALSE)
}

corrected <- base
corrected$truth_event <- declared_event
unchanged_columns <- setdiff(names(base), "truth_event")
if (!identical(base[unchanged_columns], corrected[unchanged_columns])) {
  stop("A non-truth-event cell changed", call. = FALSE)
}
if (!identical(attributes(base), attributes(corrected))) {
  stop("Data-frame attributes changed", call. = FALSE)
}
saveRDS(corrected, output_path, version = 3)

row_audit <- data.frame(
  condition_id = base$condition_id[changed],
  role = base$role[changed],
  replication = base$replication[changed],
  reconstructed_truth_H = base$truth_H[changed],
  frozen_truth_h = declared_h[changed],
  threshold = threshold,
  old_truth_event = base$truth_event[changed],
  new_truth_event = corrected$truth_event[changed],
  stringsAsFactors = FALSE
)
row_audit_path <- file.path(correction_root, "row-corrections.csv")
write.csv(row_audit, row_audit_path, row.names = FALSE)

decision <- function(block, method) {
  switch(
    method,
    bb = block$bb_probability_gt_threshold > 0.5,
    delta = block$delta_estimate > threshold,
    bootstrap = block$bootstrap_estimate > threshold
  )
}
decision_error <- function(block, method) {
  call <- decision(block, method)
  mean(!is.finite(call) | call != (block$truth_event == 1L))
}
base_target <- base[base$condition_id == target_condition, , drop = FALSE]
corrected_target <- corrected[
  corrected$condition_id == target_condition, , drop = FALSE
]
methods <- c("bb", "delta", "bootstrap")
decision_delta <- data.frame(
  condition_id = target_condition,
  method = methods,
  old_truth_event = 1L,
  new_truth_event = 0L,
  old_decision_error = vapply(
    methods, function(m) decision_error(base_target, m), numeric(1)
  ),
  new_decision_error = vapply(
    methods, function(m) decision_error(corrected_target, m), numeric(1)
  ),
  stringsAsFactors = FALSE
)
expected_old <- c(bb = 0.194, delta = 0.272, bootstrap = 0.270)
expected_new <- c(bb = 0.806, delta = 0.728, bootstrap = 0.730)
if (!isTRUE(all.equal(
  stats::setNames(decision_delta$old_decision_error, methods),
  expected_old, tolerance = 1e-15
)) || !isTRUE(all.equal(
  stats::setNames(decision_delta$new_decision_error, methods),
  expected_new, tolerance = 1e-15
))) {
  stop("Decision-error correction did not match the exact complement", call. = FALSE)
}
decision_delta_path <- file.path(
  correction_root, "decision-error-delta.csv"
)
write.csv(decision_delta, decision_delta_path, row.names = FALSE)

mixture_ids <- condition$condition_id[condition$mixture_member]
mixture_rows <- base$condition_id %in% mixture_ids
if (sum(mixture_rows) != 12000L ||
    !identical(base[mixture_rows, ], corrected[mixture_rows, ])) {
  stop("Frozen calibration-mixture rows changed", call. = FALSE)
}
mixture_invariance_path <- file.path(
  manifest_root, "primary-threshold-mixture-invariance-v1.1.json"
)
mixture_invariance <- list(
  schema_version = "primary-threshold-mixture-invariance-v1.1",
  status = "PASS",
  threshold = threshold,
  mixture_conditions = length(mixture_ids),
  mixture_rows = sum(mixture_rows),
  changed_mixture_rows = 0,
  mixture_rows_identical = TRUE,
  parent_mixture_summary_path = relative_to_paper(mixture_summary_path),
  parent_mixture_summary_sha256 = sha(mixture_summary_path),
  parent_mixture_summary_expected_sha256 =
    "d73da473bbff2e6b015d1fdaea7db2f846a6bb7a0147b200742cc65b15d5bd7c",
  affected_condition = target_condition,
  affected_condition_is_mixture_member = FALSE
)
if (mixture_invariance$parent_mixture_summary_sha256 !=
    mixture_invariance$parent_mixture_summary_expected_sha256) {
  stop("Frozen mixture summary hash changed", call. = FALSE)
}
write_json(
  mixture_invariance, mixture_invariance_path,
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

invariance <- data.frame(
  check = c(
    "input_rows", "output_rows", "input_columns", "output_columns",
    "corrected_rows", "corrected_columns", "affected_conditions",
    "affected_mixture_rows", "non_truth_event_cells_identical",
    "attributes_identical", "raw_files_modified"
  ),
  observed = c(
    nrow(base), nrow(corrected), ncol(base), ncol(corrected),
    length(changed), 1L, length(unique(base$condition_id[changed])),
    0L, TRUE, TRUE, 0L
  ),
  expected = c(
    15500L, 15500L, 55L, 55L, 500L, 1L, 1L, 0L,
    TRUE, TRUE, 0L
  ),
  pass = TRUE,
  stringsAsFactors = FALSE
)
invariance_path <- file.path(correction_root, "invariance-audit.csv")
write.csv(invariance, invariance_path, row.names = FALSE)

affected_shards <- file.path(
  research_root, "results", "raw", "binary-primary-v1", "stress",
  sprintf("stress-%03d-scale.csv", 16:20)
)
stopifnot(all(file.exists(affected_shards)))
execution_paths <- file.path(
  research_root,
  c(
    "R/primary/primary-engine-v1.1.R",
    "R/primary/primary-shard-v1.1.R",
    "scripts/prepare-primary-launch-v1.1.R",
    "scripts/run-primary-worker-v1.1.R",
    "scripts/run-binary-primary-smoke-v1.1.R",
    "scripts/profile-primary-memory-v1.1.R",
    "scripts/profile-primary-memory-child-v1.1.R",
    "tests/testthat/test-primary-strict-threshold-v1.1.R",
    "scripts/audit-primary-v1.1-execution-path.R",
    "results/manifest/primary-execution-path-v1.1.json",
    "results/manifest/binary-primary-smoke-v1.1.json"
  )
)
stopifnot(all(file.exists(execution_paths)))
execution_audit_path <- file.path(
  manifest_root, "primary-execution-path-v1.1.json"
)
manifest_path <- file.path(
  manifest_root, "primary-threshold-event-correction-v1.1.json"
)
correction_manifest <- list(
  schema_version = "primary-threshold-event-correction-v1.1",
  correction_date = "2026-07-23",
  status = "POST_RESULT_DETERMINISTIC_LABEL_CORRECTION",
  result_access_disclosed = TRUE,
  method_tuning = FALSE,
  raw_outputs_modified = FALSE,
  threshold_rule = "strict H > 0.30",
  affected_condition = target_condition,
  affected_rows = length(changed),
  affected_columns = "truth_event",
  scientific_impact = list(
    simulated_samples_changed = FALSE,
    posterior_draws_changed = FALSE,
    interval_endpoints_changed = FALSE,
    coverage_changed = FALSE,
    core_gate_changed = FALSE,
    calibration_mixture_changed = FALSE,
    empirical_analysis_changed = FALSE,
    stress_decision_error_changed = TRUE
  ),
  parent = list(
    lock_manifest_sha256 = sha(parent_lock_path),
    source_inventory_sha256 = sha(parent_inventory_path),
    base_adjudicated_rds_sha256 = sha(base_path),
    condition_table_sha256 = sha(condition_path),
    mixture_summary_sha256 = sha(mixture_summary_path)
  ),
  output = list(
    adjudicated_rds_path = relative_to_paper(output_path),
    adjudicated_rds_sha256 = sha(output_path),
    row_audit_path = relative_to_paper(row_audit_path),
    row_audit_sha256 = sha(row_audit_path),
    decision_delta_path = relative_to_paper(decision_delta_path),
    decision_delta_sha256 = sha(decision_delta_path),
    invariance_audit_path = relative_to_paper(invariance_path),
    invariance_audit_sha256 = sha(invariance_path),
    mixture_invariance_path = relative_to_paper(mixture_invariance_path),
    mixture_invariance_sha256 = sha(mixture_invariance_path)
  ),
  future_execution = list(
    status = "PASS_VERSIONED_RAW_EXECUTION_CHAIN",
    downstream_aggregation = "NOT_VERSIONED_AND_NOT_CLAIMED",
    execution_path_audit_path =
      relative_to_paper(execution_audit_path),
    execution_path_audit_sha256 = sha(execution_audit_path),
    files = lapply(execution_paths, function(path) list(
      path = relative_to_paper(path),
      sha256 = sha(path)
    ))
  ),
  affected_raw_shards = lapply(affected_shards, function(path) list(
    path = relative_to_paper(path),
    bytes = unname(file.info(path)$size),
    sha256 = sha(path)
  )),
  decision_error = lapply(seq_len(nrow(decision_delta)), function(i) {
    as.list(decision_delta[i, ])
  })
)
write_json(
  correction_manifest, manifest_path,
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

cat(sprintf(
  paste0(
    "Strict-threshold v1.1 adjudication PASS: %d rows; ",
    "output SHA-256 %s\n"
  ),
  length(changed), sha(output_path)
))
