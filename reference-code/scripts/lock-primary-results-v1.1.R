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
results_root <- file.path(research_root, "results")
lock_root <- file.path(results_root, "locked", "primary-results-v1.1")
manifest_root <- file.path(results_root, "manifest")
dir.create(lock_root, recursive = TRUE, showWarnings = FALSE)

sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)
relative_to_paper <- function(path) {
  sub(
    paste0(paper_root, "/"), "",
    normalizePath(path, mustWork = TRUE), fixed = TRUE
  )
}
resolve_paper <- function(path) file.path(paper_root, path)

parent_manifest_path <- file.path(
  manifest_root, "primary-results-lock-v1.json"
)
parent_inventory_path <- file.path(
  results_root, "locked", "primary-results-v1", "source-checksums.csv"
)
parent_note_path <- file.path(
  results_root, "locked", "primary-results-v1", "LOCKED.yml"
)
empirical_lock_path <- file.path(
  paper_root, "dev", "manifests", "empirical-output-lock.json"
)
stopifnot(all(file.exists(c(
  parent_manifest_path, parent_inventory_path, parent_note_path,
  empirical_lock_path
))))

# Re-establish the immutable parent by exact path and hash.
parent_inventory <- read.csv(
  parent_inventory_path, stringsAsFactors = FALSE
)
parent_observed <- vapply(parent_inventory$path, function(path) {
  full <- resolve_paper(path)
  if (!file.exists(full)) return(NA_character_)
  sha(full)
}, character(1))
parent_exact <- !is.na(parent_observed) &
  parent_observed == parent_inventory$sha256
if (!all(parent_exact)) {
  stop(
    "Phase 10 parent lock is not exact: ",
    paste(parent_inventory$path[!parent_exact], collapse = ", "),
    call. = FALSE
  )
}
if (sha(parent_manifest_path) !=
    "0a978b99114f671bb0ced996324171cadebca2b7c4212ee7a7f1eebd8f937c5b" ||
    sha(parent_inventory_path) !=
    "600078b846ef0e89136ae494d2bfa776d2b24950ab8d519fe6ad323aff9c9de2") {
  stop("Unexpected Phase 10 parent identity", call. = FALSE)
}

# Check the independent Phase 11 lock without rewriting it.
empirical <- read_json(empirical_lock_path, simplifyVector = FALSE)
empirical_exact <- vapply(empirical$source_files, function(entry) {
  path <- resolve_paper(entry$path)
  file.exists(path) && identical(sha(path), entry$sha256)
}, logical(1))
if (length(empirical_exact) != 14L || !all(empirical_exact)) {
  stop("Phase 11 empirical lock is not 14/14 exact", call. = FALSE)
}
empirical_optional_path <- resolve_paper(
  empirical$optional_merge_decision$path
)
empirical_optional_exact <- file.exists(empirical_optional_path) &&
  identical(
    sha(empirical_optional_path),
    empirical$optional_merge_decision$sha256
  )
if (!empirical_optional_exact) {
  stop("Phase 11 optional merge decision is not exact", call. = FALSE)
}
empirical_bound_exact <- c(
  source_files = empirical_exact,
  optional_merge_decision = empirical_optional_exact
)

role_levels <- c(
  "raw_primary_output", "frozen_config", "checkpoint",
  "audit_and_adjudication", "derived_result", "analysis_code",
  "manifest", "manuscript_source", "theory_and_decision"
)
parent_role_audit <- do.call(rbind, lapply(role_levels, function(role) {
  keep <- parent_inventory$role == role
  data.frame(
    scope = "phase10_parent",
    category = role,
    expected = sum(keep),
    exact = sum(parent_exact[keep]),
    missing = sum(is.na(parent_observed[keep])),
    mismatched = sum(
      !is.na(parent_observed[keep]) &
        parent_observed[keep] != parent_inventory$sha256[keep]
    ),
    status = if (all(parent_exact[keep])) "PASS" else "FAIL",
    stringsAsFactors = FALSE
  )
}))
parent_role_audit <- rbind(
  parent_role_audit,
  data.frame(
    scope = c("phase10_parent", "phase11_empirical"),
    category = c("all_inventory_rows", "all_source_entries"),
    expected = c(nrow(parent_inventory), length(empirical_bound_exact)),
    exact = c(sum(parent_exact), sum(empirical_bound_exact)),
    missing = c(sum(is.na(parent_observed)), 0L),
    mismatched = c(sum(!parent_exact), sum(!empirical_bound_exact)),
    status = c(
      if (all(parent_exact)) "PASS" else "FAIL",
      if (all(empirical_bound_exact)) "PASS" else "FAIL"
    ),
    stringsAsFactors = FALSE
  )
)
parent_delta_path <- file.path(lock_root, "parent-delta-audit.csv")
write.csv(parent_role_audit, parent_delta_path, row.names = FALSE)

correction_manifest_path <- file.path(
  manifest_root, "primary-threshold-event-correction-v1.1.json"
)
mixture_invariance_path <- file.path(
  manifest_root, "primary-threshold-mixture-invariance-v1.1.json"
)
derived_invariance_path <- file.path(
  manifest_root, "primary-threshold-derived-invariance-v1.1.json"
)
correction <- read_json(correction_manifest_path, simplifyVector = TRUE)
mixture_invariance <- read_json(
  mixture_invariance_path, simplifyVector = TRUE
)
derived_invariance <- read_json(
  derived_invariance_path, simplifyVector = TRUE
)
stopifnot(
  identical(
    correction$status,
    "POST_RESULT_DETERMINISTIC_LABEL_CORRECTION"
  ),
  isTRUE(correction$result_access_disclosed),
  identical(correction$affected_rows, 500L),
  isTRUE(mixture_invariance$mixture_rows_identical),
  identical(mixture_invariance$changed_mixture_rows, 0L),
  identical(derived_invariance$status, "PASS"),
  identical(derived_invariance$conditionwise$changed_cells, 6L),
  identical(derived_invariance$core$frozen_gate_passes, 1L),
  identical(
    derived_invariance$core$point_coverages_below_0_95, 12L
  ),
  identical(
    correction$future_execution$status,
    "PASS_VERSIONED_RAW_EXECUTION_CHAIN"
  )
)

file_groups <- list(
  parent_evidence = c(
    "codebase/research/results/manifest/primary-results-lock-v1.json",
    paste0(
      "codebase/research/results/locked/primary-results-v1/",
      "source-checksums.csv"
    ),
    "codebase/research/results/locked/primary-results-v1/LOCKED.yml",
    "dev/manifests/empirical-output-lock.json",
    "dev/manifests/empirical-optional-merge-decision.yml"
  ),
  frozen_inputs = c(
    "codebase/research/config/primary-condition-table-binary-v1.csv",
    "codebase/research/results/audit/binary-primary-v1/all-scale.rds",
    paste0(
      "codebase/research/results/audit/binary-primary-v1/",
      "all-scale-adjudicated.rds"
    ),
    sprintf(
      paste0(
        "codebase/research/results/raw/binary-primary-v1/stress/",
        "stress-%03d-scale.csv"
      ),
      16:20
    ),
    paste0(
      "codebase/research/results/derived/",
      "binary-mixture-calibration-summary.csv"
    )
  ),
  correction_code = c(
    "codebase/research/R/primary/primary-engine-v1.1.R",
    "codebase/research/R/primary/primary-shard-v1.1.R",
    paste0(
      "codebase/research/tests/testthat/",
      "test-primary-strict-threshold-v1.1.R"
    ),
    paste0(
      "codebase/research/scripts/",
      "adjudicate-strict-threshold-v1.1.R"
    ),
    paste0(
      "codebase/research/scripts/",
      "summarize-binary-conditionwise-v1.1.R"
    ),
    paste0(
      "codebase/research/scripts/",
      "audit-strict-threshold-v1.1.R"
    ),
    paste0(
      "codebase/research/scripts/",
      c(
        "prepare-primary-launch-v1.1.R",
        "run-primary-worker-v1.1.R",
        "run-binary-primary-smoke-v1.1.R",
        "profile-primary-memory-v1.1.R",
        "profile-primary-memory-child-v1.1.R",
        "audit-primary-v1.1-execution-path.R"
      )
    ),
    "codebase/research/scripts/lock-primary-results-v1.1.R"
  ),
  correction_evidence = c(
    paste0(
      "codebase/research/results/audit/binary-primary-v1/",
      "all-scale-adjudicated-v1.1.rds"
    ),
    paste0(
      "codebase/research/results/corrections/strict-threshold-v1.1/",
      c(
        "row-corrections.csv", "decision-error-delta.csv",
        "invariance-audit.csv", "derived-delta-audit.csv",
        "manuscript-table-delta-audit.csv"
      )
    ),
    relative_to_paper(parent_delta_path),
    c(
      "codebase/research/results/manifest/primary-threshold-event-correction-v1.1.json",
      "codebase/research/results/manifest/primary-threshold-mixture-invariance-v1.1.json",
      "codebase/research/results/manifest/primary-threshold-derived-invariance-v1.1.json",
      "codebase/research/results/manifest/primary-execution-path-v1.1.json",
      "codebase/research/results/manifest/binary-primary-smoke-v1.1.json"
    ),
    paste0(
      "codebase/research/results/corrections/strict-threshold-v1.1/",
      "execution-path-audit.csv"
    ),
    paste0(
      "codebase/research/results/smoke/binary-primary-smoke-v1.1/",
      c("smoke-scale.csv", "smoke-granular.csv")
    )
  ),
  derived_outputs = c(
    paste0(
      "codebase/research/results/derived/",
      c(
        "binary-conditionwise-summary.csv",
        "binary-conditionwise-summary-v1.1.csv",
        "binary-stress-failure-map-v1.1.csv",
        "binary-granular-summary-v1.1.csv",
        "binary-mc-validation-summary-v1.1.csv"
      )
    ),
    paste0(
      "dev/tables/simulation/binary-conditionwise/",
      c("bb-core-and-stress.csv", "bb-core-and-stress-v1.1.csv")
    ),
    paste0(
      "dev/figures/simulation/binary-conditionwise/",
      c("bb-coverage.png", "bb-coverage-v1.1.png")
    )
  ),
  claim_and_theory = c(
    "dev/manifests/primary-claim-boundary.csv",
    "dev/manifests/primary-claim-boundary-v1.1.csv",
    "dev/audit/final-formula-function-crosswalk.csv",
    "dev/audit/theorem-status-table.csv",
    "theory/regular-continuity-proof.qmd",
    "theory/regular-continuity-proof.html",
    "theory/bb-consistency-proof.qmd",
    "theory/bb-consistency-proof.html",
    "theory/tie-directional-example.qmd",
    "theory/tie-directional-example.html",
    "theory/proof-artifacts/bb-consistency-status-v1.1.yml",
    "theory/proof-artifacts/bb-consistency-claim-consequence-v1.1.yml",
    "theory/proof-artifacts/rc3-theory-revalidation.yml",
    "theory/protocols/theory-status-and-claim-consequences-v1.1.yml"
  )
)
inventory <- do.call(rbind, lapply(names(file_groups), function(group) {
  paths <- file_groups[[group]]
  full <- vapply(paths, resolve_paper, character(1))
  if (!all(file.exists(full))) {
    stop(
      "Missing v1.1 lock input: ",
      paste(paths[!file.exists(full)], collapse = ", "),
      call. = FALSE
    )
  }
  data.frame(
    path = paths,
    role = group,
    bytes = unname(file.info(full)$size),
    sha256 = vapply(full, sha, character(1)),
    stringsAsFactors = FALSE
  )
}))
inventory <- inventory[order(inventory$path), , drop = FALSE]
if (anyDuplicated(inventory$path)) {
  stop("Duplicate path in v1.1 correction inventory", call. = FALSE)
}
inventory_path <- file.path(lock_root, "correction-checksums.csv")
write.csv(inventory, inventory_path, row.names = FALSE)

lock <- list(
  schema_version = "paperA-primary-results-lock-v1.1",
  lock_date = "2026-07-23",
  status = "LOCKED_POST_RESULT_DETERMINISTIC_LABEL_CORRECTION",
  decision = "NEGATIVE",
  selected_scope = "binary_negative_methodological_result",
  result_access_disclosed = TRUE,
  method_or_hyperparameter_tuning = FALSE,
  raw_outputs_modified = FALSE,
  parent = list(
    schema_version = "paperA-primary-results-lock-v1",
    manifest_path = relative_to_paper(parent_manifest_path),
    manifest_sha256 = sha(parent_manifest_path),
    inventory_path = relative_to_paper(parent_inventory_path),
    inventory_sha256 = sha(parent_inventory_path),
    inventory_rows = nrow(parent_inventory),
    exact_rows_at_v1_1_lock = sum(parent_exact)
  ),
  correction = list(
    manifest_path = relative_to_paper(correction_manifest_path),
    manifest_sha256 = sha(correction_manifest_path),
    affected_condition = correction$affected_condition,
    affected_rows = correction$affected_rows,
    affected_column = correction$affected_columns,
    changed_conditionwise_cells =
      derived_invariance$conditionwise$changed_cells,
    decision_error = correction$decision_error
  ),
  invariant_results = list(
    simulated_samples = TRUE,
    posterior_draws = TRUE,
    interval_endpoints = TRUE,
    interval_coverage = TRUE,
    core_conditions = 12,
    core_point_coverages_below_0_95 =
      derived_invariance$core$point_coverages_below_0_95,
    core_gate_passes = derived_invariance$core$frozen_gate_passes,
    calibration_mixture_rows = mixture_invariance$mixture_rows,
    calibration_mixture_changed = FALSE,
    empirical_source_entries = length(empirical_exact),
    empirical_optional_entries = 1L,
    empirical_total_bound_entries = length(empirical_bound_exact),
    empirical_total_exact_entries = sum(empirical_bound_exact)
  ),
  theory_status = list(
    regular_continuity = "VERIFIED",
    bb_point_concentration =
      "VERIFIED_NARROW_ADMISSIBILITY_AWARE",
    first_order_distribution_and_coverage = "OPEN"
  ),
  immutable_evidence = list(
    inventory_path = relative_to_paper(inventory_path),
    inventory_rows = nrow(inventory),
    inventory_sha256 = sha(inventory_path),
    parent_delta_audit_path = relative_to_paper(parent_delta_path),
    parent_delta_audit_sha256 = sha(parent_delta_path)
  ),
  downstream = list(
    negative_manuscript_lane = "OPEN_RESTRICTED",
    package_release = "NOT_AUTHORIZED_PLACEHOLDER_CONTACT",
    preprint = "NOT_AUTHORIZED",
    journal_submission = "NOT_AUTHORIZED",
    g3_reached = FALSE
  ),
  limitations = c(
    "post-result deterministic label correction is disclosed",
    "first-order distributional validity and interval coverage are not proved",
    "all twelve core point coverages were below 0.95 and eleven failed the frozen gate",
    "the frozen-mixture threshold probabilities fail ECE and intercept rubrics",
    "rare finite-sample denominator inadmissibility remains possible",
    "polytomous, clustered, missing-data, and selection settings were not run"
  )
)
lock_path <- file.path(manifest_root, "primary-results-lock-v1.1.json")
write_json(
  lock, lock_path, auto_unbox = TRUE, pretty = TRUE, digits = NA
)

locked_note <- c(
  "schema_version: paperA-primary-results-lock-note-v1.1",
  "lock_date: \"2026-07-23\"",
  "status: LOCKED_POST_RESULT_DETERMINISTIC_LABEL_CORRECTION",
  "decision: NEGATIVE",
  "result_access_disclosed: true",
  "method_or_hyperparameter_tuning: false",
  "raw_outputs_modified: false",
  paste0("parent_manifest_sha256: ", sha(parent_manifest_path)),
  paste0("parent_inventory_rows: ", nrow(parent_inventory)),
  paste0("parent_exact_rows: ", sum(parent_exact)),
  paste0("correction_inventory_rows: ", nrow(inventory)),
  paste0("correction_inventory_sha256: ", sha(inventory_path)),
  paste0("manifest_sha256: ", sha(lock_path)),
  "mutation_rule: any later change requires a new version and disclosure"
)
writeLines(locked_note, file.path(lock_root, "LOCKED.yml"))

current <- list(
  schema_version = "paperA-primary-results-lock-current-v1",
  active_version = "v1.1",
  active_manifest_path = relative_to_paper(lock_path),
  active_manifest_sha256 = sha(lock_path),
  immutable_parent_version = "v1",
  immutable_parent_manifest_sha256 = sha(parent_manifest_path),
  status = lock$status,
  decision = lock$decision
)
current_path <- file.path(manifest_root, "primary-results-lock-current.json")
write_json(
  current, current_path, auto_unbox = TRUE, pretty = TRUE, digits = NA
)

cat(sprintf(
  paste0(
    "Locked v1.1 correction evidence: %d files; ",
    "parent %d/%d exact; manifest %s\n"
  ),
  nrow(inventory), sum(parent_exact), nrow(parent_inventory), sha(lock_path)
))
