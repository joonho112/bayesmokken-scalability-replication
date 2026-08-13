#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3a_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3a_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3a_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3a_sha256 <- function(path) {
  if (!file.exists(path)) v3a_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3a_write_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3a_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

project_root <- v3a_find_project_root()
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
v2_root <- file.path(project_root, "codebase", "research", "v2")
artifact_root <- file.path(v3_root, "governance", "artifacts")
authority_path <- file.path(
  artifact_root, "v3-fresh-test-authority-release-v1.json"
)
if (file.exists(authority_path)) {
  v3a_stop(
    "AUTHORITY_ALREADY_EXISTS",
    "The one-time fresh-test authority cannot be overwritten."
  )
}

relative_paths <- c(
  launcher = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/engine/",
    "launch_fresh_test_v3_restart_v1.R"
  ),
  worker = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/engine/",
    "run_fresh_test_worker_v3_restart_v1.R"
  ),
  launch_manifest = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-test-launch-manifest-v1.csv"
  ),
  raw_contract = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-raw-data-contract-v1.json"
  ),
  method_lock = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-method-and-acceptance-lock-v1.json"
  ),
  public_semantics_lock = paste0(
    "codebase/research/v2/evaluation-runs/phase08-validation/protocol/",
    "artifacts/phase08-public-method-semantics-lock-v1.json"
  ),
  dgp_truth = paste0(
    "codebase/research/v3/confirmatory-restart/dgp/R/",
    "dgp_truth_oracle_v3_restart_v1.R"
  ),
  dgp_generators = paste0(
    "codebase/research/v3/confirmatory-restart/dgp/R/",
    "dgp_generators_v3_restart_v1.R"
  ),
  protocol_core = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/R/",
    "evaluation_protocol_core_v3_restart_v1.R"
  ),
  phase07_engine = paste0(
    "codebase/research/v2/evaluation-runs/phase07-training/engine/",
    "phase07_engine_core_v1.R"
  ),
  summarizer = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/analysis/",
    "interval_summarizer_v3_restart_v1.R"
  ),
  evaluator = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/analysis/",
    "interval_gate_evaluator_v3_restart_v1.R"
  ),
  finalizer = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/analysis/",
    "finalize_fresh_test_v3_restart_v1.R"
  ),
  independent_validator = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/analysis/",
    "independently_validate_fresh_test_v3_restart_v1.R"
  ),
  cleanroom_receipt = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-cleanroom-receipt-v1.json"
  ),
  build_receipt = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-protocol-build-receipt-v1.json"
  ),
  evidence_boundary = paste0(
    "codebase/research/v3/confirmatory-restart/protocol/artifacts/",
    "v3-restart-evidence-boundary-v1.json"
  )
)
absolute_paths <- setNames(
  file.path(project_root, unname(relative_paths)),
  names(relative_paths)
)
if (!all(file.exists(absolute_paths))) {
  v3a_stop(
    "LOCK_INPUT_MISSING",
    paste(relative_paths[!file.exists(absolute_paths)], collapse = ",")
  )
}

cleanroom <- jsonlite::read_json(
  absolute_paths[["cleanroom_receipt"]], simplifyVector = TRUE
)
build <- jsonlite::read_json(
  absolute_paths[["build_receipt"]], simplifyVector = TRUE
)
boundary <- jsonlite::read_json(
  absolute_paths[["evidence_boundary"]], simplifyVector = TRUE
)
method <- jsonlite::read_json(
  absolute_paths[["method_lock"]], simplifyVector = TRUE
)
if (
  !identical(cleanroom$status, "PASS") ||
    !identical(as.integer(cleanroom$checks_passed), 17L) ||
    !identical(as.integer(cleanroom$checks_total), 17L) ||
    !identical(as.integer(cleanroom$existing_v2_r02_files_read), 0L) ||
    !identical(build$status, "PASS") ||
    !identical(as.integer(build$outcome_rows_read), 0L) ||
    !identical(as.integer(build$existing_v2_r02_files_read), 0L) ||
    !identical(boundary$status, "LOCKED") ||
    !identical(boundary$v2_phase9_retry_authorized, FALSE) ||
    !identical(method$status, "FROZEN_NO_SCIENTIFIC_CHANGE") ||
    !identical(method$selected_candidate_id, "P7-FS-WIDTH-RAW-G025-v1") ||
    !identical(method$acceptance_threshold_modified, FALSE)
) {
  v3a_stop(
    "RELEASE_PREREQUISITE",
    "Build, cleanroom, boundary, or scientific method lock is not releasable."
  )
}

for (path in absolute_paths[grepl("[.]R$", absolute_paths)]) {
  if (inherits(try(parse(file = path), silent = TRUE), "try-error")) {
    v3a_stop("SOURCE_PARSE", path)
  }
}

fresh_relative <- paste0(
  "codebase/research/v3/confirmatory-restart/",
  "evaluation-runs/fresh-untouched-test-v1"
)
fresh_root <- file.path(project_root, fresh_relative)
if (file.exists(fresh_root) || dir.exists(fresh_root)) {
  v3a_stop(
    "FRESH_ROOT_NOT_FRESH",
    "The authority can only be released while the output root is absent."
  )
}

locks <- lapply(seq_along(relative_paths), function(index) {
  list(
    project_relative_path = unname(relative_paths[[index]]),
    sha256 = v3a_sha256(unname(absolute_paths[[index]]))
  )
})
names(locks) <- names(relative_paths)

authority <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-fresh-test-authority-v1",
  status = "RELEASED",
  gate_id = "G-V3.0 FRESH_TEST_READY",
  release_scope = "ONE_FRESH_UNTOUCHED_INTERVAL_TEST",
  user_authority =
    "APPROVED_MINIMAL_CHANGE_V3_CONFIRMATORY_RESTART",
  prerequisites = list(
    protocol_build_status = build$status,
    cleanroom_status = cleanroom$status,
    cleanroom_checks = sprintf(
      "%d/%d",
      as.integer(cleanroom$checks_passed),
      as.integer(cleanroom$checks_total)
    ),
    v2_phase9_terminal_state = boundary$v2_phase9_gate,
    v2_phase9_retry_authorized = boundary$v2_phase9_retry_authorized,
    v2_threshold_branch = boundary$v2_phase10_threshold
  ),
  fresh_test = list(
    split_id = "SF04_FRESH_UNTOUCHED_TEST_ONLY",
    cell_ordinals = "96:127",
    scheduled_replication_keys = 108000L,
    worker_processes = 12L,
    output_root_project_relative_path = fresh_relative,
    output_root_absent_at_release = TRUE,
    seed_namespace_disjoint_from_v2 = TRUE
  ),
  scientific_contract = list(
    selected_candidate_id = "P7-FS-WIDTH-RAW-G025-v1",
    method_modified = FALSE,
    acceptance_criteria_modified = FALSE,
    comparator_set_modified = FALSE,
    test_reselection_allowed = FALSE,
    threshold_scores_used_in_interval_gate = FALSE
  ),
  evidence_boundary = list(
    existing_v2_r02_files_read = 0L,
    existing_v2_r02_scientific_rows_read = 0L,
    existing_v2_r02_use_allowed = FALSE,
    fresh_outcomes_read_before_release = 0L
  ),
  locks = locks,
  next_action = "RUN_HASH_BOUND_PREFLIGHT_THEN_EXECUTE_ONCE"
)
v3a_write_json(authority, authority_path)

cat(jsonlite::toJSON(list(
  status = "RELEASED",
  gate_id = authority$gate_id,
  authority = authority_path,
  authority_sha256 = v3a_sha256(authority_path),
  locks = length(locks)
), auto_unbox = TRUE, digits = NA), "\n")
