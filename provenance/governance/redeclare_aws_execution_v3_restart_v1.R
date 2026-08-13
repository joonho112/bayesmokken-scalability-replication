#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3ar_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3ar_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3ar_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3ar_sha256 <- function(path) {
  if (!file.exists(path)) v3ar_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3ar_write_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3ar_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

project_root <- v3ar_find_project_root()
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
governance_artifact_root <- file.path(
  v3_root, "governance", "artifacts"
)
authority_path <- file.path(
  governance_artifact_root,
  "v3-fresh-test-authority-release-v1.json"
)
validator_addendum_path <- file.path(
  governance_artifact_root,
  "v3-independent-validator-preoutcome-addendum-v1.json"
)
abort_receipt_path <- file.path(
  governance_artifact_root,
  "v3-local-preoutput-interruption-receipt-v1.json"
)
aws_addendum_path <- file.path(
  governance_artifact_root,
  "v3-aws-execution-redeclaration-v1.json"
)
preflight_path <- file.path(
  v3_root, "protocol", "aws",
  "preflight_fresh_test_aws_v3_restart_v1.R"
)
runner_path <- file.path(
  v3_root, "protocol", "aws",
  "run_fresh_test_aws_v3_restart_v1.sh"
)
for (path in c(
  authority_path, validator_addendum_path,
  preflight_path, runner_path
)) {
  if (!file.exists(path)) v3ar_stop("INPUT_MISSING", path)
}
if (file.exists(abort_receipt_path) || file.exists(aws_addendum_path)) {
  v3ar_stop(
    "REDECLARATION_EXISTS",
    "AWS execution redeclaration artifacts cannot be overwritten."
  )
}

authority <- jsonlite::read_json(
  authority_path, simplifyVector = FALSE
)
validator_addendum <- jsonlite::read_json(
  validator_addendum_path, simplifyVector = FALSE
)
authority_sha <- v3ar_sha256(authority_path)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !identical(
      validator_addendum$status,
      "RELEASED_PRE_OUTCOME"
    ) ||
    !identical(
      validator_addendum$original_authority_sha256,
      authority_sha
    )
) {
  v3ar_stop("ORIGINAL_AUTHORITY", "Original v3 authority drifted.")
}

interrupted_root_relative <-
  authority$fresh_test$output_root_project_relative_path
interrupted_root <- file.path(project_root, interrupted_root_relative)
if (!dir.exists(interrupted_root)) {
  v3ar_stop(
    "INTERRUPTED_ROOT",
    "Expected interrupted local output root is absent."
  )
}
observed_files <- list.files(
  interrupted_root,
  recursive = TRUE,
  all.files = TRUE,
  full.names = TRUE,
  no.. = TRUE
)
observed_relative <- sub(
  paste0("^", interrupted_root, "/"),
  "",
  observed_files
)
expected_logs <- file.path(
  "launch-metadata",
  sprintf("worker-%02d.log", seq_len(12L))
)
if (
  length(observed_files) != 12L ||
    !setequal(observed_relative, expected_logs)
) {
  v3ar_stop(
    "INTERRUPTED_ROOT_CONTENT",
    "Interrupted root contains files beyond the 12 startup logs."
  )
}
log_sha <- vapply(observed_files, v3ar_sha256, character(1L))
log_sizes <- file.info(observed_files)$size
if (
  length(unique(log_sha)) != 1L ||
    any(log_sizes != 661)
) {
  v3ar_stop(
    "INTERRUPTED_LOGS",
    "Startup-only worker log invariant failed."
  )
}

quarantine_relative <- paste0(
  "codebase/research/v3/confirmatory-restart/evaluation-runs/",
  "quarantine/local-preoutput-interrupted-v1"
)
quarantine_root <- file.path(project_root, quarantine_relative)
dir.create(
  dirname(quarantine_root),
  recursive = TRUE,
  showWarnings = FALSE
)
if (file.exists(quarantine_root) || dir.exists(quarantine_root)) {
  v3ar_stop("QUARANTINE_EXISTS", quarantine_root)
}
if (!file.rename(interrupted_root, quarantine_root)) {
  v3ar_stop(
    "QUARANTINE_RENAME",
    "Could not atomically quarantine the interrupted root."
  )
}

abort_receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-local-preoutput-interruption-v1",
  status = "SEALED_PREOUTPUT_INFRASTRUCTURE_INTERRUPTION",
  scientific_gate_status = "NOT_EVALUATED",
  scientific_gate_id = "G-V3.1 NOT_OPENED",
  cause =
    "LOCAL_PROCESS_GROUP_WAS_EXTERNALLY_TERMINATED",
  original_output_root_project_relative_path =
    interrupted_root_relative,
  quarantine_root_project_relative_path = quarantine_relative,
  startup_log_files = length(observed_files),
  startup_log_bytes = sum(log_sizes),
  startup_log_sha256 = unique(log_sha),
  worker_terminal_receipts_present = 0L,
  replication_feature_files_present = 0L,
  interval_endpoint_files_present = 0L,
  threshold_score_files_present = 0L,
  final_result_lock_present = FALSE,
  scientific_outcome_rows_persisted = 0L,
  scientific_outcome_rows_read = 0L,
  threshold_score_rows_read = 0L,
  v2_r02_files_read = 0L,
  method_reselection_performed = FALSE,
  acceptance_threshold_modified = FALSE,
  retry_uses_same_scientific_contract = TRUE,
  original_authority_sha256 = authority_sha
)
v3ar_write_json(abort_receipt, abort_receipt_path)

relative <- function(path) sub(
  paste0("^", project_root, "/"), "", path
)
aws_addendum <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-aws-execution-redeclaration-v1",
  status = "RELEASED_PRE_OUTCOME",
  gate_id = "G-V3.0B AWS_PREOUTCOME_EXECUTION_REDECLARED",
  user_authority =
    "RESUME_ON_AWS_ONLY_DO_NOT_USE_GCP",
  cloud_provider = "AWS_EC2_ONLY",
  gcp_access_allowed = FALSE,
  original_authority_sha256 = authority_sha,
  validator_addendum_sha256 =
    v3ar_sha256(validator_addendum_path),
  interruption_receipt = list(
    project_relative_path = relative(abort_receipt_path),
    sha256 = v3ar_sha256(abort_receipt_path)
  ),
  aws_instance = list(
    instance_id = "i-0ad4ffafc8bb19ff0",
    instance_type = "c6a.8xlarge",
    region = "us-east-1",
    availability_zone = "us-east-1d",
    operating_system = "Ubuntu",
    expected_logical_cores = 32L,
    execution_shell = "TMUX_DETACHED"
  ),
  execution_contract = list(
    output_root_project_relative_path =
      interrupted_root_relative,
    output_root_absent_after_quarantine = TRUE,
    original_hash_bound_launcher_reused = TRUE,
    original_hash_bound_worker_reused = TRUE,
    original_hash_bound_finalizer_reused = TRUE,
    independent_validator_v2_reused = TRUE,
    remote_disconnect_survival = "TMUX",
    auto_stop_after_completion_seconds = 1800L
  ),
  scientific_contract = list(
    sf04_families_changed = FALSE,
    seed_namespace_changed = FALSE,
    selected_interval_changed = FALSE,
    acceptance_criteria_changed = FALSE,
    comparator_set_changed = FALSE,
    test_reselection_allowed = FALSE,
    threshold_score_used_in_interval_gate = FALSE
  ),
  outcome_boundary = list(
    prior_attempt_scientific_rows_persisted = 0L,
    prior_attempt_scientific_rows_read = 0L,
    v2_r02_files_read = 0L,
    aws_test_outcomes_generated_before_redeclaration = 0L
  ),
  locks = list(
    aws_preflight = list(
      project_relative_path = relative(preflight_path),
      sha256 = v3ar_sha256(preflight_path)
    ),
    aws_runner = list(
      project_relative_path = relative(runner_path),
      sha256 = v3ar_sha256(runner_path)
    )
  ),
  next_action =
    "DEPLOY_EXACT_TARBALL_RUN_AWS_PREFLIGHT_THEN_LAUNCH_IN_TMUX"
)
if (file.exists(interrupted_root) || dir.exists(interrupted_root)) {
  v3ar_stop(
    "OUTPUT_ROOT_STILL_PRESENT",
    "Interrupted output root was not quarantined."
  )
}
v3ar_write_json(aws_addendum, aws_addendum_path)

cat(jsonlite::toJSON(list(
  status = aws_addendum$status,
  gate_id = aws_addendum$gate_id,
  cloud_provider = aws_addendum$cloud_provider,
  quarantine = quarantine_relative,
  abort_receipt_sha256 = v3ar_sha256(abort_receipt_path),
  aws_addendum_sha256 = v3ar_sha256(aws_addendum_path),
  scientific_outcome_rows_read = 0L,
  v2_r02_files_read = 0L
), auto_unbox = TRUE, digits = NA), "\n")
