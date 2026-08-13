#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3l_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3l_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3l_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3l_sha256 <- function(path) {
  if (!file.exists(path)) v3l_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3l_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3l_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3l_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3l_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

arguments <- commandArgs(trailingOnly = TRUE)
preflight <- "--preflight" %in% arguments
execute <- "--execute" %in% arguments
if (preflight == execute) {
  v3l_stop("MODE", "Choose exactly one of --preflight or --execute.")
}
authority_argument <- v3l_argument(arguments, "authority")
launch_argument <- v3l_argument(arguments, "launch-manifest")
output_root_argument <- v3l_argument(arguments, "output-root")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3l_stop("SCRIPT_PATH", "Cannot identify launcher script.")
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
project_root <- v3l_find_project_root(dirname(script_path))

release_token <- Sys.getenv("PAPERA_V3_FRESH_TEST_ACCESS", unset = "")
released_authority_sha <- Sys.getenv(
  "PAPERA_V3_AUTHORITY_SHA256", unset = ""
)
if (
  !identical(release_token, "G_V3_FRESH_TEST_RELEASED") ||
    !grepl("^[0-9a-f]{64}$", released_authority_sha)
) {
  v3l_stop("RELEASE_TOKEN", "Fresh-test authority is not released.")
}
authority_path <- normalizePath(
  authority_argument, winslash = "/", mustWork = TRUE
)
if (!identical(v3l_sha256(authority_path), released_authority_sha)) {
  v3l_stop("AUTHORITY_HASH", "Authority receipt hash drift.")
}
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !is.list(authority$locks)
) {
  v3l_stop("AUTHORITY_STATE", "Authority receipt is not executable.")
}

lock_path <- function(lock_id) {
  lock <- authority$locks[[lock_id]]
  if (
    !is.list(lock) ||
      !all(c("project_relative_path", "sha256") %in% names(lock))
  ) {
    v3l_stop("LOCK_RECORD", lock_id)
  }
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3l_sha256(path), lock$sha256)) {
    v3l_stop("LOCK_DRIFT", lock_id)
  }
  path
}

launcher_lock_path <- lock_path("launcher")
worker_path <- lock_path("worker")
launch_path <- lock_path("launch_manifest")
lock_path("raw_contract")
lock_path("method_lock")
lock_path("public_semantics_lock")
lock_path("dgp_truth")
lock_path("dgp_generators")
lock_path("protocol_core")
lock_path("phase07_engine")
lock_path("summarizer")
lock_path("evaluator")
lock_path("finalizer")
lock_path("independent_validator")
if (!identical(script_path, normalizePath(launcher_lock_path))) {
  v3l_stop("LAUNCHER_PATH", "Launcher is not authority-bound.")
}
if (
  !identical(
    normalizePath(launch_argument, winslash = "/", mustWork = TRUE),
    normalizePath(launch_path, winslash = "/", mustWork = TRUE)
  )
) {
  v3l_stop("LAUNCH_PATH", "Launch manifest is not authority-bound.")
}

expected_output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
provided_parent <- normalizePath(
  dirname(output_root_argument), winslash = "/", mustWork = TRUE
)
provided_output_root <- file.path(
  provided_parent, basename(output_root_argument)
)
if (!identical(provided_output_root, expected_output_root)) {
  v3l_stop("OUTPUT_ROOT", "Output root is not the released fresh root.")
}

launch <- utils::read.csv(
  launch_path, stringsAsFactors = FALSE, check.names = FALSE,
  na.strings = ""
)
if (
  nrow(launch) != 32L ||
    !identical(as.integer(launch$cell_ordinal), 96:127) ||
    sum(launch$replications) != 108000L ||
    any(launch$worker_count != 12L) ||
    any(!grepl("-SF04__", launch$cell_id, fixed = TRUE))
) {
  v3l_stop("LAUNCH_CONTRACT", "Fresh SF04 launch schedule drifted.")
}

preflight_result <- list(
  status = "PASS",
  mode = if (preflight) "PREFLIGHT" else "EXECUTE",
  gate_id = "G-V3.0 FRESH_TEST_READY",
  authority_receipt_sha256 = released_authority_sha,
  launch_manifest_sha256 = v3l_sha256(launch_path),
  worker_sha256 = v3l_sha256(worker_path),
  scheduled_replication_keys = sum(launch$replications),
  output_root_accessed = FALSE,
  existing_v2_r02_files_read = 0L
)
if (preflight) {
  cat(jsonlite::toJSON(
    preflight_result, auto_unbox = TRUE, digits = NA
  ), "\n")
  quit(save = "no", status = 0L)
}

# The output root is first touched only after every authority and design check
# above has passed.
if (file.exists(expected_output_root) || dir.exists(expected_output_root)) {
  v3l_stop("OUTPUT_ROOT_EXISTS", expected_output_root)
}
dir.create(expected_output_root, recursive = TRUE, showWarnings = FALSE)
metadata_root <- file.path(expected_output_root, "launch-metadata")
dir.create(metadata_root, recursive = TRUE, showWarnings = FALSE)

Sys.setenv(
  PAPERA_V3_FRESH_TEST_ACCESS = "G_V3_FRESH_TEST_RELEASED",
  PAPERA_V3_AUTHORITY_SHA256 = released_authority_sha
)
rscript <- file.path(R.home("bin"), "Rscript")
statuses <- parallel::mclapply(
  seq_len(12L),
  function(worker_id) {
    log_path <- file.path(
      metadata_root, sprintf("worker-%02d.log", worker_id)
    )
    system2(
      rscript,
      args = c(
        "--vanilla",
        shQuote(worker_path),
        paste0("--authority=", shQuote(authority_path)),
        paste0("--launch-manifest=", shQuote(launch_path)),
        paste0("--worker-id=", worker_id),
        "--worker-count=12",
        paste0("--output-root=", shQuote(expected_output_root))
      ),
      stdout = log_path,
      stderr = log_path,
      wait = TRUE
    )
  },
  mc.cores = 12L,
  mc.preschedule = FALSE
)
statuses <- as.integer(unlist(statuses, use.names = FALSE))

receipt_paths <- file.path(
  expected_output_root,
  sprintf("worker-%02d", seq_len(12L)),
  "terminal-receipt-v1.json"
)
receipts_exist <- file.exists(receipt_paths)
receipts <- lapply(receipt_paths[receipts_exist], function(path) {
  jsonlite::read_json(path, simplifyVector = FALSE)
})
receipt_pass <- length(receipts) == 12L &&
  all(vapply(receipts, function(value) {
    identical(value$status, "PASS") &&
      identical(as.integer(value$owned_replication_keys), 9000L) &&
      identical(as.integer(value$interval_rows), 54000L) &&
      identical(as.integer(value$threshold_rows), 27000L) &&
      identical(as.integer(value$v2_r02_files_read), 0L)
  }, logical(1L)))
terminal_status <- if (
  all(statuses == 0L) &&
    all(receipts_exist) &&
    receipt_pass
) "PASS" else "FAIL"

terminal <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-launch-terminal-receipt-v1",
  status = terminal_status,
  gate_id = "G-V3.0 FRESH_TEST_LAUNCH_TERMINAL",
  worker_processes = 12L,
  worker_exit_statuses = statuses,
  worker_receipts_present = sum(receipts_exist),
  worker_receipts_passed = sum(vapply(receipts, function(value) {
    identical(value$status, "PASS")
  }, logical(1L))),
  worker_receipt_sha256 = if (all(receipts_exist)) {
    setNames(
      vapply(receipt_paths, v3l_sha256, character(1L)),
      sprintf("worker_%02d", seq_len(12L))
    )
  } else {
    list()
  },
  scheduled_replication_keys = 108000L,
  generated_replication_keys = if (receipt_pass) 108000L else NA_integer_,
  authority_receipt_sha256 = released_authority_sha,
  launch_manifest_sha256 = v3l_sha256(launch_path),
  existing_v2_r02_files_read = 0L,
  method_reselection_performed = FALSE,
  parameter_refit_performed = FALSE,
  acceptance_threshold_modified = FALSE,
  next_action = if (identical(terminal_status, "PASS")) {
    "RUN_HASH_BOUND_FINALIZER"
  } else {
    "STOP_AND_AUDIT_NO_RETRY"
  }
)
terminal_path <- file.path(
  metadata_root, "launch-terminal-receipt-v1.json"
)
v3l_write_json(terminal, terminal_path)
cat(jsonlite::toJSON(list(
  status = terminal_status,
  worker_receipts_passed = terminal$worker_receipts_passed,
  receipt = terminal_path,
  receipt_sha256 = v3l_sha256(terminal_path)
), auto_unbox = TRUE, digits = NA), "\n")
if (!identical(terminal_status, "PASS")) quit(save = "no", status = 1L)
