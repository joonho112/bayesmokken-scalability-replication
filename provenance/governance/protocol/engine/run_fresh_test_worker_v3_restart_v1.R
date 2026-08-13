#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3w_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3w_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3w_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3w_integer_argument <- function(arguments, name, lower, upper) {
  raw <- v3w_argument(arguments, name)
  value <- suppressWarnings(as.numeric(raw))
  if (
    length(value) != 1L || is.na(value) || !is.finite(value) ||
      value != floor(value) || value < lower || value > upper
  ) {
    v3w_stop("INTEGER_ARGUMENT", name)
  }
  as.integer(value)
}

v3w_sha256 <- function(path) {
  if (!file.exists(path)) v3w_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3w_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3w_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3w_write_json <- function(value, path) {
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3w_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

arguments <- commandArgs(trailingOnly = TRUE)
authority_path_argument <- v3w_argument(arguments, "authority")
launch_path_argument <- v3w_argument(arguments, "launch-manifest")
worker_id <- v3w_integer_argument(arguments, "worker-id", 1L, 12L)
worker_count <- v3w_integer_argument(
  arguments, "worker-count", 12L, 12L
)
output_root_argument <- v3w_argument(arguments, "output-root")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3w_stop("SCRIPT_PATH", "Cannot identify worker script.")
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
project_root <- v3w_find_project_root(dirname(script_path))

release_token <- Sys.getenv("PAPERA_V3_FRESH_TEST_ACCESS", unset = "")
released_authority_sha <- Sys.getenv(
  "PAPERA_V3_AUTHORITY_SHA256", unset = ""
)
if (
  !identical(release_token, "G_V3_FRESH_TEST_RELEASED") ||
    !grepl("^[0-9a-f]{64}$", released_authority_sha)
) {
  v3w_stop("RELEASE_TOKEN", "Fresh-test authority is not released.")
}
authority_path <- normalizePath(
  authority_path_argument, winslash = "/", mustWork = TRUE
)
if (!identical(v3w_sha256(authority_path), released_authority_sha)) {
  v3w_stop("AUTHORITY_HASH", "Authority receipt hash drift.")
}
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !is.list(authority$locks)
) {
  v3w_stop("AUTHORITY_STATE", "Authority receipt is not executable.")
}

lock_path <- function(lock_id) {
  lock <- authority$locks[[lock_id]]
  if (
    !is.list(lock) ||
      !all(c("project_relative_path", "sha256") %in% names(lock))
  ) {
    v3w_stop("LOCK_RECORD", lock_id)
  }
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3w_sha256(path), lock$sha256)) {
    v3w_stop("LOCK_DRIFT", lock_id)
  }
  path
}

worker_lock_path <- lock_path("worker")
launch_lock_path <- lock_path("launch_manifest")
phase07_engine_path <- lock_path("phase07_engine")
dgp_truth_path <- lock_path("dgp_truth")
dgp_generators_path <- lock_path("dgp_generators")
protocol_core_path <- lock_path("protocol_core")
lock_path("method_lock")
lock_path("raw_contract")
lock_path("public_semantics_lock")
if (!identical(normalizePath(worker_lock_path), script_path)) {
  v3w_stop("WORKER_PATH", "Worker path is not the authority-bound path.")
}
if (
  !identical(
    normalizePath(
      launch_path_argument, winslash = "/", mustWork = TRUE
    ),
    normalizePath(launch_lock_path, winslash = "/", mustWork = TRUE)
  )
) {
  v3w_stop("LAUNCH_PATH", "Launch manifest path is not authority-bound.")
}

expected_output_relative <- authority$fresh_test$
  output_root_project_relative_path
expected_output_root <- file.path(project_root, expected_output_relative)
provided_output_root <- normalizePath(
  dirname(output_root_argument), winslash = "/", mustWork = TRUE
)
provided_output_root <- file.path(
  provided_output_root, basename(output_root_argument)
)
if (!identical(provided_output_root, expected_output_root)) {
  v3w_stop("OUTPUT_ROOT", "Output root is not the released fresh root.")
}

launch <- utils::read.csv(
  launch_lock_path,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = ""
)
if (
  nrow(launch) != 32L ||
    !identical(as.integer(launch$cell_ordinal), 96:127) ||
    sum(launch$replications) != 108000L ||
    any(launch$subfamily_id != sub("-SF03$", "-SF04", launch$subfamily_id))
) {
  v3w_stop("LAUNCH_CONTRACT", "Fresh SF04 launch schedule drifted.")
}

engine <- new.env(parent = globalenv())
sys.source(phase07_engine_path, envir = engine)
paths <- engine$p7_paths(project_root)
paths$dgp_truth <- dgp_truth_path
paths$dgp_generators <- dgp_generators_path
paths$protocol_core <- protocol_core_path
scientific_authority <- engine$p7_load_authorities(paths)

jobs <- vector("list", nrow(launch))
global_offset <- 0L
for (index in seq_len(nrow(launch))) {
  replications <- as.integer(launch$replications[[index]])
  global_keys <- global_offset + seq_len(replications)
  owned <- seq_len(replications)[
    ((global_keys - 1L) %% worker_count) + 1L == worker_id
  ]
  jobs[[index]] <- owned
  global_offset <- global_offset + replications
}
owned_keys <- sum(lengths(jobs))
if (owned_keys != 9000L) {
  v3w_stop("WORKER_SCHEDULE", paste("Owned keys:", owned_keys))
}

feature_rows <- vector("list", owned_keys)
interval_rows <- vector("list", owned_keys)
threshold_rows <- vector("list", owned_keys)
position <- 1L
started <- proc.time()[["elapsed"]]
for (index in seq_len(nrow(launch))) {
  replication_ids <- jobs[[index]]
  if (!length(replication_ids)) next
  cell <- launch[index, , drop = FALSE]
  spec <- engine$p7_make_spec(cell, scientific_authority)
  if (abs(as.double(spec$truth$H) - as.double(cell$truth_h)) > 1e-12) {
    v3w_stop("TRUTH_DRIFT", as.character(cell$cell_id))
  }
  for (replication_id in replication_ids) {
    result <- engine$p7_compute_replication(
      cell = cell,
      replication_id = replication_id,
      spec = spec,
      authority = scientific_authority,
      primary_bb_draws = 2000L
    )
    result$feature$schema_version <-
      "paperA-v3-confirmatory-restart-replication-feature-v1"
    result$feature$evidence_state <- "UNTOUCHED_TEST"
    result$interval$schema_version <-
      "paperA-v3-confirmatory-restart-interval-endpoint-v1"
    result$interval$evidence_state <- "UNTOUCHED_TEST"
    result$threshold$schema_version <-
      "paperA-v3-confirmatory-restart-threshold-score-v1"
    result$threshold$evidence_state <- "UNTOUCHED_TEST"
    feature_rows[[position]] <- result$feature
    interval_rows[[position]] <- result$interval
    threshold_rows[[position]] <- result$threshold
    position <- position + 1L
  }
}
feature <- do.call(rbind, feature_rows)
interval <- do.call(rbind, interval_rows)
threshold <- do.call(rbind, threshold_rows)
if (
  nrow(feature) != 9000L ||
    nrow(interval) != 54000L ||
    nrow(threshold) != 27000L ||
    anyDuplicated(feature[c("cell_id", "replication_id")]) ||
    anyDuplicated(interval[c("cell_id", "replication_id", "method_id")])
) {
  v3w_stop("OUTPUT_CONTRACT", "Worker output rows or keys drifted.")
}

# No output-root filesystem access occurs before all authority, source, launch,
# truth, seed, and output-path checks above have passed.
worker_root <- file.path(
  expected_output_root, sprintf("worker-%02d", worker_id)
)
if (file.exists(worker_root) || dir.exists(worker_root)) {
  v3w_stop("WORKER_ROOT_EXISTS", worker_root)
}
dir.create(worker_root, recursive = TRUE, showWarnings = FALSE)

feature_path <- file.path(worker_root, "replication-features-v1.csv")
interval_path <- file.path(worker_root, "interval-endpoints-v1.csv")
threshold_path <- file.path(worker_root, "threshold-scores-v1.csv")
engine$p7_write_csv_atomic(feature, feature_path)
engine$p7_write_csv_atomic(interval, interval_path)
engine$p7_write_csv_atomic(threshold, threshold_path)

receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-worker-terminal-receipt-v1",
  status = "PASS",
  evidence_state = "UNTOUCHED_TEST",
  worker_id = worker_id,
  worker_count = worker_count,
  owned_replication_keys = nrow(feature),
  interval_rows = nrow(interval),
  threshold_rows = nrow(threshold),
  elapsed_seconds = proc.time()[["elapsed"]] - started,
  method_reselection_performed = FALSE,
  parameter_refit_performed = FALSE,
  acceptance_threshold_modified = FALSE,
  v2_r02_files_read = 0L,
  authority_receipt_sha256 = released_authority_sha,
  files = list(
    replication_features = list(
      filename = basename(feature_path),
      rows = nrow(feature),
      sha256 = v3w_sha256(feature_path)
    ),
    interval_endpoints = list(
      filename = basename(interval_path),
      rows = nrow(interval),
      sha256 = v3w_sha256(interval_path)
    ),
    threshold_scores = list(
      filename = basename(threshold_path),
      rows = nrow(threshold),
      sha256 = v3w_sha256(threshold_path)
    )
  )
)
receipt_path <- file.path(worker_root, "terminal-receipt-v1.json")
v3w_write_json(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = "PASS",
  worker_id = worker_id,
  replication_keys = nrow(feature),
  elapsed_seconds = receipt$elapsed_seconds,
  receipt_sha256 = v3w_sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
