#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3ap_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3ap_argument <- function(arguments, name) {
  values <- grep(paste0("^--", name, "="), arguments, value = TRUE)
  if (length(values) != 1L) {
    v3ap_stop("ARGUMENT", paste("Exactly one", name, "is required."))
  }
  sub(paste0("^--", name, "="), "", values[[1L]])
}

v3ap_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3ap_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3ap_sha256 <- function(path) {
  if (!file.exists(path)) v3ap_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3ap_write_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3ap_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

arguments <- commandArgs(trailingOnly = TRUE)
authority_argument <- v3ap_argument(arguments, "authority")
execution_addendum_argument <- v3ap_argument(
  arguments, "execution-addendum"
)
output_root_argument <- v3ap_argument(arguments, "output-root")
receipt_argument <- v3ap_argument(arguments, "receipt")

script_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  v3ap_stop("SCRIPT_PATH", "Cannot identify AWS preflight script.")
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
project_root <- v3ap_find_project_root(dirname(script_path))
authority_path <- normalizePath(
  authority_argument, winslash = "/", mustWork = TRUE
)
execution_addendum_path <- normalizePath(
  execution_addendum_argument, winslash = "/", mustWork = TRUE
)
authority <- jsonlite::read_json(authority_path, simplifyVector = FALSE)
addendum <- jsonlite::read_json(
  execution_addendum_path, simplifyVector = FALSE
)
if (
  !identical(authority$status, "RELEASED") ||
    !identical(authority$gate_id, "G-V3.0 FRESH_TEST_READY") ||
    !identical(addendum$status, "RELEASED_PRE_OUTCOME") ||
    !identical(
      addendum$gate_id,
      "G-V3.0B AWS_PREOUTCOME_EXECUTION_REDECLARED"
    ) ||
    !identical(addendum$cloud_provider, "AWS_EC2_ONLY") ||
    !identical(
      addendum$original_authority_sha256,
      v3ap_sha256(authority_path)
    ) ||
    !identical(
      addendum$locks$aws_preflight$sha256,
      v3ap_sha256(script_path)
    )
) {
  v3ap_stop(
    "AWS_EXECUTION_AUTHORITY",
    "Original authority or AWS-only execution addendum is invalid."
  )
}

runner_path <- file.path(
  project_root,
  addendum$locks$aws_runner$project_relative_path
)
if (!identical(
  v3ap_sha256(runner_path),
  addendum$locks$aws_runner$sha256
)) {
  v3ap_stop("AWS_RUNNER_HASH", runner_path)
}

locked_paths <- lapply(names(authority$locks), function(lock_id) {
  lock <- authority$locks[[lock_id]]
  path <- file.path(project_root, lock$project_relative_path)
  if (!identical(v3ap_sha256(path), lock$sha256)) {
    v3ap_stop("ORIGINAL_LOCK_DRIFT", lock_id)
  }
  path
})
names(locked_paths) <- names(authority$locks)

expected_output_root <- file.path(
  project_root,
  authority$fresh_test$output_root_project_relative_path
)
provided_output_root <- file.path(
  normalizePath(
    dirname(output_root_argument),
    winslash = "/",
    mustWork = TRUE
  ),
  basename(output_root_argument)
)
if (
  !identical(provided_output_root, expected_output_root) ||
    file.exists(expected_output_root) ||
    dir.exists(expected_output_root)
) {
  v3ap_stop(
    "FRESH_OUTPUT_ROOT",
    "AWS execution requires the released output path to be absent."
  )
}

required_packages <- c("digest", "jsonlite")
package_versions <- vapply(required_packages, function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    v3ap_stop("R_PACKAGE", package)
  }
  as.character(utils::packageVersion(package))
}, character(1L))

cores <- parallel::detectCores(logical = TRUE)
memory_lines <- readLines("/proc/meminfo", warn = FALSE)
memory_kib <- as.numeric(sub(
  "^MemTotal:[[:space:]]+([0-9]+)[[:space:]]+kB.*$",
  "\\1",
  memory_lines[grepl("^MemTotal:", memory_lines)][[1L]]
))
disk <- system2(
  "df", c("-Pk", shQuote(project_root)),
  stdout = TRUE, stderr = TRUE
)
disk_fields <- strsplit(trimws(tail(disk, 1L)), "[[:space:]]+")[[1L]]
disk_available_kib <- as.numeric(disk_fields[[4L]])
if (
  !is.finite(cores) || cores < 12L ||
    !is.finite(memory_kib) || memory_kib < 50 * 1024^2 ||
    !is.finite(disk_available_kib) ||
    disk_available_kib < 20 * 1024^2
) {
  v3ap_stop(
    "AWS_RESOURCES",
    "AWS node has insufficient CPU, RAM, or available disk."
  )
}

engine <- new.env(parent = globalenv())
sys.source(locked_paths$phase07_engine, envir = engine)
paths <- engine$p7_paths(project_root)
paths$dgp_truth <- locked_paths$dgp_truth
paths$dgp_generators <- locked_paths$dgp_generators
paths$protocol_core <- locked_paths$protocol_core
scientific_authority <- engine$p7_load_authorities(paths)

launch <- utils::read.csv(
  locked_paths$launch_manifest,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = ""
)
if (
  nrow(launch) != 32L ||
    !identical(as.integer(launch$cell_ordinal), 96:127) ||
    sum(launch$replications) != 108000L
) {
  v3ap_stop("LAUNCH_MANIFEST", "SF04 launch manifest drifted.")
}
truth_residual <- vapply(seq_len(nrow(launch)), function(index) {
  spec <- engine$p7_make_spec(
    launch[index, , drop = FALSE],
    scientific_authority
  )
  as.double(spec$truth$H) - as.double(launch$truth_h[[index]])
}, numeric(1L))
if (
  any(!is.finite(truth_residual)) ||
    max(abs(truth_residual)) > 1e-9
) {
  v3ap_stop(
    "CROSS_PLATFORM_TRUTH",
    "AWS truth reconstruction differs from the locked truth registry."
  )
}

parse_paths <- unique(c(
  unname(unlist(locked_paths)),
  script_path,
  runner_path
))
parse_paths <- parse_paths[grepl("[.]R$", parse_paths)]
parse_pass <- vapply(parse_paths, function(path) {
  !inherits(try(parse(file = path), silent = TRUE), "try-error")
}, logical(1L))
if (!all(parse_pass)) {
  v3ap_stop(
    "SOURCE_PARSE",
    paste(parse_paths[!parse_pass], collapse = ",")
  )
}

receipt_path <- file.path(
  normalizePath(
    dirname(receipt_argument),
    winslash = "/",
    mustWork = TRUE
  ),
  basename(receipt_argument)
)
receipt <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-aws-preflight-receipt-v1",
  status = "PASS",
  gate_id = "G-V3.0C AWS_NODE_READY",
  cloud_provider = "AWS_EC2_ONLY",
  instance_id = addendum$aws_instance$instance_id,
  instance_type = addendum$aws_instance$instance_type,
  region = addendum$aws_instance$region,
  architecture = R.version$arch,
  r_version = R.version.string,
  logical_cores = as.integer(cores),
  memory_kib = memory_kib,
  disk_available_kib = disk_available_kib,
  required_package_versions = as.list(package_versions),
  original_authority_sha256 = v3ap_sha256(authority_path),
  aws_execution_addendum_sha256 =
    v3ap_sha256(execution_addendum_path),
  original_locks_verified = length(locked_paths),
  source_files_parsed = length(parse_paths),
  launch_cells = nrow(launch),
  scheduled_replication_keys = sum(launch$replications),
  maximum_absolute_truth_residual =
    max(abs(truth_residual)),
  output_root_accessed = FALSE,
  output_root_absent = TRUE,
  scientific_outcome_rows_read = 0L,
  threshold_score_rows_read = 0L,
  v2_r02_files_read = 0L,
  next_action = "LAUNCH_ORIGINAL_HASH_BOUND_PIPELINE_IN_TMUX"
)
v3ap_write_json(receipt, receipt_path)
cat(jsonlite::toJSON(list(
  status = receipt$status,
  gate_id = receipt$gate_id,
  logical_cores = receipt$logical_cores,
  memory_gib = receipt$memory_kib / 1024^2,
  disk_available_gib = receipt$disk_available_kib / 1024^2,
  maximum_absolute_truth_residual =
    receipt$maximum_absolute_truth_residual,
  receipt = receipt_path,
  receipt_sha256 = v3ap_sha256(receipt_path)
), auto_unbox = TRUE, digits = NA), "\n")
