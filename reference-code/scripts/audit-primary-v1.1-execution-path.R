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
  sub(
    paste0(paper_root, "/"), "",
    normalizePath(path, mustWork = TRUE), fixed = TRUE
  )
}
contains <- function(path, text) {
  any(grepl(text, readLines(path, warn = FALSE), fixed = TRUE))
}

component <- c(
  "launcher", "worker", "shard", "engine", "smoke",
  "memory_profile", "memory_child", "integration_test"
)
path <- file.path(
  research_root,
  c(
    "scripts/prepare-primary-launch-v1.1.R",
    "scripts/run-primary-worker-v1.1.R",
    "R/primary/primary-shard-v1.1.R",
    "R/primary/primary-engine-v1.1.R",
    "scripts/run-binary-primary-smoke-v1.1.R",
    "scripts/profile-primary-memory-v1.1.R",
    "scripts/profile-primary-memory-child-v1.1.R",
    "tests/testthat/test-primary-strict-threshold-v1.1.R"
  )
)
stopifnot(all(file.exists(path)))

checks <- data.frame(
  check_id = c(
    "launcher_engine", "launcher_shard", "launcher_worker",
    "launcher_smoke", "launcher_result_namespace",
    "worker_engine", "worker_shard", "worker_plan",
    "worker_launch_receipt", "worker_result_namespace",
    "shard_result_namespace", "engine_protocol_version",
    "smoke_engine", "smoke_boundary_condition",
    "smoke_emitted_event_assertion", "profile_child",
    "memory_child_engine", "integration_replication_call",
    "integration_event_assertion"
  ),
  file = c(
    rep(path[1L], 5), rep(path[2L], 5), path[3L], path[4L],
    rep(path[5L], 3), path[6L], path[7L], rep(path[8L], 2)
  ),
  required_literal = c(
    "R/primary/primary-engine-v1.1.R",
    "R/primary/primary-shard-v1.1.R",
    "scripts/run-primary-worker-v1.1.R",
    "results/manifest/binary-primary-smoke-v1.1.json",
    "results/raw/binary-primary-v1.1",
    "R/primary/primary-engine-v1.1.R",
    "R/primary/primary-shard-v1.1.R",
    "config/primary-shard-plan-v1.1.csv",
    "-launch-v1.1.json",
    "binary-primary-v1.1",
    "binary-primary-v1.1",
    "paperA-primary-v1.1",
    "R/primary/primary-engine-v1.1.R",
    "pbs04_mod_j10_h30",
    "identical(boundary_row$truth_event, 0L)",
    "scripts/profile-primary-memory-child-v1.1.R",
    "R/primary/primary-engine-v1.1.R",
    "primary_run_replication(",
    "expect_identical(result$scale$truth_event, 0L)"
  ),
  stringsAsFactors = FALSE
)
checks$pass <- mapply(
  contains, checks$file, checks$required_literal,
  USE.NAMES = FALSE
)
checks$file <- vapply(checks$file, relative_to_paper, character(1))
if (!all(checks$pass)) {
  stop(
    "Versioned execution path is disconnected: ",
    paste(checks$check_id[!checks$pass], collapse = ", "),
    call. = FALSE
  )
}

smoke_manifest_path <- file.path(
  research_root, "results", "manifest",
  "binary-primary-smoke-v1.1.json"
)
smoke_scale_path <- file.path(
  research_root, "results", "smoke", "binary-primary-smoke-v1.1",
  "smoke-scale.csv"
)
smoke_granular_path <- file.path(
  research_root, "results", "smoke", "binary-primary-smoke-v1.1",
  "smoke-granular.csv"
)
stopifnot(all(file.exists(c(
  smoke_manifest_path, smoke_scale_path, smoke_granular_path
))))
smoke <- read_json(smoke_manifest_path, simplifyVector = TRUE)
scale <- read.csv(smoke_scale_path, stringsAsFactors = FALSE)
boundary <- scale[
  scale$condition_id == "pbs04_mod_j10_h30", , drop = FALSE
]
stopifnot(
  identical(smoke$status, "PASS"),
  identical(smoke$strict_threshold_boundary$status, "PASS"),
  identical(smoke$strict_threshold_boundary$emitted_truth_event, 0L),
  nrow(boundary) == 1L,
  identical(boundary$truth_event, 0L),
  boundary$truth_H > 0.30,
  identical(boundary$protocol_version, "paperA-primary-v1.1"),
  identical(smoke$files$smoke_scale_csv, sha(smoke_scale_path)),
  identical(smoke$files$smoke_granular_csv, sha(smoke_granular_path)),
  identical(smoke$files$primary_engine_R, sha(path[4L]))
)

audit_root <- file.path(
  research_root, "results", "corrections", "strict-threshold-v1.1"
)
audit_path <- file.path(audit_root, "execution-path-audit.csv")
write.csv(checks, audit_path, row.names = FALSE)
manifest <- list(
  schema_version = "primary-v1.1-execution-path-audit-v1",
  status = "PASS_VERSIONED_RAW_EXECUTION_CHAIN",
  checks = nrow(checks),
  passed_checks = sum(checks$pass),
  old_v1_files_modified = FALSE,
  downstream_aggregation = "NOT_VERSIONED_AND_NOT_CLAIMED",
  versioned_chain = lapply(seq_along(path), function(i) list(
    component = component[i],
    path = relative_to_paper(path[i]),
    sha256 = sha(path[i])
  )),
  smoke = list(
    manifest_path = relative_to_paper(smoke_manifest_path),
    manifest_sha256 = sha(smoke_manifest_path),
    scale_path = relative_to_paper(smoke_scale_path),
    scale_sha256 = sha(smoke_scale_path),
    granular_path = relative_to_paper(smoke_granular_path),
    granular_sha256 = sha(smoke_granular_path),
    rows = nrow(scale),
    boundary_condition = boundary$condition_id,
    reconstructed_truth_H = boundary$truth_H,
    emitted_truth_event = boundary$truth_event,
    expected_truth_event = 0L
  ),
  audit_csv_path = relative_to_paper(audit_path),
  audit_csv_sha256 = sha(audit_path)
)
manifest_path <- file.path(
  research_root, "results", "manifest",
  "primary-execution-path-v1.1.json"
)
write_json(
  manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE, digits = NA
)
cat(sprintf(
  "Primary v1.1 execution-path audit PASS: %d/%d checks\n",
  sum(checks$pass), nrow(checks)
))
