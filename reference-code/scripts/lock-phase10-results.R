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
script_path <- sub("^--file=", "", args[grep("^--file=", args)])
research_root <- normalizePath(file.path(dirname(script_path), ".."),
                               mustWork = TRUE)
paper_root <- normalizePath(file.path(research_root, "..", ".."),
                            mustWork = TRUE)
results_root <- file.path(research_root, "results")
lock_root <- file.path(results_root, "locked", "primary-results-v1")
dir.create(lock_root, recursive = TRUE, showWarnings = FALSE)

rel_to_paper <- function(path) {
  sub(paste0("^", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", paper_root), "/?"),
      "", normalizePath(path, mustWork = TRUE))
}
sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

include_roots <- c(
  file.path(results_root, "raw", "binary-primary-v1"),
  file.path(results_root, "job-logs", "binary-primary-v1"),
  file.path(results_root, "smoke", "binary-primary-smoke"),
  file.path(results_root, "checkpoints"),
  file.path(results_root, "audit"),
  file.path(results_root, "derived"),
  file.path(results_root, "manifest"),
  file.path(results_root, "retries"),
  file.path(research_root, "config"),
  file.path(research_root, "R", "primary"),
  file.path(research_root, "scripts"),
  file.path(research_root, "reports"),
  file.path(paper_root, "codebase", "bayesmokken"),
  file.path(paper_root, "theory", "protocols"),
  file.path(paper_root, "dev", "manifests"),
  file.path(paper_root, "dev", "figures", "simulation"),
  file.path(paper_root, "dev", "tables", "simulation")
)
files <- unlist(lapply(include_roots, function(x) {
  if (!file.exists(x)) return(character())
  if (!dir.exists(x)) return(x)
  list.files(x, recursive = TRUE, full.names = TRUE, all.files = TRUE,
             no.. = TRUE)
}), use.names = FALSE)
files <- files[file.info(files)$isdir %in% FALSE]
files <- files[!grepl("/results/locked/", files, fixed = TRUE)]
files <- files[!grepl(
  "/\\.Rproj\\.user/|/\\.git/|/\\.\\.Rcheck/|/\\.DS_Store$",
  files
)]
files <- files[basename(files) != "primary-results-lock-v1.json"]
files <- sort(unique(normalizePath(files, mustWork = TRUE)))

role <- ifelse(
  grepl("/raw/binary-primary-v1/", files), "raw_primary_output",
  ifelse(
    grepl("/checkpoints/", files), "checkpoint",
    ifelse(
      grepl("/audit/|/retries/", files), "audit_and_adjudication",
      ifelse(
        grepl("/derived/", files), "derived_result",
        ifelse(
          grepl("/manifest/", files), "manifest",
          ifelse(
            grepl("/config/", files), "frozen_config",
            ifelse(
              grepl("/theory/", files), "theory_and_decision",
              ifelse(grepl("/dev/", files), "manuscript_source", "analysis_code")
            )
          )
        )
      )
    )
  )
)
inventory <- data.frame(
  path = vapply(files, rel_to_paper, character(1)),
  role = role,
  bytes = file.info(files)$size,
  sha256 = vapply(files, sha, character(1)),
  stringsAsFactors = FALSE
)
write.csv(inventory, file.path(lock_root, "source-checksums.csv"),
          row.names = FALSE)

key_paths <- c(
  protocol = file.path(results_root, "manifest", "primary-protocol-v1.json"),
  launch = file.path(results_root, "manifest", "primary-launch-receipt.json"),
  regular_launch = file.path(results_root, "manifest", "binary-regular-launch.json"),
  stress_launch = file.path(results_root, "manifest", "binary-stress-launch.json"),
  output_audit = file.path(results_root, "manifest", "binary-output-audit.json"),
  retry_terminal = file.path(results_root, "manifest",
                             "bootstrap-oracle-instrumentation-retry-terminal.json"),
  runtime_identity = file.path(results_root, "manifest",
                               "binary-primary-runtime-identity.json"),
  mixture_hash_audit = file.path(results_root, "audit",
                                 "binary-primary-mixture-hash-check.json"),
  conditionwise = file.path(results_root, "derived",
                            "binary-conditionwise-summary.csv"),
  calibration = file.path(results_root, "derived",
                          "binary-mixture-calibration-summary.csv"),
  robustness = file.path(results_root, "derived",
                         "crosslane-robustness-map.csv"),
  polytomous_skip = file.path(results_root, "manifest",
                              "polytomous-primary-phase10-skipped.json"),
  claim_boundary = file.path(paper_root, "dev", "manifests",
                             "primary-claim-boundary.csv"),
  source_map = file.path(paper_root, "dev", "manifests",
                         "primary-figure-table-source-map.csv")
)
stopifnot(all(file.exists(key_paths)))
key_hashes <- as.list(vapply(key_paths, sha, character(1)))

lock <- list(
  schema_version = "paperA-primary-results-lock-v1",
  lock_time_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  status = "LOCKED",
  decision = "NEGATIVE",
  negative_manuscript_allowed = TRUE,
  selected_scope = "binary_negative_methodological_result",
  gates = list(
    g1 = "NARROW",
    g2_human_label = "BINARY_ONLY",
    g2_scope = "binary_only"
  ),
  execution = list(
    binary = list(
      expected_shards = 155,
      complete_shards = 155,
      expected_replications = 15500,
      observed_replications = 15500,
      granular_rows = 278000,
      primary_streams = 46500,
      seed_collisions = 0,
      pilot_primary_collisions = 0,
      terminal_state = "TERMINAL_WITH_FAILURES"
    ),
    polytomous = list(
      status = "NOT_RUN",
      rows = 0,
      reason = "G2_BINARY_ONLY"
    )
  ),
  frozen_rubric = list(
    binary_core_gate_passes = 1,
    binary_core_conditions = 12,
    positive_method_no_go_triggered = TRUE,
    calibration_overall_pass = FALSE,
    ece = 0.192996041666680,
    calibration_intercept = -1.58836096521125
  ),
  theory_status = list(
    regular_continuity = "VERIFIED",
    standard_bb_point_consistency = "VERIFIED",
    binary_derivative = "VERIFIED",
    tie_directional_example = "VERIFIED",
    first_order_distribution_and_coverage = "OPEN",
    polytomous_production = "SKIPPED_G2_BINARY_ONLY"
  ),
  downstream = list(
    positive_inferential_method_lane = "CLOSED",
    negative_manuscript_lane = "OPEN_RESTRICTED",
    package_release = "NOT_AUTHORIZED",
    preprint = "NOT_AUTHORIZED",
    journal_submission = "NOT_AUTHORIZED",
    g3_reached = FALSE
  ),
  immutable_evidence = list(
    inventory_file = "source-checksums.csv",
    inventory_rows = nrow(inventory),
    inventory_sha256 = sha(file.path(lock_root, "source-checksums.csv")),
    key_file_hashes = key_hashes
  ),
  limitations = c(
    "first-order distributional validity is not proved",
    "equal-tail standard respondent-BB intervals under-cover in the frozen core",
    "frozen-mixture threshold probabilities fail ECE and intercept rubrics",
    "near-constant denominators can yield no defined posterior functional",
    "polytomous, clustered, missing-data, and selection settings were not run"
  )
)
manifest_path <- file.path(results_root, "manifest",
                           "primary-results-lock-v1.json")
write_json(lock, manifest_path, auto_unbox = TRUE, pretty = TRUE)

locked_note <- c(
  "schema_version: paperA-primary-results-lock-note-v1",
  paste0("lock_time_utc: \"", lock$lock_time_utc, "\""),
  "status: LOCKED",
  "decision: NEGATIVE",
  "negative_manuscript_allowed: true",
  "selected_scope: binary_negative_methodological_result",
  paste0("source_checksum_rows: ", nrow(inventory)),
  paste0("source_checksums_sha256: ", lock$immutable_evidence$inventory_sha256),
  paste0("manifest_sha256: ", sha(manifest_path)),
  "raw_outputs_duplicated: false",
  "raw_output_binding: exact path, byte size, and SHA-256 in source-checksums.csv",
  "mutation_rule: any post-lock analysis requires a new version and disclosure of result access"
)
writeLines(locked_note, file.path(lock_root, "LOCKED.yml"))

cat(sprintf("Locked %d source files; decision NEGATIVE.\n", nrow(inventory)))
