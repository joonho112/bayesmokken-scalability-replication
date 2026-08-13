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
  library(jsonlite)
})

root <- normalizePath(file.path(dirname(commandArgs(trailingOnly = FALSE)[grep(
  "^--file=", commandArgs(trailingOnly = FALSE)
)] |> sub("^--file=", "", x = _)), ".."), mustWork = TRUE)
results <- file.path(root, "results")
derived <- file.path(results, "derived")
manifest <- file.path(results, "manifest")
dev_manifest <- normalizePath(file.path(root, "..", "..", "dev", "manifests"),
                              mustWork = FALSE)
dir.create(dev_manifest, recursive = TRUE, showWarnings = FALSE)

# Explicit prerequisite closure for all six conditional polytomous steps.
skip <- list(
  schema_version = "phase10-polytomous-primary-skip-v1",
  date = "2026-07-23",
  status = "SKIPPED_PREREQUISITE_CLOSED",
  gate = list(
    g2_human_label = "BINARY_ONLY",
    g2_gate_decision = "NARROW",
    g2_scope_decision = "binary_only",
    supported_domain_approved = FALSE,
    frozen_polytomous_addendum_execution_open = FALSE
  ),
  steps = lapply(c("10.7", "10.8", "10.9", "10.10", "10.11", "10.12"),
                 function(x) list(
                   step = x,
                   status = "SKIPPED_PREREQUISITE_CLOSED",
                   scientific_rows = 0,
                   output_created = FALSE,
                   reason = paste(
                     "G2 retained binary-only scope because the required",
                     "source/proof crosswalk was not verified"
                   )
                 )),
  prohibited_inferences = c(
    "ordinal_or_polytomous_public_api",
    "bayesian_polytomous_performance",
    "binary_polytomous_pooled_metric"
  ),
  binary_lane_continues = TRUE
)
write_json(skip, file.path(manifest, "polytomous-primary-phase10-skipped.json"),
           auto_unbox = TRUE, pretty = TRUE)

cond <- read.csv(file.path(derived, "binary-conditionwise-summary.csv"),
                 stringsAsFactors = FALSE)
stress <- read.csv(file.path(derived, "binary-stress-failure-map.csv"),
                   stringsAsFactors = FALSE)
cal <- read.csv(file.path(derived, "binary-mixture-calibration-summary.csv"),
                stringsAsFactors = FALSE)

bb <- cond[cond$method == "bb", ]
split_bb <- split(bb, interaction(bb$role, bb$regularity_class, drop = TRUE))
map_rows <- lapply(split_bb, function(x) {
  data.frame(
    lane = "binary",
    domain = x$role[[1]],
    regularity_class = x$regularity_class[[1]],
    execution_status = "RUN",
    conditions = nrow(x),
    replications = sum(x$replications),
    defined_fraction_min = min(x$defined_fraction),
    coverage_min = min(x$coverage_all),
    coverage_max = max(x$coverage_all),
    core_gate_passes = if (x$role[[1]] == "core") {
      sum(x$core_gate_pass %in% TRUE)
    } else {
      NA_integer_
    },
    interpretation = if (x$role[[1]] == "core") {
      "Frozen focal coverage gate mostly failed; retain as negative evidence."
    } else {
      "Stress behavior defines an empirical no-use boundary."
    },
    stringsAsFactors = FALSE
  )
})
robustness <- do.call(rbind, map_rows)
robustness <- rbind(
  robustness,
  data.frame(
    lane = "polytomous",
    domain = "all",
    regularity_class = "G2_supported_domain_not_opened",
    execution_status = "NOT_RUN",
    conditions = 0L,
    replications = 0L,
    defined_fraction_min = NA_real_,
    coverage_min = NA_real_,
    coverage_max = NA_real_,
    core_gate_passes = NA_integer_,
    interpretation = paste(
      "No performance result: prerequisite source/proof crosswalk was not",
      "verified and G2 selected binary-only scope."
    ),
    stringsAsFactors = FALSE
  )
)
write.csv(robustness, file.path(derived, "crosslane-robustness-map.csv"),
          row.names = FALSE, na = "")

focal_status <- aggregate(
  list(rows = stress$rows),
  list(
    lane = rep("binary", nrow(stress)),
    method = stress$method,
    status = stress$status
  ),
  sum
)
focal_status$evidence_type <- "observed_primary_stress"
focal_status$interpretation <- paste(
  "Counts retain the frozen denominator; scientific failures were not",
  "reclassified or deleted."
)
not_run <- data.frame(
  lane = "polytomous",
  method = "all",
  status = "NOT_RUN",
  rows = 0L,
  evidence_type = "gate_closure",
  interpretation = paste(
    "Absence of results is not evidence of performance; the lane was closed",
    "before simulation."
  ),
  stringsAsFactors = FALSE
)
failure_integration <- rbind(focal_status, not_run)
write.csv(failure_integration,
          file.path(derived, "crosslane-failure-integration.csv"),
          row.names = FALSE)

source_map <- data.frame(
  integration_element = c(
    "binary_core_and_stress_metrics",
    "binary_failure_statuses",
    "binary_probability_calibration",
    "binary_output_completeness",
    "polytomous_not_run_status"
  ),
  source = c(
    "codebase/research/results/derived/binary-conditionwise-summary.csv",
    "codebase/research/results/derived/binary-stress-failure-map.csv",
    "codebase/research/results/derived/binary-mixture-calibration-summary.csv",
    "codebase/research/results/manifest/binary-output-audit.json",
    "codebase/research/results/manifest/polytomous-primary-phase10-skipped.json"
  ),
  role = c(
    "conditionwise frozen performance",
    "typed scientific and comparator failures",
    "untouched frozen-mixture calibration",
    "completeness, seed provenance, and terminal state",
    "signed prerequisite closure"
  ),
  pooled_across_lanes = FALSE,
  stringsAsFactors = FALSE
)
write.csv(source_map, file.path(dev_manifest, "crosslane-result-source-map.csv"),
          row.names = FALSE)

summary_manifest <- list(
  schema_version = "phase10-crosslane-integration-v1",
  date = "2026-07-23",
  status = "PASS_BINARY_ONLY_INTEGRATION",
  binary = list(
    core_conditions = sum(bb$role == "core"),
    core_gate_passes = sum(bb$role == "core" & bb$core_gate_pass %in% TRUE),
    calibration_rubric_pass = isTRUE(cal$rubric_all_pass[[1]]),
    calibration_ece = cal$ece_defined[[1]],
    calibration_intercept = cal$calibration_intercept[[1]]
  ),
  polytomous = list(status = "NOT_RUN", reason = "G2_BINARY_ONLY"),
  pooled_headline_metric_created = FALSE,
  new_simulation_launched = FALSE,
  files = list(
    robustness_map = "crosslane-robustness-map.csv",
    failure_integration = "crosslane-failure-integration.csv",
    source_map = "dev/manifests/crosslane-result-source-map.csv"
  )
)
write_json(summary_manifest,
           file.path(manifest, "crosslane-robustness-integration.json"),
           auto_unbox = TRUE, pretty = TRUE)

cat("Phase 10 integration artifacts written.\n")
