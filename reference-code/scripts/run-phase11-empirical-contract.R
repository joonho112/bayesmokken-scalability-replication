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
  library(yaml)
})

args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("^--file=", "", args[grep("^--file=", args)])
research_root <- normalizePath(file.path(dirname(script_path), ".."),
                               mustWork = TRUE)
paper_root <- normalizePath(file.path(research_root, "..", ".."),
                            mustWork = TRUE)
config_root <- file.path(research_root, "config")
result_root <- file.path(research_root, "results")
manifest_root <- file.path(result_root, "manifest")
empirical_root <- file.path(result_root, "empirical")
dev_table_root <- file.path(paper_root, "dev", "tables", "empirical")
dir.create(empirical_root, recursive = TRUE, showWarnings = FALSE)
dir.create(dev_table_root, recursive = TRUE, showWarnings = FALSE)

sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)

stopifnot(
  requireNamespace("mokken", quietly = TRUE),
  requireNamespace("bayesmokken", quietly = TRUE)
)

# Step 11.1: inspect only fixed-scale data/design diagnostics, never posterior
# output. The item set and selection rule were frozen in Phase 4.
data("transreas", package = "mokken", envir = environment())
transreas_hash <- digest(transreas, algo = "sha256")
expected_transreas_hash <-
  "aeb02367d12644c66a975e56ba7387f78563248129922320c1b3972bf2609867"
stopifnot(identical(transreas_hash, expected_transreas_hash))
item_ids <- setdiff(names(transreas), "Groep")
x <- transreas[item_ids]
det <- bayesmokken::mokken_h(x, warn = FALSE)
item_p <- vapply(x, mean, numeric(1))

eligibility <- list(
  schema_version = "selected-binary-g1-eligibility-v1",
  date = "2026-07-23",
  status = "INELIGIBLE",
  evaluated_before_empirical_posterior_output = TRUE,
  empirical_posterior_rows_accessed = 0,
  source = list(
    dataset = "mokken::transreas",
    package_version = as.character(utils::packageVersion("mokken")),
    source_sha256 = transreas_hash,
    redistribution = "not_vendored_load_from_installed_package"
  ),
  fixed_scale = list(
    n = nrow(x),
    j = ncol(x),
    item_ids = item_ids,
    missing_values = sum(is.na(x)),
    minimum_item_prevalence = min(item_p),
    maximum_item_prevalence = max(item_p),
    minimum_observed_category_mass = min(c(item_p, 1 - item_p)),
    deterministic_H = det$scale$H,
    minimum_pair_denominator = min(det$pair$cov_max),
    minimum_item_H = min(det$item$H, na.rm = TRUE),
    selection_was_result_blind = TRUE
  ),
  frozen_region_comparison = list(
    phase10_decision = "NEGATIVE",
    positive_inferential_method_lane = "CLOSED",
    provisional_g1_j = 3,
    observed_j = ncol(x),
    primary_core_j_values = c(3, 5, 10),
    provisional_g1_H_range = c(0.15, 0.30),
    observed_H = det$scale$H,
    balanced_margin_range = c(0.35, 0.65),
    observed_item_one_prevalence_range = range(item_p),
    observed_category_mass_range = range(c(item_p, 1 - item_p)),
    regular_minimum_denominator_balanced = 0.10,
    regular_minimum_denominator_moderate_skew = 0.05,
    observed_minimum_pair_denominator = min(det$pair$cov_max)
  ),
  reasons = c(
    "Phase 10 closed the positive inferential-method lane",
    "J=12 is outside the frozen primary core values and the provisional G1 region",
    "H=0.090514 is below the provisional G1 interval [0.15, 0.30]",
    "item prevalences include sparse extremes outside balanced/moderate-skew regions",
    "minimum pair denominator 0.007795 is below frozen regular-region floors"
  ),
  consequence = list(
    deterministic_trace_step_11_2 = "SKIPPED_INELIGIBLE",
    respondent_bb_step_11_3 = "SKIPPED_INELIGIBLE",
    inferential_empirical_panel = "NONE",
    scale_reselection = "FORBIDDEN"
  )
)
write_yaml(eligibility,
           file.path(manifest_root, "selected-binary-g1-eligibility.yml"))

scale_lock <- data.frame(
  dataset = "transreas",
  source = "mokken::transreas",
  source_sha256 = transreas_hash,
  item_ids = paste(item_ids, collapse = "|"),
  n = nrow(x),
  j = ncol(x),
  missing_values = sum(is.na(x)),
  prevalence_min = min(item_p),
  prevalence_max = max(item_p),
  minimum_observed_category_mass = min(c(item_p, 1 - item_p)),
  deterministic_H = det$scale$H,
  minimum_pair_denominator = min(det$pair$cov_max),
  minimum_item_H = min(det$item$H, na.rm = TRUE),
  eligibility = "INELIGIBLE",
  posterior_draws_authorized = 0L,
  stringsAsFactors = FALSE
)
write.csv(scale_lock, file.path(config_root, "empirical-scale-lock.csv"),
          row.names = FALSE)

analysis_config <- list(
  schema_version = "empirical-analysis-v1",
  date = "2026-07-23",
  paper_scope = "binary_negative_methodological_result",
  primary_result_lock =
    "codebase/research/results/manifest/primary-results-lock-v1.json",
  selected_binary = list(
    id = "transreas",
    fixed_item_set = item_ids,
    eligibility = "INELIGIBLE",
    deterministic_analysis = "SKIPPED",
    respondent_bb_analysis = "SKIPPED",
    draws = 0,
    reason = "outside frozen inferential region"
  ),
  swmdk = list(
    deterministic_provenance = "RUN",
    working_independence_bb = "SKIPPED_G2_BINARY_ONLY",
    raw_data_redistributed = FALSE
  ),
  forbidden = c(
    "post_result_item_reselection",
    "empirical_posterior_as_calibration_repair",
    "polytomous_posterior",
    "cluster_valid_uncertainty"
  )
)
write_yaml(analysis_config,
           file.path(config_root, "empirical-analysis-v1.yml"))

lane_contract <- list(
  schema_version = "empirical-lane-contract-v1",
  date = "2026-07-23",
  lanes = list(
    selected_binary_deterministic = list(
      status = "SKIPPED_INELIGIBLE",
      result_rows = 0
    ),
    selected_binary_respondent_bb = list(
      status = "SKIPPED_INELIGIBLE",
      result_rows = 0
    ),
    swmdk_deterministic_context = list(
      status = "RUN_G2_INDEPENDENT",
      inferential_role = FALSE
    ),
    swmdk_working_independence = list(
      status = "SKIPPED_G2_BINARY_ONLY",
      result_rows = 0
    )
  ),
  no_empirical_inferential_panel = TRUE
)
write_yaml(lane_contract,
           file.path(config_root, "empirical-lane-contract.yml"))

skip_binary <- list(
  schema_version = "selected-binary-empirical-skip-v1",
  status = "SKIPPED_INELIGIBLE",
  dataset = "mokken::transreas",
  fixed_scale_retained = TRUE,
  deterministic_trace_rows = 0,
  respondent_bb_draws = 0,
  posterior_output_accessed = FALSE,
  reason_manifest = "selected-binary-g1-eligibility.yml",
  result_paths_created = FALSE
)
write_json(skip_binary,
           file.path(manifest_root, "selected-binary-empirical-skipped.json"),
           auto_unbox = TRUE, pretty = TRUE)
bb_skip <- c(
  list(schema_version = "selected-binary-bb-analysis-v1"),
  skip_binary[names(skip_binary) != "schema_version"]
)
write_json(bb_skip,
           file.path(manifest_root, "selected-binary-bb-analysis.json"),
           auto_unbox = TRUE, pretty = TRUE)

scope_manifest <- list(
  schema_version = "empirical-scope-v1",
  freeze_time_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  status = "FROZEN",
  phase10_decision = "NEGATIVE",
  selected_binary_eligibility = "INELIGIBLE",
  binary_empirical_inferential_panel = "NONE",
  swmdk_deterministic_context = "OPEN",
  swmdk_bayesian_or_working_independence = "CLOSED_G2_BINARY_ONLY",
  empirical_posterior_rows_seen_at_freeze = 0,
  source_hashes = list(
    transreas = transreas_hash,
    phase10_result_lock = sha(file.path(
      manifest_root, "primary-results-lock-v1.json"
    ))
  )
)
write_json(scope_manifest,
           file.path(manifest_root, "empirical-scope-v1.json"),
           auto_unbox = TRUE, pretty = TRUE)

# Step 11.4: deterministic SWMDK context only. This is an independent
# provenance replication, not a Bayesian or cluster-valid Paper A analysis.
data("SWMDK", package = "mokken", envir = environment())
swmdk_hash <- digest(SWMDK, algo = "sha256")
expected_swmdk_hash <-
  "e1257ff16f821ef3cf6c5eed88a91ae2ffa5a067e12603f32c02660d47270797"
stopifnot(identical(swmdk_hash, expected_swmdk_hash))
teacher <- SWMDK[, 1:7, drop = FALSE]
classmate <- SWMDK[, c(1, 9:12, 14), drop = FALSE]
invisible(utils::capture.output(
  teacher_h <- mokken::coefH(
    teacher[, -1L], level.two.var = teacher[, 1L], ci = .95
  )
))
invisible(utils::capture.output(
  classmate_h <- mokken::coefH(
    classmate[, -1L], level.two.var = classmate[, 1L], ci = .95
  )
))
teacher_icc <- mokken::ICC(teacher)
classmate_icc <- mokken::ICC(classmate)
swmdk_summary <- data.frame(
  scale = c("teacher", "classmate"),
  item_ids = c(
    "Item1|Item2|Item3|Item4|Item5|Item6",
    "Item8|Item9|Item10|Item11|Item13"
  ),
  n = 639L,
  clusters = 30L,
  H_displayed = c(
    as.numeric(teacher_h$H[[1L]]),
    as.numeric(classmate_h$H[[1L]])
  ),
  SE_from_covH = c(
    sqrt(teacher_h$covH[1L, 1L]),
    sqrt(classmate_h$covH[1L, 1L])
  ),
  ICC = c(teacher_icc$scaleICC$ICC, classmate_icc$scaleICC$ICC),
  F = c(teacher_icc$scaleICC$F, classmate_icc$scaleICC$F),
  evidence_role = "deterministic_context_provenance_only",
  cluster_valid_paper_A_inference = FALSE,
  stringsAsFactors = FALSE
)
stopifnot(
  identical(swmdk_summary$H_displayed, c(0.620, 0.592)),
  max(abs(
    swmdk_summary$SE_from_covH -
      c(0.0256092325049504, 0.0253145717630435)
  )) < 1e-14,
  identical(swmdk_summary$ICC, c(0.169, 0.183)),
  identical(swmdk_summary$F, c(5.305, 5.746))
)
swmdk_path <- file.path(
  empirical_root, "swmdk-deterministic-summary.csv"
)
write.csv(swmdk_summary, swmdk_path, row.names = FALSE)
write.csv(swmdk_summary,
          file.path(dev_table_root, "swmdk-deterministic-context.csv"),
          row.names = FALSE)
swmdk_manifest <- list(
  schema_version = "swmdk-deterministic-replication-v1",
  status = "PASS_PROVENANCE_ONLY",
  source_sha256 = swmdk_hash,
  source_dimensions = c(639, 14),
  clusters = 30,
  package_version = as.character(utils::packageVersion("mokken")),
  scales = list(
    teacher = list(items = 6, H_displayed = 0.620),
    classmate = list(items = 5, H_displayed = 0.592)
  ),
  output_sha256 = sha(swmdk_path),
  inference_authorized = FALSE,
  g2_required = FALSE
)
write_json(swmdk_manifest,
           file.path(manifest_root, "swmdk-deterministic-replication.json"),
           auto_unbox = TRUE, pretty = TRUE)

# Step 11.5 signed skip.
swmdk_skip <- list(
  schema_version = "swmdk-working-independence-v1",
  status = "SKIPPED_PREREQUISITE_CLOSED",
  g2_scope = "binary_only",
  supported_score_maps = 0,
  draws = 0,
  output_created = FALSE,
  reason = paste(
    "G2 does not authorize a polytomous respondent-weight kernel for the",
    "SWMDK five-category maps"
  )
)
write_json(swmdk_skip,
           file.path(manifest_root, "swmdk-working-independence.json"),
           auto_unbox = TRUE, pretty = TRUE)

cat("Phase 11 scope and deterministic SWMDK context written.\n")
