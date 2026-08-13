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
manifest_root <- file.path(research_root, "results", "manifest")
dev_manifest_root <- file.path(paper_root, "dev", "manifests")
dir.create(dev_manifest_root, recursive = TRUE, showWarnings = FALSE)

sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)
paper_rel <- function(path) sub(
  paste0("^", paper_root, "/"), "", normalizePath(path, mustWork = TRUE),
  fixed = FALSE
)

sources <- c(
  empirical_scope = file.path(manifest_root, "empirical-scope-v1.json"),
  binary_eligibility = file.path(
    manifest_root, "selected-binary-g1-eligibility.yml"
  ),
  binary_skip = file.path(
    manifest_root, "selected-binary-empirical-skipped.json"
  ),
  binary_bb_skip = file.path(
    manifest_root, "selected-binary-bb-analysis.json"
  ),
  swmdk_replication = file.path(
    manifest_root, "swmdk-deterministic-replication.json"
  ),
  swmdk_skip = file.path(
    manifest_root, "swmdk-working-independence.json"
  ),
  swmdk_table = file.path(
    paper_root, "dev", "tables", "empirical",
    "swmdk-deterministic-context.csv"
  ),
  scope_qmd = file.path(
    paper_root, "theory", "protocols", "empirical-scope-v1.qmd"
  ),
  scope_html = file.path(
    paper_root, "theory", "protocols", "empirical-scope-v1.html"
  ),
  analysis_qmd = file.path(
    research_root, "analysis", "swmdk-deterministic-replication.qmd"
  ),
  analysis_html = file.path(
    research_root, "analysis", "swmdk-deterministic-replication.html"
  ),
  report_qmd = file.path(
    research_root, "reports", "empirical-figure-table-lock.qmd"
  ),
  report_html = file.path(
    research_root, "reports", "empirical-figure-table-lock.html"
  ),
  phase10_lock = file.path(
    manifest_root, "primary-results-lock-v1.json"
  )
)
stopifnot(all(file.exists(sources)))

merge_decision <- list(
  schema_version = "empirical-optional-merge-decision-v1",
  date = "2026-07-23",
  selected_binary_inferential_panel = "NONE_INELIGIBLE",
  swmdk_deterministic_context = list(
    generated = TRUE,
    paper_A_primary_panel = "EXCLUDE",
    supplementary_portfolio_context = "RETAIN",
    reason = paste(
      "ordinal clustered context would obscure the binary negative-result",
      "scope and could be misread as a supported polytomous method"
    )
  ),
  swmdk_working_independence = "SKIPPED_G2_BINARY_ONLY",
  manuscript_consequence = "NO_EMPIRICAL_INFERENTIAL_PANEL"
)
merge_path <- file.path(
  dev_manifest_root, "empirical-optional-merge-decision.yml"
)
write_yaml(merge_decision, merge_path)

lock <- list(
  schema_version = "empirical-output-lock-v1",
  lock_time_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  status = "LOCKED_NO_INFERENTIAL_EMPIRICAL_PANEL",
  phase10_scope = "binary_negative_methodological_result",
  selected_binary = list(
    dataset = "mokken::transreas",
    source_sha256 =
      "aeb02367d12644c66a975e56ba7387f78563248129922320c1b3972bf2609867",
    item_ids = c(
      "T09L", "T12P", "T10W", "T11P", "T04W", "T05W",
      "T02L", "T07L", "T03W", "T01L", "T08W", "T06A"
    ),
    scoring = "binary_0_1",
    included_n = 425,
    exclusion_mass = 0,
    eligibility = "INELIGIBLE",
    empirical_object_type = "NONE",
    bb_draws = 0,
    seed_contract = "NOT_APPLICABLE",
    interval_definition = "NOT_APPLICABLE",
    threshold_event = "NOT_APPLICABLE",
    practical_margin = "NOT_APPLICABLE",
    denominator_warning =
      "minimum pair denominator 0.007795 below frozen regular-region floors",
    claim_id = "E_NO_ELIGIBLE_BINARY_PANEL"
  ),
  artifacts = list(
    list(
      artifact_id = "E11_T1",
      type = "table",
      status = "LOCKED_PROVENANCE_ONLY_EXCLUDED_FROM_PRIMARY_PANEL",
      path =
        "dev/tables/empirical/swmdk-deterministic-context.csv",
      scale_item_ids = list(
        teacher = c("Item1", "Item2", "Item3", "Item4", "Item5", "Item6"),
        classmate =
          c("Item8", "Item9", "Item10", "Item11", "Item13")
      ),
      scoring =
        "installed package values 1-5; documented 0-4 discrepancy retained",
      included_n = 639,
      exclusion_mass = 0,
      empirical_object_type = "deterministic_fixed_scale_reference",
      bb_draws = 0,
      seed_contract = "NOT_APPLICABLE",
      interval_definition = "NOT_APPLICABLE",
      threshold_event = "NOT_APPLICABLE",
      practical_margin = "NOT_APPLICABLE",
      denominator_tie_warning =
        "ordinal denominator not production-crosswalked; 30 classroom clusters",
      claim_id = "E_SWMDK_DETERMINISTIC_CONTEXT_ONLY",
      source_manifest_sha256 = sha(sources[["swmdk_replication"]]),
      artifact_sha256 = sha(sources[["swmdk_table"]])
    )
  ),
  source_files = lapply(names(sources), function(nm) list(
    id = nm,
    path = paper_rel(sources[[nm]]),
    sha256 = sha(sources[[nm]])
  )),
  optional_merge_decision = list(
    path = paper_rel(merge_path),
    sha256 = sha(merge_path),
    paper_A_primary_merge = FALSE
  ),
  manual_numeric_edit_allowed = FALSE,
  change_rule = paste(
    "rerun source analysis, create a new manifest version, and disclose",
    "access to locked Phase 10 results"
  )
)

lock_path <- file.path(dev_manifest_root, "empirical-output-lock.json")
write_json(lock, lock_path, auto_unbox = TRUE, pretty = TRUE)
cat(sprintf(
  "Empirical output lock written: %s\n",
  sha(lock_path)
))
