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

paper_root <- normalizePath(".", mustWork = TRUE)
stopifnot(requireNamespace("jsonlite", quietly = TRUE))
research_root <- file.path(paper_root, "codebase", "research")
integrity <- jsonlite::read_json(
  file.path(
    research_root, "results", "manifest",
    "binary-pilot-output-integrity.json"
  ),
  simplifyVector = TRUE
)
stopifnot(identical(integrity$decision, "PASS"))
source(file.path(research_root, "R", "metrics", "coverage-mc.R"))
source(file.path(research_root, "R", "metrics", "coefficient-metrics.R"))

raw_files <- sort(list.files(
  file.path(research_root, "results", "raw", "binary-pilot"),
  pattern = "[.]csv$",
  full.names = TRUE
))
results <- do.call(rbind, lapply(
  raw_files, utils::read.csv, check.names = FALSE
))
metrics <- all_condition_metrics(results, conf_level = 0.95)
runtime <- do.call(rbind, lapply(
  split(results, results$scenario_id),
  function(data) {
    data.frame(
      scenario_id = data$scenario_id[1L],
      replications = nrow(data),
      median_total_seconds = stats::median(data$total_seconds),
      q90_total_seconds = stats::quantile(
        data$total_seconds, 0.90, names = FALSE, type = 8
      ),
      max_total_seconds = max(data$total_seconds),
      peak_memory_mb = NA_real_,
      memory_metric_status = "UNAVAILABLE_NO_PEAK_PROFILER"
    )
  }
))
derived_dir <- file.path(research_root, "results", "audit")
utils::write.csv(
  metrics,
  file.path(derived_dir, "binary-pilot-condition-metrics.csv"),
  row.names = FALSE
)
utils::write.csv(
  runtime,
  file.path(derived_dir, "binary-pilot-runtime.csv"),
  row.names = FALSE
)
cat(sprintf(
  "COVERAGE_RUNTIME_SUMMARIZED conditions=%d method_rows=%d\n",
  length(unique(results$scenario_id)), nrow(metrics)
))
