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
stopifnot(
  requireNamespace("yaml", quietly = TRUE),
  requireNamespace("jsonlite", quietly = TRUE),
  requireNamespace("digest", quietly = TRUE)
)
research_root <- file.path(paper_root, "codebase", "research")
source(file.path(
  research_root, "R", "metrics", "probability-calibration.R"
))
mixture_path <- file.path(
  research_root, "config", "binary-pilot-mixture-v1.yml"
)
rubric_path <- file.path(
  research_root, "config", "binary-pilot-rubric-v1.yml"
)
mixture <- yaml::read_yaml(mixture_path)
rubric <- yaml::read_yaml(rubric_path)
freeze <- jsonlite::read_json(
  file.path(research_root, "config", "binary-pilot-manifest.json"),
  simplifyVector = TRUE
)
stopifnot(
  identical(
    digest::digest(mixture_path, algo = "sha256", file = TRUE),
    unname(freeze$hashes[["binary-pilot-mixture-v1.yml"]])
  ),
  identical(
    digest::digest(rubric_path, algo = "sha256", file = TRUE),
    unname(freeze$hashes[["binary-pilot-rubric-v1.yml"]])
  )
)
integrity_path <- file.path(
  research_root, "results", "manifest",
  "binary-pilot-output-integrity.json"
)
integrity <- jsonlite::read_json(integrity_path, simplifyVector = TRUE)
stopifnot(identical(integrity$decision, "PASS"))

raw_files <- sort(list.files(
  file.path(research_root, "results", "raw", "binary-pilot"),
  pattern = "[.]csv$",
  full.names = TRUE
))
all_results <- do.call(rbind, lapply(
  raw_files, utils::read.csv, check.names = FALSE
))
included_ids <- vapply(
  mixture$included_scenarios, `[[`, character(1), "id"
)
data <- all_results[
  all_results$scenario_id %in% included_ids, ,
  drop = FALSE
]
declared_events <- stats::setNames(
  vapply(mixture$included_scenarios, `[[`, numeric(1), "truth_event"),
  included_ids
)
stopifnot(all(
  data$truth_event == declared_events[data$scenario_id]
))

point <- probability_calibration_metrics(data, mixture)
bootstrap <- bootstrap_calibration_metrics(
  data,
  mixture,
  replications = mixture$uncertainty$bootstrap_replications,
  seed = mixture$uncertainty$bootstrap_seed
)
intervals <- apply(
  bootstrap, 2L,
  stats::quantile,
  probs = c(0.025, 0.975),
  na.rm = TRUE,
  names = FALSE,
  type = 8
)
metrics <- point$metrics
for (name in colnames(bootstrap)) {
  metrics[[paste0(name, "_lower")]] <- intervals[1L, name]
  metrics[[paste0(name, "_upper")]] <- intervals[2L, name]
}
audit_dir <- file.path(research_root, "results", "audit")
metrics_path <- file.path(
  audit_dir, "binary-pilot-calibration-metrics.csv"
)
reliability_path <- file.path(
  audit_dir, "binary-pilot-reliability.csv"
)
utils::write.csv(metrics, metrics_path, row.names = FALSE)
utils::write.csv(point$reliability, reliability_path, row.names = FALSE)

hash_manifest <- list(
  schema_version = "binary-pilot-calibration-input-hash-v1",
  date = "2026-07-23",
  mixture_sha256 = digest::digest(
    mixture_path, algo = "sha256", file = TRUE
  ),
  rubric_sha256 = digest::digest(
    rubric_path, algo = "sha256", file = TRUE
  ),
  integrity_manifest_sha256 = digest::digest(
    integrity_path, algo = "sha256", file = TRUE
  ),
  raw_shards = as.list(stats::setNames(
    vapply(raw_files, digest::digest, character(1),
           algo = "sha256", file = TRUE),
    basename(raw_files)
  )),
  metrics_sha256 = digest::digest(
    metrics_path, algo = "sha256", file = TRUE
  ),
  reliability_sha256 = digest::digest(
    reliability_path, algo = "sha256", file = TRUE
  ),
  defined_fraction = metrics$defined_fraction,
  conditional_on_defined_probabilities = TRUE
)
yaml::write_yaml(
  hash_manifest,
  file.path(
    research_root, "results", "manifest",
    "binary-pilot-calibration-input-hash.yml"
  )
)
cat(sprintf(
  "CALIBRATION_SUMMARIZED brier=%.4f ece=%.4f defined=%.3f\n",
  metrics$brier, metrics$ece, metrics$defined_fraction
))
