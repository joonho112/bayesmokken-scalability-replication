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
source(file.path(paper_root, "codebase", "research", "R", "dgp",
                 "binary-discrete.R"))
source(file.path(paper_root, "codebase", "research", "R", "dgp",
                 "binary-latent.R"))
source(file.path(paper_root, "codebase", "oracles", "truth", "binary-truth.R"))

config_path <- file.path(
  paper_root, "codebase", "research", "config", "binary-pilot.yml"
)
mixture_path <- file.path(
  paper_root, "codebase", "research", "config",
  "binary-pilot-mixture-v1.yml"
)
rubric_path <- file.path(
  paper_root, "codebase", "research", "config",
  "binary-pilot-rubric-v1.yml"
)
config <- yaml::read_yaml(config_path)

make_scenario <- function(specification) {
  if (specification$family == "beta_binomial") {
    beta_binomial_joint(
      specification$id,
      specification$j,
      specification$marginal,
      specification$pair_h
    )
  } else if (specification$family == "normal_logistic_monotone") {
    latent_monotone_joint(
      specification$id,
      unlist(specification$intercept),
      unlist(specification$slope),
      specification$integration_bound,
      specification$integration_rel_tol
    )
  } else {
    stop("Unknown scenario family: ", specification$family)
  }
}

truth_rows <- lapply(config$scenarios, function(specification) {
  scenario <- make_scenario(specification)
  truth <- truth_binary_h(scenario$patterns, scenario$probability)
  expected_event <- specification$threshold_relation == "above"
  if (grepl("equal", specification$threshold_relation, fixed = TRUE)) {
    stopifnot(abs(truth$scale$H - config$threshold) < 1e-10)
  }
  data.frame(
    scenario_id = specification$id,
    family = specification$family,
    n = specification$n,
    j = specification$j,
    boundary_class = specification$boundary_class,
    threshold_relation = specification$threshold_relation,
    truth_H = truth$scale$H,
    truth_event = as.integer(expected_event),
    minimum_marginal = min(truth$marginal),
    maximum_marginal = max(truth$marginal),
    minimum_pair_denominator = min(truth$pair$denominator),
    probability_sum_error = abs(sum(scenario$probability) - 1),
    joint_hash = digest::digest(
      list(
        patterns = scenario$patterns,
        probability = scenario$probability
      ),
      algo = "sha256"
    )
  )
})
truth_table <- do.call(rbind, truth_rows)
utils::write.csv(
  truth_table,
  file.path(
    paper_root, "codebase", "research", "truth", "binary-scenarios.csv"
  ),
  row.names = FALSE
)

seed_rows <- do.call(rbind, lapply(seq_along(config$scenarios), function(s) {
  specification <- config$scenarios[[s]]
  data.frame(
    scenario_id = specification$id,
    replication = seq_len(config$replications_per_scenario),
    data_seed = 700000L + s * 1000L +
      seq_len(config$replications_per_scenario),
    bb_seed = 800000L + s * 1000L +
      seq_len(config$replications_per_scenario),
    bootstrap_seed = 900000L + s * 1000L +
      seq_len(config$replications_per_scenario)
  )
}))
utils::write.csv(
  seed_rows,
  file.path(
    paper_root, "codebase", "research", "config",
    "binary-pilot-seed-map.csv"
  ),
  row.names = FALSE
)

paths_to_freeze <- c(
  config_path,
  mixture_path,
  rubric_path,
  file.path(
    paper_root, "codebase", "research", "config",
    "comparator-support.yml"
  ),
  file.path(
    paper_root, "codebase", "research", "truth", "binary-scenarios.csv"
  ),
  file.path(
    paper_root, "codebase", "research", "config",
    "binary-pilot-seed-map.csv"
  )
)
hashes <- stats::setNames(
  vapply(paths_to_freeze, digest::digest, character(1),
         algo = "sha256", file = TRUE),
  basename(paths_to_freeze)
)
manifest <- list(
  schema_version = "binary-pilot-manifest-v1",
  frozen_date = "2026-07-23",
  status = "FROZEN_BEFORE_RESULTS",
  expected_scenarios = length(config$scenarios),
  expected_replications = nrow(seed_rows),
  hashes = as.list(hashes),
  source_hashes = list(
    binary_discrete = digest::digest(
      file.path(paper_root, "codebase", "research", "R", "dgp",
                "binary-discrete.R"),
      algo = "sha256", file = TRUE
    ),
    binary_latent = digest::digest(
      file.path(paper_root, "codebase", "research", "R", "dgp",
                "binary-latent.R"),
      algo = "sha256", file = TRUE
    ),
    independent_truth = digest::digest(
      file.path(paper_root, "codebase", "oracles", "truth",
                "binary-truth.R"),
      algo = "sha256", file = TRUE
    )
  )
)
manifest_path <- file.path(
  paper_root, "codebase", "research", "config",
  "binary-pilot-manifest.json"
)
jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE)

manifest_hash <- digest::digest(manifest_path, algo = "sha256", file = TRUE)
freeze_lines <- c(
  sprintf("%s  %s", unname(hashes), names(hashes)),
  sprintf("%s  %s", manifest_hash, basename(manifest_path))
)
writeLines(
  freeze_lines,
  file.path(
    paper_root, "codebase", "research", "config",
    "binary-pilot-freeze-v1.sha256"
  )
)

cat(sprintf(
  "FROZEN scenarios=%d replications=%d manifest_sha256=%s\n",
  nrow(truth_table), nrow(seed_rows), manifest_hash
))
