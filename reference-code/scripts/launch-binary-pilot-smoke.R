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
  requireNamespace("devtools", quietly = TRUE),
  requireNamespace("yaml", quietly = TRUE),
  requireNamespace("jsonlite", quietly = TRUE),
  requireNamespace("digest", quietly = TRUE)
)
devtools::load_all(file.path(paper_root, "codebase", "bayesmokken"), quiet = TRUE)
source(file.path(paper_root, "codebase", "research", "R", "dgp",
                 "binary-discrete.R"))
source(file.path(paper_root, "codebase", "research", "R", "dgp",
                 "binary-latent.R"))
source(file.path(paper_root, "codebase", "oracles", "truth", "binary-truth.R"))
source(file.path(paper_root, "codebase", "research", "R", "comparators",
                 "mokken-delta.R"))
source(file.path(paper_root, "codebase", "research", "R", "comparators",
                 "nonparametric-bootstrap.R"))
source(file.path(paper_root, "codebase", "research", "R", "comparators",
                 "mael.R"))
source(file.path(paper_root, "codebase", "research", "R", "pipeline",
                 "pilot-targets.R"))

config_dir <- file.path(paper_root, "codebase", "research", "config")
config <- yaml::read_yaml(file.path(config_dir, "binary-pilot.yml"))
seed_map <- utils::read.csv(
  file.path(config_dir, "binary-pilot-seed-map.csv"),
  check.names = FALSE
)
manifest <- jsonlite::read_json(
  file.path(config_dir, "binary-pilot-manifest.json"),
  simplifyVector = TRUE
)
for (name in names(manifest$hashes)) {
  actual <- digest::digest(
    file.path(
      if (name == "binary-scenarios.csv") {
        file.path(paper_root, "codebase", "research", "truth")
      } else {
        config_dir
      },
      name
    ),
    algo = "sha256",
    file = TRUE
  )
  stopifnot(identical(actual, unname(manifest$hashes[[name]])))
}

dispatcher <- file.path(
  paper_root, "codebase", "research", "_targets.R"
)
dispatcher_before <- digest::digest(dispatcher, algo = "sha256", file = TRUE)
stopifnot(
  identical(
    dispatcher_before,
    "280e90cb5d00b1b87af12c551bef005e7ff94cede61ac20285ab2d9e3835b2ea"
  )
)

smoke_config <- config
smoke_config$bb_draws <- 40L
smoke_config$bootstrap_draws <- 40L
smoke_config$bb_batch_size <- 20L
smoke_ids <- c("beta_balanced_below", "beta_numerical_boundary")
results <- lapply(smoke_ids, function(id) {
  specification <- config$scenarios[[match(
    id, vapply(config$scenarios, `[[`, character(1), "id")
  )]]
  seed <- seed_map[
    seed_map$scenario_id == id & seed_map$replication == 1L,
    ,
    drop = FALSE
  ]
  first <- run_pilot_replication(specification, seed, smoke_config)
  second <- run_pilot_replication(specification, seed, smoke_config)
  stable_columns <- setdiff(
    names(first),
    c("posterior_seconds", "delta_seconds", "bootstrap_seconds",
      "total_seconds")
  )
  stopifnot(identical(first[stable_columns], second[stable_columns]))
  first$restart_value_identity <- TRUE
  first
})
result <- do.call(rbind, results)

raw_dir <- file.path(
  paper_root, "codebase", "research", "results", "raw",
  "binary-pilot-smoke"
)
for (i in seq_len(nrow(result))) {
  saveRDS(
    result[i, , drop = FALSE],
    file.path(raw_dir, paste0(result$scenario_id[i], ".rds")),
    version = 3
  )
}
utils::write.csv(
  result,
  file.path(raw_dir, "binary-pilot-smoke.csv"),
  row.names = FALSE
)
dispatcher_after <- digest::digest(dispatcher, algo = "sha256", file = TRUE)
stopifnot(identical(dispatcher_before, dispatcher_after))

smoke_manifest <- list(
  schema_version = "binary-pilot-smoke-v1",
  date = "2026-07-23",
  decision = "PASS",
  scenarios = smoke_ids,
  rows = nrow(result),
  regular_status = result$replication_status[result$scenario_id ==
                                               "beta_balanced_below"],
  boundary_status = result$replication_status[result$scenario_id ==
                                                "beta_numerical_boundary"],
  boundary_failure_serialized = !is.na(
    result$error_class[result$scenario_id == "beta_numerical_boundary"]
  ),
  restart_value_identity = all(result$restart_value_identity),
  dispatcher_sha256 = dispatcher_after,
  frozen_manifest_sha256 = digest::digest(
    file.path(config_dir, "binary-pilot-manifest.json"),
    algo = "sha256", file = TRUE
  ),
  result_sha256 = digest::digest(
    file.path(raw_dir, "binary-pilot-smoke.csv"),
    algo = "sha256", file = TRUE
  )
)
yaml::write_yaml(
  smoke_manifest,
  file.path(
    paper_root, "codebase", "research", "results", "manifest",
    "binary-pilot-smoke.yml"
  )
)
cat(sprintf(
  "SMOKE_PASS regular=%s boundary=%s restart=%s\n",
  smoke_manifest$regular_status,
  smoke_manifest$boundary_status,
  smoke_manifest$restart_value_identity
))
