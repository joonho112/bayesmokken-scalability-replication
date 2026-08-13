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
config_path <- file.path(config_dir, "binary-pilot.yml")
seed_path <- file.path(config_dir, "binary-pilot-seed-map.csv")
manifest_path <- file.path(config_dir, "binary-pilot-manifest.json")
config <- yaml::read_yaml(config_path)
seed_map <- utils::read.csv(seed_path, check.names = FALSE)
freeze_manifest <- jsonlite::read_json(manifest_path, simplifyVector = TRUE)
stopifnot(
  nrow(seed_map) == freeze_manifest$expected_replications,
  !anyDuplicated(seed_map[, c("scenario_id", "replication")]),
  !anyDuplicated(seed_map$data_seed),
  !anyDuplicated(seed_map$bb_seed),
  !anyDuplicated(seed_map$bootstrap_seed)
)

for (name in names(freeze_manifest$hashes)) {
  directory <- if (name == "binary-scenarios.csv") {
    file.path(paper_root, "codebase", "research", "truth")
  } else {
    config_dir
  }
  actual <- digest::digest(
    file.path(directory, name), algo = "sha256", file = TRUE
  )
  stopifnot(identical(actual, unname(freeze_manifest$hashes[[name]])))
}

raw_dir <- file.path(
  paper_root, "codebase", "research", "results", "raw", "binary-pilot"
)
log_dir <- file.path(
  paper_root, "codebase", "research", "results", "job-logs",
  "binary-pilot"
)
launch_manifest_path <- file.path(
  paper_root, "codebase", "research", "results", "manifest",
  "binary-pilot-launch.json"
)
jobs <- lapply(seq_along(config$scenarios), function(i) {
  id <- config$scenarios[[i]]$id
  list(
    job_id = sprintf("local-pilot-%02d-%s", i, id),
    scenario_id = id,
    expected_rows = config$replications_per_scenario,
    output = paste0(id, ".csv"),
    status = "LAUNCHED"
  )
})
launch_manifest <- list(
  schema_version = "binary-pilot-launch-v1",
  date = "2026-07-23",
  decision = "LAUNCHED",
  frozen_manifest_sha256 = digest::digest(
    manifest_path, algo = "sha256", file = TRUE
  ),
  expected_shards = length(jobs),
  expected_rows = nrow(seed_map),
  jobs = jobs
)
jsonlite::write_json(
  launch_manifest, launch_manifest_path,
  auto_unbox = TRUE, pretty = TRUE
)
cat(sprintf("PILOT_LAUNCHED shards=%d rows=%d\n",
            length(jobs), nrow(seed_map)))

for (i in seq_along(config$scenarios)) {
  specification <- config$scenarios[[i]]
  id <- specification$id
  output_path <- file.path(raw_dir, paste0(id, ".csv"))
  checkpoint_path <- file.path(raw_dir, paste0(id, ".checkpoint.json"))
  if (file.exists(output_path) && file.exists(checkpoint_path)) {
    checkpoint <- jsonlite::read_json(checkpoint_path, simplifyVector = TRUE)
    if (identical(checkpoint$status, "COMPLETED") &&
        checkpoint$rows == config$replications_per_scenario &&
        identical(checkpoint$frozen_manifest_sha256,
                  launch_manifest$frozen_manifest_sha256)) {
      jobs[[i]]$status <- "REUSED_CHECKPOINT"
      cat(sprintf("SHARD_REUSED %s\n", id))
      next
    }
  }
  seeds <- seed_map[seed_map$scenario_id == id, , drop = FALSE]
  started <- Sys.time()
  rows <- lapply(seq_len(nrow(seeds)), function(r) {
    run_pilot_replication(
      specification,
      seeds[r, , drop = FALSE],
      config
    )
  })
  result <- do.call(rbind, rows)
  stopifnot(
    nrow(result) == config$replications_per_scenario,
    identical(result$replication, seq_len(config$replications_per_scenario))
  )
  utils::write.csv(result, output_path, row.names = FALSE)
  checkpoint <- list(
    schema_version = "binary-pilot-shard-v1",
    status = "COMPLETED",
    job_id = jobs[[i]]$job_id,
    scenario_id = id,
    rows = nrow(result),
    started = format(started, "%Y-%m-%dT%H:%M:%S%z"),
    completed = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    frozen_manifest_sha256 = launch_manifest$frozen_manifest_sha256,
    output_sha256 = digest::digest(
      output_path, algo = "sha256", file = TRUE
    )
  )
  jsonlite::write_json(
    checkpoint, checkpoint_path,
    auto_unbox = TRUE, pretty = TRUE
  )
  jsonlite::write_json(
    checkpoint,
    file.path(log_dir, paste0(jobs[[i]]$job_id, ".json")),
    auto_unbox = TRUE, pretty = TRUE
  )
  jobs[[i]]$status <- "COMPLETED"
  jobs[[i]]$output_sha256 <- checkpoint$output_sha256
  cat(sprintf(
    "SHARD_COMPLETED %s rows=%d elapsed=%.1fs\n",
    id, nrow(result), as.numeric(difftime(Sys.time(), started, units = "secs"))
  ))
}

launch_manifest$jobs <- jobs
launch_manifest$decision <- "TERMINAL"
launch_manifest$completed_shards <- sum(vapply(
  jobs,
  function(x) x$status %in% c("COMPLETED", "REUSED_CHECKPOINT"),
  logical(1)
))
jsonlite::write_json(
  launch_manifest, launch_manifest_path,
  auto_unbox = TRUE, pretty = TRUE
)
cat(sprintf(
  "PILOT_TERMINAL completed_shards=%d\n",
  launch_manifest$completed_shards
))
