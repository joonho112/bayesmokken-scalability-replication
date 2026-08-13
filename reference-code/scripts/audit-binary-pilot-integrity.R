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
  requireNamespace("jsonlite", quietly = TRUE),
  requireNamespace("digest", quietly = TRUE)
)
research_root <- file.path(paper_root, "codebase", "research")
launch_path <- file.path(
  research_root, "results", "manifest", "binary-pilot-launch.json"
)
launch <- jsonlite::read_json(launch_path, simplifyVector = FALSE)
stopifnot(
  identical(launch$decision, "TERMINAL"),
  launch$completed_shards == launch$expected_shards
)
seed_map <- utils::read.csv(
  file.path(research_root, "config", "binary-pilot-seed-map.csv"),
  check.names = FALSE
)
jobs <- launch$jobs
raw_dir <- file.path(research_root, "results", "raw", "binary-pilot")

inventory <- vector("list", length(jobs))
all_results <- vector("list", length(jobs))
failures <- list()
failure_index <- 0L
for (i in seq_along(jobs)) {
  job <- jobs[[i]]
  output_path <- file.path(raw_dir, job$output)
  checkpoint_path <- file.path(
    raw_dir, paste0(job$scenario_id, ".checkpoint.json")
  )
  checkpoint <- jsonlite::read_json(checkpoint_path, simplifyVector = TRUE)
  result <- utils::read.csv(output_path, check.names = FALSE)
  expected_seed <- seed_map[
    seed_map$scenario_id == job$scenario_id, , drop = FALSE
  ]
  seed_columns <- c(
    "scenario_id", "replication", "data_seed", "bb_seed", "bootstrap_seed"
  )
  seed_match <- all(vapply(
    seed_columns,
    function(column) {
      identical(
        unname(result[[column]]),
        unname(expected_seed[[column]])
      )
    },
    logical(1)
  ))
  actual_hash <- digest::digest(output_path, algo = "sha256", file = TRUE)
  hash_match <- identical(actual_hash, checkpoint$output_sha256)
  inventory[[i]] <- data.frame(
    job_id = job$job_id,
    scenario_id = job$scenario_id,
    expected_rows = job$expected_rows,
    observed_rows = nrow(result),
    output_exists = file.exists(output_path),
    checkpoint_exists = file.exists(checkpoint_path),
    checkpoint_status = checkpoint$status,
    output_sha256 = actual_hash,
    hash_match = hash_match,
    seed_match = seed_match,
    unique_replications = !anyDuplicated(result$replication),
    stringsAsFactors = FALSE
  )
  all_results[[i]] <- result

  method_fields <- list(
    replication = list(
      status = result$replication_status,
      reason = result$error_class
    ),
    delta = list(
      status = result$delta_status,
      reason = result$delta_reason
    ),
    bootstrap = list(
      status = result$bootstrap_status,
      reason = result$bootstrap_reason
    ),
    mael = list(
      status = result$mael_status,
      reason = result$mael_reason
    )
  )
  for (method in names(method_fields)) {
    field <- method_fields[[method]]
    failed <- is.na(field$status) | field$status != "OK"
    if (any(failed)) {
      failure_index <- failure_index + 1L
      failures[[failure_index]] <- data.frame(
        scenario_id = result$scenario_id[failed],
        replication = result$replication[failed],
        method = method,
        status = field$status[failed],
        reason = field$reason[failed],
        data_seed = result$data_seed[failed],
        bb_seed = result$bb_seed[failed],
        bootstrap_seed = result$bootstrap_seed[failed],
        stringsAsFactors = FALSE
      )
    }
  }
}
inventory <- do.call(rbind, inventory)
all_results <- do.call(rbind, all_results)
failures <- if (length(failures)) {
  do.call(rbind, failures)
} else {
  data.frame(
    scenario_id = character(), replication = integer(),
    method = character(), status = character(), reason = character(),
    data_seed = integer(), bb_seed = integer(), bootstrap_seed = integer()
  )
}

audit_dir <- file.path(research_root, "results", "audit")
inventory_path <- file.path(
  audit_dir, "binary-pilot-output-inventory.csv"
)
failures_path <- file.path(audit_dir, "binary-pilot-failures.csv")
utils::write.csv(inventory, inventory_path, row.names = FALSE)
utils::write.csv(failures, failures_path, row.names = FALSE)

integrity_pass <- all(
  inventory$observed_rows == inventory$expected_rows,
  inventory$output_exists,
  inventory$checkpoint_exists,
  inventory$checkpoint_status == "COMPLETED",
  inventory$hash_match,
  inventory$seed_match,
  inventory$unique_replications,
  nrow(all_results) == launch$expected_rows,
  !anyDuplicated(all_results[, c("scenario_id", "replication")])
)
method_counts <- as.data.frame(table(
  method = rep(
    c("replication", "delta", "bootstrap", "mael"),
    each = nrow(all_results)
  ),
  status = c(
    all_results$replication_status,
    all_results$delta_status,
    all_results$bootstrap_status,
    all_results$mael_status
  ),
  useNA = "ifany"
))
manifest <- list(
  schema_version = "binary-pilot-output-integrity-v1",
  date = "2026-07-23",
  decision = if (integrity_pass) "PASS" else "REPAIR",
  expected_shards = launch$expected_shards,
  observed_shards = nrow(inventory),
  expected_rows = launch$expected_rows,
  observed_rows = nrow(all_results),
  unique_scenario_replications =
    !anyDuplicated(all_results[, c("scenario_id", "replication")]),
  seed_map_match = all(inventory$seed_match),
  output_hash_match = all(inventory$hash_match),
  failure_inventory_rows = nrow(failures),
  method_status_counts = method_counts,
  inventory_sha256 = digest::digest(
    inventory_path, algo = "sha256", file = TRUE
  ),
  failures_sha256 = digest::digest(
    failures_path, algo = "sha256", file = TRUE
  ),
  frozen_manifest_sha256 = launch$frozen_manifest_sha256
)
manifest_path <- file.path(
  research_root, "results", "manifest",
  "binary-pilot-output-integrity.json"
)
jsonlite::write_json(
  manifest, manifest_path,
  auto_unbox = TRUE, pretty = TRUE
)
cat(sprintf(
  "INTEGRITY_%s shards=%d rows=%d failures=%d\n",
  manifest$decision, nrow(inventory), nrow(all_results), nrow(failures)
))
