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

protocol_hash <- digest::digest(
  file = "results/manifest/primary-protocol-v1.json",
  algo = "sha256", serialize = FALSE
)
expected_protocol_hash <-
  "cb6b31deb93caff685713e379d914d6db9c9b747a9a0509c407e927c750e86c4"
stopifnot(identical(protocol_hash, expected_protocol_hash))
smoke <- jsonlite::read_json(
  "results/manifest/binary-primary-smoke-v1.1.json",
  simplifyVector = TRUE
)
stopifnot(
  smoke$status == "PASS",
  smoke$all_comparator_statuses_typed,
  smoke$validation_prefix_all_identical
)

result_roots <- c(
  "results/raw/binary-primary-v1.1",
  "results/checkpoints/binary-primary-v1.1",
  "results/job-logs/binary-primary-v1.1",
  "results/audit/binary-primary-v1.1"
)
prelaunch_empty_root_recovery <- FALSE
if (any(file.exists(result_roots))) {
  existing_files <- unlist(lapply(
    result_roots[file.exists(result_roots)],
    list.files,
    recursive = TRUE,
    all.files = TRUE,
    full.names = TRUE,
    include.dirs = FALSE
  ), use.names = FALSE)
  if (length(existing_files)) {
    stop("Primary result root contains files before launch receipt",
         call. = FALSE)
  }
  prelaunch_empty_root_recovery <- TRUE
}

condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
shards <- list()
shard_index <- 0L
for (row in seq_len(nrow(condition))) {
  starts <- seq.int(
    1L, condition$replications[row],
    by = 100L
  )
  for (start in starts) {
    shard_index <- shard_index + 1L
    role <- condition$role[row]
    role_index <- if (role == "core") {
      sum(vapply(shards, function(x) x$role == "core", logical(1))) + 1L
    } else {
      sum(vapply(shards, function(x) x$role == "stress", logical(1))) + 1L
    }
    workers <- if (role == "core") 6L else 2L
    shards[[shard_index]] <- data.frame(
      shard_id = sprintf(
        "%s-%03d",
        if (role == "core") "regular" else "stress",
        role_index
      ),
      role = role,
      worker_id = (role_index - 1L) %% workers + 1L,
      condition_id = condition$condition_id[row],
      replication_start = start,
      replication_end = min(
        start + 99L, condition$replications[row]
      ),
      expected_rows = min(
        start + 99L, condition$replications[row]
      ) - start + 1L,
      stringsAsFactors = FALSE
    )
  }
}
shard_plan <- do.call(rbind, shards)
stopifnot(
  nrow(shard_plan) == 155L,
  sum(shard_plan$expected_rows) == 15500L,
  sum(shard_plan$role == "core") == 120L,
  sum(shard_plan$role == "stress") == 35L
)
write.csv(
  shard_plan,
  "config/primary-shard-plan-v1.1.csv",
  row.names = FALSE
)

for (path in c(
  result_roots,
  "results/raw/binary-primary-v1.1/regular",
  "results/raw/binary-primary-v1.1/stress",
  "results/checkpoints/binary-primary-v1.1/regular",
  "results/checkpoints/binary-primary-v1.1/stress",
  "results/job-logs/binary-primary-v1.1/regular/shards",
  "results/job-logs/binary-primary-v1.1/stress/shards",
  "results/job-logs/binary-primary-v1.1/regular/workers",
  "results/job-logs/binary-primary-v1.1/stress/workers"
)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

hash <- function(path) digest::digest(
  file = path, algo = "sha256", serialize = FALSE
)
code_files <- c(
  bb_respondent = "../bayesmokken/R/bb-respondent.R",
  primary_bootstrap = "R/primary/primary-bootstrap.R",
  primary_engine = "R/primary/primary-engine-v1.1.R",
  primary_shard = "R/primary/primary-shard-v1.1.R",
  worker_runner = "scripts/run-primary-worker-v1.1.R",
  prepare_launcher = "scripts/prepare-primary-launch-v1.1.R"
)
code_hashes <- as.list(vapply(code_files, hash, character(1)))
input_hashes <- list(
  protocol_manifest = protocol_hash,
  primary_config = hash("config/primary-simulation-v1.yml"),
  condition_table = hash(
    "config/primary-condition-table-binary-v1.csv"
  ),
  seed_map = hash("config/primary-seed-map-binary-v1.csv"),
  shard_plan = hash("config/primary-shard-plan-v1.1.csv"),
  smoke_manifest = hash(
    "results/manifest/binary-primary-smoke-v1.1.json"
  )
)
freeze_time <- format(
  Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
)

manifest_for_role <- function(role) {
  plan <- shard_plan[shard_plan$role == role, ]
  role_name <- if (role == "core") "regular" else "stress"
  list(
    schema_version = paste0(
      "binary-", role_name, "-launch-v1.1"
    ),
    state = "LAUNCHED",
    launch_time_utc = freeze_time,
    logical_job_ids = sprintf(
      "binary-%s-worker-%02d",
      role_name, sort(unique(plan$worker_id))
    ),
    os_pids = "recorded_in_worker_start_logs",
    role = role,
    seed_namespace = "paperA-primary-v1.1",
    expected_shards = nrow(plan),
    expected_rows = sum(plan$expected_rows),
    expected_shard_ids = plan$shard_id,
    protocol_and_input_hashes = input_hashes,
    execution_code_hashes = code_hashes,
    scientific_results_inspected_at_launch = FALSE,
    retry_policy = "same-seed infrastructure error only"
  )
}
jsonlite::write_json(
  manifest_for_role("core"),
  "results/manifest/binary-regular-launch-v1.1.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
jsonlite::write_json(
  manifest_for_role("stress"),
  "results/manifest/binary-stress-launch-v1.1.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
receipt <- list(
  schema_version = "paperA-primary-launch-receipt-v1.1",
  state = "LAUNCHED",
  receipt_written_before_first_DGP = TRUE,
  launch_time_utc = freeze_time,
  protocol_hash = protocol_hash,
  shard_plan_hash = input_hashes$shard_plan,
  regular_manifest_hash = hash(
    "results/manifest/binary-regular-launch-v1.1.json"
  ),
  stress_manifest_hash = hash(
    "results/manifest/binary-stress-launch-v1.1.json"
  ),
  expected_shards = nrow(shard_plan),
  expected_rows = sum(shard_plan$expected_rows),
  code_hashes = code_hashes,
  result_roots_created_after_receipt_validation = TRUE,
  prelaunch_empty_root_recovery = prelaunch_empty_root_recovery,
  prelaunch_recovery_reason = if (prelaunch_empty_root_recovery) {
    "initial prepare stopped before receipt due R logical literal typo; roots contained zero files and no DGP ran"
  } else {
    NA_character_
  },
  primary_results_read = FALSE
)
jsonlite::write_json(
  receipt,
  "results/manifest/primary-launch-receipt-v1.1.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
cat(
  "LAUNCHED receipt prepared before DGP: shards=", nrow(shard_plan),
  " rows=", sum(shard_plan$expected_rows), "\n", sep = ""
)
