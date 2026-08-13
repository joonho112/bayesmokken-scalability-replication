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

hash_file <- function(path) digest::digest(
  file = path, algo = "sha256", serialize = FALSE
)
plan <- read.csv(
  "config/primary-shard-plan-v1.csv",
  stringsAsFactors = FALSE
)
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
pilot_seed <- read.csv(
  "config/binary-pilot-seed-map.csv",
  stringsAsFactors = FALSE
)
protocol_hash <- hash_file(
  "results/manifest/primary-protocol-v1.json"
)
launch_regular <- jsonlite::read_json(
  "results/manifest/binary-regular-launch.json",
  simplifyVector = FALSE
)
launch_stress <- jsonlite::read_json(
  "results/manifest/binary-stress-launch.json",
  simplifyVector = FALSE
)
stopifnot(
  identical(
    launch_regular$protocol_and_input_hashes$protocol_manifest,
    protocol_hash
  ),
  identical(
    launch_stress$protocol_and_input_hashes$protocol_manifest,
    protocol_hash
  )
)

worker_terminal <- list.files(
  "results/job-logs/binary-primary-v1",
  pattern = "worker-[0-9]+-terminal[.]json$",
  recursive = TRUE,
  full.names = TRUE
)
if (length(worker_terminal) != 8L) {
  stop(
    "Expected 8 terminal worker receipts, observed ",
    length(worker_terminal), call. = FALSE
  )
}
worker_state <- vapply(worker_terminal, function(path) {
  jsonlite::read_json(path, simplifyVector = TRUE)$state
}, character(1))
if (any(worker_state != "TERMINAL_SUCCESS")) {
  stop(
    "At least one worker has an infrastructure failure: ",
    paste(worker_terminal[worker_state != "TERMINAL_SUCCESS"],
          collapse = ", "),
    call. = FALSE
  )
}

inventory <- lapply(seq_len(nrow(plan)), function(row) {
  shard <- plan[row, ]
  role_dir <- if (shard$role == "core") "regular" else "stress"
  scale_path <- file.path(
    "results", "raw", "binary-primary-v1", role_dir,
    paste0(shard$shard_id, "-scale.csv")
  )
  granular_path <- file.path(
    "results", "raw", "binary-primary-v1", role_dir,
    paste0(shard$shard_id, "-granular.csv")
  )
  log_path <- file.path(
    "results", "job-logs", "binary-primary-v1", role_dir,
    "shards", paste0(shard$shard_id, ".json")
  )
  present <- file.exists(scale_path) &&
    file.exists(granular_path) && file.exists(log_path)
  observed_rows <- if (file.exists(scale_path)) {
    nrow(read.csv(scale_path))
  } else {
    NA_integer_
  }
  terminal <- if (file.exists(log_path)) {
    jsonlite::read_json(log_path, simplifyVector = FALSE)
  } else {
    NULL
  }
  hash_match <- !is.null(terminal) &&
    identical(hash_file(scale_path), terminal$output$scale_sha256) &&
    identical(
      hash_file(granular_path), terminal$output$granular_sha256
    )
  data.frame(
    shard_id = shard$shard_id,
    role = shard$role,
    worker_id = shard$worker_id,
    condition_id = shard$condition_id,
    replication_start = shard$replication_start,
    replication_end = shard$replication_end,
    expected_rows = shard$expected_rows,
    observed_rows = observed_rows,
    files_present = present,
    terminal_state = if (is.null(terminal)) {
      NA_character_
    } else {
      terminal$state
    },
    hash_match = hash_match,
    scale_path = scale_path,
    granular_path = granular_path,
    shard_log_path = log_path,
    stringsAsFactors = FALSE
  )
})
inventory <- do.call(rbind, inventory)
inventory_pass <- with(
  inventory,
  all(files_present) &&
    all(terminal_state == "TERMINAL_SUCCESS") &&
    all(hash_match) &&
    all(expected_rows == observed_rows)
)
if (!inventory_pass) {
  stop("Shard inventory failed completeness or hash checks",
       call. = FALSE)
}

scale <- do.call(rbind, lapply(
  inventory$scale_path, read.csv, stringsAsFactors = FALSE
))
granular <- do.call(rbind, lapply(
  inventory$granular_path, read.csv, stringsAsFactors = FALSE
))
scale <- scale[order(scale$condition_id, scale$replication), ]
seed <- seed[order(seed$condition_id, seed$replication), ]
stopifnot(
  nrow(scale) == 15500L,
  !anyDuplicated(paste(scale$condition_id, scale$replication)),
  identical(scale$condition_id, seed$condition_id),
  identical(scale$replication, seed$replication),
  identical(as.integer(scale$data_seed), seed$data_seed),
  identical(as.integer(scale$bb_seed), seed$bb_seed),
  identical(
    as.integer(scale$bootstrap_seed), seed$bootstrap_seed
  ),
  all(scale$protocol_manifest_sha256 == protocol_hash)
)

primary_values <- unlist(scale[c(
  "data_seed", "bb_seed", "bootstrap_seed"
)], use.names = FALSE)
pilot_values <- unlist(pilot_seed[c(
  "data_seed", "bb_seed", "bootstrap_seed"
)], use.names = FALSE)
collision <- data.frame(
  audit = c(
    "primary_internal_unique",
    "pilot_primary_overlap",
    "primary_seed_rows",
    "primary_method_streams"
  ),
  observed = c(
    length(unique(primary_values)),
    sum(primary_values %in% pilot_values),
    nrow(scale),
    length(primary_values)
  ),
  expected = c(46500, 0, 15500, 46500),
  pass = c(
    length(unique(primary_values)) == 46500,
    sum(primary_values %in% pilot_values) == 0,
    nrow(scale) == 15500,
    length(primary_values) == 46500
  ),
  stringsAsFactors = FALSE
)
stopifnot(all(collision$pass))

failure <- scale[
  scale$replication_status != "OK" |
    scale$delta_status != "OK" |
    scale$bootstrap_status != "OK",
]
dir.create(
  "results/audit/binary-primary-v1",
  recursive = TRUE, showWarnings = FALSE
)
write.csv(
  inventory,
  "results/audit/binary-output-inventory.csv",
  row.names = FALSE
)
write.csv(
  failure,
  "results/audit/binary-failures.csv",
  row.names = FALSE
)
write.csv(
  collision,
  "results/audit/binary-seed-collision-audit.csv",
  row.names = FALSE
)
saveRDS(
  scale,
  "results/audit/binary-primary-v1/all-scale.rds",
  version = 3
)
saveRDS(
  granular,
  "results/audit/binary-primary-v1/all-granular.rds",
  version = 3
)

manifest <- list(
  schema_version = "binary-primary-output-audit-v1",
  audit_status = "PASS",
  lane_terminal_state = if (nrow(failure)) {
    "TERMINAL_WITH_FAILURES"
  } else {
    "TERMINAL_SUCCESS"
  },
  terminal_workers = length(worker_terminal),
  terminal_worker_states = as.list(table(worker_state)),
  expected_shards = nrow(plan),
  observed_complete_shards = sum(inventory$files_present),
  expected_rows = 15500L,
  observed_rows = nrow(scale),
  granular_rows = nrow(granular),
  scientific_non_OK_rows = sum(scale$replication_status != "OK"),
  delta_non_OK_rows = sum(scale$delta_status != "OK"),
  bootstrap_non_OK_rows = sum(scale$bootstrap_status != "OK"),
  primary_internal_seed_collisions =
    length(primary_values) - length(unique(primary_values)),
  pilot_primary_seed_collisions =
    sum(primary_values %in% pilot_values),
  protocol_manifest_sha256 = protocol_hash,
  files = list(
    inventory = hash_file(
      "results/audit/binary-output-inventory.csv"
    ),
    failures = hash_file(
      "results/audit/binary-failures.csv"
    ),
    seed_collision = hash_file(
      "results/audit/binary-seed-collision-audit.csv"
    ),
    all_scale_rds = hash_file(
      "results/audit/binary-primary-v1/all-scale.rds"
    ),
    all_granular_rds = hash_file(
      "results/audit/binary-primary-v1/all-granular.rds"
    )
  )
)
jsonlite::write_json(
  manifest,
  "results/manifest/binary-output-audit.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
cat(
  "PASS: audited ", nrow(inventory), " shards, ",
  nrow(scale), " rows, ", nrow(granular),
  " granular rows; scientific non-OK=", 
  manifest$scientific_non_OK_rows, "\n", sep = ""
)
