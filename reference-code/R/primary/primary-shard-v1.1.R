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

primary_atomic_save_rds <- function(object, path) {
  temp <- paste0(path, ".tmp-", Sys.getpid())
  saveRDS(object, temp, version = 3)
  if (!file.rename(temp, path)) {
    stop("Could not atomically publish checkpoint: ", path, call. = FALSE)
  }
  invisible(path)
}

primary_atomic_write_csv <- function(object, path) {
  temp <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(object, temp, row.names = FALSE, na = "")
  if (!file.rename(temp, path)) {
    stop("Could not atomically publish CSV: ", path, call. = FALSE)
  }
  invisible(path)
}

primary_write_json <- function(object, path) {
  temp <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    object, temp, pretty = TRUE, auto_unbox = TRUE, digits = NA,
    null = "null", na = "null"
  )
  if (!file.rename(temp, path)) {
    stop("Could not atomically publish JSON: ", path, call. = FALSE)
  }
  invisible(path)
}

primary_run_shard <- function(shard, condition_table, seed_map, config,
                              protocol_hash) {
  role_dir <- if (shard$role == "core") "regular" else "stress"
  raw_dir <- file.path(
    "results", "raw", "binary-primary-v1.1", role_dir
  )
  checkpoint_dir <- file.path(
    "results", "checkpoints", "binary-primary-v1.1", role_dir
  )
  shard_log_dir <- file.path(
    "results", "job-logs", "binary-primary-v1.1", role_dir, "shards"
  )
  scale_path <- file.path(
    raw_dir, paste0(shard$shard_id, "-scale.csv")
  )
  granular_path <- file.path(
    raw_dir, paste0(shard$shard_id, "-granular.csv")
  )
  checkpoint_path <- file.path(
    checkpoint_dir, paste0(shard$shard_id, ".rds")
  )
  shard_log_path <- file.path(
    shard_log_dir, paste0(shard$shard_id, ".json")
  )
  if (file.exists(scale_path) || file.exists(granular_path)) {
    stop(
      "Refusing to overwrite a completed shard: ", shard$shard_id,
      call. = FALSE
    )
  }

  condition <- condition_table[
    condition_table$condition_id == shard$condition_id,
    , drop = FALSE
  ]
  seed <- seed_map[
    seed_map$condition_id == shard$condition_id &
      seed_map$replication >= shard$replication_start &
      seed_map$replication <= shard$replication_end,
    , drop = FALSE
  ]
  stopifnot(
    nrow(condition) == 1L,
    nrow(seed) == shard$expected_rows,
    identical(seed$replication, seq.int(
      shard$replication_start, shard$replication_end
    ))
  )
  scenario_truth <- primary_make_scenario_truth(condition)
  control <- primary_control_from_config(config)

  state <- if (file.exists(checkpoint_path)) {
    readRDS(checkpoint_path)
  } else {
    list(
      next_index = 1L,
      scale = list(),
      granular = list(),
      resumed_from_checkpoint = FALSE
    )
  }
  if (state$next_index > 1L) {
    state$resumed_from_checkpoint <- TRUE
  }
  start_time <- Sys.time()

  if (state$next_index <= nrow(seed)) {
    for (index in seq.int(state$next_index, nrow(seed))) {
      result <- primary_run_replication(
        condition,
        seed[index, , drop = FALSE],
        scenario_truth,
        control,
        protocol_manifest_sha256 = protocol_hash,
        bootstrap_oracle_checks = if (index == 1L) 1L else 0L
      )
      state$scale[[index]] <- result$scale
      state$granular[[index]] <- result$granular
      state$next_index <- index + 1L
      if (index %% as.integer(config$sharding$checkpoint_every) == 0L ||
          index == nrow(seed)) {
        primary_atomic_save_rds(state, checkpoint_path)
      }
    }
  }
  scale <- do.call(rbind, state$scale)
  granular <- do.call(rbind, state$granular)
  stopifnot(
    nrow(scale) == shard$expected_rows,
    identical(scale$replication, seed$replication),
    all(scale$condition_id == shard$condition_id),
    all(scale$protocol_manifest_sha256 == protocol_hash),
    !anyDuplicated(paste(scale$condition_id, scale$replication))
  )
  primary_atomic_write_csv(scale, scale_path)
  primary_atomic_write_csv(granular, granular_path)
  terminal <- list(
    schema_version = "binary-primary-shard-terminal-v1.1",
    shard_id = shard$shard_id,
    state = "TERMINAL_SUCCESS",
    role = shard$role,
    condition_id = shard$condition_id,
    replication_start = shard$replication_start,
    replication_end = shard$replication_end,
    rows = nrow(scale),
    granular_rows = nrow(granular),
    scientific_non_OK_rows = sum(scale$replication_status != "OK"),
    comparator_non_OK_rows = list(
      delta = sum(scale$delta_status != "OK"),
      bootstrap = sum(scale$bootstrap_status != "OK")
    ),
    resumed_from_checkpoint = state$resumed_from_checkpoint,
    start_time_utc = format(
      start_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
    ),
    terminal_time_utc = format(
      Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
    ),
    protocol_manifest_sha256 = protocol_hash,
    output = list(
      scale_csv = scale_path,
      scale_sha256 = digest::digest(
        file = scale_path, algo = "sha256", serialize = FALSE
      ),
      granular_csv = granular_path,
      granular_sha256 = digest::digest(
        file = granular_path, algo = "sha256", serialize = FALSE
      ),
      checkpoint_rds = checkpoint_path,
      checkpoint_sha256 = digest::digest(
        file = checkpoint_path, algo = "sha256", serialize = FALSE
      )
    )
  )
  primary_write_json(terminal, shard_log_path)
  terminal
}
