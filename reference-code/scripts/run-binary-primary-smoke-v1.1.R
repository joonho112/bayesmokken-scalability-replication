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

pkgload::load_all("../bayesmokken", quiet = TRUE)
source("R/dgp/binary-discrete.R")
source("R/dgp/binary-latent.R")
source("R/dgp/registry.R")
source("../oracles/truth/binary-truth.R")
source("R/comparators/mokken-delta.R")
source("R/primary/primary-bootstrap.R")
source("R/primary/primary-engine-v1.1.R")

config <- yaml::read_yaml("config/primary-simulation-v1.yml")
condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
protocol_hash <- digest::digest(
  file = "results/manifest/primary-protocol-v1.json",
  algo = "sha256",
  serialize = FALSE
)
expected_protocol_hash <-
  "cb6b31deb93caff685713e379d914d6db9c9b747a9a0509c407e927c750e86c4"
stopifnot(identical(protocol_hash, expected_protocol_hash))

smoke_ids <- c(
  "pbm01_bal_j3_h10",
  "pbm11_bal_j10_h25",
  "pbs05_nearconst_j3_h30",
  "pbs04_mod_j10_h30"
)
control <- primary_control_from_config(config)
control$bb_draws <- 60L
control$validation_draws <- 120L
control$bootstrap_draws <- 60L
control$bb_batch_size <- 20L
control$bootstrap_batch_size <- 20L
control$validation_core_first <- 1L
control$validation_stress_first <- 1L

result <- lapply(smoke_ids, function(id) {
  condition_row <- condition[condition$condition_id == id, , drop = FALSE]
  seed_row <- seed[
    seed$condition_id == id & seed$replication == 1L,
    , drop = FALSE
  ]
  stopifnot(nrow(condition_row) == 1L, nrow(seed_row) == 1L)
  scenario_truth <- primary_make_scenario_truth(condition_row)
  primary_run_replication(
    condition_row,
    seed_row,
    scenario_truth,
    control,
    protocol_manifest_sha256 = protocol_hash,
    bootstrap_oracle_checks = if (
      condition_row$regularity_class == "binary_near_constant"
    ) 0L else 5L
  )
})
scale <- do.call(rbind, lapply(result, `[[`, "scale"))
granular <- do.call(rbind, lapply(result, `[[`, "granular"))

stopifnot(
  nrow(scale) == 4L,
  all(scale$condition_id == smoke_ids),
  all(scale$validation_status == "OK"),
  all(scale$validation_prefix_identical),
  all(
    is.na(scale$bootstrap_oracle_max_error) |
      scale$bootstrap_oracle_max_error <= 1e-12
  ),
  all(scale$protocol_manifest_sha256 == protocol_hash)
)
boundary_row <- scale[
  scale$condition_id == "pbs04_mod_j10_h30", , drop = FALSE
]
stopifnot(
  nrow(boundary_row) == 1L,
  identical(boundary_row$truth_event, 0L),
  boundary_row$truth_H > 0.30,
  identical(boundary_row$protocol_version, "paperA-primary-v1.1")
)

output_dir <- "results/smoke/binary-primary-smoke-v1.1"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
scale_file <- file.path(output_dir, "smoke-scale.csv")
granular_file <- file.path(output_dir, "smoke-granular.csv")
if (file.exists(scale_file) || file.exists(granular_file)) {
  stop("Smoke outputs already exist; refusing overwrite", call. = FALSE)
}
scale_temp <- paste0(scale_file, ".tmp")
granular_temp <- paste0(granular_file, ".tmp")
write.csv(scale, scale_temp, row.names = FALSE)
write.csv(granular, granular_temp, row.names = FALSE)
stopifnot(file.rename(scale_temp, scale_file))
stopifnot(file.rename(granular_temp, granular_file))

manifest <- list(
  schema_version = "binary-primary-smoke-v1.1",
  date = "2026-07-23",
  status = "PASS",
  included_in_primary_estimand = FALSE,
  protocol_manifest_sha256 = protocol_hash,
  smoke_draws = list(
    bb = control$bb_draws,
    validation_bb = control$validation_draws,
    bootstrap = control$bootstrap_draws
  ),
  rows = nrow(scale),
  condition_ids = smoke_ids,
  strict_threshold_boundary = list(
    condition_id = "pbs04_mod_j10_h30",
    declared_truth_h = 0.30,
    reconstructed_truth_h = unname(boundary_row$truth_H),
    emitted_truth_event = unname(boundary_row$truth_event),
    expected_truth_event = 0L,
    status = "PASS"
  ),
  regular_statuses = unname(
    scale$replication_status[scale$role == "core"]
  ),
  stress_statuses = unname(
    scale$replication_status[scale$role == "stress"]
  ),
  all_comparator_statuses_typed = all(
    !is.na(scale$delta_status) & !is.na(scale$bootstrap_status)
  ),
  validation_prefix_all_identical = all(
    scale$validation_prefix_identical
  ),
  maximum_bootstrap_oracle_error = max(
    scale$bootstrap_oracle_max_error, na.rm = TRUE
  ),
  files = list(
    smoke_scale_csv = digest::digest(
      file = scale_file, algo = "sha256", serialize = FALSE
    ),
    smoke_granular_csv = digest::digest(
      file = granular_file, algo = "sha256", serialize = FALSE
    ),
    bb_respondent_R = digest::digest(
      file = "../bayesmokken/R/bb-respondent.R",
      algo = "sha256", serialize = FALSE
    ),
    primary_engine_R = digest::digest(
      file = "R/primary/primary-engine-v1.1.R",
      algo = "sha256", serialize = FALSE
    ),
    primary_bootstrap_R = digest::digest(
      file = "R/primary/primary-bootstrap.R",
      algo = "sha256", serialize = FALSE
    )
  )
)
jsonlite::write_json(
  manifest,
  "results/manifest/binary-primary-smoke-v1.1.json",
  pretty = TRUE,
  auto_unbox = TRUE,
  digits = NA
)
cat(
  "PASS: binary primary smoke; rows=", nrow(scale),
  " granular=", nrow(granular),
  " max bootstrap oracle error=",
  manifest$maximum_bootstrap_oracle_error, "\n", sep = ""
)
