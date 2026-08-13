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

condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
ids <- c(
  "pbm01_bal_j3_h10",
  "pbm11_bal_j10_h25",
  "pbs06_latent_j4"
)
rows <- lapply(ids, function(id) {
  specification <- condition[
    condition$condition_id == id, , drop = FALSE
  ]
  seed_row <- seed[
    seed$condition_id == id & seed$replication == 4L,
    , drop = FALSE
  ]
  scenario <- construct_registered_binary_dgp(specification)
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  data <- sample_binary_joint(
    scenario,
    as.integer(specification$n),
    as.integer(seed_row$data_seed)
  )
  serial <- bayesmokken::bayes_mokken_h(
    data, draws = 2000, seed = seed_row$bb_seed,
    batch_size = 100, workers = 1, warn = FALSE
  )
  scheduled <- bayesmokken::bayes_mokken_h(
    data, draws = 2000, seed = seed_row$bb_seed,
    batch_size = 100, workers = 4, warn = FALSE
  )
  data.frame(
    condition_id = id,
    replication = 4L,
    pair_identical = identical(
      serial$draws$pair, scheduled$draws$pair
    ),
    item_identical = identical(
      serial$draws$item, scheduled$draws$item
    ),
    scale_identical = identical(
      serial$draws$scale, scheduled$draws$scale
    ),
    stream_hash_identical = identical(
      serial$rng$stream_map_hash,
      scheduled$rng$stream_map_hash
    ),
    stringsAsFactors = FALSE
  )
})
result <- do.call(rbind, rows)
stopifnot(all(result[, 3:6]))
write.csv(
  result,
  "results/audit/binary-primary-runtime-identity.csv",
  row.names = FALSE
)
manifest <- list(
  schema_version = "binary-primary-runtime-identity-v1",
  status = "PASS",
  conditions = nrow(result),
  draws_per_condition_schedule = 2000L,
  workers_compared = c(1L, 4L),
  pair_item_scale_and_stream_all_identical = TRUE,
  result_sha256 = digest::digest(
    file = "results/audit/binary-primary-runtime-identity.csv",
    algo = "sha256", serialize = FALSE
  )
)
jsonlite::write_json(
  manifest,
  "results/manifest/binary-primary-runtime-identity.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
cat("Runtime identity PASS: 3 primary conditions\n")
