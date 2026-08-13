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

argument <- commandArgs(trailingOnly = TRUE)
condition_id <- sub(
  "^--condition=", "",
  grep("^--condition=", argument, value = TRUE)
)
replication <- as.integer(sub(
  "^--replication=", "",
  grep("^--replication=", argument, value = TRUE)
))
stopifnot(length(condition_id) == 1L, length(replication) == 1L)

pkgload::load_all("../bayesmokken", quiet = TRUE)
source("R/dgp/binary-discrete.R")
source("R/dgp/binary-latent.R")
source("R/dgp/registry.R")
source("../oracles/truth/binary-truth.R")
source("R/comparators/mokken-delta.R")
source("R/primary/primary-bootstrap.R")
source("R/primary/primary-engine-v1.1.R")
condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
condition <- condition[
  condition$condition_id == condition_id, , drop = FALSE
]
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- seed[
  seed$condition_id == condition_id &
    seed$replication == replication,
  , drop = FALSE
]
config <- yaml::read_yaml("config/primary-simulation-v1.yml")
protocol_hash <- digest::digest(
  file = "results/manifest/primary-protocol-v1.json",
  algo = "sha256", serialize = FALSE
)
scenario_truth <- primary_make_scenario_truth(condition)
invisible(primary_run_replication(
  condition, seed, scenario_truth,
  primary_control_from_config(config),
  protocol_manifest_sha256 = protocol_hash,
  bootstrap_oracle_checks = 0L
))
