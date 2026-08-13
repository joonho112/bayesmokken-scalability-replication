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
source("R/primary/primary-bootstrap.R")

data <- readRDS("results/audit/binary-primary-v1/all-scale.rds")
retry <- data[
  data$bootstrap_status == "PACKAGE_ERROR" &
    data$bootstrap_reason == "BOOTSTRAP:bm_input_error" &
    data$condition_id == "pbs05_nearconst_j3_h30",
  , drop = FALSE
]
stopifnot(
  nrow(retry) == 5L,
  identical(retry$replication, c(1L, 101L, 201L, 301L, 401L))
)
authorization <- list(
  schema_version =
    "bootstrap-oracle-instrumentation-retry-authorization-v1",
  status = "INFRASTRUCTURE_RETRY_AUTHORIZED",
  written_before_retry = TRUE,
  reason = paste(
    "first-row grouped-bootstrap public oracle instrumentation is",
    "inapplicable to a one-pattern sample; scientific bootstrap law",
    "and all frozen seeds/configs remain unchanged"
  ),
  rows = nrow(retry),
  seed_keys = lapply(seq_len(nrow(retry)), function(row) {
    list(
      condition_id = retry$condition_id[row],
      replication = retry$replication[row],
      data_seed = retry$data_seed[row],
      bootstrap_seed = retry$bootstrap_seed[row]
    )
  }),
  raw_rows_retained = TRUE,
  replacement_seed = FALSE,
  maximum_retries_same_seed = 1L
)
jsonlite::write_json(
  authorization,
  "results/manifest/bootstrap-oracle-instrumentation-retry.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)

condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
condition <- condition[
  condition$condition_id == "pbs05_nearconst_j3_h30",
  , drop = FALSE
]
scenario <- construct_registered_binary_dgp(condition)
result <- lapply(seq_len(nrow(retry)), function(row) {
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  sample <- sample_binary_joint(
    scenario, as.integer(condition$n), retry$data_seed[row]
  )
  fit <- primary_nonparametric_bootstrap_scale(
    sample,
    draws = 1000L,
    seed = retry$bootstrap_seed[row],
    conf_level = 0.95,
    minimum_defined_fraction = 0.95,
    batch_size = 250L,
    oracle_checks = 0L
  )
  data.frame(
    condition_id = retry$condition_id[row],
    replication = retry$replication[row],
    data_seed = retry$data_seed[row],
    bootstrap_seed = retry$bootstrap_seed[row],
    original_status = retry$bootstrap_status[row],
    original_reason = retry$bootstrap_reason[row],
    adjudicated_status = fit$status,
    adjudicated_reason = fit$reason,
    estimate = fit$estimate,
    lower = fit$lower,
    upper = fit$upper,
    valid_fraction = fit$valid_fraction,
    same_seed = TRUE,
    oracle_checks = 0L,
    stringsAsFactors = FALSE
  )
})
result <- do.call(rbind, result)
stopifnot(
  all(result$adjudicated_status == "LOW_DEFINED_FRACTION"),
  all(result$valid_fraction == 0),
  all(result$same_seed)
)
dir.create(
  "results/retries/binary-primary-v1/bootstrap-oracle-instrumentation",
  recursive = TRUE, showWarnings = FALSE
)
overlay_file <- paste0(
  "results/retries/binary-primary-v1/",
  "bootstrap-oracle-instrumentation/adjudication.csv"
)
write.csv(result, overlay_file, row.names = FALSE)

adjudicated <- data
key <- paste(adjudicated$condition_id, adjudicated$replication)
retry_key <- paste(result$condition_id, result$replication)
index <- match(retry_key, key)
adjudicated$bootstrap_status[index] <- result$adjudicated_status
adjudicated$bootstrap_reason[index] <- result$adjudicated_reason
adjudicated$bootstrap_estimate[index] <- result$estimate
adjudicated$bootstrap_lower[index] <- result$lower
adjudicated$bootstrap_upper[index] <- result$upper
adjudicated$bootstrap_valid_fraction[index] <- result$valid_fraction
adjudicated$bootstrap_covered[index] <- FALSE
saveRDS(
  adjudicated,
  "results/audit/binary-primary-v1/all-scale-adjudicated.rds",
  version = 3
)

terminal <- authorization
terminal$status <- "TERMINAL_SUCCESS"
terminal$written_before_retry <- TRUE
terminal$adjudicated_status <- "LOW_DEFINED_FRACTION"
terminal$scientific_failure_removed <- FALSE
terminal$instrumentation_error_removed <- TRUE
terminal$files <- list(
  overlay_sha256 = digest::digest(
    file = overlay_file, algo = "sha256", serialize = FALSE
  ),
  adjudicated_scale_sha256 = digest::digest(
    file = "results/audit/binary-primary-v1/all-scale-adjudicated.rds",
    algo = "sha256", serialize = FALSE
  )
)
jsonlite::write_json(
  terminal,
  "results/manifest/bootstrap-oracle-instrumentation-retry-terminal.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)
cat(
  "Retry PASS: 5 instrumentation errors adjudicated to retained ",
  "LOW_DEFINED_FRACTION with identical seeds\n", sep = ""
)
