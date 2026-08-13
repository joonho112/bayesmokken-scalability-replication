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
get_argument <- function(name) {
  value <- grep(paste0("^--", name, "="), argument, value = TRUE)
  if (length(value) != 1L) {
    stop("Expected exactly one --", name, "= argument", call. = FALSE)
  }
  sub(paste0("^--", name, "="), "", value)
}
role_name <- get_argument("role")
worker_id <- as.integer(get_argument("worker"))
if (!role_name %in% c("regular", "stress") || !is.finite(worker_id)) {
  stop("Invalid worker role or id", call. = FALSE)
}
role <- if (role_name == "regular") "core" else "stress"

pkgload::load_all("../bayesmokken", quiet = TRUE)
source("R/dgp/binary-discrete.R")
source("R/dgp/binary-latent.R")
source("R/dgp/registry.R")
source("../oracles/truth/binary-truth.R")
source("R/comparators/mokken-delta.R")
source("R/primary/primary-bootstrap.R")
source("R/primary/primary-engine-v1.1.R")
source("R/primary/primary-shard-v1.1.R")

protocol_hash <- digest::digest(
  file = "results/manifest/primary-protocol-v1.json",
  algo = "sha256", serialize = FALSE
)
launch <- jsonlite::read_json(
  paste0(
    "results/manifest/binary-", role_name, "-launch-v1.1.json"
  ),
  simplifyVector = TRUE
)
stopifnot(
  launch$state == "LAUNCHED",
  launch$protocol_and_input_hashes$protocol_manifest ==
    protocol_hash
)
plan <- read.csv(
  "config/primary-shard-plan-v1.1.csv",
  stringsAsFactors = FALSE
)
assignment <- plan[
  plan$role == role & plan$worker_id == worker_id,
  , drop = FALSE
]
condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
config <- yaml::read_yaml("config/primary-simulation-v1.yml")
worker_dir <- file.path(
  "results", "job-logs", "binary-primary-v1.1",
  role_name, "workers"
)
start_file <- file.path(
  worker_dir, sprintf("worker-%02d-start.json", worker_id)
)
terminal_file <- file.path(
  worker_dir, sprintf("worker-%02d-terminal.json", worker_id)
)
start_time <- Sys.time()
primary_write_json(list(
  schema_version = "binary-primary-worker-start-v1.1",
  state = "RUNNING",
  logical_job_id = sprintf(
    "binary-%s-worker-%02d", role_name, worker_id
  ),
  os_pid = Sys.getpid(),
  role = role,
  worker_id = worker_id,
  shard_count = nrow(assignment),
  shard_ids = assignment$shard_id,
  start_time_utc = format(
    start_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
  ),
  protocol_manifest_sha256 = protocol_hash
), start_file)

terminal <- list()
infrastructure_failures <- list()
for (row in seq_len(nrow(assignment))) {
  shard <- assignment[row, , drop = FALSE]
  result <- tryCatch(
    primary_run_shard(
      shard, condition, seed, config, protocol_hash
    ),
    error = identity
  )
  if (inherits(result, "error")) {
    infrastructure_failures[[length(infrastructure_failures) + 1L]] <-
      list(
        shard_id = shard$shard_id,
        error_class = class(result)[1L],
        message = conditionMessage(result)
      )
  } else {
    terminal[[length(terminal) + 1L]] <- result
  }
}
state <- if (length(infrastructure_failures)) {
  "TERMINAL_INFRASTRUCTURE_FAILURES"
} else {
  "TERMINAL_SUCCESS"
}
primary_write_json(list(
  schema_version = "binary-primary-worker-terminal-v1.1",
  state = state,
  logical_job_id = sprintf(
    "binary-%s-worker-%02d", role_name, worker_id
  ),
  os_pid = Sys.getpid(),
  role = role,
  worker_id = worker_id,
  expected_shards = nrow(assignment),
  completed_shards = length(terminal),
  infrastructure_failure_count = length(infrastructure_failures),
  infrastructure_failures = infrastructure_failures,
  start_time_utc = format(
    start_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
  ),
  terminal_time_utc = format(
    Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
  ),
  elapsed_seconds = as.numeric(difftime(
    Sys.time(), start_time, units = "secs"
  )),
  protocol_manifest_sha256 = protocol_hash
), terminal_file)
cat(
  state, " role=", role_name, " worker=", worker_id,
  " completed=", length(terminal),
  " failed=", length(infrastructure_failures), "\n", sep = ""
)
if (length(infrastructure_failures)) quit(status = 2L)
