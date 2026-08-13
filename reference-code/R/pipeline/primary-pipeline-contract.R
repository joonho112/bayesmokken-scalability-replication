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

primary_pipeline_paths <- function(root = ".") {
  relative <- c(
    config = "config/primary-simulation-v1.yml",
    conditions = "config/primary-condition-table-binary-v1.csv",
    seeds = "config/primary-seed-map-binary-v1.csv",
    rubric = "config/primary-acceptance-rubric-v1.yml",
    protocol_manifest = "results/manifest/primary-protocol-v1.json"
  )
  stats::setNames(file.path(root, relative), names(relative))
}

validate_primary_artifact_contract <- function(paths) {
  required_names <- c(
    "config", "conditions", "seeds", "rubric", "protocol_manifest"
  )
  if (!identical(names(paths), required_names)) {
    stop("Primary path contract has missing or reordered names",
         call. = FALSE)
  }
  absent <- paths[!file.exists(paths)]
  if (length(absent)) {
    stop("Primary protocol artifacts absent: ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  condition <- utils::read.csv(
    paths[["conditions"]], stringsAsFactors = FALSE
  )
  seed <- utils::read.csv(paths[["seeds"]], stringsAsFactors = FALSE)
  config <- yaml::read_yaml(paths[["config"]])
  if (!identical(config$result_access_status, "LOCKED_NOT_RUN")) {
    stop("Primary config is not in LOCKED_NOT_RUN state", call. = FALSE)
  }
  if (!all(condition$condition_id %in% unique(seed$condition_id))) {
    stop("At least one condition lacks a seed-map row", call. = FALSE)
  }
  list(
    status = "PROTOCOL_ARTIFACTS_VALID",
    condition_rows = nrow(condition),
    seed_rows = nrow(seed),
    result_access_status = config$result_access_status
  )
}
