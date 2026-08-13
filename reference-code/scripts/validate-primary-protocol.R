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

manifest_file <- "results/manifest/primary-protocol-v1.json"
manifest <- jsonlite::read_json(manifest_file, simplifyVector = TRUE)
stopifnot(
  identical(manifest$status, "FROZEN_LOCKED_NOT_RUN"),
  identical(manifest$result_access_status, "LOCKED_NOT_RUN")
)

hash_rows <- lapply(names(manifest$files), function(path) {
  expected <- unname(manifest$files[[path]])
  present <- file.exists(path)
  observed <- if (present) {
    digest::digest(file = path, algo = "sha256", serialize = FALSE)
  } else {
    NA_character_
  }
  data.frame(
    path = path,
    present = present,
    expected_sha256 = expected,
    observed_sha256 = observed,
    match = present && identical(observed, expected),
    stringsAsFactors = FALSE
  )
})
hash_rows <- do.call(rbind, hash_rows)
if (!all(hash_rows$match)) {
  print(hash_rows[!hash_rows$match, ], row.names = FALSE)
  stop("Primary protocol hash mismatch", call. = FALSE)
}

condition <- utils::read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
seed <- utils::read.csv(
  "config/primary-seed-map-binary-v1.csv",
  stringsAsFactors = FALSE
)
all_seed <- unlist(seed[c(
  "data_seed", "bb_seed", "bootstrap_seed"
)], use.names = FALSE)
stopifnot(
  nrow(condition) == 19L,
  sum(condition$replications) == 15500L,
  nrow(seed) == 15500L,
  !anyDuplicated(all_seed),
  all(condition$condition_id %in% unique(seed$condition_id))
)

result_paths <- c(
  "results/raw/binary-primary-v1",
  "results/checkpoints/binary-primary-v1",
  "results/job-logs/binary-primary-v1",
  "results/audit/binary-primary-v1"
)
if (any(file.exists(result_paths))) {
  stop(
    "Primary result path exists while protocol is LOCKED_NOT_RUN: ",
    paste(result_paths[file.exists(result_paths)], collapse = ", "),
    call. = FALSE
  )
}

cat(
  "PASS: ", nrow(hash_rows), " protocol hashes; ",
  nrow(seed), " seed rows; ",
  length(all_seed), " unique method streams; result paths absent\n",
  sep = ""
)
