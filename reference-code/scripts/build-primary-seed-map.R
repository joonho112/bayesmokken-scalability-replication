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

condition_file <- "config/primary-condition-table-binary-v1.csv"
output_file <- "config/primary-seed-map-binary-v1.csv"
condition <- utils::read.csv(condition_file, stringsAsFactors = FALSE)
stopifnot(
  !anyDuplicated(condition$condition_id),
  all(condition$replications >= 1L),
  nrow(condition) < 100L,
  max(condition$replications) < 10000L
)

stream_base <- c(
  data_seed = 1100000000,
  bb_seed = 1200000000,
  bootstrap_seed = 1300000000
)
rows <- lapply(seq_len(nrow(condition)), function(index) {
  replication <- seq_len(condition$replications[index])
  local_key <- index * 10000L + replication
  data.frame(
    namespace = "paperA-primary-v1",
    lane = "binary",
    condition_ordinal = index,
    condition_id = condition$condition_id[index],
    replication = replication,
    data_seed = stream_base[["data_seed"]] + local_key,
    bb_seed = stream_base[["bb_seed"]] + local_key,
    bootstrap_seed = stream_base[["bootstrap_seed"]] + local_key,
    stringsAsFactors = FALSE
  )
})
seed_map <- do.call(rbind, rows)
all_seed <- unlist(
  seed_map[c("data_seed", "bb_seed", "bootstrap_seed")],
  use.names = FALSE
)
stopifnot(
  nrow(seed_map) == sum(condition$replications),
  !anyDuplicated(all_seed),
  all(all_seed > 0),
  all(all_seed <= .Machine$integer.max)
)
utils::write.csv(seed_map, output_file, row.names = FALSE)
cat(
  "seed_rows=", nrow(seed_map),
  " streams=", length(all_seed),
  " unique=", length(unique(all_seed)),
  "\n", sep = ""
)
