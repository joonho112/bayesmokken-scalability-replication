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

condition <- read.csv(
  "config/primary-condition-table-binary-v1.csv",
  stringsAsFactors = FALSE
)
tasks <- do.call(rbind, lapply(
  condition$condition_id, function(id) {
    data.frame(condition_id = id, replication = 1:3)
  }
))
rows <- vector("list", nrow(tasks))
for (row in seq_len(nrow(tasks))) {
  process <- processx::process$new(
    "Rscript",
    c(
      "scripts/profile-primary-memory-child-v1.1.R",
      paste0("--condition=", tasks$condition_id[row]),
      paste0("--replication=", tasks$replication[row])
    ),
    wd = normalizePath("."),
    stdout = "|",
    stderr = "|",
    cleanup = TRUE
  )
  peak <- 0
  polls <- 0L
  while (process$is_alive()) {
    handle <- tryCatch(
      ps::ps_handle(process$get_pid()),
      error = identity
    )
    rss <- if (inherits(handle, "error")) {
      NA_real_
    } else {
      tryCatch(
        unname(ps::ps_memory_info(handle)[["rss"]]),
        error = function(error) NA_real_
      )
    }
    if (is.finite(rss)) peak <- max(peak, rss)
    polls <- polls + 1L
    Sys.sleep(0.02)
  }
  process$wait()
  status <- process$get_exit_status()
  error_text <- process$read_all_error()
  rows[[row]] <- data.frame(
    condition_id = tasks$condition_id[row],
    replication = tasks$replication[row],
    exit_status = status,
    polls = polls,
    polling_interval_ms = 20,
    peak_rss_mb = peak / 1024^2,
    profile_status = if (status == 0L && peak > 0) {
      "OK"
    } else {
      "PROFILE_ERROR"
    },
    error_text = if (nzchar(error_text)) error_text else NA_character_,
    stringsAsFactors = FALSE
  )
}
profile <- do.call(rbind, rows)
stopifnot(
  nrow(profile) == 57L,
  all(profile$profile_status == "OK"),
  all(profile$peak_rss_mb > 0)
)
write.csv(
  profile,
  "results/audit/binary-primary-memory-profile-v1.1.csv",
  row.names = FALSE
)
cat(
  "Memory profile PASS: rows=", nrow(profile),
  " median_MiB=", stats::median(profile$peak_rss_mb),
  " max_MiB=", max(profile$peak_rss_mb), "\n", sep = ""
)
