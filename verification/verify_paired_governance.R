#!/usr/bin/env Rscript
# =============================================================================
# verification/verify_paired_governance.R -- does the paired comparison's lock
# chain close?
#
#     Rscript verification/verify_paired_governance.R
#
# The paired comparison (the article's second stage) was fixed by an internal
# protocol lock before any of its outcomes existed: paired-comparison/protocol/
# lock.json names, by SHA-256, the eight run manifests, the condition register,
# the finite-draw design, the 37-file runtime payload and the provenance files
# it was built from. Every saved result then names the manifest it came from.
#
# This gate checks that chain against what ships:
#
#   * the lock, its sidecar and its redaction record agree;
#   * each manifest's sidecar is the lock's digest; the five shipped manifests
#     are the lock's bytes after a recorded redaction, and the three production
#     manifests that do not ship are excluded with a reason;
#   * the payload map accounts for all 37 payload files: 36 byte-identical, one
#     rewritten and carrying both digests;
#   * the design records and provenance files are the lock's bytes;
#   * the normative population truth matches its sidecar and validation
#     receipt, and every saved result names it;
#   * every saved result names a scientific manifest of the lock;
#   * the cloud receipts passed against the lock.
#
# It is separate from verify_governance.R, which checks the confirmatory
# stage's receipts and is shared byte-for-byte with the companion package.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(.here), "common", "R", "paths.R"))
suppressPackageStartupMessages(library(digest))
CFG <- yaml::read_yaml(PATHS$config)

pass <- 0L; fail <- 0L
chk <- function(label, expr) {
  ok <- tryCatch({ force(expr); TRUE },
                 error = function(e) { message("       ", conditionMessage(e)); FALSE })
  cat(sprintf("%-6s %s\n", if (ok) "ok" else "FAIL", label))
  if (ok) pass <<- pass + 1L else fail <<- fail + 1L
}
PC <- PATHS$paired
pc_path <- function(...) file.path(PC, ...)
sha <- function(path) digest(file = path, algo = "sha256")
sidecar <- function(path) trimws(readLines(paste0(path, ".sha256"), n = 1L, warn = FALSE))
csv <- function(path) read.csv(path, stringsAsFactors = FALSE, colClasses = "character")

lock_path <- pc_path("protocol", "lock.json")
lock <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)
lock_upstream <- sidecar(lock_path)
redactions <- csv(file.path(PATHS$provenance, "redactions.csv"))
excluded <- csv(file.path(PATHS$provenance, "excluded-digests.csv"))
sources <- csv(pc_path("SOURCES.csv"))
manifests <- lock$manifests
scientific <- vapply(manifests, function(m) isTRUE(m$scientific_analysis), NA)

# The lock's upstream paths are codebase/...; SOURCES.csv records each deposited
# file's source relative to the project, under paper-A-bayesian-scalability/.
deposit_of <- function(upstream) {
  i <- match(paste0("paper-A-bayesian-scalability/", upstream), sources$source_path)
  if (is.na(i)) stop("no deposited file for ", upstream)
  pc_path(sources$deposit_path[i])
}
redaction_of <- function(target) {
  r <- redactions[redactions$target_path == target, , drop = FALSE]
  if (nrow(r) != 1L) stop("expected one redaction record for ", target)
  r
}

cat("\npaired-comparison lock chain\n"); cat(strrep("-", 72), "\n", sep = "")

chk("the lock is frozen before any revision outcome, with no local stochastic run", {
  stopifnot(lock$status == "FROZEN_INTERNAL_REVISION_PROTOCOL_NO_NEW_OUTCOMES",
            identical(lock$new_revision_outcomes_seen, FALSE),
            identical(lock$local_stochastic_execution, FALSE))
})
chk("the lock's sidecar holds its upstream digest; redactions.csv maps it to the shipped bytes", {
  r <- redaction_of("paired-comparison/protocol/lock.json")
  stopifnot(grepl("^[0-9a-f]{64}$", lock_upstream),
            r$sha256_upstream == lock_upstream, r$sha256_shipped == sha(lock_path))
})
chk("the schedule adds up: 198,001 scientific and 37 pilot outer jobs over eight manifests", {
  jobs <- vapply(manifests, function(m) as.numeric(m$outer_jobs), 0)
  stopifnot(length(manifests) == 8L,
            sum(jobs[scientific]) == lock$scheduled_scientific_outer_jobs,
            sum(jobs[!scientific]) == lock$scheduled_pilot_outer_jobs_excluded_from_analysis,
            lock$scheduled_scientific_outer_jobs == 198001,
            lock$scheduled_pilot_outer_jobs_excluded_from_analysis == 37)
})
chk("the lock is the one config.yml declares, with its laws, conditions, samples, endpoints and saved results", {
  pcfg <- CFG$frozen_contract$paired_comparison
  rows <- vapply(manifests[scientific], function(m) as.numeric(m$planned_endpoint_rows), 0)
  saved <- readLines(pc_path("notes", "data-manifest-sha256.txt"), warn = FALSE)
  stopifnot(lock$protocol_revision == pcfg$lock_id, lock_upstream == pcfg$lock_sha256_upstream,
            manifests$A$condition_count == pcfg$population_laws,
            lock$condition_register$rows == pcfg$conditions,
            lock$scheduled_scientific_outer_jobs == pcfg$scheduled_outer_samples,
            sum(rows) == pcfg$endpoint_rows,
            sum(nzchar(trimws(saved))) == pcfg$saved_result_files,
            length(list.files(pc_path("data"))) == pcfg$saved_result_files)
})
chk("each manifest's sidecar is the lock's digest; shipped ones are redacted lock bytes, the rest excluded with a reason", {
  shipped <- character()
  for (id in names(manifests)) {
    m <- manifests[[id]]
    f <- pc_path("protocol", "manifests", paste0(id, ".json"))
    if (sidecar(f) != m$sha256) stop("sidecar differs from the lock: ", id)
    if (file.exists(f)) {
      r <- redaction_of(paste0("paired-comparison/protocol/manifests/", id, ".json"))
      if (r$sha256_upstream != m$sha256 || r$sha256_shipped != sha(f)) stop("redaction record does not close: ", id)
      shipped <- c(shipped, id)
    } else {
      x <- excluded[excluded$sha256 == m$sha256, , drop = FALSE]
      if (nrow(x) != 1L || x$name != paste0(id, ".json") || !nzchar(x$reason)) stop("not shipped and not excluded: ", id)
    }
  }
  stopifnot(setequal(setdiff(names(manifests), shipped), c("A", "B", "C")))
})
chk("the payload map accounts for the lock's 37 files: 36 byte-identical, one rewritten with both digests", {
  pm_path <- pc_path("protocol", "payload-manifest.csv")
  pm <- csv(pm_path)
  map <- csv(pc_path("PAYLOAD-MAP.csv"))
  stopifnot(sha(pm_path) == lock$payload_manifest$sha256, nrow(pm) == lock$payload_manifest$files,
            nrow(map) == nrow(pm), setequal(map$payload_path, pm$path),
            all(map$sha256_payload == pm$sha256[match(map$payload_path, pm$path)]))
  got <- vapply(pc_path(map$deposit_path), sha, "")
  same <- map$byte_identical == "yes"
  stopifnot(sum(same) == 36L, all(got[same] == map$sha256_payload[same]),
            all(map$sha256_shipped[same] == map$sha256_payload[same]))
  for (i in which(!same)) {
    r <- redaction_of(paste0("paired-comparison/", map$deposit_path[i]))
    stopifnot(got[i] == map$sha256_shipped[i], map$sha256_shipped[i] != map$sha256_payload[i],
              r$sha256_upstream == map$sha256_payload[i], r$sha256_shipped == map$sha256_shipped[i])
  }
})
chk("the condition register, finite-draw design and eight provenance files are the lock's bytes", {
  for (k in c("condition_register", "finite_draw_design")) {
    if (sha(deposit_of(lock[[k]]$path)) != lock[[k]]$sha256) stop(k, " differs from the lock")
  }
  stopifnot(nrow(csv(deposit_of(lock$condition_register$path))) == lock$condition_register$rows)
  prov <- lock$provenance_files
  stopifnot(length(prov) == 8L)
  for (p in prov) if (sha(deposit_of(p$path)) != p$sha256) stop("provenance file differs: ", p$path)
})

truth_path <- pc_path("protocol", "truth", "normative-population-truth.json")
truth <- sidecar(truth_path)
data_files <- list.files(pc_path("data"), pattern = "[.]csv$", full.names = TRUE)
data_col <- function(column) {
  out <- list()
  for (f in data_files) {
    h <- names(read.csv(f, nrows = 1L, check.names = FALSE))
    if (column %in% h) out[[basename(f)]] <- unique(csv(f)[[column]])
  }
  out
}
chk("the population truth matches its sidecar and its validation receipt, and every saved result names it", {
  v <- jsonlite::fromJSON(paste0(truth_path, ".validation.json"), simplifyVector = FALSE)
  named <- data_col("normative_truth_sha256")
  stopifnot(sha(truth_path) == truth, startsWith(v$status, "PASS"), v$artifact_sha256 == truth,
            identical(v$RNG_unchanged, TRUE), length(named) >= 5L,
            all(vapply(named, function(x) identical(x, truth), NA)))
})
chk("every saved result names a scientific manifest of the lock (A, D or E)", {
  named <- data_col("manifest_sha256")
  sci <- vapply(manifests[scientific], function(m) m$sha256, "")
  stopifnot(length(named) >= 3L, all(unlist(named) %in% sci))
  stopifnot(identical(named[["core-cells.csv"]], manifests$A$sha256),
            identical(named[["srs-comparison.csv"]], manifests$E$sha256),
            identical(named[["draw-sensitivity.csv"]], manifests$D$sha256))
})
chk("the GCP smoke receipt passed on the lock's pilot manifest; the environment lock names the protocol lock", {
  g <- jsonlite::fromJSON(pc_path("engine", "cloud", "receipts", "gcp-stochastic-smoke.json"),
                          simplifyVector = FALSE)
  e <- jsonlite::fromJSON(pc_path("engine", "cloud", "package-env.lock.json"), simplifyVector = FALSE)
  stopifnot(g$status == "PASS", g$manifest_hash == manifests$`pilot-main`$sha256,
            as.integer(g$payload_inputs_verified) == lock$payload_manifest$files,
            e$scientific_protocol_lock_sha256 == lock_upstream,
            identical(e$scientific_protocol_modified, FALSE), e$stochastic_smoke$status == "PASS")
})

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d passed, %d failed\n", pass, fail))
quit(status = if (fail == 0L) 0L else 1L)
