#!/usr/bin/env Rscript
# Reconcile every shipped worker shard with its receipt and the 224-row
# confirmatory cell summary.  This is intentionally independent of the exhibit
# builder: a changed raw row must fail even when no plotted/keyed row uses it.

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(.here), "common", "R", "paths.R"))
source(file.path(PATHS$root, "common", "R", "io.R"))

pass <- 0L; fail <- 0L
chk <- function(label, expr) {
  ok <- tryCatch({ force(expr); TRUE },
                 error = function(e) { message("       ", conditionMessage(e)); FALSE })
  cat(sprintf("%-6s %s\n", if (ok) "ok" else "FAIL", label))
  if (ok) pass <<- pass + 1L else fail <<- fail + 1L
}

origins <- utils::read.csv(file.path(PATHS$provenance, "package-file-origins.csv"),
                           stringsAsFactors = FALSE, check.names = FALSE)
relpath <- function(path) {
  root <- paste0(normalizePath(PATHS$root), .Platform$file.sep)
  sub(paste0("^", root), "", normalizePath(path), fixed = FALSE)
}
raw_sha256 <- function(path) {
  if (!grepl("[.]gz$", path)) return(digest::digest(file = path, algo = "sha256"))
  con <- gzfile(path, open = "rb")
  on.exit(close(con), add = TRUE)
  digest::digest(readBin(con, what = "raw", n = 1e9), algo = "sha256",
                 serialize = FALSE)
}
verify_origin <- function(path) {
  rel <- relpath(path)
  z <- origins[origins$target_path == rel, , drop = FALSE]
  stopifnot(nrow(z) == 1L, file.info(path)$size == z$bytes_shipped,
            identical(raw_sha256(path), z$sha256_uncompressed))
  z
}
same_num <- function(x, y, tol = 1e-12) {
  all((is.na(x) & is.na(y)) | (is.finite(x) & is.finite(y) & abs(x - y) <= tol))
}

cat("\nraw numeric basis: Paper A\n", strrep("-", 72), "\n", sep = "")

ep_files <- sort(list.files(PATHS$endpoints, "[.]csv[.]gz$", full.names = TRUE))
ft_files <- sort(list.files(PATHS$features, "[.]csv[.]gz$", full.names = TRUE))
th_files <- sort(list.files(PATHS$thresholds, "[.]csv[.]gz$", full.names = TRUE))
rc_files <- sort(list.files(PATHS$receipts, "terminal-receipt-v1[.]json$", full.names = TRUE))

chk("12 endpoint, feature, threshold, and receipt shards are present",
    stopifnot(length(ep_files) == 12L, length(ft_files) == 12L,
              length(th_files) == 12L, length(rc_files) == 12L))

chk("all 48 worker files match the immutable origin register", {
  invisible(lapply(c(ep_files, ft_files, th_files, rc_files), verify_origin))
})

chk("each worker receipt matches its three uncompressed shard digests and rows", {
  for (w in seq_len(12L)) {
    rec <- jsonlite::read_json(rc_files[w], simplifyVector = TRUE)
    stopifnot(rec$status == "PASS", rec$worker_id == w, rec$worker_count == 12L,
              rec$owned_replication_keys == 9000L,
              rec$interval_rows == 54000L, rec$threshold_rows == 27000L)
    ze <- origins[origins$target_path == relpath(ep_files[w]), , drop = FALSE]
    zf <- origins[origins$target_path == relpath(ft_files[w]), , drop = FALSE]
    zt <- origins[origins$target_path == relpath(th_files[w]), , drop = FALSE]
    stopifnot(rec$files$interval_endpoints$rows == 54000L,
              rec$files$replication_features$rows == 9000L,
              rec$files$threshold_scores$rows == 27000L,
              rec$files$interval_endpoints$sha256 == ze$sha256_uncompressed,
              rec$files$replication_features$sha256 == zf$sha256_uncompressed,
              rec$files$threshold_scores$sha256 == zt$sha256_uncompressed)
  }
})

ep <- read_worker_tier("endpoints")
ft <- read_worker_tier("replication-features")
th <- read_worker_tier("threshold-scores")

chk("worker tiers have their exact schemas", {
  stopifnot(identical(names(ep), c(
    "schema_version", "evidence_state", "cell_ordinal", "cell_id", "family_id",
    "subfamily_id", "evaluation_domain", "primary_regular_gate_eligible", "n", "j",
    "target_h", "truth_h", "replication_id", "method_id", "status", "lower", "upper",
    "point_estimate", "defined_draws", "total_draws", "interval_defined",
    "interval_length", "runtime_seconds", "bb_draws")),
    identical(names(ft), c(
      "schema_version", "evidence_state", "cell_ordinal", "cell_id", "family_id",
      "subfamily_id", "evaluation_domain", "primary_regular_gate_eligible", "n", "j",
      "target_h", "truth_h", "replication_id", "dgp_global_rng_rank", "dgp_scalar_seed",
      "bb_outer_global_rng_rank", "bb_outer_scalar_seed", "npb_global_rng_rank",
      "npb_scalar_seed", "point_status", "point_estimate", "scale_numerator",
      "scale_denominator", "normalized_scale_denominator", "minimum_pair_denominator",
      "minimum_marginal_gap", "minimum_item_margin", "maximum_item_margin", "if_se",
      "if_skewness", "bb_defined_draws", "npb_defined_draws", "elapsed_seconds")),
    identical(names(th), c(
      "schema_version", "evidence_state", "cell_ordinal", "cell_id", "family_id",
      "subfamily_id", "evaluation_domain", "n", "j", "target_h", "truth_h",
      "replication_id", "threshold", "event_truth", "raw_score", "score_status",
      "defined_draws", "total_draws", "bb_draws")))
})

chk("keys, domains, bounds, and probability scores satisfy the data contract", {
  stopifnot(!anyDuplicated(ep[c("cell_id", "replication_id", "method_id")]),
            !anyDuplicated(ft[c("cell_id", "replication_id")]),
            !anyDuplicated(th[c("cell_id", "replication_id", "threshold")]),
            all(ep$evaluation_domain %in% c("PRIMARY_REGULAR", "STRESS_DIAGNOSTIC")),
            all(ft$evaluation_domain %in% c("PRIMARY_REGULAR", "STRESS_DIAGNOSTIC")),
            all(th$evaluation_domain %in% c("PRIMARY_REGULAR", "STRESS_DIAGNOSTIC")),
            all(ep$evidence_state == "UNTOUCHED_TEST"),
            all(ft$evidence_state == "UNTOUCHED_TEST"),
            all(th$evidence_state == "UNTOUCHED_TEST"),
            all(ep$lower[ep$interval_defined] <= ep$upper[ep$interval_defined]),
            same_num(ep$interval_length[ep$interval_defined],
                     ep$upper[ep$interval_defined] - ep$lower[ep$interval_defined]),
            all(th$threshold %in% c(.2, .3, .4)),
            all(th$event_truth %in% c(0, 1)),
            all(th$raw_score[is.finite(th$raw_score)] >= 0 &
                th$raw_score[is.finite(th$raw_score)] <= 1),
            all(th$score_status[is.na(th$raw_score)] != "OK"))
})

chk("all 108,000 seed triples are unique and preserve the frozen offsets", {
  stopifnot(!anyDuplicated(ft$dgp_scalar_seed),
            !anyDuplicated(ft$bb_outer_scalar_seed),
            !anyDuplicated(ft$npb_scalar_seed),
            !anyDuplicated(ft$dgp_global_rng_rank),
            ft$bb_outer_scalar_seed - ft$dgp_scalar_seed == 1L,
            ft$npb_scalar_seed - ft$dgp_scalar_seed == 7L,
            ft$bb_outer_global_rng_rank - ft$dgp_global_rng_rank == 1L,
            ft$npb_global_rng_rank - ft$dgp_global_rng_rank == 7L)
})

chk("interleaved shards and the 64-value RNG stride are exact", {
  for (w in seq_len(12L)) {
    d <- read_locked_csv_gz(ft_files[w])
    for (z in split(d, d$cell_id)) {
      z <- z[order(z$replication_id), ]
      stopifnot(all(diff(z$replication_id) == 12L))
    }
  }
  by_cell <- split(ft, ft$cell_id)
  for (d in by_cell) {
    d <- d[order(d$replication_id), ]
    stopifnot(all(diff(d$dgp_global_rng_rank) == 64L),
              all(diff(d$dgp_scalar_seed) == 64L))
  }
})

cm_path <- file.path(PATHS$confirmatory, "cell_metrics-v1.csv")
chk("the frozen 224-row cell summary matches its origin digest",
    verify_origin(cm_path))
cm <- read_confirmatory("cell_metrics-v1.csv")

summarise_endpoints <- function(d, method_override = NULL) {
  if (!is.null(method_override)) d$method_id <- method_override
  dplyr::summarise(
    dplyr::group_by(d, method_id, cell_id),
    scheduled_n = dplyr::n(),
    covered_n = sum(interval_defined & lower <= truth_h & upper >= truth_h),
    defined_n = sum(interval_defined),
    unconditional_coverage = covered_n / scheduled_n,
    conditional_mean_length = mean(interval_length[interval_defined], na.rm = TRUE),
    .groups = "drop"
  )
}

raw_sum <- summarise_endpoints(ep)
raw <- ep[ep$method_id == "CMP-RAW-BB-EQUAL-TAIL-v1", ]
k <- 1 + CFG$constants$gamma / sqrt(raw$n)
mid <- (raw$lower + raw$upper) / 2
raw$lower <- mid - k * (mid - raw$lower)
raw$upper <- mid + k * (raw$upper - mid)
raw$interval_length <- raw$upper - raw$lower
cal_sum <- summarise_endpoints(raw, "P7-FS-WIDTH-RAW-G025-v1")
calc <- dplyr::bind_rows(raw_sum, cal_sum)
cmp <- dplyr::inner_join(calc, cm, by = c("method_id", "cell_id"), suffix = c(".calc", ".lock"))

chk("all 224 cell/method rows are reconstructed from the 648,000 endpoints", {
  stopifnot(nrow(calc) == 224L, nrow(cmp) == 224L,
            calc$method_id %in% cm$method_id,
            cmp$scheduled_n.calc == cmp$scheduled_n.lock,
            cmp$covered_n.calc == cmp$covered_n.lock,
            cmp$defined_n.calc == cmp$defined_n.lock,
            same_num(cmp$unconditional_coverage.calc, cmp$unconditional_coverage.lock),
            same_num(cmp$conditional_mean_length.calc,
                     cmp$conditional_mean_length.lock, tol = 1e-11))
})

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d passed, %d failed\n", pass, fail))
if (fail) quit(status = 1L)
cat("PASS  worker receipts, seeds, schemas, and raw-to-summary reconciliation\n")
