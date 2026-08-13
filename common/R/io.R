# =============================================================================
# common/R/io.R -- typed readers for the frozen snapshot.
#
# Exhibit code reads frozen CSV/RDS inputs through this file. Named tier readers
# assert the dimensions and required columns declared in config.yml; the
# independent verification/verify_numeric_basis.R gate enforces exact raw
# schemas, origin digests, receipt hashes, key/domain constraints, and full
# raw-to-summary reconciliation.
#
# Two traps this file exists to avoid, both of which have cost a sibling package
# real work:
#
#   * `data.table::fread()` handed a .gz path DECOMPRESSES IT IN PLACE, silently
#     mutating the frozen snapshot. The compressed tiers are read through
#     gzfile() connections here and nowhere else.
#
#   * The locked CSVs store doubles as C99 hex floats ("0x1.b99...p-1") so they
#     round-trip exactly. R's as.numeric() parses them natively, but only if
#     nothing coerces the column to factor or truncates it first.
#
# Tier readers are added in Step 2.5 once data-frozen/ is populated.
# =============================================================================

if (!exists("PATHS")) {
  stop("source common/R/paths.R before common/R/io.R", call. = FALSE)
}

CFG <- yaml::read_yaml(PATHS$config)

# ---- assertion vocabulary ---------------------------------------------------
assert <- function(cond, msg) {
  if (!isTRUE(cond)) stop("contract violation: ", msg, call. = FALSE)
  invisible(TRUE)
}

assert_close <- function(x, y, tol = 1e-9,
                         msg = "value drifted from the frozen contract") {
  assert(is.finite(x) && is.finite(y) && abs(x - y) <= tol,
         paste0(msg, " (", format(x, digits = 17), " vs ",
                format(y, digits = 17), ")"))
}

#' Assert a data frame's row count against a config.yml contract path.
#'
#' @param d      the data frame
#' @param keys   character vector naming the path into frozen_contract,
#'               e.g. c("confirmatory", "family_metrics_rows")
assert_rows <- function(d, keys, what = deparse(substitute(d))) {
  expected <- CFG$frozen_contract
  for (k in keys) {
    assert(!is.null(expected[[k]]),
           paste0("no contract at frozen_contract$", paste(keys, collapse = "$")))
    expected <- expected[[k]]
  }
  assert(nrow(d) == expected,
         paste0(what, ": expected ", expected, " rows, read ", nrow(d)))
  invisible(d)
}

assert_cols <- function(d, cols, what = deparse(substitute(d))) {
  miss <- setdiff(cols, names(d))
  assert(length(miss) == 0L,
         paste0(what, ": missing column(s) ", paste(miss, collapse = ", ")))
  invisible(d)
}

# ---- primitives -------------------------------------------------------------

#' Parse C99 hex floats (and ordinary decimals) without losing a bit.
hx <- function(x) {
  vapply(as.character(x), function(s) {
    v <- suppressWarnings(as.numeric(s))
    if (is.na(v) && !is.na(s) && nzchar(s)) {
      stop("unparseable numeric: ", s, call. = FALSE)
    }
    v
  }, numeric(1), USE.NAMES = FALSE)
}

#' Read a locked CSV exactly as written.
#'
#' Some locked files carry duplicated metadata headers (the SF04 truth lock
#' repeats `schema_version`). The files are immutable, so the first occurrence
#' is kept -- which is what Python's csv.DictReader also resolves to.
read_locked_csv <- function(path) {
  assert(file.exists(path), paste("missing frozen file:", path))
  d <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  d[, !duplicated(names(d)), drop = FALSE]
}

#' Read a gzipped locked CSV through a connection.
#'
#' Never hand the path to fread(); see the header note.
read_locked_csv_gz <- function(path) {
  assert(file.exists(path), paste("missing frozen file:", path))
  con <- gzfile(path, open = "rt")
  on.exit(close(con), add = TRUE)
  d <- utils::read.csv(con, stringsAsFactors = FALSE, check.names = FALSE)
  d[, !duplicated(names(d)), drop = FALSE]
}

# ---- tier readers -----------------------------------------------------------
# One reader per tier. Each asserts its shape before returning, so a tier that
# was copied incompletely fails here rather than in a figure.

#' The SF04 truth lock: the 32-cell design and the truth values it was
#' evaluated against.
read_design <- function() {
  d <- read_locked_csv(file.path(PATHS$design, "v3-restart-sf04-truth-lock-v1.csv"))
  assert_rows(d, c("design", "cells_total"), what = "SF04 truth lock")
  assert_cols(d, c("cell_id", "family_id", "evaluation_domain", "n", "j",
                   "target_h", "truth_h"), what = "SF04 truth lock")
  cc <- CFG$frozen_contract$design
  assert(sum(d$evaluation_domain == "PRIMARY_REGULAR") == cc$cells_regular,
         paste0("expected ", cc$cells_regular, " primary regular cells"))
  assert(sum(d$evaluation_domain == "STRESS_DIAGNOSTIC") == cc$cells_stress,
         paste0("expected ", cc$cells_stress, " stress cells"))
  d
}

#' One file from the confirmatory final tier.
read_confirmatory <- function(name) {
  d <- read_locked_csv(file.path(PATHS$confirmatory, name))
  cc <- CFG$frozen_contract$confirmatory
  expect <- switch(name,
                   "family_metrics-v1.csv"  = cc$family_metrics_rows,
                   "cell_metrics-v1.csv"    = cc$cell_metrics_rows,
                   "stress_evidence-v1.csv" = cc$stress_evidence_rows,
                   NULL)
  if (!is.null(expect)) {
    assert(nrow(d) == expect,
           paste0(name, ": expected ", expect, " rows, read ", nrow(d)))
  }
  d
}

#' One PPSRS locked artifact, by file name.
read_empirical <- function(name) {
  path <- file.path(PATHS$empirical, name)
  if (grepl("[.]rds$", name)) {
    assert(file.exists(path), paste("missing frozen file:", path))
    return(readRDS(path))
  }
  read_locked_csv(path)
}

#' The PPSRS response matrix, long format, as mirrored under D-4.
#'
#' Figure 1 draws the observed-data panel from this, so the mirror is a hard
#' dependency of the exhibit layer, not a convenience.
read_responses <- function() {
  path <- file.path(PATHS$responses, "ppsrs_caliciuri_2024.csv")
  d <- read_locked_csv(path)
  assert_cols(d, c("id", "item", "resp"), what = "PPSRS responses")
  cc <- CFG$frozen_contract$empirical
  complete <- length(Reduce(intersect, split(d$id, d$item)))
  assert(complete == cc$respondents,
         paste0("PPSRS: expected ", cc$respondents,
                " complete cases, found ", complete))
  assert(length(unique(d$item)) == cc$items,
         paste0("PPSRS: expected ", cc$items, " items"))
  d
}

#' One phase08 interval-validation artifact.
read_validation <- function(name) read_locked_csv(file.path(PATHS$validation, name))

#' Bind one gzipped tier across all twelve workers.
#'
#' @param tier  "endpoints", "threshold-scores" or "replication-features"
read_worker_tier <- function(tier) {
  dir <- switch(tier,
                "endpoints"            = PATHS$endpoints,
                "threshold-scores"     = PATHS$thresholds,
                "replication-features" = PATHS$features,
                stop("unknown worker tier: ", tier, call. = FALSE))
  files <- sort(list.files(dir, pattern = "[.]csv[.]gz$", full.names = TRUE))
  assert(length(files) == CFG$frozen_contract$worker_tiers$workers,
         paste0(tier, ": expected ",
                CFG$frozen_contract$worker_tiers$workers, " worker files, found ",
                length(files)))
  parts <- lapply(files, read_locked_csv_gz)
  hdrs <- unique(lapply(parts, names))
  assert(length(hdrs) == 1L,
         paste0(tier, ": worker files do not share one header"))
  out <- do.call(rbind, parts)
  key <- gsub("-", "_", tier)
  assert_rows(out, c("worker_tiers", key, "rows"), what = tier)
  assert(ncol(out) == CFG$frozen_contract$worker_tiers[[key]]$columns,
         paste0(tier, ": expected ",
                CFG$frozen_contract$worker_tiers[[key]]$columns,
                " columns, read ", ncol(out)))
  out
}
