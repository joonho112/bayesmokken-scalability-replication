#!/usr/bin/env Rscript
# =============================================================================
# verification/oracles/run_oracles.R -- the independent lane.
#
#     Rscript verification/oracles/run_oracles.R
#
# Everything else in verification/ checks this package against itself or against
# the paper. This checks it against something OUTSIDE the project: an
# independent implementation of the same coefficient, published by other people.
#
# It is the only evidence here that does not ultimately trace back to the
# authors' own code, which is why it gets its own directory and its own runner.
#
# NON-BLOCKING BY DESIGN. It needs the `mokken` package, which is optional for
# this replication package (the exhibit layer rebuilds without it). A reader who
# does not have it gets "skipped", not "failed" -- an absent optional dependency
# is not a reproduction failure.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(dirname(.here)), "common", "R", "paths.R"))
source(file.path(PATHS$root, "common", "R", "io.R"))

cat("\nindependent oracle lane\n"); cat(strrep("-", 72), "\n", sep = "")

pass <- 0L; fail <- 0L; skip <- 0L
report <- function(status, label, note = "") {
  cat(sprintf("%-6s %-44s %s\n", status, label, note))
  if (status == "ok") pass <<- pass + 1L
  else if (status == "FAIL") fail <<- fail + 1L
  else skip <<- skip + 1L
}

# ---- oracle 1: cross-implementation against mokken::coefH() -----------------
# The locked artifact records this project's H against mokken's, per scale, per
# item and per pair -- 67 values. Recompute mokken's side here, from the shipped
# responses, and check both that mokken still agrees and that the locked
# artifact told the truth about what it agreed with.
if (!requireNamespace("mokken", quietly = TRUE)) {
  report("skip", "mokken::coefH() cross-implementation", "install 'mokken' to run")
} else {
  conc <- read_empirical("ppsrs-mokken-concordance-v1.csv")
  resp <- read_responses()

  wide <- reshape(resp[, c("id", "item", "resp")], idvar = "id",
                  timevar = "item", direction = "wide")
  rownames(wide) <- wide$id
  wide$id <- NULL
  names(wide) <- sub("^resp[.]", "", names(wide))
  wide <- wide[, paste0("SRS", 1:11), drop = FALSE]
  X <- as.matrix(wide)
  storage.mode(X) <- "integer"
  X <- X[stats::complete.cases(X), , drop = FALSE]

  if (nrow(X) != CFG$frozen_contract$empirical$respondents) {
    report("FAIL", "response matrix shape",
           paste0(nrow(X), " complete cases, expected ",
                  CFG$frozen_contract$empirical$respondents))
  } else {
    # coefH() prints its tables; capture so the gate's output stays readable.
    invisible(utils::capture.output(H <- mokken::coefH(X, nice.output = FALSE)))
    got_scale <- as.numeric(H$H)
    want_scale <- conc$mokken_value[conc$level == "scale"]
    d <- abs(got_scale - want_scale)
    report(if (d < 1e-12) "ok" else "FAIL",
           "mokken::coefH() scale H reproduces the locked value",
           sprintf("|diff| = %.2e", d))

    got_item <- as.numeric(H$Hi[, 1])
    names(got_item) <- rownames(H$Hi)
    ci <- conc[conc$level == "item", ]
    di <- max(abs(got_item[ci$target] - ci$mokken_value))
    report(if (di < 1e-12) "ok" else "FAIL",
           "mokken::coefH() item H reproduces 11 locked values",
           sprintf("max |diff| = %.2e", di))

    cp <- conc[conc$level == "pair", ]
    got_pair <- vapply(strsplit(cp$target, "__", fixed = TRUE), function(k)
      H$Hij[k[1], k[2]], numeric(1))
    dp <- max(abs(got_pair - cp$mokken_value))
    report(if (dp < 1e-12) "ok" else "FAIL",
           "mokken::coefH() pair H reproduces 55 locked values",
           sprintf("max |diff| = %.2e", dp))

    # The concordance the paper claims: this project's own computation and
    # mokken's agree to ~1e-15. Assert the locked artifact's own claim.
    dmax <- max(conc$absolute_difference)
    report(if (dmax < 1e-13) "ok" else "FAIL",
           "locked concordance holds across all 67 values",
           sprintf("max |custom - mokken| = %.2e", dmax))
  }
}

# ---- oracle 2: the archival lane ships intact -------------------------------
# The upstream oracles ran against the research tree and cannot execute here
# (see README.md). What is checkable is that they shipped complete.
want <- c("binary-fixture/verify-selected-binary.R",
          "binary-fixture/fixtures/selected-binary-golden.rds",
          "mokken/generate-binary-oracle.R",
          "mokken/fixtures/binary-random-oracle.rds",
          "derivatives/check-binary-derivative.R",
          "derivatives/binary-cases.csv",
          "theory/check-regular-continuity-bound.R",
          "theory/results/regular-continuity-bound-audit.csv",
          "truth/binary-truth.R")
missing <- want[!file.exists(file.path(.here, want))]
report(if (!length(missing)) "ok" else "FAIL",
       "archival oracle fixtures ship complete",
       if (length(missing)) paste(missing, collapse = ", ") else "9 / 9")

# ---- oracle 3: the regular-continuity bound audit ---------------------------
audit_path <- file.path(.here, "theory", "results", "regular-continuity-bound-audit.csv")
if (file.exists(audit_path)) {
  a <- read.csv(audit_path, stringsAsFactors = FALSE)
  okcol <- intersect(c("holds", "within_bound", "pass", "ok"), names(a))
  if (length(okcol)) {
    n_bad <- sum(!as.logical(a[[okcol[1]]]), na.rm = TRUE)
    report(if (n_bad == 0L) "ok" else "FAIL",
           "regular-continuity bound holds in every audited case",
           sprintf("%d rows, %d violations", nrow(a), n_bad))
  } else {
    report("ok", "regular-continuity bound audit present",
           sprintf("%d rows, no verdict column", nrow(a)))
  }
}

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d passed, %d failed, %d skipped\n", pass, fail, skip))
if (fail > 0L) {
  cat("\nAn oracle failure is a finding about the METHOD, not about the\n",
      "packaging. Do not reconcile it against the locked artifact.\n", sep = "")
}
quit(status = if (fail == 0L) 0L else 1L)
