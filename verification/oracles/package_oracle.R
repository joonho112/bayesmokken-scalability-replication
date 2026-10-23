#!/usr/bin/env Rscript
# =============================================================================
# verification/oracles/package_oracle.R -- does the bayesmokken version this
# package pins give the article's binary interval?
#
#     Rscript verification/oracles/package_oracle.R [--lib PATH]
#
# The article's interval is computed by bayesmokken's binary procedure. The
# package has moved on since the article's application was run (0.10.0 changes
# its clustered polytomous path), so this oracle asks the pinned version, not a
# remembered one, for the article's numbers:
#
#   * the deterministic scale H and the complete-case n of the SRS application;
#   * the raw and calibrated 95% intervals, the width multiplier and the draw
#     counts, from the article's 50,000 stored BB draws passed through the
#     package's own interval routine;
#   * the documented call of the article's Appendix H, which must still run;
#   * the two package files the paired comparison's engine mirrors, pinned at
#     0.9.0: every function they define must be unchanged in the pinned version.
#
# Each number is compared with its key in the article's rebuilt ledger
# (outputs/key_numbers.csv), at 1e-12, or exactly for counts. The result is
# written to package-<version>-binary.json and .md next to this file.
#
# NON-BLOCKING when the package is absent, like the rest of the oracle lane:
# without bayesmokken it reports "skip". With --lib PATH it loads the package
# from PATH and must find the pinned version there; that is how the release
# rehearsal runs it, against a scratch library.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(dirname(.here)), "common", "R", "paths.R"))
source(file.path(PATHS$root, "common", "R", "io.R"))

args <- commandArgs(trailingOnly = TRUE)
lib <- if ("--lib" %in% args) args[match("--lib", args) + 1L] else NULL
pinned <- CFG$environment$engines$bayesmokken$version

cat("\npackage oracle (bayesmokken ", pinned, ", binary procedure)\n", sep = "")
cat(strrep("-", 72), "\n", sep = "")

have <- if (is.null(lib)) {
  requireNamespace("bayesmokken", quietly = TRUE)
} else {
  nzchar(system.file(package = "bayesmokken", lib.loc = lib))
}
installed <- if (have) as.character(utils::packageVersion("bayesmokken", lib.loc = lib)) else NA
if (!have || installed != pinned) {
  msg <- if (!have) "bayesmokken is not installed" else
    sprintf("installed %s, pinned %s", installed, pinned)
  if (!is.null(lib)) { cat("FAIL   ", msg, "\n", sep = ""); quit(status = 1L) }
  cat("skip   ", msg, " -- install the pinned version to run\n", sep = "")
  quit(status = 0L)
}
ns <- loadNamespace("bayesmokken", lib.loc = lib)

ledger <- read.csv(file.path(PATHS$art_root, "key_numbers.csv"), stringsAsFactors = FALSE)
key <- function(k) {
  v <- ledger$value[ledger$key == k]
  if (length(v) != 1L) stop("ledger key not found: ", k)
  as.numeric(v)
}

rows <- list()
add <- function(label, value, reference, ref_name, tol) {
  d <- abs(value - reference)
  ok <- if (tol == 0) identical(value, reference) else isTRUE(d <= tol)
  rows[[length(rows) + 1L]] <<- list(check = label, value = value, reference = reference,
                                     reference_key = ref_name, abs_diff = d,
                                     tolerance = tol, result = if (ok) "PASS" else "FAIL")
  cat(sprintf("%-6s %-46s %s\n", if (ok) "ok" else "FAIL", label,
              if (tol == 0) sprintf("%s = %s", format(value), ref_name)
              else sprintf("|diff| = %.2e", d)))
}

# ---- the SRS response matrix, as the oracle lane builds it -------------------
resp <- read_responses()
wide <- reshape(resp[, c("id", "item", "resp")], idvar = "id",
                timevar = "item", direction = "wide")
rownames(wide) <- wide$id
wide$id <- NULL
names(wide) <- sub("^resp[.]", "", names(wide))
X <- as.data.frame(wide[, paste0("SRS", 1:11), drop = FALSE])
X <- X[stats::complete.cases(X), , drop = FALSE]

# ---- the deterministic coefficient ------------------------------------------
fit <- bayesmokken::mokken_h(X, warn = FALSE)
H <- as.numeric(bayesmokken::bm_scale_h(fit)$H)
add("deterministic scale H", H, key("ppsrs_h"), "ppsrs_h", 1e-12)
add("complete cases", as.numeric(nrow(X)), key("srs_n"), "srs_n", 0)

# ---- the intervals from the article's stored draws ---------------------------
draws <- readRDS(file.path(PATHS$paired, "data", "ppsrs-bb-scale-h-draws-v1.rds"))$scale_H
from_draws <- get(".bm_interval_from_draws", envir = ns)
cal <- unclass(from_draws(draws, H, nrow(X), interval = "calibrated", level = 0.95))
raw <- unclass(from_draws(draws, H, nrow(X), interval = "equal_tail", level = 0.95))
add("raw equal-tail lower", raw$lower, key("srs_rawbb_lower"), "srs_rawbb_lower", 1e-12)
add("raw equal-tail upper", raw$upper, key("srs_rawbb_upper"), "srs_rawbb_upper", 1e-12)
add("calibrated lower", cal$lower, key("srs_calibratedbb_lower"), "srs_calibratedbb_lower", 1e-12)
add("calibrated upper", cal$upper, key("srs_calibratedbb_upper"), "srs_calibratedbb_upper", 1e-12)
add("width multiplier", cal$width_multiplier, key("srs_width_multiplier"), "srs_width_multiplier", 1e-12)
saved <- read.csv(file.path(PATHS$paired, "data", "srs-comparison.csv"), stringsAsFactors = FALSE)
saved <- saved[saved$reporting_role == "PRIMARY_B50000" & saved$method_id == "V4-BB-CAL-G025-T8-v1", ]
stopifnot(nrow(saved) == 1L)
add("defined draws", as.numeric(cal$defined_draws), as.numeric(saved$defined_draws),
    "srs-comparison.csv defined_draws", 0)
add("total draws", as.numeric(cal$total_draws), as.numeric(saved$total_draws),
    "srs-comparison.csv total_draws", 0)

# ---- the call the article documents (Appendix H) -----------------------------
doc <- bayesmokken::bb_mokken_h(X, draws = 2000, seed = 1, interval = "calibrated",
                                level = 0.95, warn = FALSE)
iv <- unclass(doc$interval)
ok_call <- identical(iv$status, "OK") && is.finite(iv$lower) && is.finite(iv$upper) &&
  iv$lower <= iv$upper
rows[[length(rows) + 1L]] <- list(check = "the Appendix H call runs", value = iv$status,
                                  reference = "OK", reference_key = "status", abs_diff = NA,
                                  tolerance = 0, result = if (ok_call) "PASS" else "FAIL")
cat(sprintf("%-6s %-46s %s\n", if (ok_call) "ok" else "FAIL", "the Appendix H call runs",
            sprintf("status %s, [%.4f, %.4f]", iv$status, iv$lower, iv$upper)))

# ---- the engine's mirrored package files -------------------------------------
# Every computational function a mirrored file defines must be identical in the
# pinned namespace. S3 display methods (print.*, format.*) are listed but not
# compared: the package defines its printing in R/print-methods.R, which is
# collated after these files and overrides them -- already so at 0.9.0 -- so a
# mirrored display method is not what the package runs, and cannot touch a
# number.
inv <- file.path(PATHS$paired, "engine", "inventory", "public-bayesmokken-0.9.0")
manifest <- jsonlite::fromJSON(file.path(inv, "source-manifest.json"), simplifyVector = FALSE)
pins <- vapply(manifest$files, `[[`, "", "sha256")
names(pins) <- vapply(manifest$files, `[[`, "", "path")
mirrored <- list.files(file.path(inv, "R"), pattern = "[.]R$")
for (f in mirrored) {
  path <- file.path(inv, "R", f)
  env <- new.env(parent = ns)
  for (e in parse(path, keep.source = FALSE)) eval(e, env)
  all_fns <- Filter(function(n) is.function(env[[n]]), ls(env, all.names = TRUE))
  display <- grep("^(print|format)[.]", all_fns, value = TRUE)
  fns <- setdiff(all_fns, display)
  same <- vapply(fns, function(n) {
    exists(n, envir = ns, inherits = FALSE) &&
      identical(formals(env[[n]]), formals(get(n, envir = ns))) &&
      identical(body(env[[n]]), body(get(n, envir = ns)))
  }, NA)
  pinned_ok <- identical(digest::digest(file = path, algo = "sha256"), pins[[paste0("R/", f)]])
  ok <- pinned_ok && length(fns) > 0L && all(same)
  value <- sprintf("%d / %d computational functions identical%s", sum(same), length(fns),
                   if (length(display)) paste0("; display method not compared: ",
                                               paste(display, collapse = ", ")) else "")
  rows[[length(rows) + 1L]] <- list(check = paste0("mirrored ", f, " unchanged"), value = value,
                                    reference = "0.9.0 pin (commit 2cfcf40)", reference_key = "source-manifest.json",
                                    abs_diff = NA, tolerance = 0, result = if (ok) "PASS" else "FAIL")
  cat(sprintf("%-6s %-46s %s\n", if (ok) "ok" else "FAIL", paste0("mirrored ", f, " unchanged"),
              paste0(value, if (pinned_ok) "" else "; file differs from its 0.9.0 pin")))
}

# ---- receipt ------------------------------------------------------------------
n_pass <- sum(vapply(rows, function(r) r$result == "PASS", NA))
receipt <- list(
  schema = "package-oracle-1",
  package = "bayesmokken", version = installed, pinned = pinned,
  library = if (is.null(lib)) "default library" else "scratch library (--lib)",
  R = R.version.string,
  ledger = "outputs/key_numbers.csv (the article's rebuilt ledger)",
  draws = "paired-comparison/data/ppsrs-bb-scale-h-draws-v1.rds (50,000 stored BB draws)",
  checks = rows, passed = n_pass, total = length(rows)
)
stem <- file.path(.here, paste0("package-", installed, "-binary"))
jsonlite::write_json(receipt, paste0(stem, ".json"), auto_unbox = TRUE, digits = NA, pretty = TRUE)
md <- c(sprintf("# Package oracle: bayesmokken %s, binary procedure", installed), "",
        sprintf("%s, %s. Ledger: %s. Draws: %s.", receipt$R, receipt$library, receipt$ledger, receipt$draws), "",
        "| Check | Value | Reference | Absolute difference | Result |", "|---|---|---|---|---|",
        vapply(rows, function(r) sprintf("| %s | %s | %s (`%s`) | %s | %s |", r$check,
               if (is.numeric(r$value)) format(r$value, digits = 17) else r$value,
               if (is.numeric(r$reference)) format(r$reference, digits = 17) else r$reference,
               r$reference_key, if (is.na(r$abs_diff)) "—" else sprintf("%.2e", r$abs_diff),
               r$result), ""),
        "", sprintf("%d / %d checks pass.", n_pass, length(rows)))
writeLines(md, paste0(stem, ".md"))

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d / %d checks pass; receipt %s.{json,md}\n", n_pass, length(rows), basename(stem)))
quit(status = if (n_pass == length(rows)) 0L else 1L)
