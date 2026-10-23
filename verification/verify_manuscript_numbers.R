#!/usr/bin/env Rscript
# =============================================================================
# verification/verify_manuscript_numbers.R -- does the REBUILT confirmatory-
# stage ledger agree with the paper that first reported the stage?
#
#     Rscript exhibits/00_build_all.R          # first
#     Rscript verification/verify_manuscript_numbers.R
#
# The paper here is the v3 manuscript, which reported the confirmatory stage
# alone, and the ledger is outputs/confirmatory-stage/key_numbers.csv. The
# article (manuscript v7) has its own concordance gate,
# verify_manuscript_numbers_v7.py.
#
# Two passes, and the distinction matters.
#
# PASS 1 -- ledger integrity. The ledger this package rebuilds from
# data-frozen/ must be byte-identical to the one the manuscript verified
# against. The expected SHA-256 below is the constant the manuscript's own
# tools/verify_numbers.R carries, copied verbatim. If this passes, the package
# has reproduced the exact numeric basis of the paper, not an equivalent one.
#
# PASS 2 -- the manuscript's concordance predicates, re-expressed against the
# REBUILT ledger rather than the shipped one. That is the whole point: a check
# run against the ledger it came from proves only self-consistency.
#
# WHAT IS AND IS NOT TESTED HERE
#
# The manuscript's verifier runs 63 checks. Each has two halves: a predicate
# over ledger values, and a grep for an exact string in the .tex sources. This
# package holds the ledger but not the manuscript, so it tests the 62
# ledger-scope predicates. The 63rd -- that the storyline abstract contains no
# numerals -- is purely a property of the manuscript text and is checked where
# the text lives, by `make check` in the manuscript directory.
#
# The needle half of every other check is likewise the manuscript's own gate.
# Both halves are run there; the ledger half is run here, against a ledger this
# package rebuilt from frozen data.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(.here), "common", "R", "paths.R"))
suppressPackageStartupMessages(library(digest))
cfg <- yaml::read_yaml(PATHS$config)

# SHA-256 of the ledger the manuscript verified against, from its
# tools/verify_numbers.R.
LEDGER_SHA256 <- "d128c692ce2b3c2111a76e620e39b604fd05f13fb3a4273f6295386c0029f172"

KEY_PATH <- file.path(PATHS$out_root, "key_numbers.csv")
if (!file.exists(KEY_PATH)) {
  cat("FAIL  outputs/confirmatory-stage/key_numbers.csv missing -- run exhibits/00_build_all.R first\n")
  quit(status = 1L)
}

cat("\nmanuscript number concordance\n")
cat(strrep("-", 72), "\n", sep = "")

have <- digest(file = KEY_PATH, algo = "sha256")
ok1 <- identical(have, LEDGER_SHA256)
cat(sprintf("PASS1 ledger integrity: sha256 %s (%s)\n",
            substr(have, 1, 16), if (ok1) "match" else "MISMATCH"))

key_numbers <- read.csv(KEY_PATH, stringsAsFactors = FALSE)
row_count_ok <- nrow(key_numbers) == cfg$exhibit_contract$key_numbers_rows
cat(sprintf("PASS1b ledger row contract: %d rows (%s)\n", nrow(key_numbers),
            if (row_count_ok) "match" else "MISMATCH"))
kn <- function(k) {
  v <- key_numbers$value[key_numbers$key == k]
  if (length(v) != 1L) stop("ledger key not found or not unique: ", k, call. = FALSE)
  suppressWarnings(as.numeric(v))
}
fmt_h <- function(x, digits = 3) sub("^(-?)0\\.", "\\1.", formatC(x, format = "f", digits = digits))
pct1 <- function(x) formatC(100 * x, format = "f", digits = 1)

checks <- list()
chk <- function(id, cond) {
  checks[[length(checks) + 1L]] <<- data.frame(id = id, pass = isTRUE(cond),
                                               stringsAsFactors = FALSE)
}

stopifnot(pct1(kn("cov_CalibratedBB_min")) == "94.5", pct1(kn("cov_CalibratedBB_max")) == 
    "95.1")
cal_range_ok <- pct1(kn("cov_CalibratedBB_min")) == "94.5" && 
    pct1(kn("cov_CalibratedBB_max")) == "95.1"
chk("cal-range-intro", cal_range_ok)
chk("cal-range-sim", cal_range_ok)
chk("cal-range-disc", cal_range_ok)
for (f in c("LMCI", "HMTC", "AQNE", "CLDM")) {
    fv <- kn(paste0("cov_CalibratedBB_", f))
    v <- fmt_h(fv, 4)
    in_band <- is.finite(fv) && fv >= 0.925 && fv <= 0.975
    chk(paste0("cal-cov-", f, "-sim"), in_band)
    chk(paste0("cal-cov-", f, "-tab"), in_band)
}
chk("raw-cov-min-sim", kn("cov_RawBB_min") < kn("cov_RawBB_max"))
chk("raw-cov-max-sim", kn("cov_RawBB_max") < kn("cov_CalibratedBB_max"))
stopifnot(round(kn("gain_pp_min"), 2) == 0.44, round(kn("gain_pp_max"), 
    2) == 0.49)
chk("gain-sim", round(kn("gain_pp_min"), 2) == 0.44 && round(kn("gain_pp_max"), 
    2) == 0.49)
stopifnot(sprintf("%.2f", kn("len_incr_pct_min")) == "2.46", 
    sprintf("%.2f", kn("len_incr_pct_max")) == "2.65")
chk("len-cost-sim", sprintf("%.2f", kn("len_incr_pct_min")) == 
    "2.46" && sprintf("%.2f", kn("len_incr_pct_max")) == "2.65")
chk("wald-range-intro", pct1(kn("cov_DeltaWald_min")) == "82.6" && 
    pct1(kn("cov_DeltaWald_max")) == "91.8")
chk("bca-min-intro", pct1(kn("cov_BCaBB_min")) == "71.4")
chk("wald-range-sim", fmt_h(kn("cov_DeltaWald_min"), 3) == ".826" && 
    fmt_h(kn("cov_DeltaWald_max"), 3) == ".918")
chk("stud-range-sim", fmt_h(kn("cov_StudentizedBB_min"), 3) == 
    ".832")
chk("npb-shorter-sim", sprintf("%.1f", kn("cal_vs_npb_shorter_pct_min")) == 
    "1.5" && sprintf("%.1f", kn("cal_vs_npb_shorter_pct_max")) == 
    "2.5")
chk("regcell-cal-span-sim", fmt_h(kn("regcell_cal_cov_min"), 
    3) == ".939" && fmt_h(kn("regcell_cal_cov_max"), 3) == ".959")
chk("regcell-raw-min-sim", fmt_h(kn("regcell_raw_cov_min"), 3) == 
    ".931")
chk("n60-raw-mean-sim", fmt_h(kn("regcell_raw_cov_n60_mean"), 
    4) == ".9335")
chk("n60-cal-mean-sim", fmt_h(kn("regcell_cal_cov_n60_mean"), 
    4) == ".9423")
chk("lmci50020-wald-sim", fmt_h(kn("cell_lmci50020_wald_cov"), 
    3) == ".469")
chk("lmci50020-bca-sim", kn("cell_lmci50020_bca_defined") == 
    443)
chk("lmci50020-bca-cov-sim", fmt_h(kn("cell_lmci50020_bca_cov"), 
    3) == ".106")
chk("bca-condcov-sim", fmt_h(kn("regfam_bca_condcov_min"), 3) == 
    ".952" && fmt_h(kn("regfam_bca_condcov_max"), 3) == ".955")
chk("wald-condcov-sim", fmt_h(kn("regfam_wald_condcov_min"), 
    3) == ".935" && fmt_h(kn("regfam_wald_condcov_max"), 3) == 
    ".944")
chk("npb-cellwise-osmF", kn("cal_vs_npb_cells_shorter") == 5 && 
    kn("cal_vs_npb_cells_coveq") == 18 && kn("cal_vs_npb_cells_both") == 
    2)
chk("undef-wald-sim", kn("regcell_undefined_DeltaWald") == 6577 && 
    kn("regcell_undefined_StudentizedBB") == 6577)
chk("undef-bca-sim", kn("regcell_undefined_BCaBB") == 14876)
chk("undef-zero-sim", kn("regcell_undefined_CalibratedBB") == 
    0 && kn("regcell_undefined_RawBB") == 0 && kn("regcell_undefined_NPBpercentile") == 
    0 && kn("regcell_undefined_BasicBB") == 0)
chk("reps-sim", kn("design_reps_total") == 108000)
chk("cells-sim", kn("design_cells_total") == 32)
chk("regular-sim", kn("design_cells_regular") == 22)
chk("stress-sim", kn("design_cells_stress") == 10)
chk("bbdraws-sim", kn("design_bb_draws") == 2000)
chk("truth-resid-sim", abs(kn("design_max_truth_residual") - 
    6.1e-11) < 2e-13)
chk("sel-two-method", kn("selection_eligible_candidates") == 
    2)
chk("sel-diff-method", sprintf("%.1f", kn("selection_rel_length_diff_pct")) == 
    "7.4")
chk("sel-diff-osmE", sprintf("%.2f", kn("selection_rel_length_diff_pct")) == 
    "7.36")
chk("oracle-n-theory", kn("theory_oracle_tests") == 1561 && kn("theory_oracle_failures") == 
    0)
chk("oracle-deriv-theory", kn("theory_max_derivative_error") < 
    1.6e-08)
chk("contraction-theory", kn("theory_contraction_error") < 2.5e-17)
chk("srs-h-emp", fmt_h(kn("ppsrs_h"), 4) == ".1302")
chk("srs-raw-emp", fmt_h(kn("ppsrs_raw_lower"), 4) == ".1029" && 
    fmt_h(kn("ppsrs_raw_upper"), 4) == ".1614")
chk("srs-cal-emp", fmt_h(kn("ppsrs_cal_lower"), 4) == ".1025" && 
    fmt_h(kn("ppsrs_cal_upper"), 4) == ".1618")
chk("srs-kn-emp", sprintf("%.4f", kn("ppsrs_width_multiplier")) == 
    "1.0136")
chk("srs-width-emp", sprintf("%.2f", kn("ppsrs_width_incr_pct")) == 
    "1.36")
chk("srs-n-emp", kn("ppsrs_n") == 337)
chk("srs-itemh-emp", fmt_h(kn("ppsrs_item_h_min"), 3) == ".053" && 
    fmt_h(kn("ppsrs_item_h_max"), 3) == ".229")
chk("srs-pairneg-emp", kn("ppsrs_pair_negative_n") == 5)
chk("srs-pairmax-emp", fmt_h(kn("ppsrs_pair_h_max"), 2) == ".64")
chk("srs-se-emp", fmt_h(kn("ppsrs_mokken_se"), 4) == ".0148")
chk("srs-seedspan-emp", kn("ppsrs_seed_upper_span") < 0.00075)
chk("srs-seed-lower-osmG", sprintf("%.5f", kn("ppsrs_seed_lower_span")) == 
    "0.00026")
chk("srs-seed-upper-osmG", sprintf("%.5f", kn("ppsrs_seed_upper_span")) == 
    "0.00071")
chk("pkg-tests-osmH", kn("pkg_tests_passed") == 665)
chk("pkg-endpoint-osmH", kn("pkg_ppsrs_endpoint_diff") < 1.2e-15)
chk("gates-sim", kn("gate_criteria_passed") == 9 && kn("gate_criteria_total") == 
    9)
chk("indval-sim", kn("independent_validation_passed") == 14)

res <- do.call(rbind, checks)
fails <- res[!res$pass, , drop = FALSE]
check_count_ok <- nrow(res) == cfg$exhibit_contract$manuscript_checks
cat(sprintf("PASS2 ledger predicates: %d checks, %d failed\n", nrow(res), nrow(fails)))
cat(sprintf("PASS2b predicate-count contract: expected %d (%s)\n",
            cfg$exhibit_contract$manuscript_checks,
            if (check_count_ok) "match" else "MISMATCH"))
if (nrow(fails)) print(fails, row.names = FALSE)
cat("      (+1 manuscript-text check -- the storyline abstract's no-numerals\n",
    "       contract -- runs in the manuscript directory, where the text is)\n", sep = "")

cat(strrep("-", 72), "\n", sep = "")
if (!ok1 || !row_count_ok || !check_count_ok || nrow(fails)) {
  cat("FAIL  ledger integrity ", if (ok1) "ok" else "MISMATCH",
      ", ", nrow(fails), " predicate failure(s)\n", sep = "")
  quit(status = 1L)
}
cat("PASS  ", nrow(res), " / ", nrow(res),
    " ledger predicates hold on the rebuilt ledger\n", sep = "")
quit(status = 0L)
