# ============================================================================
# 99_verify_manuscript_numbers.R --- the pre-submission number audit.
#
# Two passes:
#   PASS 1 (ledger integrity): re-derive every key in key_numbers.csv from
#           the locked artifacts (by re-sourcing the builder into a temp
#           file) and confirm nothing drifted.
#   PASS 2 (manuscript concordance): for a curated registry of headline
#           numbers, confirm that the exact string in the .tex sources
#           matches the value implied by the ledger.
#
# Exit status is nonzero on any failure. Run before every submission build.
# ============================================================================

source("00_common.R")
stopifnot(file.exists(KEY_PATH))

# ---- PASS 1: ledger re-derivation ------------------------------------------
old <- read.csv(KEY_PATH, stringsAsFactors = FALSE)
tmp <- tempfile(fileext = ".csv")
ok1 <- local({
  env <- new.env()
  KEY_PATH_ORIG <- KEY_PATH
  # re-run the builder with output redirected
  builder <- readLines("01_build_key_numbers.R")
  builder <- gsub('write.csv(ledger, KEY_PATH, row.names = FALSE)',
                  sprintf('write.csv(ledger, "%s", row.names = FALSE)', tmp),
                  builder, fixed = TRUE)
  writeLines(builder, con = (tf <- tempfile(fileext = ".R")))
  sys.source(tf, envir = env)
  new <- read.csv(tmp, stringsAsFactors = FALSE)
  same_keys <- identical(sort(old$key), sort(new$key))
  m <- merge(old, new, by = "key")
  drift <- abs(as.numeric(m$value.x) - as.numeric(m$value.y))
  max_drift <- max(drift)
  cat(sprintf("PASS1 ledger: %d keys, same set = %s, max drift = %.3g\n",
              nrow(m), same_keys, max_drift))
  same_keys && max_drift < 1e-9
})

# ---- PASS 2: manuscript concordance ----------------------------------------
tex <- function(path) {
  x <- paste(readLines(file.path("..", path), warn = FALSE), collapse = " ")
  gsub("[[:space:]]+", " ", x)   # collapse wrapping so needles are stable
}
SRC <- list(
  intro = tex("sections/01_introduction.tex"),
  theory = tex("sections/03_theory.tex"),
  method = tex("sections/04_method.tex"),
  sim = tex("sections/06_simulation.tex"),
  emp = tex("sections/07_empirical.tex"),
  disc = tex("sections/08_discussion.tex"),
  abstract = tex("frontmatter/abstract.tex"),
  tab3 = tex("floats/tab3_family.tex"),
  tab4 = tex("floats/tab4_srs.tex"),
  osmB = tex("online-supplemental-materials/appendices/appendix_B.tex"),
  osmC = tex("online-supplemental-materials/appendices/appendix_C.tex"),
  osmD = tex("online-supplemental-materials/appendices/appendix_D.tex"),
  osmE = tex("online-supplemental-materials/appendices/appendix_E.tex"),
  osmF = tex("online-supplemental-materials/appendices/appendix_F.tex"),
  osmG = tex("online-supplemental-materials/appendices/appendix_G.tex"),
  osmH = tex("online-supplemental-materials/appendices/appendix_H.tex")
)

checks <- list()
# No default condition (round-2 hardening): every check must supply an
# explicit predicate binding the needle to ledger/protocol values.
chk <- function(id, where, needle, cond) {
  found <- grepl(needle, SRC[[where]], fixed = TRUE)
  checks[[length(checks) + 1L]] <<- data.frame(
    id = id, where = where, needle = needle,
    pass = found && isTRUE(cond)
  )
}
pct1 <- function(x) formatC(100 * x, format = "f", digits = 1)

# -- coverage range (abstract, intro, sim, disc)
stopifnot(pct1(kn("cov_CalibratedBB_min")) == "94.5",
          pct1(kn("cov_CalibratedBB_max")) == "95.1")
cal_range_ok <- pct1(kn("cov_CalibratedBB_min")) == "94.5" &&
  pct1(kn("cov_CalibratedBB_max")) == "95.1"
chk("cal-range-abstract", "abstract", "94.5\\%--95.1\\%", cal_range_ok)
chk("cal-range-intro", "intro", "$94.5\\%$ to $95.1\\%$", cal_range_ok)
chk("cal-range-sim", "sim", "range of $94.5\\%$ to $95.1\\%$", cal_range_ok)
chk("cal-range-disc", "disc", "$94.5\\%$ to $95.1\\%$", cal_range_ok)

# -- family coverages (sim text + table)
for (f in c("LMCI", "HMTC", "AQNE", "CLDM")) {
  fv <- kn(paste0("cov_CalibratedBB_", f))
  v <- fmt_h(fv, 4)
  in_band <- is.finite(fv) && fv >= 0.925 && fv <= 0.975
  chk(paste0("cal-cov-", f, "-sim"), "sim", paste0("$", v, "$ (", f, ")"), in_band)
  chk(paste0("cal-cov-", f, "-tab"), "tab3", v, in_band)
}
chk("raw-cov-min-sim", "sim", fmt_h(kn("cov_RawBB_min"), 4),
    kn("cov_RawBB_min") < kn("cov_RawBB_max"))
chk("raw-cov-max-sim", "sim", fmt_h(kn("cov_RawBB_max"), 4),
    kn("cov_RawBB_max") < kn("cov_CalibratedBB_max"))

# -- gains and length costs
stopifnot(round(kn("gain_pp_min"), 2) == 0.44,
          round(kn("gain_pp_max"), 2) == 0.49)
chk("gain-sim", "sim", "$+0.44$ to $+0.49$ percentage",
    round(kn("gain_pp_min"), 2) == 0.44 && round(kn("gain_pp_max"), 2) == 0.49)
stopifnot(sprintf("%.2f", kn("len_incr_pct_min")) == "2.46",
          sprintf("%.2f", kn("len_incr_pct_max")) == "2.65")
chk("len-cost-sim", "sim", "$2.46\\%$ to $2.65\\%$",
    sprintf("%.2f", kn("len_incr_pct_min")) == "2.46" &&
      sprintf("%.2f", kn("len_incr_pct_max")) == "2.65")

# -- comparator ranges
chk("wald-range-abstract", "abstract", "82.6\\%--91.8\\%",
    pct1(kn("cov_DeltaWald_min")) == "82.6" &&
      pct1(kn("cov_DeltaWald_max")) == "91.8")
chk("wald-range-sim", "sim", "$.826$ to $.918$",
    fmt_h(kn("cov_DeltaWald_min"), 3) == ".826" &&
      fmt_h(kn("cov_DeltaWald_max"), 3) == ".918")
chk("stud-range-sim", "sim", "$.832$ to $.929$",
    fmt_h(kn("cov_StudentizedBB_min"), 3) == ".832")
chk("bca-min-abstract", "abstract", "71.4\\%",
    pct1(kn("cov_BCaBB_min")) == "71.4")
chk("npb-shorter-sim", "sim", "$1.5\\%$ to $2.5\\%$",
    sprintf("%.1f", kn("cal_vs_npb_shorter_pct_min")) == "1.5" &&
      sprintf("%.1f", kn("cal_vs_npb_shorter_pct_max")) == "2.5")

# -- cell-level statements
chk("regcell-cal-span-sim", "sim", "$.939$ to $.959$",
    fmt_h(kn("regcell_cal_cov_min"), 3) == ".939" &&
      fmt_h(kn("regcell_cal_cov_max"), 3) == ".959")
chk("regcell-raw-min-sim", "sim", "minimum is $.931$",
    fmt_h(kn("regcell_raw_cov_min"), 3) == ".931")
chk("n60-raw-mean-sim", "sim", "$.9335$ (raw)",
    fmt_h(kn("regcell_raw_cov_n60_mean"), 4) == ".9335")
chk("n60-cal-mean-sim", "sim", "$.9423$",
    fmt_h(kn("regcell_cal_cov_n60_mean"), 4) == ".9423")
chk("lmci50020-wald-sim", "sim", "covered $.469$",
    fmt_h(kn("cell_lmci50020_wald_cov"), 3) == ".469")
chk("lmci50020-bca-sim", "sim", "443 of 4{,}000",
    kn("cell_lmci50020_bca_defined") == 443)
chk("lmci50020-bca-cov-sim", "sim", "coverage of $.106$",
    fmt_h(kn("cell_lmci50020_bca_cov"), 3) == ".106")
chk("bca-condcov-sim", "sim", "the screened BCa covered $.952$ to $.955$",
    fmt_h(kn("regfam_bca_condcov_min"), 3) == ".952" &&
      fmt_h(kn("regfam_bca_condcov_max"), 3) == ".955")
chk("wald-condcov-sim", "sim", "the screened Wald $.935$ to $.944$",
    fmt_h(kn("regfam_wald_condcov_min"), 3) == ".935" &&
      fmt_h(kn("regfam_wald_condcov_max"), 3) == ".944")
chk("npb-cellwise-osmF", "osmF",
    "shorter in 5 and at least as well covered in 18 of the 22 regular cells, with both simultaneously in 2",
    kn("cal_vs_npb_cells_shorter") == 5 &&
      kn("cal_vs_npb_cells_coveq") == 18 &&
      kn("cal_vs_npb_cells_both") == 2)
chk("undef-wald-sim", "sim", "6{,}577",
    kn("regcell_undefined_DeltaWald") == 6577 &&
      kn("regcell_undefined_StudentizedBB") == 6577)
chk("undef-bca-sim", "sim", "14{,}876",
    kn("regcell_undefined_BCaBB") == 14876)
chk("undef-zero-sim", "sim", "\\emph{zero} undefined",
    kn("regcell_undefined_CalibratedBB") == 0 &&
      kn("regcell_undefined_RawBB") == 0 &&
      kn("regcell_undefined_NPBpercentile") == 0 &&
      kn("regcell_undefined_BasicBB") == 0)

# -- design constants
chk("reps-sim", "sim", "108{,}000 replications",
    kn("design_reps_total") == 108000)
chk("cells-sim", "sim", "32 cells", kn("design_cells_total") == 32)
chk("regular-sim", "sim", "22", kn("design_cells_regular") == 22)
chk("stress-sim", "sim", "10", kn("design_cells_stress") == 10)
chk("bbdraws-sim", "sim", "$B = 2{,}000$", kn("design_bb_draws") == 2000)
chk("truth-resid-sim", "sim", "$6.1\\times10^{-11}$",
    abs(kn("design_max_truth_residual") - 6.100e-11) < 2e-13)

# -- selection facts
chk("sel-two-method", "method", "two primary candidates",
    kn("selection_eligible_candidates") == 2)
chk("sel-diff-method", "method", "$7.4\\%$ shorter",
    sprintf("%.1f", kn("selection_rel_length_diff_pct")) == "7.4")
chk("sel-diff-osmE", "osmE", "$7.36\\%$ shorter",
    sprintf("%.2f", kn("selection_rel_length_diff_pct")) == "7.36")

# -- theory oracle facts
chk("oracle-n-theory", "theory", "1{,}561 checks",
    kn("theory_oracle_tests") == 1561 && kn("theory_oracle_failures") == 0)
chk("oracle-deriv-theory", "theory", "1.6 \\times 10^{-8}",
    kn("theory_max_derivative_error") < 1.6e-8)
chk("contraction-theory", "theory", "$2.4 \\times 10^{-17}$",
    kn("theory_contraction_error") < 2.5e-17)

# -- PPSRS numbers
chk("srs-h-emp", "emp", "$\\Hhat = .1302$",
    fmt_h(kn("ppsrs_h"), 4) == ".1302")
chk("srs-raw-emp", "emp", "$[.1029, .1614]$",
    fmt_h(kn("ppsrs_raw_lower"), 4) == ".1029" &&
      fmt_h(kn("ppsrs_raw_upper"), 4) == ".1614")
chk("srs-cal-emp", "emp", "$[.1025, .1618]$",
    fmt_h(kn("ppsrs_cal_lower"), 4) == ".1025" &&
      fmt_h(kn("ppsrs_cal_upper"), 4) == ".1618")
chk("srs-kn-emp", "emp", "1.0136",
    sprintf("%.4f", kn("ppsrs_width_multiplier")) == "1.0136")
chk("srs-width-emp", "emp", "+1.36\\%",
    sprintf("%.2f", kn("ppsrs_width_incr_pct")) == "1.36")
chk("srs-n-emp", "emp", "$n = 337$", kn("ppsrs_n") == 337)
chk("srs-itemh-emp", "emp", "$.053$ to $.229$",
    fmt_h(kn("ppsrs_item_h_min"), 3) == ".053" &&
      fmt_h(kn("ppsrs_item_h_max"), 3) == ".229")
chk("srs-pairneg-emp", "emp", "five of 55",
    kn("ppsrs_pair_negative_n") == 5)
chk("srs-pairmax-emp", "emp", "$\\Hij = .64$",
    fmt_h(kn("ppsrs_pair_h_max"), 2) == ".64")
chk("srs-se-emp", "emp", "$.0148$",
    fmt_h(kn("ppsrs_mokken_se"), 4) == ".0148")
chk("srs-seedspan-emp", "emp", ".0007",
    kn("ppsrs_seed_upper_span") < 0.00075)
chk("srs-seed-lower-osmG", "osmG", "$.00026$",
    sprintf("%.5f", kn("ppsrs_seed_lower_span")) == "0.00026")
chk("srs-seed-upper-osmG", "osmG", "$.00071$",
    sprintf("%.5f", kn("ppsrs_seed_upper_span")) == "0.00071")

# -- package facts
chk("pkg-tests-method", "method", "665 unit tests",
    kn("pkg_tests_passed") == 665)
chk("pkg-endpoint-method", "method", "1.1 \\times 10^{-15}",
    kn("pkg_ppsrs_endpoint_diff") < 1.2e-15)
chk("pkg-tests-osmH", "osmH", "665 unit tests",
    kn("pkg_tests_passed") == 665)

# -- gates and validation
chk("gates-sim", "sim", "nine blocking gates",
    kn("gate_criteria_passed") == 9 && kn("gate_criteria_total") == 9)
chk("indval-sim", "sim", "14 of 14",
    kn("independent_validation_passed") == 14)

# ---- report -----------------------------------------------------------------
res <- do.call(rbind, checks)
fails <- res[!res$pass, , drop = FALSE]
cat(sprintf("PASS2 manuscript: %d checks, %d failed\n", nrow(res), nrow(fails)))
if (nrow(fails)) print(fails, row.names = FALSE)

if (!ok1 || nrow(fails)) {
  stop("NUMBER VERIFICATION FAILED")
} else {
  cat("ALL NUMBER CHECKS PASSED\n")
}
