# ============================================================================
# 01_build_key_numbers.R --- the manuscript number ledger.
#
# Reads ONLY locked artifacts and writes key_numbers.csv: one row per
# REGISTERED headline number appearing in the manuscript text, abstract,
# tables, or figure annotations. Every figure script asserts against this
# ledger before writing output; 99_verify_manuscript_numbers.R re-derives
# the ledger and runs a curated concordance audit of the .tex sources (it
# audits the registered claims, not every numeral in the document).
#
# Never edit key_numbers.csv by hand.
# ============================================================================

source("00_common.R")

rows <- list()
put <- function(key, value, source) {
  rows[[length(rows) + 1L]] <<- data.frame(
    key = key, value = format(value, digits = 15, scientific = FALSE),
    source = source, stringsAsFactors = FALSE
  )
}

REL_FINAL <- "codebase/research/v3/confirmatory-restart/evaluation-runs/fresh-untouched-test-v1/final"
REL_PPSRS <- "codebase/research/v3/empirical-ppsrs/artifacts"

# ---- design constants (SF04 truth lock) ------------------------------------
put("design_cells_total", nrow(sf04), "v3-restart-sf04-truth-lock-v1.csv")
put("design_cells_regular", sum(sf04$evaluation_domain == "PRIMARY_REGULAR"),
    "v3-restart-sf04-truth-lock-v1.csv")
put("design_cells_stress", sum(sf04$evaluation_domain == "STRESS_DIAGNOSTIC"),
    "v3-restart-sf04-truth-lock-v1.csv")
put("design_reps_regular", unique(sf04$replications[sf04$evaluation_domain == "PRIMARY_REGULAR"]),
    "v3-restart-sf04-truth-lock-v1.csv")
put("design_reps_stress", unique(sf04$replications[sf04$evaluation_domain == "STRESS_DIAGNOSTIC"]),
    "v3-restart-sf04-truth-lock-v1.csv")
put("design_reps_total", sum(sf04$replications), "v3-restart-sf04-truth-lock-v1.csv")
put("design_bb_draws", unique(sf04$primary_bb_draws), "v3-restart-sf04-truth-lock-v1.csv")
put("design_n_levels", length(unique(sf04$n)), "v3-restart-sf04-truth-lock-v1.csv")
put("design_j_levels", length(unique(sf04$j)), "v3-restart-sf04-truth-lock-v1.csv")
stopifnot(sum(sf04$replications) == 108000L)

# max |truth residual| across the 32 locked cells (solver audit headline)
put("design_max_truth_residual", max(abs(hx(sf04$truth_residual))),
    "v3-restart-sf04-truth-lock-v1.csv")

# ---- family-level coverage and length --------------------------------------
fam <- family_metrics |>
  select(method_id, family, coverage, mcse, mean_length)

for (m in METHODS$method_id) {
  short <- METHODS$slug[METHODS$method_id == m]
  sub <- fam |> filter(method_id == m)
  for (f in levels(FAMILIES$short)) {
    r <- sub |> filter(family == f)
    put(paste0("cov_", short, "_", f), r$coverage, file.path(REL_FINAL, "family_metrics-v1.csv"))
    put(paste0("mcse_", short, "_", f), r$mcse, file.path(REL_FINAL, "family_metrics-v1.csv"))
    put(paste0("len_", short, "_", f), r$mean_length, file.path(REL_FINAL, "family_metrics-v1.csv"))
  }
  put(paste0("cov_", short, "_min"), min(sub$coverage), file.path(REL_FINAL, "family_metrics-v1.csv"))
  put(paste0("cov_", short, "_max"), max(sub$coverage), file.path(REL_FINAL, "family_metrics-v1.csv"))
}

cal <- fam |> filter(method_id == "P7-FS-WIDTH-RAW-G025-v1")
raw <- fam |> filter(method_id == "CMP-RAW-BB-EQUAL-TAIL-v1")
cmp <- cal |>
  inner_join(raw, by = "family", suffix = c("_cal", "_raw")) |>
  mutate(
    gain_pp = 100 * (coverage_cal - coverage_raw),
    len_incr_pct = 100 * (mean_length_cal / mean_length_raw - 1)
  )
for (i in seq_len(nrow(cmp))) {
  put(paste0("gain_pp_", cmp$family[i]), cmp$gain_pp[i], file.path(REL_FINAL, "family_metrics-v1.csv"))
  put(paste0("len_incr_pct_", cmp$family[i]), cmp$len_incr_pct[i], file.path(REL_FINAL, "family_metrics-v1.csv"))
}
put("gain_pp_min", min(cmp$gain_pp), file.path(REL_FINAL, "family_metrics-v1.csv"))
put("gain_pp_max", max(cmp$gain_pp), file.path(REL_FINAL, "family_metrics-v1.csv"))
put("len_incr_pct_min", min(cmp$len_incr_pct), file.path(REL_FINAL, "family_metrics-v1.csv"))
put("len_incr_pct_max", max(cmp$len_incr_pct), file.path(REL_FINAL, "family_metrics-v1.csv"))

# selected vs NPB percentile family mean length (same-gate comparison)
npb <- fam |> filter(method_id == "CMP-NPB-PERCENTILE-v1")
rel_npb <- cal |>
  inner_join(npb, by = "family", suffix = c("_cal", "_npb")) |>
  mutate(shorter_pct = 100 * (1 - mean_length_cal / mean_length_npb))
put("cal_vs_npb_shorter_pct_min", min(rel_npb$shorter_pct),
    file.path(REL_FINAL, "family_metrics-v1.csv"))
put("cal_vs_npb_shorter_pct_max", max(rel_npb$shorter_pct),
    file.path(REL_FINAL, "family_metrics-v1.csv"))

# ---- gate, validation, eligibility -----------------------------------------
gate <- read_confirmatory("gate_criteria-v1.csv")
put("gate_criteria_total", nrow(gate), file.path(REL_FINAL, "gate_criteria-v1.csv"))
put("gate_criteria_passed", sum(gate$pass), file.path(REL_FINAL, "gate_criteria-v1.csv"))
val <- read_confirmatory("independent-validation-checks-v2.csv")
put("independent_validation_total", nrow(val),
    file.path(REL_FINAL, "independent-validation-checks-v2.csv"))
put("independent_validation_passed", sum(val$status == "PASS"),
    file.path(REL_FINAL, "independent-validation-checks-v2.csv"))
put("same_gate_eligible_n", sum(eligibility$same_gate_eligible),
    file.path(REL_FINAL, "same_gate_eligibility-v1.csv"))

# ---- cell-level headline patterns ------------------------------------------
reg <- cell_metrics |> filter(evaluation_domain == "PRIMARY_REGULAR")
reg_cal <- reg |> filter(method_id == "P7-FS-WIDTH-RAW-G025-v1")
reg_raw <- reg |> filter(method_id == "CMP-RAW-BB-EQUAL-TAIL-v1")
put("regcell_cal_cov_min", min(reg_cal$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_cal_cov_max", max(reg_cal$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_raw_cov_min", min(reg_raw$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_cal_undefined_total", sum(reg_cal$total_undefined_n),
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_raw_undefined_total", sum(reg_raw$total_undefined_n),
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
# small-N (n = 60) regular cells: where the raw undercoverage concentrates
small_raw <- reg_raw |> filter(n == 60)
small_cal <- reg_cal |> filter(n == 60)
put("regcell_raw_cov_n60_min", min(small_raw$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_raw_cov_n60_mean", mean(small_raw$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_cal_cov_n60_mean", mean(small_cal$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
# delta-method Wald at n = 60 (the practice-relevant contrast)
wald_n60 <- reg |> filter(method_id == "CMP-DELTA-IF-WALD-v1", n == 60)
put("regcell_wald_cov_n60_min", min(wald_n60$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regcell_wald_cov_n60_mean", mean(wald_n60$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))
bca_reg <- reg |> filter(method_id == "CMP-BCA-BB-v1")
put("regcell_bca_cov_min", min(bca_reg$coverage), file.path(REL_FINAL, "cell_metrics-v1.csv"))

# family-level CONDITIONAL coverage of the strict-screened Wald/BCa variants
# (covered / defined, from the locked cell metrics): shows the unconditional
# collapse is definedness-driven, not conditional-miscoverage-driven.
cond_family <- function(mid) {
  s <- reg |> filter(method_id == mid) |>
    group_by(family) |>
    summarise(cc = sum(covered_n) / sum(defined_n), .groups = "drop")
  range(s$cc)
}
bca_cc <- cond_family("CMP-BCA-BB-v1")
wald_cc <- cond_family("CMP-DELTA-IF-WALD-v1")
put("regfam_bca_condcov_min", bca_cc[1], file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regfam_bca_condcov_max", bca_cc[2], file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regfam_wald_condcov_min", wald_cc[1], file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("regfam_wald_condcov_max", wald_cc[2], file.path(REL_FINAL, "cell_metrics-v1.csv"))

# cellwise calibrated-vs-NPB tallies (the family-level advantage does NOT
# hold cell by cell; the OSM discloses the exact counts)
cvn <- reg |>
  filter(method_id %in% c("P7-FS-WIDTH-RAW-G025-v1", "CMP-NPB-PERCENTILE-v1")) |>
  select(cell_id, method_id, coverage, conditional_mean_length) |>
  tidyr::pivot_wider(names_from = method_id,
                     values_from = c(coverage, conditional_mean_length))
stopifnot(nrow(cvn) == 22L)
cal_len <- cvn[["conditional_mean_length_P7-FS-WIDTH-RAW-G025-v1"]]
npb_len <- cvn[["conditional_mean_length_CMP-NPB-PERCENTILE-v1"]]
cal_cov <- cvn[["coverage_P7-FS-WIDTH-RAW-G025-v1"]]
npb_cov <- cvn[["coverage_CMP-NPB-PERCENTILE-v1"]]
put("cal_vs_npb_cells_shorter", sum(cal_len < npb_len),
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("cal_vs_npb_cells_coveq", sum(cal_cov >= npb_cov),
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("cal_vs_npb_cells_both", sum(cal_len < npb_len & cal_cov >= npb_cov),
    file.path(REL_FINAL, "cell_metrics-v1.csv"))

# regular-lane definedness by method class (the J-crowding failure mode)
und <- reg |> group_by(method_id) |> summarise(u = sum(total_undefined_n))
for (m in METHODS$method_id) {
  short <- METHODS$slug[METHODS$method_id == m]
  put(paste0("regcell_undefined_", short), und$u[und$method_id == m],
      file.path(REL_FINAL, "cell_metrics-v1.csv"))
}
# the emblematic regular cell: LMCI 500x20, H = .45
c500 <- reg |> filter(family == "LMCI", n == 500, j == 20)
put("cell_lmci50020_cal_cov",
    c500$coverage[c500$method_id == "P7-FS-WIDTH-RAW-G025-v1"],
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("cell_lmci50020_bca_cov",
    c500$coverage[c500$method_id == "CMP-BCA-BB-v1"],
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("cell_lmci50020_bca_defined",
    c500$defined_n[c500$method_id == "CMP-BCA-BB-v1"],
    file.path(REL_FINAL, "cell_metrics-v1.csv"))
put("cell_lmci50020_wald_cov",
    c500$coverage[c500$method_id == "CMP-DELTA-IF-WALD-v1"],
    file.path(REL_FINAL, "cell_metrics-v1.csv"))

# ---- stress headline numbers -----------------------------------------------
st_cal <- stress_evidence |> filter(method_id == "P7-FS-WIDTH-RAW-G025-v1")
put("stress_cal_cov_min", min(st_cal$coverage), file.path(REL_FINAL, "stress_evidence-v1.csv"))
put("stress_cal_undefined_total", sum(st_cal$total_undefined_n),
    file.path(REL_FINAL, "stress_evidence-v1.csv"))
put("stress_cal_scheduled_total", sum(st_cal$scheduled_n),
    file.path(REL_FINAL, "stress_evidence-v1.csv"))
# worst definedness collapse among comparators (analytic studentized, low-N/high-J)
stud <- stress_evidence |>
  filter(method_id == "CMP-ANALYTIC-STUDENTIZED-BB-v1", stress_reason == "LOW_N_HIGH_J")
put("stress_stud_lownhighj_defined_min", min(stud$defined_n),
    file.path(REL_FINAL, "stress_evidence-v1.csv"))
put("stress_stud_lownhighj_scheduled", unique(stud$scheduled_n),
    file.path(REL_FINAL, "stress_evidence-v1.csv"))

# ---- phase-8 selection (development) ---------------------------------------
sel <- jsonlite::read_json(
  file.path(PATHS$validation, "phase08-primary-interval-decision-v1.json"),
  simplifyVector = TRUE
)
stopifnot(identical(sel$selected_candidate_id, "P7-FS-WIDTH-RAW-G025-v1"))
put("selection_eligible_candidates", sel$eligible_primary_candidate_count,
    "phase08-primary-interval-decision-v1.json")
put("selection_rel_length_diff_pct", 100 * sel$relative_length_difference,
    "phase08-primary-interval-decision-v1.json")

# ---- theory numerical verification (phase 3 receipt) -----------------------
th <- jsonlite::read_json(
  file.path(PATHS$receipts_fz, "phase03-theory-ready-validation-receipt-v1.json"),
  simplifyVector = TRUE
)
put("theory_oracle_tests", th$details$numerical_oracle_receipt$derivative_oracle_tests,
    "phase03-theory-ready-validation-receipt-v1.json")
put("theory_oracle_failures", th$details$numerical_oracle_receipt$derivative_oracle_failures,
    "phase03-theory-ready-validation-receipt-v1.json")
put("theory_max_derivative_error", th$details$numerical_oracle_receipt$maximum_derivative_absolute_error,
    "phase03-theory-ready-validation-receipt-v1.json")
put("theory_max_if_centering_error", th$details$numerical_oracle_receipt$maximum_influence_centering_error,
    "phase03-theory-ready-validation-receipt-v1.json")
put("theory_contraction_error", th$details$numerical_oracle_receipt$local_quadratic_contraction_error,
    "phase03-theory-ready-validation-receipt-v1.json")

# ---- PPSRS empirical -------------------------------------------------------
emp <- ppsrs_interval[1, ]
put("ppsrs_n", emp$n, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_j", emp$j, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_h", emp$point_estimate, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_raw_lower", emp$raw_lower, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_raw_upper", emp$raw_upper, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_cal_lower", emp$calibrated_lower, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_cal_upper", emp$calibrated_upper, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_raw_length", emp$raw_length, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_cal_length", emp$calibrated_length, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_width_multiplier", emp$width_multiplier, file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))
put("ppsrs_width_incr_pct", 100 * (emp$width_multiplier - 1),
    file.path(REL_PPSRS, "ppsrs-calibrated-interval-v1.csv"))

put("ppsrs_mokken_h", ppsrs_summary$mokken_scale_H, file.path(REL_PPSRS, "ppsrs-classical-h-summary-v1.csv"))
put("ppsrs_mokken_se", ppsrs_summary$mokken_scale_se, file.path(REL_PPSRS, "ppsrs-classical-h-summary-v1.csv"))
put("ppsrs_impl_diff", abs(ppsrs_summary$scale_H - ppsrs_summary$mokken_scale_H),
    file.path(REL_PPSRS, "ppsrs-classical-h-summary-v1.csv"))

put("ppsrs_item_h_min", min(ppsrs_items$H_i), file.path(REL_PPSRS, "ppsrs-item-h-v1.csv"))
put("ppsrs_item_h_max", max(ppsrs_items$H_i), file.path(REL_PPSRS, "ppsrs-item-h-v1.csv"))
put("ppsrs_pair_negative_n", sum(ppsrs_pairs$H_ij < 0), file.path(REL_PPSRS, "ppsrs-pair-h-v1.csv"))
put("ppsrs_pair_h_max", max(ppsrs_pairs$H_ij), file.path(REL_PPSRS, "ppsrs-pair-h-v1.csv"))
put("ppsrs_pair_h_min", min(ppsrs_pairs$H_ij), file.path(REL_PPSRS, "ppsrs-pair-h-v1.csv"))

# margin range (item p1) for the application description
put("ppsrs_p1_min", min(ppsrs_items$p_1), file.path(REL_PPSRS, "ppsrs-item-h-v1.csv"))
put("ppsrs_p1_max", max(ppsrs_items$p_1), file.path(REL_PPSRS, "ppsrs-item-h-v1.csv"))

# seed sensitivity spans
put("ppsrs_seed_lower_span", diff(range(ppsrs_seed_sens$calibrated_lower)),
    file.path(REL_PPSRS, "ppsrs-seed-sensitivity-v1.csv"))
put("ppsrs_seed_upper_span", diff(range(ppsrs_seed_sens$calibrated_upper)),
    file.path(REL_PPSRS, "ppsrs-seed-sensitivity-v1.csv"))

# BB diagnostics used in text
diagn <- read_empirical("ppsrs-bb-diagnostics-v1.csv")
dv <- function(name) as.numeric(diagn$value[match(name, diagn$diagnostic)])
put("ppsrs_mcse_lower", dv("calibrated_lower_endpoint_MCSE"),
    file.path(REL_PPSRS, "ppsrs-bb-diagnostics-v1.csv"))
put("ppsrs_mcse_upper", dv("calibrated_upper_endpoint_MCSE"),
    file.path(REL_PPSRS, "ppsrs-bb-diagnostics-v1.csv"))
put("ppsrs_min_scale_denominator", dv("minimum_main_draw_scale_denominator"),
    file.path(REL_PPSRS, "ppsrs-bb-diagnostics-v1.csv"))

# ---- package / application gate --------------------------------------------
app <- jsonlite::read_json(
  file.path(PATHS$receipts_fz, "phase11-application-ready-receipt-v1.json"),
  simplifyVector = TRUE
)
put("pkg_tests_passed", app$unit_tests$passed, "phase11-application-ready-receipt-v1.json")
put("pkg_ppsrs_endpoint_diff", app$ppsrs_maximum_endpoint_absolute_difference,
    "phase11-application-ready-receipt-v1.json")

# ---- write ------------------------------------------------------------------
ledger <- do.call(rbind, rows)
stopifnot(!anyDuplicated(ledger$key))
stopifnot(nrow(ledger) == CFG$exhibit_contract$key_numbers_rows)
write.csv(ledger, KEY_PATH, row.names = FALSE)
message("key_numbers.csv written: ", nrow(ledger), " keys")
