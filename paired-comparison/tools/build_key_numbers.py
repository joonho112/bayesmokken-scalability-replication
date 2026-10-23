#!/usr/bin/env python3
"""Build the v5 key-number ledger from the saved results under data/.

Every registered value is read from a saved-result CSV (fresh paired
comparison, sensitivity modules, SRS comparison) and written with its source
file, row key, and column, so that verify_numbers.py can rebuild the ledger
and compare it byte for byte. Historical SF04 values stay in the v3 ledger
(data/key_numbers_v3.csv), whose SHA-256 is asserted separately.

No scientific statistic is recomputed; the only arithmetic is display-level
(percentage points, relative lengths, counts over rows).
"""
from pathlib import Path
import csv, hashlib, json, math, sys

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / "data"
OUT = Path(__file__).resolve().parent / "key_numbers_v5.csv"

IDS = {
    "CalibratedBB": "V4-BB-CAL-G025-T8-v1",
    "RawBB": "V4-BB-ET-T8-v1",
    "NPBpercentile": "V4-NPB-ET-T8-v1",
    "NPBBCa": "V4-NPB-BCA-BOOT-v1",
    "Wald": "V4-MOKKEN-WALD-v1",
    "RP": "V4-MOKKEN-RP-v1",
    "ScrIFWald": "V4-DIAG-SCREENED-IF-WALD-v1",
    "ScrBBBCa": "V4-DIAG-SCREENED-BB-BCA-v1",
}
SLUG = {v: k for k, v in IDS.items()}
FAM = {"DGP-LMCI-v1": "LMCI", "DGP-HMTC-v1": "HMTC", "DGP-AQNE-v1": "AQNE", "DGP-CLDM-v1": "CLDM"}

rows_out = []


def read(name):
    with (DATA / name).open(newline="") as f:
        return list(csv.DictReader(f))


def fnum(x):
    if x is None or x in ("", "NA", "nan"):
        return float("nan")
    return float.fromhex(x) if "0x" in x.lower() else float(x)


def reg(key, value, source, note=""):
    if isinstance(value, float):
        if math.isnan(value):
            raise ValueError(f"NaN for {key}")
        value = repr(value)
    rows_out.append({"key": key, "value": str(value), "source": source, "note": note})


# ---------------------------------------------------------------------------
# Module A aggregates (family and overall), six standard methods + diagnostics
# ---------------------------------------------------------------------------
agg = read("core-aggregates.csv")
for r in agg:
    if r["module"] != "A":
        continue
    dom = "reg" if r["evaluation_domain"] == "PRIMARY_REGULAR" else "stress"
    fam = FAM.get(r["family_group"], "overall")
    slug = SLUG[r["method_id"]]
    pre = f"fresh_{'' if dom == 'reg' else 'stress_'}"
    reg(f"{pre}cov_{slug}_{fam}", fnum(r["coverage"]), "core-aggregates.csv")
    reg(f"{pre}mcse_{slug}_{fam}", fnum(r["coverage_mcse"]), "core-aggregates.csv")
    reg(f"{pre}yield_{slug}_{fam}", fnum(r["interval_yield"]), "core-aggregates.csv")
    if r["defined_length_mean"] not in ("", "NA"):
        reg(f"{pre}len_{slug}_{fam}", fnum(r["defined_length_mean"]), "core-aggregates.csv")

# relative length (calibrated vs raw) by family, regular
fam_len = {}
for r in agg:
    if r["module"] == "A" and r["evaluation_domain"] == "PRIMARY_REGULAR" and r["family_group"] in FAM:
        fam_len[(FAM[r["family_group"]], SLUG[r["method_id"]])] = fnum(r["defined_length_mean"])
rel = {f: 100 * (fam_len[(f, "CalibratedBB")] / fam_len[(f, "RawBB")] - 1) for f in FAM.values()}
for f, v in rel.items():
    reg(f"fresh_len_incr_pct_{f}", v, "core-aggregates.csv", "100*(cal/raw-1), family mean lengths")
reg("fresh_len_incr_pct_max", max(rel.values()), "core-aggregates.csv")
reg("fresh_len_incr_pct_min", min(rel.values()), "core-aggregates.csv")
relnpb = {f: 100 * (fam_len[(f, "CalibratedBB")] / fam_len[(f, "NPBpercentile")] - 1) for f in FAM.values()}
reg("fresh_len_vs_npb_pct_max", max(relnpb.values()), "core-aggregates.csv", "100*(cal/npb-1) family means; negative = shorter")
reg("fresh_len_vs_npb_pct_min", min(relnpb.values()), "core-aggregates.csv")
relbca = {f: 100 * (fam_len[(f, "CalibratedBB")] / fam_len[(f, "NPBBCa")] - 1) for f in FAM.values()}
reg("fresh_len_vs_bca_pct_max", max(relbca.values()), "core-aggregates.csv")
reg("fresh_len_vs_bca_pct_min", min(relbca.values()), "core-aggregates.csv")

# calibrated family coverage min/max (regular)
calfam = [fnum(r["coverage"]) for r in agg if r["module"] == "A" and r["evaluation_domain"] == "PRIMARY_REGULAR"
          and r["family_group"] in FAM and r["method_id"] == IDS["CalibratedBB"]]
reg("fresh_cov_CalibratedBB_fam_min", min(calfam), "core-aggregates.csv")
reg("fresh_cov_CalibratedBB_fam_max", max(calfam), "core-aggregates.csv")
for slug in ("RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
    v = [fnum(r["coverage"]) for r in agg if r["module"] == "A" and r["evaluation_domain"] == "PRIMARY_REGULAR"
         and r["family_group"] in FAM and r["method_id"] == IDS[slug]]
    reg(f"fresh_cov_{slug}_fam_min", min(v), "core-aggregates.csv")
    reg(f"fresh_cov_{slug}_fam_max", max(v), "core-aggregates.csv")
# largest family MCSE among standard methods, regular
mcse = [fnum(r["coverage_mcse"]) for r in agg if r["module"] == "A" and r["evaluation_domain"] == "PRIMARY_REGULAR"
        and r["family_group"] in FAM and r["method_id"] in [IDS[s] for s in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP")]]
reg("fresh_fam_mcse_max_standard", max(mcse), "core-aggregates.csv")

# ---------------------------------------------------------------------------
# Paired aggregates (calibrated minus comparator)
# ---------------------------------------------------------------------------
pagg = read("core-paired-aggregates.csv")
for r in pagg:
    if r["module"] != "A":
        continue
    dom = "" if r["evaluation_domain"] == "PRIMARY_REGULAR" else "stress_"
    fam = FAM.get(r["family_group"], "overall")
    slug = SLUG[r["right_method_id"]]
    reg(f"fresh_{dom}gain_{slug}_{fam}_pp", 100 * fnum(r["coverage_difference"]), "core-paired-aggregates.csv", "pp")
    reg(f"fresh_{dom}gain_{slug}_{fam}_mcse_pp", 100 * fnum(r["coverage_difference_mcse"]), "core-paired-aggregates.csv", "pp")
    reg(f"fresh_{dom}gain_{slug}_{fam}_mclo_pp", 100 * fnum(r["coverage_difference_MC_lower"]), "core-paired-aggregates.csv", "pp")
    reg(f"fresh_{dom}gain_{slug}_{fam}_mchi_pp", 100 * fnum(r["coverage_difference_MC_upper"]), "core-paired-aggregates.csv", "pp")
    if r["common_length_ratio"] not in ("", "NA"):
        reg(f"fresh_{dom}lenratio_{slug}_{fam}", fnum(r["common_length_ratio"]), "core-paired-aggregates.csv")
    reg(f"fresh_{dom}derr_{slug}_{fam}_pp", 100 * fnum(r["absolute_nominal_error_difference"]), "core-paired-aggregates.csv", "pp; positive = farther from .95")

# ---------------------------------------------------------------------------
# Cells (module A): regular extremes, stress cells, standard-method yields
# ---------------------------------------------------------------------------
cells = read("core-cells.csv")
regcal = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS["CalibratedBB"]]
regraw = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS["RawBB"]]
reg("fresh_regcell_cal_cov_min", min(regcal), "core-cells.csv")
reg("fresh_regcell_cal_cov_max", max(regcal), "core-cells.csv")
reg("fresh_regcell_raw_cov_min", min(regraw), "core-cells.csv")
reg("fresh_regcell_raw_cov_max", max(regraw), "core-cells.csv")
for slug in ("NPBpercentile", "NPBBCa", "Wald", "RP"):
    v = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug]]
    reg(f"fresh_regcell_{slug}_cov_min", min(v), "core-cells.csv")
    reg(f"fresh_regcell_{slug}_cov_max", max(v), "core-cells.csv")
    y = [fnum(r["interval_yield"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug]]
    reg(f"fresh_regcell_{slug}_yield_min", min(y), "core-cells.csv")
    u = sum(int(r["undefined_count"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug])
    reg(f"fresh_reg_undefined_{slug}_total", u, "core-cells.csv", "sum over 22 regular cells")
for slug in ("ScrIFWald", "ScrBBBCa"):
    u = sum(int(r["undefined_count"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug])
    reg(f"fresh_reg_undefined_{slug}_total", u, "core-cells.csv")
    v = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug]]
    reg(f"fresh_regcell_{slug}_cov_min", min(v), "core-cells.csv")
reg("fresh_reg_undefined_CalibratedBB_total", sum(int(r["undefined_count"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS["CalibratedBB"]), "core-cells.csv")
reg("fresh_reg_undefined_RawBB_total", sum(int(r["undefined_count"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS["RawBB"]), "core-cells.csv")
# N=60 mean cell coverage raw vs calibrated (regular)
for slug in ("CalibratedBB", "RawBB"):
    v = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug] and r["n"] == "60"]
    reg(f"fresh_regcell_N60_mean_cov_{slug}", sum(v) / len(v), "core-cells.csv", f"mean over {len(v)} N=60 regular cells")
    v = [fnum(r["coverage"]) for r in cells if r["evaluation_domain"] == "PRIMARY_REGULAR" and r["method_id"] == IDS[slug] and r["n"] == "500"]
    reg(f"fresh_regcell_N500_mean_cov_{slug}", sum(v) / len(v), "core-cells.csv", f"mean over {len(v)} N=500 regular cells")

# specific regular cells named in the text
def cell(fam, n, J, slug, col="coverage"):
    for r in cells:
        if FAM[r["family_id"]] == fam and r["n"] == str(n) and r["J"] == str(J) and r["method_id"] == IDS[slug]:
            return fnum(r[col])
    raise KeyError((fam, n, J, slug))

for slug in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
    reg(f"fresh_cell_CLDM60x3_cov_{slug}", cell("CLDM", 60, 3, slug), "core-cells.csv")
    reg(f"fresh_cell_LMCI500x20_cov_{slug}", cell("LMCI", 500, 20, slug), "core-cells.csv")
for slug in ("ScrIFWald", "ScrBBBCa"):
    reg(f"fresh_cell_LMCI500x20_cov_{slug}", cell("LMCI", 500, 20, slug), "core-cells.csv")
    reg(f"fresh_cell_LMCI500x20_yield_{slug}", cell("LMCI", 500, 20, slug, "interval_yield"), "core-cells.csv")

# stress cells
for slug in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
    for fam, n, J, tag in (("CLDM", 120, 3, "CLDM120x3"), ("HMTC", 120, 3, "HMTC120x3"),
                          ("LMCI", 120, 3, "LMCI120x3"), ("AQNE", 120, 3, "AQNE120x3")):
        reg(f"fresh_stress_{tag}_cov_{slug}", cell(fam, n, J, slug), "core-cells.csv")
        reg(f"fresh_stress_{tag}_yield_{slug}", cell(fam, n, J, slug, "interval_yield"), "core-cells.csv")
    reg(f"fresh_stress_lownhighj_cov_min_{slug}", min(cell(f, 60, 20, slug) for f in ("LMCI", "HMTC", "AQNE")), "core-cells.csv", "min over the three low-N/high-J lane cells (LMCI, HMTC, AQNE 60x20)")
    reg(f"fresh_stress_lownhighj_cov_max_{slug}", max(cell(f, 60, 20, slug) for f in ("LMCI", "HMTC", "AQNE")), "core-cells.csv")
    reg(f"fresh_stress_lownhighj_yield_min_{slug}", min(cell(f, 60, 20, slug, "interval_yield") for f in ("LMCI", "HMTC", "AQNE")), "core-cells.csv")
    reg(f"fresh_stress_strongLD_cov_min_{slug}", min(cell("CLDM", 60, 20, slug), cell("CLDM", 500, 10, slug), cell("CLDM", 500, 20, slug)), "core-cells.csv", "three strong-local-dependence CLDM cells")
    reg(f"fresh_stress_strongLD_cov_max_{slug}", max(cell("CLDM", 60, 20, slug), cell("CLDM", 500, 10, slug), cell("CLDM", 500, 20, slug)), "core-cells.csv")
reg("fresh_stress_CLDM120x3_condcov_NPBBCa", cell("CLDM", 120, 3, "NPBBCa", "conditional_coverage"), "core-cells.csv")
reg("fresh_stress_HMTC120x3_defined_CalibratedBB", int(cell("HMTC", 120, 3, "CalibratedBB", "defined_count")), "core-cells.csv")
reg("fresh_stress_HMTC120x3_defined_NPBpercentile", int(cell("HMTC", 120, 3, "NPBpercentile", "defined_count")), "core-cells.csv")
reg("fresh_stress_HMTC120x3_defined_max_standard", int(max(cell("HMTC", 120, 3, m, "defined_count") for m in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"))), "core-cells.csv", "max defined count over the six standard intervals")

# ---------------------------------------------------------------------------
# Paired cells: nominal-error tally across A (32), B (10), C (12) with raw BB
# ---------------------------------------------------------------------------
paired = read("core-paired.csv") + read("B-calibrated-paired-contrasts.csv") + read("C-calibrated-paired-contrasts.csv")
raw_pairs = [r for r in paired if r["right_method_id"] == IDS["RawBB"]]
assert len(raw_pairs) == 54, len(raw_pairs)
worse = sum(1 for r in raw_pairs if fnum(r["absolute_nominal_error_difference"]) > 1e-12)
better = sum(1 for r in raw_pairs if fnum(r["absolute_nominal_error_difference"]) < -1e-12)
same = 54 - worse - better
gains = sum(1 for r in raw_pairs if fnum(r["coverage_difference"]) > 1e-12)
losses = sum(1 for r in raw_pairs if fnum(r["coverage_difference"]) < -1e-12)
reg("tally_conditions_total", 54, "core-paired + B + C paired contrasts")
reg("tally_error_worse", worse, "core-paired + B + C", "|cov-.95| increased after calibration")
reg("tally_error_better", better, "core-paired + B + C")
reg("tally_error_same", same, "core-paired + B + C")
reg("tally_cov_gain", gains, "core-paired + B + C")
reg("tally_cov_loss", losses, "core-paired + B + C")
worse_below = sum(1 for r in raw_pairs if fnum(r["absolute_nominal_error_difference"]) > 1e-12 and fnum(r["coverage_right"]) < 0.95 - 1e-12)
reg("tally_error_worse_raw_below_nominal", worse_below, "core-paired + B + C", "worse cells whose raw coverage was below .95 (widening overshot nominal)")
reg("tally_error_worse_raw_at_or_above", worse - worse_below, "core-paired + B + C", "worse cells whose raw coverage was already at or above .95")
regA = [r for r in read("core-paired.csv") if r["evaluation_domain"] == "PRIMARY_REGULAR"]
# cellwise comparisons vs NPB percentile and BCa in the 22 regular cells
for slug in ("NPBpercentile", "NPBBCa"):
    rs = [r for r in regA if r["right_method_id"] == IDS[slug]]
    assert len(rs) == 22
    reg(f"fresh_regcells_cal_shorter_than_{slug}", sum(1 for r in rs if fnum(r["common_length_ratio"]) < 1), "core-paired.csv", "of 22 regular cells")
    reg(f"fresh_regcells_cal_cov_ge_{slug}", sum(1 for r in rs if fnum(r["coverage_difference"]) >= 0), "core-paired.csv", "of 22")
    reg(f"fresh_regcells_cal_cov_gt_{slug}", sum(1 for r in rs if fnum(r["coverage_difference"]) > 0), "core-paired.csv", "of 22")
    reg(f"fresh_regcells_cal_both_{slug}", sum(1 for r in rs if fnum(r["common_length_ratio"]) < 1 and fnum(r["coverage_difference"]) >= 0), "core-paired.csv", "shorter and at least as covered")
rs = [r for r in regA if r["right_method_id"] == IDS["RawBB"]]
reg("fresh_regcells_gain_raw_min_pp", 100 * min(fnum(r["coverage_difference"]) for r in rs), "core-paired.csv")
reg("fresh_regcells_gain_raw_max_pp", 100 * max(fnum(r["coverage_difference"]) for r in rs), "core-paired.csv")
reg("fresh_regcells_lenratio_raw_min", min(fnum(r["common_length_ratio"]) for r in rs), "core-paired.csv")
reg("fresh_regcells_lenratio_raw_max", max(fnum(r["common_length_ratio"]) for r in rs), "core-paired.csv")


# gains by sample size (regular cells) and the normal-approximation prediction
from collections import defaultdict
byN = defaultdict(list)
for r in regA:
    if r["right_method_id"] == IDS["RawBB"]:
        byN[int(r["n"])].append(100 * fnum(r["coverage_difference"]))
z = 1.959963984540054
phi = math.exp(-z * z / 2) / math.sqrt(2 * math.pi)
for n, v in sorted(byN.items()):
    reg(f"fresh_regcells_gain_raw_meanpp_N{n}", sum(v) / len(v), "core-paired.csv", f"mean over {len(v)} regular cells")
    reg(f"normal_pred_gain_pp_N{n}", 100 * 2 * phi * z * 0.25 / math.sqrt(n), "2*phi(z)*z*gamma/sqrt(n)", "normal-approximation prediction")
reg("normal_pred_gain_coef", 2 * phi * z * 0.25, "2*phi(z)*z*gamma", "coverage gain ~ coef/sqrt(n)")

# ---------------------------------------------------------------------------
# Module B (matched cuts), module C (ties), module D (draws)
# ---------------------------------------------------------------------------
B = read("B-all-method-cells.csv")
for r in B:
    if r["method_id"] in IDS.values() and SLUG[r["method_id"]] in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
        key = f"B_{FAM[r['family_id']]}_N{r['n']}_J{r['J']}_cov_{SLUG[r['method_id']]}"
        reg(key, fnum(r["coverage"]), "B-all-method-cells.csv")
        reg(key.replace("_cov_", "_yield_"), fnum(r["interval_yield"]), "B-all-method-cells.csv")
Bp = read("B-calibrated-paired-contrasts.csv")
for r in Bp:
    if r["right_method_id"] == IDS["RawBB"]:
        reg(f"B_{FAM[r['family_id']]}_N{r['n']}_J{r['J']}_gain_raw_pp", 100 * fnum(r["coverage_difference"]), "B-calibrated-paired-contrasts.csv")
        reg(f"B_{FAM[r['family_id']]}_N{r['n']}_J{r['J']}_gain_raw_mcse_pp", 100 * fnum(r["coverage_difference_mcse"]), "B-calibrated-paired-contrasts.csv")
bj10 = [100 * fnum(r["coverage_difference"]) for r in Bp if r["right_method_id"] == IDS["RawBB"] and r["J"] == "10"]
reg("B_J10_gain_raw_min_pp", min(bj10), "B-calibrated-paired-contrasts.csv")
reg("B_J10_gain_raw_max_pp", max(bj10), "B-calibrated-paired-contrasts.csv")

C = read("C-all-method-cells.csv")
for r in C:
    if r["method_id"] in IDS.values() and SLUG[r["method_id"]] in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
        g = fnum(r["target_standardized_gap"])
        gtag = {0.0: "g0", 0.5: "g05", 2.0: "g2"}[g]
        key = f"C_{FAM[r['family_id']]}_N{r['n']}_{gtag}_cov_{SLUG[r['method_id']]}"
        reg(key, fnum(r["coverage"]), "C-all-method-cells.csv")
        reg(key.replace("_cov_", "_yield_"), fnum(r["interval_yield"]), "C-all-method-cells.csv")
tie = read("C-sample-exact-tie-diagnostics.csv")
for r in tie:
    g = fnum(r["target_standardized_gap"])
    gtag = {0.0: "g0", 0.5: "g05", 2.0: "g2"}[g]
    reg(f"C_{FAM[r['family_id']]}_N{r['n']}_{gtag}_sampletie", fnum(r["sample_exact_tie_proportion"]), "C-sample-exact-tie-diagnostics.csv")
ties = [fnum(r["coverage"]) for r in C if r["exact_population_tie"] == "True" and r["method_id"] == IDS["CalibratedBB"]]
reg("C_exacttie_cal_cov_min", min(ties), "C-all-method-cells.csv")
reg("C_exacttie_cal_cov_max", max(ties), "C-all-method-cells.csv")
yields = [fnum(r["interval_yield"]) for r in C if r["method_id"] in [IDS[s] for s in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP")]]
reg("C_standard_yield_min", min(yields), "C-all-method-cells.csv")
st = [fnum(r["sample_exact_tie_proportion"]) for r in tie]
reg("C_sampletie_min", min(st), "C-sample-exact-tie-diagnostics.csv")
reg("C_sampletie_max", max(st), "C-sample-exact-tie-diagnostics.csv")

D = read("draw-sensitivity.csv")
DT = {"V4D-CORE-CLDM-N0120-J03-H3200": "CLDMboundary", "V4D-CORE-LMCI-N0060-J03-H1500": "LMCI60x3",
      "V4D-MATCHED-LMCI-N0200-J20-H3000": "LMCI200x20", "V4D-TIE-LMCI-N0100-J10-H3000-G0000": "LMCItie"}
for r in D:
    key = f"D_{DT[r['condition_id']]}_B{r['B_draws']}_cov_{SLUG[r['method_id']]}"
    reg(key, fnum(r["coverage"]), "draw-sensitivity.csv")
    reg(key.replace("_cov_", "_mcse_"), fnum(r["coverage_mcse"]), "draw-sensitivity.csv")
    reg(key.replace("_cov_", "_yield_"), fnum(r["interval_yield"]), "draw-sensitivity.csv")
Dp = read("draw-prefix-stability.csv")
for r in Dp:
    if r["inner_id"] == "1" and r["method_id"] == IDS["RawBB"] and r["condition_id"] == "V4D-CORE-CLDM-N0120-J03-H3200" and r["B_draws"] in ("2000", "10000"):
        reg(f"D_CLDMboundary_B{r['B_draws']}_absdiff_lower_RawBB", fnum(r["lower_absolute_difference_mean"]), "draw-prefix-stability.csv")
        reg(f"D_CLDMboundary_B{r['B_draws']}_absdiff_upper_RawBB", fnum(r["upper_absolute_difference_mean"]), "draw-prefix-stability.csv")
    if r["inner_id"] == "1" and r["method_id"] == IDS["CalibratedBB"] and r["condition_id"] == "V4D-CORE-LMCI-N0060-J03-H1500" and r["B_draws"] in ("2000", "10000"):
        reg(f"D_LMCI60x3_B{r['B_draws']}_absdiff_lower_CalibratedBB", fnum(r["lower_absolute_difference_mean"]), "draw-prefix-stability.csv")
        reg(f"D_LMCI60x3_B{r['B_draws']}_absdiff_upper_CalibratedBB", fnum(r["upper_absolute_difference_mean"]), "draw-prefix-stability.csv")
dmax = max(fnum(r["coverage_mcse"]) for r in D)
reg("D_cov_mcse_max", dmax, "draw-sensitivity.csv")

# ---------------------------------------------------------------------------
# SRS (module E) and archived SRS artifacts
# ---------------------------------------------------------------------------
srs = read("srs-comparison.csv")
for r in srs:
    if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] in IDS.values() and SLUG[r["method_id"]] in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"):
        s = SLUG[r["method_id"]]
        reg(f"srs_{s.lower()}_lower", fnum(r["lower"]), "srs-comparison.csv")
        reg(f"srs_{s.lower()}_upper", fnum(r["upper"]), "srs-comparison.csv")
        reg(f"srs_{s.lower()}_length", fnum(r["interval_length"]), "srs-comparison.csv")
    if r["method_id"] == IDS["CalibratedBB"] and r["B_draws"] in ("2000", "10000"):
        reg(f"srs_cal_B{r['B_draws']}_lower", fnum(r["lower"]), "srs-comparison.csv")
        reg(f"srs_cal_B{r['B_draws']}_upper", fnum(r["upper"]), "srs-comparison.csv")
# aliases used by figure scripts
cal = next(r for r in srs if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] == IDS["CalibratedBB"])
rp = next(r for r in srs if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] == IDS["RP"])
raw = next(r for r in srs if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] == IDS["RawBB"])
reg("srs_cal_lower", fnum(cal["lower"]), "srs-comparison.csv")
reg("srs_cal_upper", fnum(cal["upper"]), "srs-comparison.csv")
reg("ppsrs_h", fnum(cal["point_estimate"]), "srs-comparison.csv")
reg("srs_n", 337, "srs-comparison.csv")
kn_ = 1 + 0.25 / math.sqrt(337)
reg("srs_width_multiplier", kn_, "1 + .25/sqrt(337)")
reg("srs_width_incr_pct", 100 * (kn_ - 1), "1 + .25/sqrt(337)")
reg("srs_cal_raw_ratio_check", fnum(cal["interval_length"]) / fnum(raw["interval_length"]), "srs-comparison.csv", "must equal width multiplier")
upper_max = max(fnum(r["upper"]) for r in srs if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] in [IDS[s] for s in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP")])
reg("srs_standard_upper_max", upper_max, "srs-comparison.csv")
lower_min = min(fnum(r["lower"]) for r in srs if r["reporting_role"] == "PRIMARY_B50000" and r["method_id"] in [IDS[s] for s in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP")])
reg("srs_standard_lower_min", lower_min, "srs-comparison.csv")

items = read("ppsrs-item-h-v1.csv")
reg("ppsrs_item_h_max", max(fnum(r["H_i"]) for r in items), "ppsrs-item-h-v1.csv")
reg("ppsrs_item_h_min", min(fnum(r["H_i"]) for r in items), "ppsrs-item-h-v1.csv")
pairs = read("ppsrs-pair-h-v1.csv")
reg("ppsrs_pair_negative_n", sum(1 for r in pairs if fnum(r["H_ij"]) < 0), "ppsrs-pair-h-v1.csv")
reg("ppsrs_pair_h_max", max(fnum(r["H_ij"]) for r in pairs), "ppsrs-pair-h-v1.csv")
reg("ppsrs_pair_h_min", min(fnum(r["H_ij"]) for r in pairs), "ppsrs-pair-h-v1.csv")
seeds = read("ppsrs-seed-sensitivity-v1.csv")
for r in seeds:
    reg(f"ppsrs_seed_{r['seed']}_cal_lower", fnum(r["calibrated_lower"]), "ppsrs-seed-sensitivity-v1.csv")
    reg(f"ppsrs_seed_{r['seed']}_cal_upper", fnum(r["calibrated_upper"]), "ppsrs-seed-sensitivity-v1.csv")
lo = [fnum(r["calibrated_lower"]) for r in seeds]; up = [fnum(r["calibrated_upper"]) for r in seeds]
reg("ppsrs_seed_lower_range", max(lo) - min(lo), "ppsrs-seed-sensitivity-v1.csv")
reg("ppsrs_seed_upper_range", max(up) - min(up), "ppsrs-seed-sensitivity-v1.csv")
reg("ppsrs_seed_endpoint_move_max", max(max(lo) - min(lo), max(up) - min(up)), "ppsrs-seed-sensitivity-v1.csv")
dsens = read("ppsrs-draw-count-sensitivity-v1.csv")
for r in dsens:
    reg(f"ppsrs_prefix_{r['draws']}_cal_lower", fnum(r["calibrated_lower"]), "ppsrs-draw-count-sensitivity-v1.csv")
    reg(f"ppsrs_prefix_{r['draws']}_cal_upper", fnum(r["calibrated_upper"]), "ppsrs-draw-count-sensitivity-v1.csv")

# status inventory
groups = read("all-status-warning-groups.csv")
tot_rows = sum(int(r["actual_outer_rows"]) for r in groups)
reg("status_groups_total", len(groups), "all-status-warning-groups.csv")
reg("status_rows_total", tot_rows, "all-status-warning-groups.csv")
ok = 0
for r in groups:
    for s, n in json.loads(r["status_counts"]).items():
        if s in ("OK", "OK_WITH_UNDEFINED_DRAWS", "OK_WITH_WARNINGS"):
            ok += n
reg("status_rows_ok", ok, "all-status-warning-groups.csv")
reg("status_rows_nonproduced", tot_rows - ok, "all-status-warning-groups.csv")


# ---------------------------------------------------------------------------
# Confirmatory stage (historical SF04 summaries; hex-float files)
# ---------------------------------------------------------------------------
HID = {"CalibratedBB": "P7-FS-WIDTH-RAW-G025-v1", "RawBB": "CMP-RAW-BB-EQUAL-TAIL-v1", "NPBpercentile": "CMP-NPB-PERCENTILE-v1",
       "BasicBB": "CMP-BASIC-BB-v1", "StudentizedBB": "CMP-ANALYTIC-STUDENTIZED-BB-v1", "BCaBB": "CMP-BCA-BB-v1", "DeltaWald": "CMP-DELTA-IF-WALD-v1"}
HSLUG = {v: k for k, v in HID.items()}
hfam = read("historical-sf04-family_metrics-v1.csv")
H = {}
for r in hfam:
    H[(HSLUG[r["method_id"]], FAM[r["family_id"]])] = (fnum(r["family_macro_unconditional_coverage"]), fnum(r["family_macro_coverage_mcse"]), fnum(r["family_equal_cell_conditional_mean_length"]))
for (slug, fam), (c, m, l) in H.items():
    reg(f"hist_cov_{slug}_{fam}", c, "historical-sf04-family_metrics-v1.csv")
    reg(f"hist_mcse_{slug}_{fam}", m, "historical-sf04-family_metrics-v1.csv")
    reg(f"hist_len_{slug}_{fam}", l, "historical-sf04-family_metrics-v1.csv")
reg("hist_mcse_max", max(v[1] for v in H.values()), "historical-sf04-family_metrics-v1.csv")
reg("hist_mcse_min", min(v[1] for v in H.values()), "historical-sf04-family_metrics-v1.csv")
lift = {f: 100 * (H[("CalibratedBB", f)][0] - H[("RawBB", f)][0]) for f in FAM.values()}
for f, v in lift.items():
    reg(f"hist_lift_pp_{f}", v, "historical-sf04-family_metrics-v1.csv", "100*(cal-raw)")
reg("hist_lift_pp_min", min(lift.values()), "historical-sf04-family_metrics-v1.csv")
reg("hist_lift_pp_max", max(lift.values()), "historical-sf04-family_metrics-v1.csv")
hl = {f: 100 * (H[("CalibratedBB", f)][2] / H[("RawBB", f)][2] - 1) for f in FAM.values()}
reg("hist_len_incr_pct_min", min(hl.values()), "historical-sf04-family_metrics-v1.csv")
reg("hist_len_incr_pct_max", max(hl.values()), "historical-sf04-family_metrics-v1.csv")
hn = {f: 100 * (H[("CalibratedBB", f)][2] / H[("NPBpercentile", f)][2] - 1) for f in FAM.values()}
reg("hist_len_vs_npb_pct_min", min(hn.values()), "historical-sf04-family_metrics-v1.csv", "negative = calibrated shorter")
reg("hist_len_vs_npb_pct_max", max(hn.values()), "historical-sf04-family_metrics-v1.csv")
for slug in HID:
    v = [H[(slug, f)][0] for f in FAM.values()]
    reg(f"hist_cov_{slug}_fam_min", min(v), "historical-sf04-family_metrics-v1.csv")
    reg(f"hist_cov_{slug}_fam_max", max(v), "historical-sf04-family_metrics-v1.csv")
eff = read("cell-efficiency.csv")
reg("hist_cells_cal_shorter_than_npb", sum(1 for r in eff if r["cal_shorter"] == "TRUE"), "cell-efficiency.csv", "of 22")
reg("hist_cells_cal_cov_ge_npb", sum(1 for r in eff if r["cal_at_least_as_covered"] == "TRUE"), "cell-efficiency.csv", "of 22")
reg("hist_cells_cal_both", sum(1 for r in eff if r["both"] == "TRUE"), "cell-efficiency.csv", "of 22")
hs = read("stress-audit.csv")
def hcell(fam, n, j, slug, col="coverage"):
    for r in hs:
        if FAM[r["family_id"]] == fam and r["n"] == str(n) and r["j"] == str(j) and r["method_id"] == HID[slug]:
            return fnum(r[col])
    raise KeyError((fam, n, j, slug))
for slug in ("CalibratedBB", "RawBB", "BasicBB", "NPBpercentile"):
    reg(f"hist_stress_CLDM120x3_cov_{slug}", hcell("CLDM", 120, 3, slug), "stress-audit.csv")
    reg(f"hist_stress_CLDM120x3_defined_{slug}", int(hcell("CLDM", 120, 3, slug, "defined")), "stress-audit.csv")
sld = [hcell("CLDM", 60, 20, "CalibratedBB"), hcell("CLDM", 500, 10, "CalibratedBB"), hcell("CLDM", 500, 20, "CalibratedBB")]
reg("hist_stress_strongLD_cov_CalibratedBB_sorted", ", ".join(f"{x:.4f}" for x in sorted(sld)), "stress-audit.csv", "three strong-LD CLDM cells")
reg("hist_stress_strongLD_cov_min_RawBB", min(hcell("CLDM", 60, 20, "RawBB"), hcell("CLDM", 500, 10, "RawBB"), hcell("CLDM", 500, 20, "RawBB")), "stress-audit.csv")
reg("hist_stress_studentized_lownhighj_defined_min", int(min(hcell(f, 60, 20, "StudentizedBB", "defined") for f in ("LMCI", "HMTC", "AQNE"))), "stress-audit.csv")
reg("hist_stress_HMTC120x3_defined_max", int(max(hcell("HMTC", 120, 3, s, "defined") for s in HID)), "stress-audit.csv")

# ---------------------------------------------------------------------------
# write
# ---------------------------------------------------------------------------
keys = [r["key"] for r in rows_out]
dups = {k for k in keys if keys.count(k) > 1}
if dups:
    sys.exit(f"duplicate ledger keys: {sorted(dups)}")
with OUT.open("w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=["key", "value", "source", "note"])
    w.writeheader(); w.writerows(rows_out)
sha = hashlib.sha256(OUT.read_bytes()).hexdigest()
print(f"wrote {OUT.name}: {len(rows_out)} keys, sha256 {sha[:16]}")
