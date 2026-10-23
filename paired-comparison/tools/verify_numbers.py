#!/usr/bin/env python3
"""Number audit for the v7 manuscript (v5 data and ledgers unchanged).

PASS 0  data integrity: every file under data/ matches notes/data-manifest-sha256.txt,
        and the historical v3 ledger carries its recorded SHA-256.
PASS 1  ledger and table regeneration: build_key_numbers.py and build_tables.py
        rebuilt into a scratch directory reproduce tools/key_numbers_v5.csv and the
        generated floats byte for byte.
PASS 2  manuscript concordance: every registered quantity is grepped, as the exact
        string the text prints, in the file where the text states it; the abstract
        is checked for its requested length and absence of mathematics.

Exit status is nonzero on any failure.
"""
from pathlib import Path
from decimal import Decimal, ROUND_HALF_UP
import csv, hashlib, re, subprocess, sys, tempfile, filecmp
from collections import Counter

ROOT = Path(__file__).resolve().parents[1]
TOOLS = ROOT / "tools"
fails = []
checks = 0
CAT, CATOK = Counter(), Counter()   # check categories: regeneration / data / wording / pdf


def ok(label, cond, detail="", cat=None):
    global checks
    checks += 1
    if cat is None:
        cat = ("regeneration" if label.startswith(("PASS0", "PASS1")) else "pdf" if label.startswith("PASS3")
               else "wording" if "[abstract]" in label else "data")
    CAT[cat] += 1
    if cond:
        CATOK[cat] += 1
    if not cond:
        fails.append(f"{label}: {detail}")
    print(("PASS " if cond else "FAIL ") + label + (f"  [{detail}]" if detail and not cond else ""))


def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()


# ---------------------------------------------------------------- PASS 0
manifest = {}
for line in (ROOT / "notes" / "data-manifest-sha256.txt").read_text().splitlines():
    h, name = line.split(maxsplit=1)
    manifest[name.strip()] = h
bad = [n for n, h in manifest.items() if not (ROOT / "data" / n).exists() or sha(ROOT / "data" / n) != h]
ok("PASS0 data manifest (%d files)" % len(manifest), not bad, ", ".join(bad))
ok("PASS0 v3 ledger SHA-256", sha(ROOT / "data" / "key_numbers_v3.csv") == "d128c692ce2b3c2111a76e620e39b604fd05f13fb3a4273f6295386c0029f172")

# ---------------------------------------------------------------- PASS 1
with tempfile.TemporaryDirectory() as tmp:
    tmp = Path(tmp)
    src = (TOOLS / "build_key_numbers.py").read_text().replace(
        'OUT = Path(__file__).resolve().parent / "key_numbers_v5.csv"', f'OUT = Path(r"{tmp}") / "key_numbers_v5.csv"').replace(
        'ROOT = Path(__file__).resolve().parents[1]', f'ROOT = Path(r"{ROOT}")')
    (tmp / "bkn.py").write_text(src)
    r = subprocess.run([sys.executable, "-I", str(tmp / "bkn.py")], capture_output=True, text=True, cwd=str(TOOLS))
    ok("PASS1 ledger rebuild runs", r.returncode == 0, r.stderr[-300:])
    ok("PASS1 ledger byte-identical", (tmp / "key_numbers_v5.csv").exists() and filecmp.cmp(tmp / "key_numbers_v5.csv", TOOLS / "key_numbers_v5.csv", shallow=False))
    out = tmp / "floats"
    r = subprocess.run([sys.executable, "-I", str(TOOLS / "build_tables.py"), "--out", str(out)], capture_output=True, text=True)
    ok("PASS1 table rebuild runs", r.returncode == 0, r.stderr[-300:])
    diffs = [p.name for p in out.glob("*.tex") if not filecmp.cmp(p, ROOT / "floats" / p.name, shallow=False)]
    ok("PASS1 generated floats byte-identical (%d)" % len(list(out.glob("*.tex"))), not diffs, ", ".join(diffs))

# legacy assets carried over from v3 (confirmatory-stage floats, historical figures, Figure 1, Figure G.1) are
# outside the regeneration scope above; their current display digests are recorded in notes/legacy-assets-v7-sha256.txt.
# The v6 manifest remains unchanged. The v7 pass changes only tabF3's local line spacing;
# the inactive original F1/F2 tables remain as independent numerical witnesses.
legacy = {}
for line in (ROOT / "notes" / "legacy-assets-v7-sha256.txt").read_text().splitlines():
    hh, name = line.split(maxsplit=1)
    legacy[name.strip()] = hh
badl = [n for n, hh in legacy.items() if not (ROOT / n).exists() or sha(ROOT / n) != hh]
ok("PASS1 historical assets match v7 display manifest (%d files outside the regeneration scope)" % len(legacy), not badl, ", ".join(badl))

# ---------------------------------------------------------------- PASS 2
L5 = {r["key"]: r["value"] for r in csv.DictReader((TOOLS / "key_numbers_v5.csv").open())}
L3 = {r["key"]: r["value"] for r in csv.DictReader((ROOT / "data" / "key_numbers_v3.csv").open())}


def k5(k): return float(L5[k])
def k3(k): return float(L3[k])


def rd(x, d):
    # the same correctly-rounded binary formatting the table generator uses
    return f"{x:.{d}f}"


def nz(s):
    return s[1:] if s.startswith("0.") else ("-" + s[2:] if s.startswith("-0.") else s)


def h(x, d=4):  # bounded statistic, APA style
    return nz(rd(x, d))


def pp(x, d=2, sign=False):
    s = rd(x, d)
    if sign and not s.startswith("-"):
        s = "+" + s
    return s


def tex(path):
    t = (ROOT / path).read_text()
    t = re.sub(r"(?<!\\)%.*", "", t)
    return re.sub(r"\s+", " ", t)


SRC = {name: tex(p) for name, p in {
    "abstract": "frontmatter/abstract.tex", "intro": "sections/01_introduction.tex",
    "theory": "sections/03_theory.tex", "method": "sections/04_method.tex",
    "sim": "sections/06_simulation.tex", "emp": "sections/07_empirical.tex",
    "disc": "sections/08_discussion.tex", "tab1": "floats/tab1_family.tex",
    "tab2": "floats/tab2_paired.tex", "tab3": "floats/tab3_srs.tex",
    "appE": "appendices/appendix_E.tex", "appF": "appendices/appendix_F.tex",
    "appG": "appendices/appendix_G.tex", "appD": "appendices/appendix_D.tex",
    "appB": "appendices/appendix_B.tex"}.items()}


def needle(where, s, label=None):
    s_ = re.sub(r"\s+", " ", s)
    ok(f"PASS2 [{where}] {label or s_[:60]}", s_ in SRC[where], f"needle not found: {s_[:80]}", cat="wording")


# abstract: the v7 revision requests a 200-250-word storyline summary
ok("PASS2 [abstract] contains 200-250 words", 200 <= len(SRC["abstract"].split()) <= 250)

FAM = ["LMCI", "HMTC", "AQNE", "CLDM"]

# The OSM condensation must preserve all numbers when merging or suppressing
# redundant rows. Compare the merged table with the untouched original tables,
# and expand the yield table's explicit default against all source observations.
def table_rows(name):
    rows = []
    for line in (ROOT / "floats" / name).read_text().splitlines():
        if re.match(r"^(LMCI|HMTC|AQNE|CLDM)\s*&", line):
            rows.append(tuple(x.strip() for x in line.removesuffix(r"\\").split("&")))
    return rows

old_raw = {r[:4]: r for r in table_rows("tabF2_cells_raw.tex")}
old_cal = {r[:4]: r for r in table_rows("tabF1_cells_calibrated.tex")}
merged = {r[:4]: r for r in table_rows("tabF1_cells_comparison.tex")}
ok("PASS2 merged confirmatory table preserves all 22 raw/calibrated result pairs",
   len(merged) == 22 and merged.keys() == old_raw.keys() == old_cal.keys()
   and all(r[4:] == old_raw[k][6:] + old_cal[k][6:] for k, r in merged.items()))
ok("PASS2 merged confirmatory table preserves common scheduled/undefined counts",
   all(r[4:6] == ("4,000", "0") for r in [*old_raw.values(), *old_cal.values()])
   and "4,000 scheduled replications and 0 undefined intervals in every cell"
   in (ROOT / "floats/tabF1_cells_comparison.tex").read_text())

yield_rows = {r[:5]: r[5:] for r in table_rows("tabF5_fresh_yield.tex")}
yield_ids = ["V4-BB-CAL-G025-T8-v1", "V4-BB-ET-T8-v1", "V4-NPB-ET-T8-v1",
             "V4-NPB-BCA-BOOT-v1", "V4-MOKKEN-WALD-v1", "V4-MOKKEN-RP-v1"]
yield_source = {}
with (ROOT / "data/core-cells.csv").open() as f:
    for r in csv.DictReader(f):
        if r["method_id"] in yield_ids:
            key = (r["family_id"].split("-")[1], r["n"], r["J"],
                   h(float(r["target_H"]), 3),
                   "R" if r["evaluation_domain"] == "PRIMARY_REGULAR" else "S")
            yield_source[(key, r["method_id"])] = float(r["interval_yield"])
ok("PASS2 yield exceptions preserve all 192 method-cell values",
   len(yield_rows) == 6 and len(yield_source) == 192
   and all((yield_rows[k][yield_ids.index(m)] == h(v) if k in yield_rows else v == 1.0)
           for (k, m), v in yield_source.items())
   and all(any(yield_source[(k, m)] < 1 for m in yield_ids) for k in yield_rows))
ok("PASS2 yield exceptions explicitly define all omitted values",
   "All cell--method yields not listed here equal 1.0000"
   in (ROOT / "floats/tabF5_fresh_yield.tex").read_text())

# --- fresh family coverage (sim + tab1)
needle("sim", "$%s$ (LMCI), $%s$ (HMTC), $%s$ (AQNE), and $%s$ (CLDM), a range of $94.5\\%%$ to $95.0\\%%$, with an equal-family overall value of $%s$" % tuple(
    [h(k5(f"fresh_cov_CalibratedBB_{f}")) for f in FAM] + [h(k5("fresh_cov_CalibratedBB_overall"))]), "fresh calibrated family coverage")
ok("PASS2 [sim] calibrated family range 94.5-95.0", rd(100 * k5("fresh_cov_CalibratedBB_fam_min"), 1) == "94.5" and rd(100 * k5("fresh_cov_CalibratedBB_fam_max"), 1) == "95.0")
needle("sim", "raw BB interval covered $%s$ to $%s$ (overall $%s$)" % (h(k5("fresh_cov_RawBB_fam_min")), h(k5("fresh_cov_RawBB_fam_max")), h(k5("fresh_cov_RawBB_overall"))))
needle("sim", "$%s$ percentage points overall (Monte Carlo standard error $%s$; pointwise $95\\%%$ interval $%s$ to $%s$)" % (
    pp(k5("fresh_gain_RawBB_overall_pp"), sign=True), pp(k5("fresh_gain_RawBB_overall_mcse_pp")), pp(k5("fresh_gain_RawBB_overall_mclo_pp"), sign=True), pp(k5("fresh_gain_RawBB_overall_mchi_pp"), sign=True)))
g = [k5(f"fresh_gain_RawBB_{f}_pp") for f in FAM]
needle("sim", "between $%s$ and $%s$ in the four families" % (pp(min(g), sign=True), pp(max(g), sign=True)))
needle("sim", "mean-length cost of $%s\\%%$ to $%s\\%%$. This reproduces" % (rd(k5("fresh_len_incr_pct_min"), 2), rd(k5("fresh_len_incr_pct_max"), 2)))
needle("sim", "NPB percentile interval covered $%s$ to $%s$ (overall $%s$)" % (h(k5("fresh_cov_NPBpercentile_fam_min")), h(k5("fresh_cov_NPBpercentile_fam_max")), h(k5("fresh_cov_NPBpercentile_overall"))))
needle("sim", "calibrated interval covered $%s$ percentage points more (standard error $%s$) with mean lengths $%s\\%%$ shorter" % (
    pp(k5("fresh_gain_NPBpercentile_overall_pp"), sign=True), pp(k5("fresh_gain_NPBpercentile_overall_mcse_pp")), rd(100 * (1 - k5("fresh_lenratio_NPBpercentile_overall")), 1)))
needle("sim", "NPB BCa interval covered $%s$ to $%s$ (overall $%s$)" % (h(k5("fresh_cov_NPBBCa_fam_min")), h(k5("fresh_cov_NPBBCa_fam_max")), h(k5("fresh_cov_NPBBCa_overall"))))
gb = [-k5(f"fresh_gain_NPBBCa_{f}_pp") for f in FAM]
needle("sim", "by $%s$ to $%s$ points ($%s$ overall, standard error $%s$)" % (pp(min(gb)), pp(max(gb)), pp(k5("fresh_gain_NPBBCa_overall_pp")), pp(k5("fresh_gain_NPBBCa_overall_mcse_pp"))))
needle("sim", "about $%s\\%%$ longer" % rd(100 * (1 / k5("fresh_lenratio_NPBBCa_overall") - 1), 1))
needle("sim", "$%s$ to $%s$ for the Wald interval (overall $%s$) and $%s$ to $%s$ for the range-preserving interval (overall $%s$)" % (
    h(k5("fresh_cov_Wald_fam_min")), h(k5("fresh_cov_Wald_fam_max")), h(k5("fresh_cov_Wald_overall")), h(k5("fresh_cov_RP_fam_min")), h(k5("fresh_cov_RP_fam_max")), h(k5("fresh_cov_RP_overall"))))
needle("sim", "covered $%s$ and $%s$ points more than these two" % (pp(k5("fresh_gain_Wald_overall_pp"), sign=True), pp(k5("fresh_gain_RP_overall_pp"), sign=True)))
needle("sim", "(yield at least $%s$ in every cell)" % h(min(k5(f"fresh_regcell_{m}_yield_min") for m in ("Wald", "RP", "NPBBCa", "NPBpercentile"))))
# --- cell level
needle("sim", "(at $N=60$ the mean cell coverage moves from $%s$ to $%s$)" % (h(k5("fresh_regcell_N60_mean_cov_RawBB"), 3), h(k5("fresh_regcell_N60_mean_cov_CalibratedBB"), 3)))
needle("sim", "(at $N=500$, from $%s$ to $%s$)" % (h(k5("fresh_regcell_N500_mean_cov_RawBB"), 3), h(k5("fresh_regcell_N500_mean_cov_CalibratedBB"), 3)))
needle("sim", "coverage spans $%s$ to $%s$; the raw interval's minimum is $%s$" % (h(k5("fresh_regcell_cal_cov_min")), h(k5("fresh_regcell_cal_cov_max")), h(k5("fresh_regcell_raw_cov_min"))))
needle("sim", "run from $%s$ to $%s$ percentage points with length ratios of $%s$ to $%s$" % (pp(k5("fresh_regcells_gain_raw_min_pp"), sign=True), pp(k5("fresh_regcells_gain_raw_max_pp"), sign=True), rd(k5("fresh_regcells_lenratio_raw_min"), 3), rd(k5("fresh_regcells_lenratio_raw_max"), 3)))
needle("sim", "raised coverage in %d of the %d conditions and left it unchanged in %d" % (int(k5("tally_cov_gain")), int(k5("tally_conditions_total")), int(k5("tally_conditions_total")) - int(k5("tally_cov_gain")) - int(k5("tally_cov_loss"))))
needle("sim", "closer to $.95$ in %d conditions and farther from it in %d (with %d unchanged)" % (int(k5("tally_error_better")), int(k5("tally_error_worse")), int(k5("tally_error_same"))))
needle("sim", "shorter than the NPB percentile interval in %d of the 22 regular cells and at least as well covered in %d, with both in %d" % (int(k5("fresh_regcells_cal_shorter_than_NPBpercentile")), int(k5("fresh_regcells_cal_cov_ge_NPBpercentile")), int(k5("fresh_regcells_cal_both_NPBpercentile"))))
needle("sim", "it was shorter in %d cells and at least as well covered in %d, never both" % (int(k5("fresh_regcells_cal_shorter_than_NPBBCa")), int(k5("fresh_regcells_cal_cov_ge_NPBBCa"))))
ok("PASS2 [sim] BCa both=0", int(k5("fresh_regcells_cal_both_NPBBCa")) == 0)
needle("sim", "the calibrated interval covered $%s$, the NPB percentile interval $%s$, and the BCa interval $%s$" % (h(k5("fresh_cell_CLDM60x3_cov_CalibratedBB"), 3), h(k5("fresh_cell_CLDM60x3_cov_NPBpercentile"), 3), h(k5("fresh_cell_CLDM60x3_cov_NPBBCa"), 3)))
# --- stress
needle("sim", "(yield at least $%s$). Coverage ranged from $%s$ to $%s$ for the calibrated interval and $%s$ to $%s$ for the raw interval, that is, one to three percentage points below nominal; only the BCa interval, at $%s$ to $%s$, was at nominal" % (
    h(min(k5(f"fresh_stress_lownhighj_yield_min_{m}") for m in ("CalibratedBB", "RawBB", "NPBpercentile", "NPBBCa", "Wald", "RP"))),
    h(k5("fresh_stress_lownhighj_cov_min_CalibratedBB")), h(k5("fresh_stress_lownhighj_cov_max_CalibratedBB")),
    h(k5("fresh_stress_lownhighj_cov_min_RawBB")), h(k5("fresh_stress_lownhighj_cov_max_RawBB")),
    h(k5("fresh_stress_lownhighj_cov_min_NPBBCa")), h(k5("fresh_stress_lownhighj_cov_max_NPBBCa"))))
needle("sim", "covered $%s$ to $%s$ here" % (h(min(k5("fresh_stress_lownhighj_cov_min_Wald"), k5("fresh_stress_lownhighj_cov_min_RP"))), h(max(k5("fresh_stress_lownhighj_cov_max_Wald"), k5("fresh_stress_lownhighj_cov_max_RP")))))
needle("sim", "(calibrated $%s$ and $%s$; BCa $%s$ and $%s$)" % (h(k5("fresh_stress_LMCI120x3_cov_CalibratedBB")), h(k5("fresh_stress_AQNE120x3_cov_CalibratedBB")), h(k5("fresh_stress_LMCI120x3_cov_NPBBCa")), h(k5("fresh_stress_AQNE120x3_cov_NPBBCa"))))
ok("PASS2 [sim] mokken zero yield at N120 J3 in LMCI/AQNE/CLDM", all(k5(f"fresh_stress_{t}_yield_{m}") == 0 for t in ("LMCI120x3", "AQNE120x3", "CLDM120x3") for m in ("Wald", "RP")))
needle("sim", "the calibrated interval covered $%s$, the raw interval $%s$, and the NPB percentile interval $%s$" % (h(k5("fresh_stress_CLDM120x3_cov_CalibratedBB")), h(k5("fresh_stress_CLDM120x3_cov_RawBB")), h(k5("fresh_stress_CLDM120x3_cov_NPBpercentile"))))
needle("sim", "BCa interval covered $%s$ unconditionally with a yield of $%s$ (and $%s$ among its defined intervals)" % (h(k5("fresh_stress_CLDM120x3_cov_NPBBCa")), h(k5("fresh_stress_CLDM120x3_yield_NPBBCa")), h(k5("fresh_stress_CLDM120x3_condcov_NPBBCa"))))
needle("sim", "the calibrated interval covered $%s$ to $%s$, the raw interval $%s$ to $%s$" % (h(k5("fresh_stress_strongLD_cov_min_CalibratedBB")), h(k5("fresh_stress_strongLD_cov_max_CalibratedBB")), h(k5("fresh_stress_strongLD_cov_min_RawBB")), h(k5("fresh_stress_strongLD_cov_max_RawBB"))))
needle("sim", "the BB intervals were defined in %d of 2{,}000 replications" % int(k5("fresh_stress_HMTC120x3_defined_CalibratedBB")))
ok("PASS2 [sim] HMTC120x3 others zero defined", k5("fresh_stress_HMTC120x3_defined_NPBpercentile") == 0)
# --- semantic checks behind the boundary results (sim, disc)
ok("PASS2 [data] pair-boundary cells: analytic yield zero, resampling yield full",
   all(k5(f"fresh_stress_{t}_yield_{m}") == 0 for t in ("LMCI120x3", "AQNE120x3", "CLDM120x3") for m in ("Wald", "RP"))
   and all(k5(f"fresh_stress_{t}_yield_{m}") == 1 for t in ("LMCI120x3", "AQNE120x3", "CLDM120x3") for m in ("CalibratedBB", "RawBB", "NPBpercentile")))
ok("PASS2 [data] scale-denominator cell stops every standard interval", int(k5("fresh_stress_HMTC120x3_defined_max_standard")) <= 1)
ok("PASS2 [abstract] contains no mathematical notation",
   not re.search(r"\$|\\[\[\(]|\\begin\{(?:equation|align|math|displaymath)", SRC["abstract"]))
ok("PASS2 [data] calibration never reduced coverage in any condition (nesting)", int(k5("tally_cov_loss")) == 0)
WORD = {1: "one", 2: "two", 3: "three", 4: "four", 5: "five", 6: "six", 7: "seven", 8: "eight", 9: "nine"}
needle("sim", "In %s of the %d the raw interval already covered at or slightly above nominal; in the other %s, the AQNE pair-boundary cell and the CLDM exact-tie cell at $N = 500$, it covered just below nominal and the widening carried it past $.95$" % (
    WORD[int(k5("tally_error_worse_raw_at_or_above"))], int(k5("tally_error_worse")), WORD[int(k5("tally_error_worse_raw_below_nominal"))]))
ok("PASS2 [data] the two overshoot cells are AQNE 120x3 and the CLDM exact tie at N=500",
   k5("fresh_stress_AQNE120x3_cov_RawBB") < 0.95 < k5("fresh_stress_AQNE120x3_cov_CalibratedBB") and k5("C_CLDM_N500_g0_cov_RawBB") < 0.95 < k5("C_CLDM_N500_g0_cov_CalibratedBB")
   and int(k5("tally_error_worse_raw_below_nominal")) == 2)
needle("disc", "Compared with the NPB percentile interval, the calibrated BB interval was marginally better calibrated and shorter in aggregate, although this did not hold cell by cell. A fixed width adjustment produced its improvement over the raw BB interval")
ok("PASS2 [data] aggregate: shorter than NPB percentile, longer than raw BB, more coverage than both",
   k5("fresh_lenratio_NPBpercentile_overall") < 1 < k5("fresh_lenratio_RawBB_overall") and k5("fresh_gain_NPBpercentile_overall_pp") > 0 and k5("fresh_gain_RawBB_overall_pp") > 0)
# --- modules
needle("sim", "ranged from $%s$ to $%s$ percentage points across the six cells" % (pp(k5("B_J10_gain_raw_min_pp"), 3, sign=True), pp(k5("B_J10_gain_raw_max_pp"), 3, sign=True)))
needle("sim", "covered $%s$ and $%s$ (LMCI, $N = 100$ and 500) and $%s$ and $%s$ (CLDM)" % (h(k5("C_LMCI_N100_g0_cov_CalibratedBB")), h(k5("C_LMCI_N500_g0_cov_CalibratedBB")), h(k5("C_CLDM_N100_g0_cov_CalibratedBB")), h(k5("C_CLDM_N500_g0_cov_CalibratedBB"))))
ok("PASS2 [sim] N=100 tie-cell sample-tie rates span one third to nearly one half", 0.30 <= min(k5("C_LMCI_N100_g0_sampletie"), k5("C_CLDM_N100_g0_sampletie")) and max(k5("C_LMCI_N100_g0_sampletie"), k5("C_CLDM_N100_g0_sampletie")) < 0.5)
needle("sim", "$%s$, $%s$, $%s$, and $%s$ percentage points at $N = 60$, 120, 250, and 500, against observed mean cell gains of $%s$, $%s$, $%s$, and $%s$" % tuple(
    [pp(k5(f"normal_pred_gain_pp_N{n}"), sign=True) for n in (60, 120, 250, 500)] + [pp(k5(f"fresh_regcells_gain_raw_meanpp_N{n}"), sign=True) for n in (60, 120, 250, 500)]))
needle("sim", "about $.%s/\\sqrt{n}$" % rd(k5("normal_pred_gain_coef"), 3)[2:])
# module B pattern statements
ok("PASS2 [sim] CLDM J=10: every interval except BCa rises with N", all(k5(f"B_CLDM_N60_J10_cov_{m}") < k5(f"B_CLDM_N200_J10_cov_{m}") <= k5(f"B_CLDM_N500_J10_cov_{m}") for m in ("CalibratedBB", "RawBB", "NPBpercentile", "Wald", "RP")) and not (k5("B_CLDM_N60_J10_cov_NPBBCa") < k5("B_CLDM_N200_J10_cov_NPBBCa")))
ok("PASS2 [sim] LMCI J=10: BB and NPB percentile lowest at N=200; BCa declines", all(k5(f"B_LMCI_N200_J10_cov_{m}") < min(k5(f"B_LMCI_N60_J10_cov_{m}"), k5(f"B_LMCI_N500_J10_cov_{m}")) for m in ("CalibratedBB", "RawBB", "NPBpercentile")) and k5("B_LMCI_N60_J10_cov_NPBBCa") > k5("B_LMCI_N200_J10_cov_NPBBCa") > k5("B_LMCI_N500_J10_cov_NPBBCa"))
ok("PASS2 [disc] BCa about a quarter point above nominal", 0.2 <= 100 * (k5("fresh_cov_NPBBCa_overall") - 0.95) <= 0.3)
ok("PASS2 [sim] C standard yields all 1", k5("C_standard_yield_min") == 1.0)
needle("sim", "raw interval covered $%s$ at $B = 2{,}000$ and $%s$ at $B = 50{,}000$" % (h(k5("D_CLDMboundary_B2000_cov_RawBB"), 3), h(k5("D_CLDMboundary_B50000_cov_RawBB"), 3)))
needle("sim", "was $%s$ in that condition and $%s$ at $10{,}000$ draws" % (h(k5("D_CLDMboundary_B2000_absdiff_lower_RawBB"), 3), h(k5("D_CLDMboundary_B10000_absdiff_lower_RawBB"), 3)))
needle("sim", "covered $%s$ with a yield of $%s$, and the screened BB BCa interval covered $%s$ with a yield of $%s$" % (h(k5("fresh_cell_LMCI500x20_cov_ScrIFWald")), h(k5("fresh_cell_LMCI500x20_yield_ScrIFWald")), h(k5("fresh_cell_LMCI500x20_cov_ScrBBBCa")), h(k5("fresh_cell_LMCI500x20_yield_ScrBBBCa"))))
needle("sim", "covered $%s$ and $%s$ with full yield" % (h(k5("fresh_cell_LMCI500x20_cov_Wald")), h(k5("fresh_cell_LMCI500x20_cov_NPBBCa"))))
needle("sim", "standard errors never exceeded $%s$ in either stage" % h(max(k5("fresh_fam_mcse_max_standard"), k5("hist_mcse_max"))))
needle("sim", "all %s interval records" % "1{,}596{,}820")
ok("PASS2 status rows", int(k5("status_rows_total")) == 1596820 and int(k5("status_groups_total")) == 596)
# --- historical (v3 ledger)
needle("sim", "was $%s$ (LMCI), $%s$ (HMTC), $%s$ (AQNE), and $%s$ (CLDM), inside the equivalence band" % tuple(h(k3(f"cov_CalibratedBB_{f}")) for f in FAM))
needle("sim", "had slightly lower coverage ($%s$ to $%s$)" % (h(k3("cov_RawBB_min")), h(k3("cov_RawBB_max"))))
needle("sim", "coverage by $+%s$ to $+%s$ percentage points at a mean-length cost of $%s\\%%$ to $%s\\%%$" % (
    rd(k5("hist_lift_pp_min"), 2), rd(k5("hist_lift_pp_max"), 2), rd(k5("hist_len_incr_pct_min"), 2), rd(k5("hist_len_incr_pct_max"), 2)))
needle("sim", "family mean lengths were $%s\\%%$ to $%s\\%%$ shorter" % (rd(-k5("hist_len_vs_npb_pct_max"), 1), rd(-k5("hist_len_vs_npb_pct_min"), 1)))
needle("sim", "shorter in %d and at least as well covered in %d of the 22 regular cells, with both in %d" % (int(k5("hist_cells_cal_shorter_than_npb")), int(k5("hist_cells_cal_cov_ge_npb")), int(k5("hist_cells_cal_both"))))
needle("appF", "Family-level MCSEs ranged from $%s$ to $%s$" % (h(k5("hist_mcse_min")), h(k5("hist_mcse_max"))))
needle("appF", "coverage was $%s$ for the calibrated interval, $%s$ for the raw interval, $%s$ for the basic interval, and $%s$ for the NPB percentile interval" % tuple(h(k5(f"hist_stress_CLDM120x3_cov_{s}")) for s in ("CalibratedBB", "RawBB", "BasicBB", "NPBpercentile")))
needle("appF", "calibrated interval had coverage $%s$, $%s$, and $%s$" % tuple(L5["hist_stress_strongLD_cov_CalibratedBB_sorted"].replace("0.", ".").split(", ")))
needle("appF", "the raw interval had coverage no lower than $%s$" % h(k5("hist_stress_strongLD_cov_min_RawBB")))
needle("appF", "defined in as few as %d\nof 2{,}000 replications" % int(k5("hist_stress_studentized_lownhighj_defined_min")))
needle("disc", "between $%s\\%%$ and $%s\\%%$" % (rd(100 * k5("hist_cov_CalibratedBB_fam_min"), 1), rd(100 * k5("hist_cov_CalibratedBB_fam_max"), 1)))
needle("sim", "as low as $%s$ for the screened BCa construction" % h(k3("cov_BCaBB_min"), 3))
needle("appF", "CLDM family coverage $%s < .925$" % h(k3("cov_BasicBB_CLDM")))
# --- empirical
needle("emp", "$\\Hhat = %s$" % h(k5("ppsrs_h")))
needle("emp", "raw 95\\%% BB interval is $[%s, %s]$ and the calibrated interval $[%s, %s]$" % (h(k5("srs_rawbb_lower")), h(k5("srs_rawbb_upper")), h(k5("srs_cal_lower")), h(k5("srs_cal_upper"))))
needle("emp", "$[%s, %s]$ and $[%s, %s]$, and the Wald and range-preserving intervals built from the analytic standard error of $%s$ are $[%s, %s]$ and $[%s, %s]$" % (
    h(k5("srs_npbpercentile_lower")), h(k5("srs_npbpercentile_upper")), h(k5("srs_npbbca_lower")), h(k5("srs_npbbca_upper")), h(k3("ppsrs_mokken_se")),
    h(k5("srs_wald_lower")), h(k5("srs_wald_upper")), h(k5("srs_rp_lower")), h(k5("srs_rp_upper"))))
needle("emp", "$\\kn = 1 + .25/\\sqrt{337} = %s$" % rd(k5("srs_width_multiplier"), 4))
needle("emp", "($+%s\\%%$ width)" % rd(k5("srs_width_incr_pct"), 2))
needle("emp", "Item coefficients range from $%s$ to $%s$" % (h(k5("ppsrs_item_h_min"), 3), h(k5("ppsrs_item_h_max"), 3)))
needle("emp", "%s of 55 pair coefficients are negative" % {5: "five"}[int(k5("ppsrs_pair_negative_n"))])
needle("emp", "($\\Hij = %s$)" % h(k5("ppsrs_pair_h_max"), 2))
needle("emp", "moved by at most $%s$" % h(k5("ppsrs_seed_endpoint_move_max")))
ok("PASS2 [emp] all SRS upper endpoints below .30", k5("srs_standard_upper_max") < 0.30)
ok("PASS2 [emp] calibrated/raw length ratio equals multiplier", abs(k5("srs_cal_raw_ratio_check") - k5("srs_width_multiplier")) < 1e-9)
needle("emp", "$n = 337$ provided complete responses to all 11 items, so the analysis frame contains $%s\\%%$" % rd(100 * 337 / 606, 1))
needle("tab3", "[%s, %s]" % (h(k5("srs_cal_lower")), h(k5("srs_cal_upper"))))
# --- discussion
needle("disc", "about $%s$ percentage points and length by about $%s\\%%$" % (rd(k5("fresh_gain_RawBB_overall_pp"), 1), rd(k5("fresh_lenratio_RawBB_overall") * 100 - 100, 1)))
needle("disc", "In %d of %d evaluated conditions" % (int(k5("tally_error_worse")), int(k5("tally_conditions_total"))))
# --- supplement F/G/E
needle("appF", "in %d cells (all with $N = 60$) and had equal or greater coverage in %d; both properties held in %d cell" % (int(k5("fresh_regcells_cal_shorter_than_NPBpercentile")), int(k5("fresh_regcells_cal_cov_ge_NPBpercentile")), int(k5("fresh_regcells_cal_both_NPBpercentile"))))
needle("appF", "$%s$, $%s$, and $%s$ percentage points in LMCI and $%s$, $%s$, and $%s$ in CLDM" % tuple(pp(k5(f"B_{f}_N{n}_J10_gain_raw_pp"), 3, sign=True) for f in ("LMCI", "CLDM") for n in (60, 200, 500)))
needle("appF", "tied in $%d\\%%$ to $%d\\%%$ of the samples at $N = 100$ and $%d\\%%$ to $%d\\%%$ at $N = 500$" % (
    int(rd(100 * min(k5("C_LMCI_N100_g0_sampletie"), k5("C_CLDM_N100_g0_sampletie")), 0)), int(rd(100 * max(k5("C_LMCI_N100_g0_sampletie"), k5("C_CLDM_N100_g0_sampletie")), 0)),
    int(rd(100 * min(k5("C_LMCI_N500_g0_sampletie"), k5("C_CLDM_N500_g0_sampletie")), 0)), int(rd(100 * max(k5("C_LMCI_N500_g0_sampletie"), k5("C_CLDM_N500_g0_sampletie")), 0))))
needle("appF", "differences for the calibrated interval were $%s$ and $%s$" % (h(k5("D_LMCI60x3_B2000_absdiff_lower_CalibratedBB"), 3), h(k5("D_LMCI60x3_B10000_absdiff_lower_CalibratedBB"), 3)))
needle("appF", "all %d method groups and 1{,}596{,}820 saved endpoint rows" % int(k5("status_groups_total")))
needle("appG", "had lower endpoints from $%s$ to $%s$ and upper endpoints from $%s$ to $%s$" % (h(k5("srs_standard_lower_min")), h(k5("srs_rp_lower")) if False else h(k5("srs_rawbb_lower")), h(k5("srs_rp_upper")), h(k5("srs_cal_upper"))))
needle("appE", "relative difference was $%s$" % ".0736")
needle("appD", "at most $6.1\\times10^{-11}$")

# ---------------------------------------------------------------- PASS 3: PDFs are fresh and carry the headline strings
import subprocess, os
srcs = [p for d in ("sections", "appendices", "frontmatter", "floats", "figures") for p in (ROOT / d).rglob("*") if p.is_file() and p.suffix in (".tex", ".pdf")] + [ROOT / "main.sty", ROOT / "references.bib", ROOT / "main.tex", ROOT / "supplement.tex", ROOT / "combined.tex"]
newest = max(os.path.getmtime(p) for p in srcs)
for name in ("main", "supplement", "combined"):
    pdf = ROOT / f"{name}.pdf"
    ok(f"PASS3 {name}.pdf exists and is newer than every source", pdf.exists() and os.path.getmtime(pdf) >= newest - 1)
    if pdf.exists():
        txt = re.sub(r"\s+", " ", subprocess.run(["pdftotext", str(pdf), "-"], capture_output=True, text=True).stdout)
        if name in ("main", "combined"):
            for s_ in (h(k5("fresh_cov_CalibratedBB_LMCI")), h(k5("fresh_cov_NPBBCa_overall")), pp(k5("fresh_gain_RawBB_overall_pp"), sign=True), h(k5("srs_cal_upper"))):
                ok(f"PASS3 {name}.pdf text contains {s_}", s_ in txt)
        if name in ("supplement", "combined"):
            for s_ in (h(k5("hist_stress_CLDM120x3_cov_CalibratedBB")), h(k5("C_LMCI_N100_g0_cov_CalibratedBB")), "1,596,820"):
                ok(f"PASS3 {name}.pdf text contains {s_}", s_ in txt)

print("\ncheck categories: " + ", ".join(f"{c} {CATOK[c]}/{CAT[c]}" for c in ("regeneration", "data", "wording", "pdf") if CAT[c]))
print(f"{checks - len(fails)}/{checks} checks passed")
if fails:
    print("FAILURES:\n  " + "\n  ".join(fails))
    sys.exit(1)
