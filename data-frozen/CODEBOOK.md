# Codebook — the frozen snapshot

Six tiers, 120 evidence files, 36.10 MB. Everything the exhibit layer reads lives here
and nothing else does. Exhibit reads use `common/R/io.R`; named readers assert
their declared shapes. `verification/verify_numeric_basis.R` separately checks
raw-file digests, exact schemas, keys, seeds, receipts, and all 224 cell rows.

```r
source("common/R/paths.R")
source("common/R/io.R")

sf04 <- read_design()                       # the 32-cell design and truth lock
fam  <- read_confirmatory("family_metrics-v1.csv")
ep   <- read_worker_tier("endpoints")       # 648,000 rows, binds all 12 workers
it   <- read_empirical("ppsrs-item-h-v1.csv")
resp <- read_responses()                    # 337 x 11, the CC-BY mirror
```

| Tier | Files | Size | What it is |
|---|---:|---:|---|
| [`design/`](#design) | 1 | 0.01 MB | the 32-cell design and its truth values |
| [`confirmatory/`](#confirmatory) | 11 | 0.10 MB | the run's final aggregated output |
| [`worker-tiers/`](worker-tiers/SCHEMA.md) | 49 | 34.42 MB | the raw per-replication evidence |
| [`empirical/`](#empirical) | 37 | 1.45 MB | the SRS application, plus the response mirror |
| [`validation/`](#validation) | 20 | 0.10 MB | the earlier interval-validation study |
| `receipts/` | 2 | 0.01 MB | cross-cutting theory and application-ready receipts |

The worker tiers have their own document,
[`worker-tiers/SCHEMA.md`](worker-tiers/SCHEMA.md), because their columns are
where a reader would go to recompute a coverage number independently. They are
four directories:

| Path | Rows | What |
|---|---:|---|
| `worker-tiers/endpoints/` | 648,000 | one row per interval: bounds, definedness, length |
| `worker-tiers/threshold-scores/` | 324,000 | the probability-calibration evidence |
| `worker-tiers/replication-features/` | 108,000 | one row per replication, carrying its seeds |
| `worker-tiers/receipts/` | — | what each of the twelve workers completed |

A sixth tier, `receipts/`, holds the two cross-cutting locked receipts the
ledger builder reads: the theory numerical-verification receipt and the package
application-ready receipt.

---

## design

`v3-restart-sf04-truth-lock-v1.csv` — 32 rows, one per design cell.

| Column | Type | Meaning |
|---|---|---|
| `cell_id`, `cell_ordinal` | chr, int | cell identity, 1–32 |
| `family_id` | chr | `DGP-LMCI-v1` latent monotone, `DGP-HMTC-v1` heterogeneous margins, `DGP-AQNE-v1` nonexchangeable items, `DGP-CLDM-v1` local dependence |
| `evaluation_domain` | chr | `PRIMARY_REGULAR` (22 cells) or `STRESS_DIAGNOSTIC` (10) |
| `n` | int | respondents; 4 levels |
| `j` | int | items; 4 levels |
| `target_h` | hex double | the design's intended population H |
| `truth_h` | hex double | the realized population H |

**Doubles are stored as C99 hex floats** (`0x1.b99…p-1`) so they round-trip
exactly. Parse with `hx()`; `as.numeric()` handles them natively, but only if
nothing coerces the column to factor first.

The design's integrity claim: `max |truth_h − target_h|` = **6.10030359560199e-11**
across all 32 cells. `read_design()` asserts the cell counts; the residual is
asserted by the Phase 2 contract check and appears in the manuscript ledger.

Replication budget: 4,000 per regular cell, 2,000 per stress cell →
22 × 4,000 + 10 × 2,000 = **108,000**.

## confirmatory

The twelve workers' output, aggregated and locked. **All seven methods appear
here**, including the proposed calibrated interval, which is derived rather than
stored (see [`worker-tiers/SCHEMA.md`](worker-tiers/SCHEMA.md)).

| File | Rows | What |
|---|---:|---|
| `family_metrics-v1.csv` | 28 | 7 methods × 4 families — the headline coverage table |
| `cell_metrics-v1.csv` | 224 | 7 methods × 32 cells |
| `stress_evidence-v1.csv` | 70 | 7 methods × 10 stress cells |
| `efficiency_metrics-v1.csv` | — | interval length and relative efficiency |
| `same_gate_eligibility-v1.csv` | — | which method–cell pairs the gate admits |
| `interval_integrity_checks-v1.csv` | — | per-method integrity diagnostics |
| `gate_criteria-v1.csv` | — | the acceptance criteria, as frozen |
| `interval-gate-result-v1.json` | — | the gate verdict |
| `result-lock-v1.json` | — | the result lock |
| `independent-validation-checks-v2.csv`, `-receipt-v2.json` | — | the independent validator's pass |

Key columns in `family_metrics-v1.csv`:

| Column | Meaning |
|---|---|
| `method_id`, `family_id` | the cell of the table |
| `family_macro_unconditional_coverage` | coverage, **counting undefined intervals as misses** |
| `family_macro_coverage_mcse` | Monte Carlo standard error of that coverage |
| `family_equal_cell_conditional_mean_length` | mean length over defined intervals, equally weighted across cells |

> Coverage is unconditional; length is conditional. The two are not summaries of
> the same subset, and the manuscript labels them accordingly.

## empirical

The Italian administration of the Scientific Reasoning Scale — 337 complete
cases, 11 true/false items, 55 item pairs.

### `empirical/artifacts/` — 34 locked files

| File | Rows | What |
|---|---:|---|
| `ppsrs-calibrated-interval-v1.csv` | **1** | the reported interval; exactly one method row, asserted |
| `ppsrs-classical-h-summary-v1.csv` | — | the classical point estimates |
| `ppsrs-item-h-v1.csv` | 11 | per-item H |
| `ppsrs-pair-h-v1.csv` | 55 | per-pair H |
| `ppsrs-bb-scale-h-draws-v1.rds` | — | the locked Bayesian bootstrap draws of scale H |
| `ppsrs-seed-sensitivity-v1.csv` | — | interval stability across seeds |
| `ppsrs-draw-count-sensitivity-v1.csv` | — | interval stability across draw counts |
| `ppsrs-mokken-concordance-v1.csv` | — | point-estimate agreement with `mokken::coefH()` |
| `ppsrs-ordered-margin-gaps-v1.csv`, `ppsrs-pair-denominators-v1.csv`, `ppsrs-item-regularity-v1.csv` | — | regularity diagnostics |
| `ppsrs-source-lock-v1.csv` | 4 | the provenance digests — **redacted, see below** |
| `ppsrs-*-receipt-v1.json`, `*-manifest-v1.csv`, `*-checks-v1.csv` | — | analysis, eligibility and validation receipts |
| `ppsrs-*-figure-data-v1.csv` | — | the exact rows behind each published panel |
| `ppsrs-*.pdf`, `*.png` | — | the upstream renderings, kept for reference |

### `empirical/responses/` — the mirror

`ppsrs_caliciuri_2024.csv` (long format: `id`, `item`, `resp`),
`ppsrs_caliciuri_2024.rds`, `dataset_manifest.yml`.

`read_responses()` asserts 337 complete cases and 11 items on every load.

**This mirror is a hard dependency, not a convenience.**
`01_fig1_concept.R` draws the observed-data panel of Figure 1 directly from the
response matrix; without it that figure cannot be rebuilt. Licence and the
two-hop provenance chain (OSF → IRW → mirror) are in
[`../LICENSE-DATA`](../LICENSE-DATA) and [`../DATA_ACCESS.md`](../DATA_ACCESS.md).

> **One redaction in this tier.** `ppsrs-source-lock-v1.csv` recorded its four verified files
> by absolute path on the authoring machine. Those paths were rewritten
> project-relative before shipping; the evidentiary content — `size_bytes`,
> `expected_sha256`, `observed_sha256`, `status` — is untouched. The upstream
> digest is recorded in [`../provenance/redactions.csv`](../provenance/redactions.csv)
> so the departure from byte-identity is verifiable rather than silent.

## validation

`analysis/interval/artifacts/` from the earlier Phase 8 interval-validation
study — 20 files. One of them is read by the ledger builder; the rest ship
because they are that decision's evidence and cost 100 KB. The study's 256 MB
raw tier is outside this paper's boundary
(`../provenance/publication-boundary.md`).

Notable: `frozen-interval-candidate-set-v1.csv` and
`frozen-interval-selection-rules-v1.csv` are the pre-declared candidate set and
selection rules — the record that the method was chosen before its confirmatory
outcome existed.
