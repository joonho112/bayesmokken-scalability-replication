# The three worker evidence tiers

The confirmatory run was executed by twelve parallel workers. Each wrote three
CSV tiers and a terminal receipt. All three tiers ship, gzipped, one file per
worker so a reader can stream rather than load.

| Tier | Files | Rows | Cols | Shipped |
|---|---:|---:|---:|---:|
| `endpoints/` | 12 | **648,000** | 24 | 22.37 MB |
| `threshold-scores/` | 12 | **324,000** | 19 | 2.38 MB |
| `replication-features/` | 12 | **108,000** | 33 | 9.65 MB |
| `receipts/` | 12 | — | — | 48 KB |

Read them through `common/R/io.R`:

```r
source("common/R/paths.R"); source("common/R/io.R")
ep <- read_worker_tier("endpoints")               # binds all twelve, asserts shape
```

> **Never hand a `.gz` path to `data.table::fread()`.** It decompresses in
> place, silently mutating the frozen snapshot. `read_worker_tier()` opens a
> `gzfile()` connection instead.

Digests of record are of the **uncompressed** content
(`provenance/package-file-origins.csv`, column `sha256_uncompressed`). Gzip
output is not byte-stable across implementations, so a container-level hash
would fail on another machine for no scientific reason.

---

## `endpoints/` — one row per interval

648,000 = 108,000 replications × **6 methods**.

### Why six methods and not seven

The paper reports **seven** intervals, but only six appear here. The proposed
interval, `P7-FS-WIDTH-RAW-G025-v1` (*Calibrated BB*), is **not stored** — it is
a deterministic width transformation of `CMP-RAW-BB-EQUAL-TAIL-v1`: the midpoint
is preserved and each half-width is multiplied by a factor that depends on the
cell's *n*, with the frozen constant γ = 0.25 (`config.yml`, `constants.gamma`).

So the calibrated interval is *derived*, not *drawn*. It appears in the
aggregated `data-frozen/confirmatory/` tier — `family_metrics`, `cell_metrics`,
`efficiency_metrics`, `stress_evidence`, `same_gate_eligibility` — where all
seven methods are present.

This was verified against the upstream tree: the six-method structure is how the
run wrote its output, not an artifact of copying.

| Column | Meaning |
|---|---|
| `schema_version`, `evidence_state` | provenance stamps |
| `cell_ordinal`, `cell_id` | design cell, 1–32 |
| `family_id`, `subfamily_id` | data-generating family (LMCI, HMTC, AQNE, CLDM) |
| `evaluation_domain` | `PRIMARY_REGULAR` (22 cells) or `STRESS_DIAGNOSTIC` (10) |
| `primary_regular_gate_eligible` | whether the row counts toward the primary gate |
| `n`, `j` | respondents and items |
| `target_h`, `truth_h` | design target and the realized population value |
| `replication_id` | 1 … 4,000 (regular) or 1 … 2,000 (stress) |
| `method_id` | one of the six computed intervals |
| `status` | per-replication computation status |
| `lower`, `upper` | interval bounds |
| `point_estimate` | the coefficient estimate |
| `defined_draws`, `total_draws` | bootstrap draws that yielded a defined H |
| `interval_defined` | whether an interval exists at all |
| `interval_length` | `upper - lower`, `NA` when undefined |
| `runtime_seconds` | per-replication wall clock |
| `bb_draws` | Bayesian bootstrap draws requested (2,000) |

> **Undefined intervals are unconditional misses.** An `interval_defined ==
> FALSE` row does not "not count" — it counts as a failure to cover. Any
> conditional summary must say so explicitly; the exhibit layer labels
> conditional lengths as conditional.

## `threshold-scores/` — the probability-calibration evidence

324,000 rows, 19 columns. Design coordinates as above, plus:

| Column | Meaning |
|---|---|
| `threshold` | the H threshold being scored against |
| `event_truth` | whether the population value actually exceeds it |
| `raw_score` | the raw probability score |
| `score_status` | computation status |
| `defined_draws`, `total_draws`, `bb_draws` | as above |

## `replication-features/` — one row per replication

108,000 rows, 33 columns, and **exactly one row per replication**: this count
equals `frozen_contract.design.reps_total`, which the reader asserts on every
load.

This is the tier that makes `provenance/seed-tree.md` checkable rather than
merely descriptive. A reader can select any cell and replication and regenerate
it.

| Column group | Columns |
|---|---|
| **seeds** | `dgp_scalar_seed`, `bb_outer_scalar_seed`, `npb_scalar_seed` |
| **RNG position** | `dgp_global_rng_rank`, `bb_outer_global_rng_rank`, `npb_global_rng_rank` |
| point estimate | `point_status`, `point_estimate` |
| coefficient internals | `scale_numerator`, `scale_denominator`, `normalized_scale_denominator` |
| regularity diagnostics | `minimum_pair_denominator`, `minimum_marginal_gap`, `minimum_item_margin`, `maximum_item_margin` |
| influence-function terms | `if_se`, `if_skewness` |
| draw accounting | `bb_defined_draws`, `npb_defined_draws` |
| cost | `elapsed_seconds` |

The regularity diagnostics are what the screened comparators condition on: a
replication whose `minimum_marginal_gap` is at or near zero is where the
delta-method and studentized variants issue typed refusals.

## `receipts/` — per-worker terminal receipts

`worker-NN-terminal-receipt-v1.json`, one per worker: what the worker was asked
to compute, what it completed, and its self-reported status. The launch
metadata that scheduled the workers is deliberately not shipped
(`provenance/publication-boundary.md`).
