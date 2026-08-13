# How the frozen snapshot was produced

The confirmatory study ran once, on one cloud instance, in July 2026. This
document says what it did, what went wrong, and how the record establishes that
nothing was decided after the fact.

Everything asserted here is drawn from the receipts in
[`../provenance/governance/`](../provenance/governance/). Where a number appears
below, it appears in a receipt too.

## The design

32 cells, allocated in `protocol/artifacts/v3-restart-cell-allocation-v1.csv`:

| | Cells | Replications each | Total |
|---|---:|---:|---:|
| `PRIMARY_REGULAR` | 22 | 4,000 | 88,000 |
| `STRESS_DIAGNOSTIC` | 10 | 2,000 | 20,000 |
| | **32** | | **108,000** |

Crossed over four data-generating families (LMCI latent monotone, HMTC
heterogeneous margins, AQNE nonexchangeable items, CLDM local dependence), four
levels of *n* and four of *J*. Each replication computes **six** intervals at
2,000 Bayesian bootstrap draws; the seventh — the proposed calibrated interval —
is a deterministic width transformation of the raw equal-tail BB interval and is
derived rather than drawn (see
[`../data-frozen/worker-tiers/SCHEMA.md`](../data-frozen/worker-tiers/SCHEMA.md)).

Stress cells are not failures-in-waiting: they are deliberately hard
constructions — `LOW_N_HIGH_J`, `PAIR_DENOMINATOR_BOUNDARY`,
`NEAR_PAIR_DENOMINATOR` — chosen to probe where the estimator's regularity
assumptions bind. They are reported separately throughout.

## What ran, and where

| | |
|---|---|
| Instance | AWS EC2 `c6a.8xlarge`, `us-east-1d`, Ubuntu, 32 logical cores |
| Workers | 12, in a detached `tmux` session |
| Authority | `RESUME_ON_AWS_ONLY_DO_NOT_USE_GCP` — recorded in `v3-aws-execution-redeclaration-v1.json` before the run |
| Output | 61 files, **395,113,736 bytes** |

The launcher, worker, finalizer and independent validator were all **hash-bound
and reused unchanged** from the pre-declared protocol
(`execution_contract.original_hash_bound_*_reused: true`). The output root was
verified absent before the run began, so nothing could be mistaken for a
previous attempt.

Twelve workers, one per shard; each wrote `interval-endpoints-v1.csv`,
`threshold-scores-v1.csv`, `replication-features-v1.csv` and a terminal receipt.
All twelve receipts passed (`worker_receipts_passed: 12`).

## The remote finalizer failed

`v3-aws-run-completion-marker-v1.txt` reads:

```
status=FAIL
exit_status=1
scientific_gate=NOT_EVALUATED_OR_NOT_FINALIZED
timestamp_utc=2026-07-26T00:36:59Z
```

The run log ends with `Error: [WORKER_RECEIPT_HASH] 1`. **The computation
succeeded; the remote finalize step did not.** The marker is explicit that the
scientific gate was *not evaluated* on the instance, which is the honest state:
the raw evidence existed, and nothing had yet judged it.

This is why the record is worth reading rather than summarizing. A pipeline that
reported success at every step would tell you less.

## The evidence was moved and re-verified

Rather than repair the finalizer in place — on a machine holding un-adjudicated
results — the raw output was bundled, transferred, and finalized locally.

| Step | Receipt | Result |
|---|---|---|
| Bundle | `v3-aws-raw-transfer-receipt-v1.json` | 34,583,194 bytes, 86 tar members, **0 unsafe tar paths** |
| Manifest | `v3-aws-raw-transfer-manifest-v1.tsv` | 70 entries, 70 hashes and 70 sizes verified in staging |
| Import | `v3-local-raw-import-receipt-v1.json` | output root verified absent first; **61 files, 395,113,736 bytes, 61 hashes verified after import** |

The bundle was verified *before* extraction, not after. Its SHA-256
(`9d9a55d7…`) is recorded in the import receipt and in the post-process receipt,
so the chain from instance to local disk closes on a digest rather than on a
claim.

> The bundle itself does not ship — its contents do, as
> `data-frozen/worker-tiers/`. It is a transport container, and shipping both
> would be 34 MB of duplication. Its `.sha256` sidecar, manifest and receipts do
> ship, so the transfer remains auditable. See
> [`../provenance/publication-boundary.md`](../provenance/publication-boundary.md).

## A defect was found, confirmed, and bounded

Before the gate was evaluated, an audit compared the truth values in the launch
lock against those serialized into the endpoint files
(`v3-truth-serialization-diagnostic-receipt-v1.json`, gate
`G-V3.0H TRUTH_SERIALIZATION_DEFECT_CONFIRMED`).

| | |
|---|---|
| Endpoint rows scanned | 648,000 |
| Cells checked | 32 |
| Exact binary match | 8 |
| Binary mismatch | **24** |
| Maximum absolute difference | **3.886e-16** |
| Within the worker's 1e-12 tolerance | all 32 |

Twenty-four of thirty-two cells disagreed in the last bit or two of the double,
from a round-trip through serialization. The audit read **only** the two
semantic columns needed; it did not read outcome columns and computed no
coverage or efficiency metric (`coverage_or_efficiency_metrics_computed:
false`), so confirming the defect could not have informed the result. The
diagnosed repair — canonicalize the in-memory `truth_h` to the launch lock —
is recorded in the receipt.

The status is `PASS_DEFECT_CONFIRMED`: the defect is real, it is bounded at
4e-16, and it is on the record rather than absorbed.

> Do not confuse this with the design residual. `max |truth_h − target_h| =
> 6.100303595602e-11` is how far the realized population values sit from the
> design's targets — a property of the data-generating construction. The
> serialization difference above is a different quantity, four orders of
> magnitude smaller, between two encodings of the *same* truth value.

## Then the gate was evaluated

`v3-local-postprocess-completion-receipt-v1.json`, gate
`G-V3.2 LOCAL_POSTPROCESS_VALIDATED`:

| | |
|---|---|
| Scientific gate | **`G-V3.1 INTERVAL_POSITIVE`: PASS**, 9 of 9 criteria |
| Independent validation | **PASS**, 14 of 14 checks |
| Selected primary | `P7-FS-WIDTH-RAW-G025-v1` |
| Replication keys | **108,000** |
| Interval endpoint rows | **648,000** |
| Threshold score rows | **324,000** |
| Raw files re-verified after post-process | 61 |

Those three counts are the tiers this package ships, confirmed by a receipt
written at the time rather than by counting the files afterwards. The exhibit
layer's readers assert the same numbers on every load.

The acceptance criteria and the gate verdict ship as
`../data-frozen/confirmatory/gate_criteria-v1.csv` and
`interval-gate-result-v1.json`; the independent validator's 14 checks as
`independent-validation-checks-v2.csv`.

## The order that matters

The claim this record supports is not "the pipeline worked". It is **that every
rule was fixed before the outcome it governs existed**:

```
protocol lock, method and acceptance lock, cell allocation, truth lock
        │   (hash-bound, pre-outcome)
        ▼
   the run  ──►  raw evidence, 395 MB, hashes verified twice
        │
        ▼
   truth-serialization audit   (reads 2 semantic columns; no outcome metric)
        │
        ▼
   gate evaluation  ──►  9/9 criteria, then independent validation 14/14
        │
        ▼
   result lock, authority release
```

Each arrow is a receipt with a SHA-256, and each receipt names the digest of the
authority it descends from. `../provenance/governance/DIGESTS.csv` lists them;
`verification/verify_governance.R` walks the chain and fails if any reference
dangles.

## What you cannot re-run, and what you can

**Cannot.** This pipeline. It needs the research tree's layout, a twelve-worker
fleet, and roughly 32 core-hours. Nothing here is wired to run and the package
does not pretend otherwise.

**Can.** Everything downstream of the snapshot: `exhibits/00_build_all.R`
rebuilds all 15 exhibits and the 196-key ledger in about five seconds, and the
ledger is byte-identical to the one the manuscript ships.

**Can, independently.** Recompute any coverage number yourself from
`data-frozen/worker-tiers/endpoints/` — all 648,000 rows are there, with
`interval_defined` so that undefined intervals can be counted as the
unconditional misses they are. `replication-features/` carries the seed of every
one of the 108,000 replications, so an individual replication can be
regenerated rather than taken on trust.

## The `-v1.1` engine files

`primary-engine-v1.1.R` and `primary-shard-v1.1.R` are the revision that ran;
the base files are their predecessor. Both ship because the audit scripts that
compare them are part of the record:

- `audit-primary-v1.1-execution-path.R` — which code path actually executed
- `validate-primary-runtime-identity.R` — that the runtime matched the declared protocol
- `adjudicate-strict-threshold-v1.1.R`, `audit-strict-threshold-v1.1.R` — the strict-threshold re-adjudication

Reading the pair is how you check that the revision changed what it said it
changed.
