# The seed tree

Every one of the 108,000 replications carries its own seeds, and they ship. This
document says how they are laid out and how to use one.

The claim this supports is narrow and checkable: **randomness in this study was
assigned by a deterministic map from the design, not drawn as the run went
along.** A reader can pick any cell and any replication and see exactly which
seeds governed it.

## Where the seeds are

`data-frozen/worker-tiers/replication-features/` — 108,000 rows, one per
replication, keyed by `(cell_id, replication_id)`. That key is unique, which the
reader asserts on load.

Six columns carry the randomness:

| Column | Stream |
|---|---|
| `dgp_scalar_seed` | the data-generating draw for that replication |
| `bb_outer_scalar_seed` | the Bayesian bootstrap weight draws |
| `npb_scalar_seed` | the nonparametric bootstrap comparator |
| `dgp_global_rng_rank` | the DGP stream's position in the global sequence |
| `bb_outer_global_rng_rank` | likewise |
| `npb_global_rng_rank` | likewise |

## The layout, as it actually is

Measured across all 108,000 rows of the shipped tier:

| Property | Value |
|---|---|
| Distinct `dgp_scalar_seed` | **108,000** — one per replication, no reuse |
| Distinct `bb_outer_scalar_seed` | 108,000 |
| Distinct `npb_scalar_seed` | 108,000 |
| `bb_outer_scalar_seed − dgp_scalar_seed` | **always exactly 1** |
| `npb_scalar_seed − dgp_scalar_seed` | **always exactly 7** |
| Seed stride between consecutive replications in a cell | 64 |
| `dgp_global_rng_rank` stride | 64 |
| `dgp_scalar_seed` range | 2,050,648,407 – 2,058,712,343 |
| `dgp_global_rng_rank` range | 24,576,000 – 32,639,936 |

So each replication owns a **block of 64 consecutive seed values**, and the
three streams take fixed offsets 0, 1 and 7 within that block. The block is
wider than the three streams need, which is what stops any stream in one
replication from colliding with any stream in another — including the
comparators added later.

The offsets are constants of the design, not incidental: they hold for all
108,000 rows without exception.

## How the blocks are assigned

`reference-code/scripts/build-primary-seed-map.R` is the generator. Its logic:
each condition gets an index, each replication a local key of
`index × 10000 + replication`, and each stream a base
(`data_seed`, `bb_seed`, `bootstrap_seed`) that separates the streams before the
per-replication offset is applied.

The map is built **from the condition table alone** — no outcome, no timing, no
result. That is the property that matters: the seed a replication gets is a
function of where it sits in the design, and could have been written down before
the study ran. It was.

## Work was interleaved across the twelve workers

Within a cell, consecutive `replication_id` values sit in *different* worker
files: worker-01 holds replications 1, 13, 25, …, worker-02 holds 2, 14, 26, and
so on. The shard assignment is `replication_id mod 12`.

This matters for reading the raw tiers. A single worker file is **not** a
contiguous slice of the design — it is every twelfth replication of every cell.
Any per-cell summary has to bind all twelve files first, which is what
`read_worker_tier()` does.

## Using a seed

To regenerate one replication:

```r
source("common/R/paths.R"); source("common/R/io.R")

rf  <- read_worker_tier("replication-features")
row <- rf[rf$cell_id == "DGP-LMCI-v1-SF04__N0060__J03__H1500" &
          rf$replication_id == 1L, ]

row$dgp_scalar_seed        # 2050648407 -- the data
row$bb_outer_scalar_seed   # 2050648408 -- the bootstrap weights
row$npb_scalar_seed        # 2050648414 -- the comparator
```

The generating code is `reference-code/dgp-v3/dgp_generators_v3_restart_v1.R`,
with `reference-code/R/dgp/registry.R` mapping `family_id` to a generator, and
the cell's `n`, `j` and `target_h` in
`data-frozen/design/v3-restart-sf04-truth-lock-v1.csv`.

> That code is archival and nothing here sources it (see
> `reference-code/README.md`). Regenerating a replication is a thing a reader
> can do deliberately, with the pieces named above — it is not something the
> package does on its own.

## Figure seeds

Two figures draw illustrative material rather than reporting a statistic, and
they are seeded so parity holds:

- **Figure 1**, panel 2 — three illustrative Dirichlet weight draws. The header
  of `exhibits/01_fig1_concept.R` records that these are display-only and that
  every *reported* statistic in the figure comes from a locked artifact.

No other exhibit uses randomness. This was checked the hard way: an unseeded
jitter is a known way to break figure parity for no scientific reason, and the
150-dpi render hashes in `verification/expected/` would have caught it.

## What the seeds do not license

They let you regenerate a replication and check it. They do **not** let you
re-run the study — that needs the twelve-worker fleet and roughly 32 core-hours
(`reference-code/PIPELINE.md`). And a regenerated replication reproduces the
*computation*, not the platform: BLAS and RNG-stream details can differ across
machines, so treat a mismatch in the last bits as a platform difference until
you have ruled one out.

The upstream run took that seriously enough to audit it. The truth-serialization
audit found 24 of 32 cells disagreeing in the last bit or two between two
encodings of the same value, bounded at 3.886e-16 — recorded in
`provenance/governance/artifacts/v3-truth-serialization-diagnostic-receipt-v1.json`
and narrated in `reference-code/PIPELINE.md`.
