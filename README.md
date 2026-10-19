# Replication package: a calibrated Bayesian bootstrap interval for Mokken's H

[![Code: MIT](https://img.shields.io/badge/Code-MIT-blue.svg)](LICENSE)
[![Content: CC BY 4.0](https://img.shields.io/badge/Content-CC%20BY%204.0-green.svg)](LICENSE-DATA)
[![R >= 4.1](https://img.shields.io/badge/R-%3E%3D%204.1-1f65b7.svg)](https://www.r-project.org/)

This repository is the replication package for

> **A Calibrated Bayesian Bootstrap Confidence Interval for Mokken's
> Scale-Level Scalability Coefficient.**
> JoonHo Lee (2026). arXiv preprint (identifier forthcoming).
> <!-- TODO(author): replace with the arXiv identifier / DOI once posted. -->

It contains the code that produces every number, figure and table in the paper;
the frozen data those exhibits are built from; the complete raw evidence
underneath it; an annotated reference copy of the pipeline that produced it; and
the governance record showing what was fixed before what. A rendered walkthrough
is the [**replication guide**](https://joonho112.github.io/bayesmokken-scalability-replication/)
(source in `docs/`).

**You need no external data.** Clone, run four commands, and all 15 exhibits
rebuild in about six seconds; the full bare-copy rehearsal takes about 12.

---

## Quick start

```bash
Rscript 00_setup.R                          # reports what's missing; installs nothing
Rscript exhibits/00_build_all.R             # 9 figures + 6 floats + the ledger, ~6s
Rscript verification/verify_reproduction.R  # 16 / 16
bash verification/cold_start_rehearsal.sh   # everything, from a bare copy, ~12s
```

Requires macOS, R ≥ 4.1, eleven CRAN packages, and four command-line tools
(`pdfinfo`, `pdftoppm`, `python3`, `quarto`); `00_setup.R` checks that exact
contract and exercises the Quartz PDF and JSON paths used by the build.
`bayesmokken` and `mokken` are **optional** — they are needed only for the
independent oracle lane, not to rebuild a single exhibit. Every entry point
works when invoked by absolute path from outside the clone.

---

## What is reproduced

From a frozen snapshot of a **32-cell, 108,000-replication** confirmatory
simulation and an application to the Scientific Reasoning Scale:

- **All 15 published exhibits.** The six LaTeX floats are **byte-identical** to
  what the paper prints; the nine figures match on page geometry and a
  fixed-DPI render hash. The parity target is the published manuscript build,
  not this package's own output.
- **The 196-key number ledger, byte-identical** to the one the manuscript was
  verified against — SHA-256 `d128c692ce2b3c21…`, the constant the manuscript's
  own verifier carries. The frozen snapshot carries the paper's entire numeric
  basis exactly, not approximately.
- **62 of the manuscript's 63 concordance checks**, re-expressed against the
  *rebuilt* ledger rather than the shipped one. The 63rd is a property of the
  manuscript's text and is checked where the text lives.

The headline: family-level coverage of **94.53 %–95.06 %** for the calibrated
interval against **94.04 %–94.59 %** for the raw equal-tail one, at a nominal
95 % and a prespecified equivalence band of [92.5 %, 97.5 %].

## What is *not* reproduced

The confirmatory run. Twelve parallel workers on a 32-core cloud instance
produced **395 MB** of raw output; re-running it needs the research tree's
layout and about 32 core-hours. The pipeline ships as annotated reference code
(`reference-code/`) and is documented in
[`PIPELINE.md`](reference-code/PIPELINE.md) rather than enabled — including how
the remote finalizer failed, how the evidence was moved and re-verified, and a
defect that was found, confirmed and bounded *before* the gate was evaluated.

The reasoning is in [`provenance/publication-boundary.md`](provenance/publication-boundary.md):
**395 MB of raw output is an input to the claims, not a claim.**

---

## The raw evidence does ship

Unusually for a package this size, the tier underneath the analysis ships too —
392 MB of CSV, gzipped to 34 MB:

| Tier | Rows | What |
|---|---:|---|
| `worker-tiers/endpoints/` | **648,000** | every interval: bounds, definedness, length |
| `worker-tiers/threshold-scores/` | **324,000** | the probability-calibration evidence |
| `worker-tiers/replication-features/` | **108,000** | one row per replication, **carrying its seeds** |

So you can recompute any coverage number in the paper yourself, and regenerate
any individual replication rather than taking it on trust
([`provenance/seed-tree.md`](provenance/seed-tree.md)).

## Data availability

**The simulation evidence is unencumbered** — synthetic, from a documented seed
tree.

**The empirical responses ship under their depositors' own licence.** The
Scientific Reasoning Scale administration is CC BY 4.0 (OSF project
[`jk9dp`](https://osf.io/jk9dp/), licence verified against the OSF API), reaching
the analysis through the [Item Response Warehouse](https://datapages.github.io/irw/)
rendering. Both hops are digest-locked. 337 complete cases, 11 items.

The mirror is a **hard dependency**, not a convenience: Figure 1 draws its
observed-data panel from the response matrix itself.

See [`DATA_ACCESS.md`](DATA_ACCESS.md) for the chain and how to re-obtain it,
and [`LICENSE-SCOPE.md`](LICENSE-SCOPE.md) for artifact-class routing.

---

## Layout

```
├── 00_setup.R              environment check; installs nothing
├── config.yml              the declared contract: tiers, counts, gates
├── common/R/               paths.R (the only file that resolves a location), io.R
├── data-frozen/            36 MB, 120 files — see CODEBOOK.md
├── exhibits/               the runnable layer
├── outputs/                9 figures, 6 floats, the 196-key ledger
├── reference-code/         the pipeline, annotated, NEVER sourced
├── provenance/             boundary, seeds, governance, the registers
├── verification/           the gates, their controls, and the oracles
├── docs/                   the replication guide
└── paired-comparison/      the article's paired comparison with standard intervals:
                            saved results, protocol and lock, engine, reconstruction scripts
```

Two conventions carry the rest. **Absolute paths live in exactly one file**
(`common/R/paths.R`), which contains none itself. And the executable paths in
`provenance/runnable-code.csv` never source or execute `reference-code/`.
Verification may read archival files as text/data to validate their banners and
digests; the quarantine gate distinguishes those reads from execution.

---

## Verification

| Gate | Asks | Result |
|---|---|---|
| `verify_reproduction.R` | did the build reproduce the paper's exhibits? | **16 / 16** |
| `verify_manuscript_numbers.R` | does the rebuilt ledger agree with the paper? | digest match + **62 / 62** |
| `verify_semantics.R` | are IDs, exact inputs, axes, claims and the codebook consistent? | **20 / 20** |
| `verify_governance.R` | does the receipt chain close? | **114 / 114** |
| `verify_reobtainment.R` | does an order-independent IRW row set reproduce the archived CSV? | **pass** |
| `verify_quarantine.py` | can runnable code execute the archival pipeline? | **0 findings** |
| `disclosure_scan.py` | does the exact release set contain a disclosure or licence defect? | **0 findings** |
| `oracles/run_oracles.R` | does an independent implementation agree? | **6 / 6** |
| `negative_controls.sh` | do the gates fail when they should? | **16 / 16** |
| `cold_start_rehearsal.sh` | does it work from a bare copy? | **15 / 15** |

```bash
bash verification/cold_start_rehearsal.sh   # runs all of the above
```

**A gate that cannot fail is not a gate.** Each control plants one
defect in a scratch copy and asserts the owning gate turns red — including one
that changes nothing and requires all five gates to pass.

**The oracle lane is the only evidence here that is external to the project:**
`mokken::coefH()`, a separate codebase by different authors, recomputed live
from the shipped responses and agreeing to 8.33e-17 at scale level.

Known limits are in the guide's
[reproducibility chapter](https://joonho112.github.io/bayesmokken-scalability-replication/09-reproducibility.html) —
principally cross-platform Poppler raster identity for figure parity.

---

## The paired comparison with standard intervals

The published article adds a second simulation stage to the confirmatory run
described above. On fresh common samples from the same 32 population laws, the
calibrated interval was evaluated side by side with six standard intervals
(raw equal-tail Bayesian bootstrap, nonparametric-bootstrap percentile and BCa,
and the Wald and range-preserving intervals of `mokken`) in five modules —
198,001 scheduled samples and 1,596,820 interval endpoints, under a separate
internal protocol lock. That stage is the article's main simulation evidence,
and it lives in one self-contained directory:

[**`paired-comparison/`**](paired-comparison/README.md) — the 32 saved-result
files from which every table and figure of the article is reconstructed, the
scripts that reconstruct them (ledger, 13 table floats, all figures), the
protocol, method contracts, designs and lock, the engine sources and cloud
execution record, and a SHA-256 manifest of every file. Its README states the
two levels of reproduction the article distinguishes and lists, with sizes and
digests, what is deposited and what is not (the three large production job
manifests and the 8.9 GB per-replication exports).

Nothing in that directory is read by the exhibit layer or the gates above, and
nothing there reads them; the two stages are verified independently.

---

## Software

| Package | Version | Source |
|---|---|---|
| bayesmokken | ≥ 0.9.0 | <https://github.com/joonho112/bayesmokken> |

Pinned, not vendored.

## Companion package

The clustered-polytomous extension has its own package:
[`bayesmokken-clustered-polytomous-replication`](https://github.com/joonho112/bayesmokken-clustered-polytomous-replication).

Neither package depends on the other and they share no data. A reviewed base
set of **14 release-support files** is byte-identical; the exact paths and
SHA-256 values are recorded in `provenance/shared-harness-files.csv`. This set
includes `00_setup.R`, licence/metadata files, six verification scripts, shared
styles, handoff, and upstream-oracle documentation. Package-specific code and
all evidence remain separate.

## Citation

```
Lee, J. (2026). Replication package for "A Calibrated Bayesian Bootstrap
Confidence Interval for Mokken's Scale-Level Scalability Coefficient."
```

`CITATION.cff` carries the machine-readable form. Please cite the paper as well.

## Licence

Code is [MIT](LICENSE). Data, exhibits and the guide are
[CC BY 4.0](LICENSE-DATA); the SRS responses are redistributed under their
depositors' own CC BY 4.0 terms, which this package cannot relicense.
