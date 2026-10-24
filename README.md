# Replication package: a calibrated Bayesian bootstrap interval for Mokken's H

[![Code: MIT](https://img.shields.io/badge/Code-MIT-blue.svg)](LICENSE)
[![Content: CC BY 4.0](https://img.shields.io/badge/Content-CC%20BY%204.0-green.svg)](LICENSE-DATA)
[![R >= 4.1](https://img.shields.io/badge/R-%3E%3D%204.1-1f65b7.svg)](https://www.r-project.org/)

This repository is the replication package for

> **A Calibrated Bayesian Bootstrap Confidence Interval for Mokken's
> Scale-Level Scalability Coefficient.**
> JoonHo Lee and Stefanie A. Wind (2026). Preprint (identifier forthcoming).
> <!-- TODO(author): replace with the preprint identifier / DOI once posted. -->

**Correspondence:** JoonHo Lee ([jlee296@ua.edu](mailto:jlee296@ua.edu)).

The article rests on two simulation stages and an empirical application. This
package contains the code that produces every number, figure and table of the
article and its Online Supplement; the saved results those exhibits are built
from; the complete raw evidence of the confirmatory stage; an annotated
reference copy of the pipeline that produced it; the protocol locks and receipts
showing what was fixed before what; and the paired comparison's engine sources
and cloud execution record. A rendered walkthrough is the
[**replication guide**](https://joonho112.github.io/bayesmokken-scalability-replication/)
(source in `docs/`).

**You need no external data.** Clone, run four commands, and the 27 exhibits
the article prints rebuild, together with the 15 of its confirmatory stage, in
about 16 seconds.

---

## Quick start

```bash
Rscript 00_setup.R                          # reports what's missing; installs nothing
Rscript exhibits/00_build_all.R             # both layers below, ~16 s
Rscript verification/verify_reproduction.R  # 28 / 28 + 16 / 16
bash verification/cold_start_rehearsal.sh   # everything, from a bare copy, ~110 s
```

Requires macOS, R ≥ 4.1, eleven CRAN packages, and five command-line tools
(`pdfinfo`, `pdftoppm`, `pdftotext`, `python3`, `quarto`); `00_setup.R` checks that exact
contract and exercises the Quartz PDF and JSON paths used by the build.
`bayesmokken` and `mokken` are **optional** — they are needed only for the
independent oracle lane, not to rebuild a single exhibit. Every entry point
works when invoked by absolute path from outside the clone.

---

## The two stages

| Stage | What it established | Deposited in | Rebuilt into |
|---|---|---|---|
| **Confirmatory stage** | 32 cells, 108,000 replications: the calibrated interval met all nine prespecified acceptance criteria | `data-frozen/`, `reference-code/`, `provenance/governance/` | `outputs/confirmatory-stage/` |
| **Paired comparison** | on fresh common samples from the same 32 population laws, the calibrated interval side by side with five other standard intervals (six in total), plus four sensitivity modules: 198,001 scheduled samples, 1,596,820 interval endpoints, under its own protocol lock | [`paired-comparison/`](paired-comparison/README.md) | `outputs/` |

The article prints exhibits from both: of its 11 figures and 16 tables, Figure 1,
three appendix figures and two appendix tables come from the confirmatory stage.
`outputs/` holds all 27 in the manuscript's own layout.

## What is reproduced

- **All 27 exhibits the article prints.** The 16 LaTeX floats are
  **byte-identical** to the published manuscript build; the 11 figures match on
  page geometry and a fixed-DPI render hash. The parity target is the published
  build, not this package's own output.
- **The article's 1,402-key number ledger, byte-identical** to the one the
  manuscript was verified against.
- **The article's own number audit**, run unchanged against the *rebuilt*
  ledger: all 28 regeneration and data checks selected by this wrapper's
  policy pass. The remaining 94 registered checks are not run by the wrapper.
  One of those wording checks reads the deposited SRS float, so 29 checks are
  technically possible here; the other 93 need the manuscript's sources or
  PDFs. All 122 run with the manuscript's `make check`.
- **The confirmatory stage on its own**: its 15 exhibits and 196-key ledger
  (SHA-256 `d128c692…`) against the build of the manuscript version that first
  reported it, and 62 of that manuscript's 63 concordance checks on the rebuilt
  ledger.

The headline, from the paired comparison: family-level coverage of **.9451 to
.9502** for the calibrated interval (equal-family overall .9477) against **.9406
to .9466** for the raw equal-tail interval (overall .9437), at a nominal .95 — a
paired gain of +0.41 percentage points at a mean-length cost of 2.46% to 2.65%.
This reproduces the confirmatory stage, where the calibrated interval's family
coverage was .9453 to .9506.

## What is *not* reproduced

**Neither stage's stochastic computation.**

The confirmatory run used twelve parallel workers on a 32-core cloud instance,
produced **395 MB** of raw output, and needs the research tree's layout and about
32 core-hours. The pipeline ships as annotated reference code
(`reference-code/`) and is documented in
[`PIPELINE.md`](reference-code/PIPELINE.md) rather than enabled — including how
the remote finalizer failed, how the evidence was moved and re-verified, and a
defect that was found, confirmed and bounded *before* the gate was evaluated.

The paired comparison ran on Google Cloud. Its engine ships as source
(`paired-comparison/engine/`) and refuses to generate samples anywhere but a
verified Google Cloud Linux node. Two parts of its record are not deposited: the
module A, B and C production job manifests (158 MB, whose digests are in the
lock, its sidecars and `provenance/excluded-digests.csv`) and the 8.9 GiB of
per-replication exports. The paired comparison's
[README](paired-comparison/README.md) states the two levels of reproduction the
article distinguishes (Appendix H) and which file answers which requirement.

The reasoning is in [`provenance/publication-boundary.md`](provenance/publication-boundary.md):
**raw output is an input to the claims, not a claim.**

---

## The raw evidence does ship

For the confirmatory stage, the tier underneath the analysis ships too — 392 MB
of CSV, gzipped to 34 MB:

| Tier | Rows | What |
|---|---:|---|
| `worker-tiers/endpoints/` | **648,000** | every interval: bounds, definedness, length |
| `worker-tiers/threshold-scores/` | **324,000** | the probability-calibration evidence |
| `worker-tiers/replication-features/` | **108,000** | one row per replication, **carrying its seeds** |

So you can recompute any coverage number of that stage yourself, and regenerate
any individual replication rather than taking it on trust
([`provenance/seed-tree.md`](provenance/seed-tree.md)). For the paired
comparison, the 32 saved-result files carry the full-precision summaries, with
failure rows and undefined quantities present and their scheduled and
conditional denominators distinguished.

## Data availability

**The simulation evidence is unencumbered** — synthetic, from documented seed
trees.

**The empirical responses ship under their depositors' own licence.** The
Scientific Reasoning Scale administration is CC BY 4.0 (OSF project
[`jk9dp`](https://osf.io/jk9dp/), licence verified against the OSF API), reaching
the analysis through the [Item Response Warehouse](https://datapages.github.io/irw/)
rendering. Both hops are digest-locked. 337 complete cases, 11 items. The
paired comparison's engine consumed the same matrix, which ships with it under
the same terms.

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
├── data-frozen/            the confirmatory stage's snapshot, 36 MB, 120 evidence files — see CODEBOOK.md
├── exhibits/               the runnable layer: 01–08 the confirmatory stage, 10_article_v7.R the article
├── outputs/                what the article prints: figures/ (11), floats/ (16), the 1,402-key ledger
│   └── confirmatory-stage/ the confirmatory stage's 9 figures, 6 floats, the 196-key ledger
├── paired-comparison/      the paired comparison: saved results, the article's reconstruction scripts,
│                           protocol and lock, engine, cloud record, the supplement's companion records
├── reference-code/         the confirmatory pipeline, annotated, NEVER sourced
├── provenance/             boundary, seeds, governance, the registers
├── verification/           the gates, their controls, and the oracles
└── docs/                   the replication guide
```

Three conventions carry the rest. **Absolute paths live in exactly one file**
(`common/R/paths.R`), which contains none itself. The executable paths in
`provenance/runnable-code.csv` never source or execute `reference-code/`;
verification may read archival files as text or data to validate their banners
and digests, and the quarantine gate distinguishes those reads from execution.
And **the article's own scripts run unchanged**: `exhibits/10_article_v7.R`
runs `paired-comparison/tools/`, byte-identical to the manuscript's, in a
scratch copy and collects their outputs, so the deposit is never written to.

---

## Verification

| Gate | Asks | Result |
|---|---|---|
| `verify_reproduction.R` | did the build reproduce what the article prints, and the confirmatory stage's exhibits? | **28 / 28** + **16 / 16** |
| `verify_manuscript_numbers_v7.py` | does the rebuilt ledger pass the article's own number audit? | **28 / 28** portable checks |
| `verify_manuscript_numbers.R` | does the rebuilt confirmatory-stage ledger agree with the paper that first reported it? | digest match + **62 / 62** |
| `verify_semantics.R` | do registers, inputs, axes, colours and the captions' claims agree with the data? | **49 / 49** |
| `verify_governance.R` | does the confirmatory stage's receipt chain close? | **114 / 114** |
| `verify_paired_governance.R` | does the paired comparison's lock chain close? | **10 / 10** |
| `verify_reobtainment.R` | does an order-independent IRW row set reproduce the archived CSV? | **pass** |
| `verify_quarantine.py` | can runnable code execute the archival pipeline? | **0 findings** |
| `disclosure_scan.py` | does the exact release set contain a disclosure or licence defect? | **0 findings** |
| `oracles/run_oracles.R` | does an independent implementation agree? | **6 / 6** |
| `oracles/package_oracle.R` | does the pinned bayesmokken 0.10.0 give the article's SRS interval? | **12 / 12** |
| `oracles/stage2_engine_tests.py` | do the paired comparison's deterministic engine tests pass from this copy? | **5 / 5** (198 checks) |
| `negative_controls.sh` | do the gates fail when they should? | **25 / 25** |
| `cold_start_rehearsal.sh` | does it work from a bare copy? | **21 / 21** |

```bash
bash verification/cold_start_rehearsal.sh   # runs all of the above
```

**A gate that cannot fail is not a gate.** Each control plants one
defect in a scratch copy and asserts the owning gate turns red — including one
that changes nothing and requires every integrity gate to pass.

**The oracle lane is the only evidence here that is external to the project:**
`mokken::coefH()`, a separate codebase by different authors, recomputed live
from the shipped responses and agreeing to 8.33e-17 at scale level.

Known limits are in the guide's
[reproducibility chapter](https://joonho112.github.io/bayesmokken-scalability-replication/09-reproducibility.html) —
principally cross-platform Poppler raster identity for figure parity.

---

## Software

| Package | Version | Source |
|---|---|---|
| bayesmokken | 0.10.0 | <https://github.com/joonho112/bayesmokken> |

Pinned, not vendored. The paired comparison's engine mirrors two files of the
public package as they stood at 0.9.0; those copies are pinned in
`paired-comparison/engine/inventory/`.

## Companion package

The clustered-polytomous extension has its own package:
[`bayesmokken-clustered-polytomous-replication`](https://github.com/joonho112/bayesmokken-clustered-polytomous-replication).

Neither package depends on the other and they share no data. A reviewed base
set of **10 release-support files** is byte-identical; the exact paths and
SHA-256 values are recorded in `provenance/shared-harness-files.csv`. This set
includes licence/metadata files, three verification scripts, shared styles, the
1.0.0 handoff record, and upstream-oracle documentation. Package-specific code
and all evidence remain separate.

## Versions

2.0.0 accompanies the article's final version. Version 1.0.0 accompanied the
earlier manuscript version that reported the confirmatory stage alone;
everything it reproduced is still reproduced here, as the confirmatory-stage
layer.

## Citation

```
Lee, J., & Wind, S. A. (2026). Replication package for "A Calibrated Bayesian
Bootstrap Confidence Interval for Mokken's Scale-Level Scalability Coefficient"
(Version 2.0.0).
```

`CITATION.cff` carries the machine-readable form. Please cite the article as well.

## Licence

Code is [MIT](LICENSE). Data, exhibits and the guide are
[CC BY 4.0](LICENSE-DATA); the SRS responses are redistributed under their
depositors' own CC BY 4.0 terms, which this package cannot relicense.
