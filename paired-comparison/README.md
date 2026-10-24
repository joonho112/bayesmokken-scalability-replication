# Paired comparison with standard intervals — the article's revision stage

This directory deposits the second simulation stage of

> **A Calibrated Bayesian Bootstrap Confidence Interval for Mokken's
> Scale-Level Scalability Coefficient.** JoonHo Lee and Stefanie A. Wind
> (2026).

Its files are those of the article's final version (manuscript v7, 40-page
article and 49-page Online Supplement): every file below that also exists in
the manuscript folder is byte-identical to it (`SOURCES.csv`).

The rest of this repository holds the **confirmatory stage** (the 32-cell,
108,000-replication run, its worker tiers, governance record and exhibit
layer). The article's main simulation evidence is a later, separately locked
**paired comparison**: on fresh common samples from the same 32 population
laws, the calibrated interval is evaluated side by side with five other standard
intervals (six standard intervals in total) (raw equal-tail Bayesian bootstrap, nonparametric-bootstrap
percentile and BCa, and the Wald and range-preserving intervals of `mokken`),
plus two historically screened diagnostics, in five modules:

| Module | What | Conditions | Scheduled outer samples | Draws |
|---|---|---:|---:|---|
| A | fresh paired comparison on the 32 confirmatory laws | 32 | 108,000 (22 regular × 4,000 + 10 stress × 2,000) | B = 2,000 |
| B | matched N / J contrasts at H = .30 | 10 | 40,000 | B = 2,000 |
| C | designated-pair gap (tie) sensitivity | 12 | 48,000 | B = 2,000 |
| D | finite-draw sensitivity with independent inner seeds | 4 | 2,000 (500 per cell; 3 inner seed pairs on the first 50) | B ∈ {2,000; 10,000; 50,000} |
| E | the Scientific Reasoning Scale application (337 × 11) | 1 | 1 (stored BB draws reused, fresh NPB draws) | B ∈ {2,000; 10,000; 50,000} |

In all, 198,001 scheduled scientific outer samples and 1,596,820 endpoint rows,
computed on Google Cloud (Linux x86_64, R 4.6.0, `mokken` 3.1.2, `boot` 1.3-32)
under the internal protocol lock `PAPERA-V4-REVISION-20261006-v1`
(`protocol/lock.json`, locked 2026-10-06T11:56:18Z, before any new sample was
drawn and after the confirmatory results were known). The lock is an internal,
time-ordered record, not an externally witnessed registration.

Nothing here reads anything outside this directory. The archive's article
layer (`../exhibits/10_article_v7.R`) runs the scripts in `tools/` unchanged,
in a scratch copy of this directory, and collects their outputs into
`../outputs/`; this directory itself is never written to. Its lock chain is
checked by `../verification/verify_paired_governance.R`.

---

## Two levels of reproduction

The article's Appendix H distinguishes two levels. This directory supports the
first completely and the second in part; the table after each paragraph says
which file answers which requirement.

**Saved-result reconstruction** starts from the locked population truths, the
full-precision endpoint and summary exports of both stages, and the archived
SRS artifacts, and regenerates every table and figure of the article and its
supplement without new random sampling. The scripts that do so, the saved
summaries they read, and a manifest of their SHA-256 digests are deposited
here. Failure rows and undefined quantities remain present in the saved
summaries, with their scheduled and conditional denominators distinguished.
Display rounding is applied at generation time and is not an input to any
analysis.

| Requirement | Here |
|---|---|
| locked population truths | `protocol/truth/normative-population-truth.json` (+ `.sha256`, validation receipt); the per-condition truths are also carried in the `data/` summaries |
| summary exports of the paired comparison (modules A–E, status inventory) | `data/` — 28 files, byte-identical to the Phase 8 analysis exports of the revision study |
| summary exports of the confirmatory stage used by the article | `data/historical-sf04-*.csv`, `data/key_numbers_v3.csv` (the confirmatory ledger, SHA-256 `d128c692…`, the same file as `../outputs/confirmatory-stage/key_numbers.csv`), `data/sf04-gate-spec.csv`, `data/cell-efficiency.csv`, `data/stress-audit.csv`, `data/tail-misses.csv` |
| archived SRS artifacts | `data/ppsrs-*` (item and pair H, the 50,000 stored BB draws, seed and draw-count sensitivity) |
| the scripts | `tools/` and `Makefile` (see *Running the reconstruction*) |
| the digest manifest | `notes/data-manifest-sha256.txt` (the 32 saved-result files, asserted by `tools/verify_numbers.py`) and `MANIFEST-sha256.txt` (every file in this directory) |

**Fresh stochastic execution** additionally requires the versioned R engines,
the data-generating and sample manifests, the package environment, the
generator and seed contracts, the protocol locks, and the cloud execution
instructions of the paired comparison. The confirmatory stage's archived raw
outputs (`../data-frozen/worker-tiers/`) make re-running its original
computation unnecessary, and every random stream of that stage is seeded and
draw-major, so its results are independent of batch size and worker count. The
original confirmatory response matrices were not recovered and shown identical
to the paired comparison's matrices, which is why the latter used fresh common
samples under the same laws. Saved-result agreement is not proof of a fresh
stochastic rerun.

| Requirement | Here |
|---|---|
| versioned R engines | `engine/R/` (runner, sample factory, method interface, the six standard intervals and two diagnostics, design builders) and `engine/upstream/` (the SF04 data-generating constructors and truth oracle the factory calls); `engine/inventory/public-bayesmokken-0.9.0/` pins the two public-package files the engine mirrors, at commit `2cfcf40a` |
| data-generating manifests | `protocol/core-design.csv` + `core-specs.rds`, `matched-design.csv` + `matched-specs.rds`, `sensitivity-design.csv` + `sensitivity-specs.rds`, `finite-draw-design.csv`, `condition-register.csv` (59 conditions); the `.rds` specifications hold the complete constructor outputs and no generated samples |
| sample (job and seed) manifests | `protocol/manifests/`: the three pilot manifests and the module D and E production manifests are deposited; the module A, B and C production manifests are **not** (see *What is not here*); every manifest's upstream digest is in `protocol/lock.json` and the `.sha256` sidecars |
| package environment | `engine/cloud/package-env.lock.json` (GCP node, R 4.6.0, package versions, build strings, source-tarball digests, single-thread settings) and `engine/cloud/receipts/gcp-stochastic-smoke.json` (the Phase 6 parity smoke, PASS) |
| generator and seed contracts | `protocol/method-contract.yaml`, `protocol/core-comparison.yaml`, `protocol/analysis-plan.yaml`, `engine/run/README.md` (seed domains SAMPLE / BB / NPB, the contiguous allocator, L'Ecuyer-CMRG + Inversion + Rejection) |
| protocol locks | `protocol/lock.json` (+ `lock.json.sha256`, the upstream digest), `protocol/payload-manifest.csv` (the 37-file runtime payload; `PAYLOAD-MAP.csv` maps each entry to its copy here), `protocol/analysis-review.md`, the two design notes |
| cloud execution instructions | `engine/cloud/stochastic-smoke-readme.md`, `engine/run/README.md`, `engine/run/run-shard.R`, `engine/run/check-manifest.py` |

The engine refuses to generate samples or draws anywhere but on a verified
Google Cloud Linux node; this is a property of `engine/R/runner.R` and
`engine/R/sample-factory.R`, not a configuration. Nothing in this directory
starts, bills or authorizes any cloud resource.

---

## Layout

```
paired-comparison/
├── README.md               this file
├── MANIFEST-sha256.txt     SHA-256 of every other file here (shasum -c)
├── SOURCES.csv             where each file came from, with source and shipped digests
├── PAYLOAD-MAP.csv         the 37 runtime-payload files of protocol/payload-manifest.csv → their copies here
├── Makefile                the manuscript's Makefile; `figures` and `tables` run here
├── notes/                  data-manifest-sha256.txt — the 32 saved-result files;
│                           legacy-assets-v7-sha256.txt — the manuscript's pins of the 9 confirmatory-stage display files
├── data/                   32 saved-result files (28 revision-study exports, 4 confirmatory-stage files)
├── tools/                  build_key_numbers.py, build_tables.py, verify_numbers.py,
│                           00_common.R, 02_fig2_design.R … 07_supp_figures.R, key_numbers_v5.csv
├── floats/                 the 16 tables the article prints (14 generated + 2 confirmatory-stage), two earlier
│                           confirmatory-stage tables the manuscript retains but no longer prints, table-bindings.csv
├── figures/                the figures the article prints (PDF, PNG previews), historical/ = confirmatory-stage figures
├── manuscript-records/     the Online Supplement's companion records (see below)
├── protocol/               analysis plan, method contract, designs and specs, lock, payload manifest, manifests/, truth/
└── engine/                 R/ engines, upstream/ constructors, cloud/ environment and smoke, run/ entry points,
                            inventory/ stored SRS inputs and pinned package files, tests/ deterministic receipts
```

The manuscript's seven build tools (`preflight.py`, `bundle_source.py`,
`filter_aux.py` and four `*_v3_reference.*` scripts) are not deposited: they
act on the manuscript's LaTeX sources and PDFs, which are not part of this
directory.

**The supplement's companion records.** Appendices E, G and H of the Online
Supplement cite three records by path, as files supplied with the manuscript:
`reproducibility/execution-history.txt`, `reproducibility/software-history.txt`
and `reproducibility/application-provenance.txt`. Their byte copies, with the
record set's README, the three appendix sources saved before the supplement was
condensed (`source-excerpts/`) and the set's own digest manifest, are in
`manuscript-records/`: read the supplement's `reproducibility/…` as
`paired-comparison/manuscript-records/…`.

Counts and digests: `MANIFEST-sha256.txt`. Provenance of every file:
`SOURCES.csv` (source path relative to the research workspace, source digest,
shipped digest, transformation).

---

## Running the reconstruction

Requirements: R ≥ 4.1 with `dplyr`, `tidyr`, `readr`, `ggplot2`, `scales`,
`patchwork`, `ragg` (figures on macOS use the Quartz PDF device, as the
article's figures did), and Python 3 (standard library only). No package of
this repository's exhibit layer is needed, and `bayesmokken` is not needed.

```bash
cd paired-comparison

shasum -a 256 -c MANIFEST-sha256.txt                       # every file here
( cd data && shasum -a 256 -c ../notes/data-manifest-sha256.txt )   # the 32 saved-result files

python3 -I tools/build_key_numbers.py      # rebuilds tools/key_numbers_v5.csv (1,402 keys) from data/; byte-identical
python3 -I tools/build_tables.py --out /tmp/floats-rebuilt   # the 14 generated floats + table-bindings.csv; compare with floats/
Rscript tools/03_fig3_coverage.R           # one figure; writes figures/fig3_coverage.{pdf,png} in place
make tables                                # all generated floats, in place
make figures                               # ledger + all generated figures, in place
```

The scripts locate this directory relative to themselves and read only
`data/`, `tools/key_numbers_v5.csv` and, for the ledger assertions in the
figure scripts, the rebuilt ledger. Every headline number a figure draws is
asserted against the ledger before the file is written, and every printed table
cell is witnessed in `floats/table-bindings.csv` with its source file, row and
column. Figure PDFs carry a creation timestamp, so compare regenerated figures
by content, not by bytes.

`tools/verify_numbers.py` is the manuscript's number audit. Its PASS0 (data
manifest, confirmatory ledger) and PASS1 (ledger and the 14 generated floats
rebuilt byte-identically; the 9 confirmatory-stage display files against
`notes/legacy-assets-v7-sha256.txt`) run here; PASS2 and PASS3 grep the
manuscript's LaTeX sources and PDFs, which are not part of this deposit, so the
script stops after PASS1 when run from this directory. The `Makefile`'s `pair`, `combined`, `check` and `source` targets
likewise belong to the manuscript tree.

---

## Byte identity and the nine rewritten files

Every file was copied byte for byte from the manuscript folder or the
revision-study tree, with nine exceptions, all JSON, whose only change is the
replacement of machine-local path metadata: the author's workspace prefix was
removed (leaving the project-relative paths the files' own `path` fields
already use), and the cloud node's per-user library prefix was replaced by the
label `GCP_HOME/`. No digest, count, seed, method identifier or schedule value
changed; the check that only string leaves containing those prefixes differ was
run on each file. Upstream and shipped digests for all nine are in
`../provenance/redactions.csv`, alongside the confirmatory stage's three
redactions:

- `protocol/lock.json` — the upstream digest `ac4c1cae…` in `lock.json.sha256`
  is the digest the GCP environment lock and the validation receipts name;
- `protocol/manifests/pilot-main.json`, `pilot-draw.json`,
  `pilot-empirical.json`, `D.json`, `E.json` — the `.sha256` sidecars keep the
  upstream digests;
- `engine/tests/legacy-parity.json`, `engine/tests/protocol-lock-validation.json`;
- `engine/cloud/package-env.lock.json`.

`PAYLOAD-MAP.csv` verifies that 36 of the 37 runtime-payload files are
byte-identical to the digests `protocol/payload-manifest.csv` locked; the
37th, `legacy-parity.json`, is one of the rewritten receipts and is listed with
both digests.

---

## What is not here

| Item | Size | Why, and where its identity is recorded |
|---|---:|---|
| production job manifests for modules A, B, C (`A.json`, `B.json`, `C.json`) | 90.1 MB, 30.2 MB, 37.4 MB (21.5 MB gzipped together) | one row per scheduled job with its seeds; too large for the repository. Digests in `protocol/lock.json`, `protocol/manifests/*.sha256` and `../provenance/excluded-digests.csv`; schedule counts and seed ranges in `lock.json`; the allocator is deterministic (`engine/run/README.md`, `engine/run/build-protocol.R`). Available from the author, or as a release asset |
| full-precision per-replication exports (`validated-export01/`: endpoints, method details, RNG lineage, sample diagnostics, timing; 2,008 files) | 8.9 GiB (9,590,365,609 bytes) | the per-job rows the `data/` summaries aggregate; the export report with per-chunk digests and the independent key-pairing and RNG-integrity receipts are in the research tree. The `data/` summaries are the article's complete numeric basis |
| Phase 8 analysis staging databases (SQLite) | 1.85 GB, 677 MB, 815 MB, 356 MB | intermediate stores of the analysis scripts that produced `data/` |
| retrieved raw node archives (four nodes) | 1.56 GB (archives), 3.1 GB extracted | the compute nodes' raw output; superseded by the validated export |
| working ledgers and inventories of the revision study (input inventory with machine-local paths, retrospective correction ledgers, phase checkpoints, cloud operations logs) | — | authoring records, not inputs to any claim |

Nothing excluded is an input to a number in the article that the deposited
`data/` files do not already carry.

---

## Licences

Code (`tools/`, `engine/**/*.R`, `*.py`, `Makefile`) is MIT, as everywhere in
this repository. Saved results, protocol files, floats and figures are CC BY
4.0. `engine/inventory/empirical-X.rds` is the 337 × 11 Scientific Reasoning
Scale response matrix as the engine consumed it (no respondent identifiers);
like `../data-frozen/empirical/responses/`, it is redistributed under the
depositors' own CC BY 4.0 terms (Caliciuri et al., 2024, OSF `jk9dp`), which
this repository cannot relicense. The `data/ppsrs-*` files are statistics
derived from that administration. See `../LICENSE-SCOPE.md` and
`../DATA_ACCESS.md`.

## Candidate PDF legend display correction

The current canonical manuscript tools use vector colourbars for Figure 6(b)
and Figure F.4. Historical Figure F.2 is independently rebuilt by
`tools/08_historical_cells.R` with `tools/historical-v3-style.R`, extracted from
the original seven-method manuscript recipe and reading the existing saved
historical CSV. The archive's stage-1 port reproduces that corrected canonical
display. The previous v3 render target remains preserved; only the PDF legend
display is corrected, with scientific values and labels unchanged. See
`../provenance/pdf-legend-display-correction.json`.
