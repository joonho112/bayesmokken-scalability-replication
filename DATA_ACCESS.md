# Data access

**You need no external data.** Everything the exhibit layer reads ships: the
confirmatory stage's snapshot in `data-frozen/`, and the paired comparison's
saved results in `paired-comparison/data/`. This document exists so that a
reader can verify where they came from, and re-obtain the one third-party input
independently if they want to.

## What ships

| Tier | Origin | Redistribution |
|---|---|---|
| `data-frozen/`: design, confirmatory, worker tiers, validation | synthetic, generated from the documented seed tree | the authors' own — no upstream terms |
| `data-frozen/empirical/artifacts/` | statistics derived from the SRS application | the authors' own |
| `data-frozen/empirical/responses/` | **third-party responses** | redistributed under the depositors' CC BY 4.0 |
| `paired-comparison/data/`, `protocol/`, `engine/` | the paired comparison's saved results, protocol record and engine: modules A–D summarize synthetic samples from its own seed domains, module E statistics derived from the SRS application | the authors' own — no upstream terms |
| `paired-comparison/engine/inventory/empirical-X.rds` | **third-party responses**: the same SRS matrix, as the paired comparison's engine consumed it | redistributed under the depositors' CC BY 4.0 |

## The empirical responses

The application data is an Italian administration of the Scientific Reasoning
Scale: **337 complete cases, 11 true/false items.**

### Provenance, in two hops

```
OSF project jk9dp  ──►  Item Response Warehouse  ──►  data-frozen/empirical/responses/
   the depositors        the rendering the             the mirror this
                         analysis actually read        package ships
```

**Hop 1 — the deposit.** Caliciuri et al. (2024), *Psychometric properties of
the Scientific Reasoning Scale: application to the Italian context*,
<https://osf.io/jk9dp/>.

| | |
|---|---|
| Licence | **CC BY Attribution 4.0 International** (OSF licence id `563c1cf88c5e4a3877f9e96a`) |
| Verified | against the OSF API on 2026-07-26 |
| Design | 11 true/false items, Italian adults 18+, three Qualtrics orderings, snowball recruitment |
| Collection | 2024-03-25 to 2024-05-31 |
| Responses | 624 received → 606 consent-eligible → **337 complete cases analyzed** |

Source files at OSF, with the digests recorded at verification time:

| GUID | File | SHA-256 |
|---|---|---|
| `ynf8g` | `3. CFA&IRT_SRS (n=337).sav` | `5e74c650295a44f5250c43f01ee6df949b19db4addb177878dcb22b0de76fac0` |
| `748k2` | `Report_SRS (readme).html` | `0744fa9e760212d6348c49032eb16a8d2da15a71d029f0bdc5822e3ca9e4ea60` |
| `rgcwq` | `1. CODEBOOK SRS.xlsx` | `6ea931e5ac46a4365e8c67d03db435c097048afec07df82901d73b3c6f2f6f26` |

**Hop 2 — the rendering.** The analysis did **not** read the SPSS file
directly. It read an archived [Item Response Warehouse](https://datapages.github.io/irw/)
rendering. The pinned transform is
[`PPSRS_Caliciuri_2024.r`](https://github.com/itemresponsewarehouse/misc/blob/b494b1f65286e61a8608cfe028bc46356be7d071/data/PPSRS_Caliciuri_2024.r)
(SHA-256 `953a01a72e331c523acb4d7822c894b6cd2b1f3f3cc41fde4789f9f183f3ba50`)
in the IRW organization's `misc` fork at commit
`b494b1f65286e61a8608cfe028bc46356be7d071`. That fork identifies
[`ben-domingue/irw`](https://github.com/ben-domingue/irw) as its original
repository; the transform entered that history in
[`bd7ed42aa506fbc5be37dee17a4554145470a032`](https://github.com/ben-domingue/irw/commit/bd7ed42aa506fbc5be37dee17a4554145470a032).

The transform creates the long `id`/`item`/`resp` layout and `SRS1` … `SRS11`
names. It does **not** perform a complete-case filter: the 337-case source file
already represents the complete-case analysis set. Its direct output has the
same 3,707 keyed rows as the shipped CSV, but a different row order and byte
serialization. The archived IRW export order is therefore recorded explicitly
in `provenance/ppsrs-irw-export-order-v1.csv`.

### What ships here, and its digests

| File | Bytes | SHA-256 |
|---|---:|---|
| `ppsrs_caliciuri_2024.csv` | 47,707 | `0f05a9bdefac02edf13d28132f4c3d6b7894125c40de8c0048cc3a8d9e07c64f` |
| `ppsrs_caliciuri_2024.rds` | 7,062 | `72ca8785e01bcc78f26ff616f7a2249161d6072676cd65e0d0eb96ba84def6fc` |
| `dataset_manifest.yml` | 2,506 | `bcf4e0cb628f4cd18c72d1740f5d24608758adce1bf51a5cc445e3361067465b` |

All three are asserted against `data-frozen/empirical/artifacts/ppsrs-source-lock-v1.csv`
by the verification harness. To check by hand:

```bash
shasum -a 256 data-frozen/empirical/responses/*
```

### Re-obtaining it independently

1. Download the deposit from <https://osf.io/jk9dp/> (file `ynf8g`) and verify
   the OSF digest above.
2. Apply the pinned organization-fork transform linked above; verify its
   SHA-256 before execution. The historical commit link records its origin in
   the original repository.
3. Give the transform's `.RData`, `.rds`, or `.csv` output to the normalization
   script:

   ```bash
   Rscript verification/reobtain_ppsrs.R INPUT \
     /tmp/ppsrs_caliciuri_2024.csv /tmp/ppsrs_caliciuri_2024.rds
   ```

4. The normalized CSV must have SHA-256
   `0f05a9bdefac02edf13d28132f4c3d6b7894125c40de8c0048cc3a8d9e07c64f`.
   The RDS object is compared semantically because RDS compression and
   serialization bytes may vary by R/zlib runtime. Run
   `Rscript verification/verify_reobtainment.R` for the offline control.

The exact-byte claim applies only after the documented export-order stage. The
unpinned transform output is claimed to have the same keyed row multiset, not
the same bytes.

### What a downstream user inherits

Attribution to **Caliciuri et al. (2024)** for the responses, and credit to the
**Item Response Warehouse** for the rendering. This package adds no restriction
and can remove none. See [`LICENSE-DATA`](LICENSE-DATA).

## What does not ship, and why

For the confirmatory stage: the run's scheduling metadata, the AWS transfer
containers, and the 256 MB raw tier of the earlier Phase 8 validation study.
Each exclusion has a reason on record in
[`provenance/publication-boundary.md`](provenance/publication-boundary.md) and a
per-file verdict in [`provenance/ship-ledger.csv`](provenance/ship-ledger.csv).
The three worker tiers — every interval endpoint, every threshold score, and the
seed of every one of the 108,000 replications — do ship.

For the paired comparison: the module A, B and C production job manifests
(158 MB of per-job seed and condition rows) and the 8.9 GiB of per-replication
exports. The manifests' digests are recorded in `paired-comparison/protocol/lock.json`,
in their `.sha256` sidecars and in
[`provenance/excluded-digests.csv`](provenance/excluded-digests.csv); the
paired comparison's [README](paired-comparison/README.md) lists both with sizes.

Nothing excluded is an input to a claim of the article.

## The engine

`bayesmokken` is pinned, not vendored: <https://github.com/joonho112/bayesmokken>
(version 0.10.0). It is **optional** for this package — the exhibit layer
rebuilds from the saved results without it — and needed only to run the oracle
lane or to compute a new interval of your own.
