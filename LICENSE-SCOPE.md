# Which licence covers which file

Two licences apply. This file routes every artifact class to one of them so the
question never needs to be inferred from a file's location.

The machine-readable authority is `provenance/release-files.csv`, with one row
per public file. **Executable type takes precedence over directory:** every
`.R`, `.py`, and `.sh` file is MIT-licensed even when it sits under
`data-frozen/` or `provenance/`. The path rules below apply after that override.

| Path | Class | Licence |
|---|---|---|
| `00_setup.R`, `common/`, `exhibits/`, `verification/`, `reference-code/` | code | [MIT](LICENSE) |
| `data-frozen/design/`, `data-frozen/confirmatory/`, `data-frozen/worker-tiers/`, `data-frozen/validation/` | synthetic simulation evidence | [CC BY 4.0](LICENSE-DATA) |
| `data-frozen/empirical/artifacts/` | derived statistics from the SRS application | [CC BY 4.0](LICENSE-DATA) |
| `data-frozen/empirical/responses/` | **third-party responses** | CC BY 4.0 **upstream** — Caliciuri et al. (2024), OSF `jk9dp`; see [LICENSE-DATA](LICENSE-DATA) |
| `outputs/` | rebuilt figures, tables and ledger: the article's (`outputs/figures/`, `outputs/floats/`, `outputs/key_numbers.csv`) and the confirmatory stage's (`outputs/confirmatory-stage/`) | [CC BY 4.0](LICENSE-DATA) |
| `provenance/` | protocol, receipts, registers (except executable code) | [CC BY 4.0](LICENSE-DATA) |
| `docs/` | the replication guide | [CC BY 4.0](LICENSE-DATA) |
| `docs/assets/guide-icons.woff`, its licence notice, and the guide's Bootstrap icon font/styles | third-party guide icons | MIT; the upstream copyright and licence are retained in `docs/assets/guide-icons-LICENSE.txt` |
| `verification/oracles/` | code | [MIT](LICENSE) |
| `paired-comparison/tools/`, `paired-comparison/engine/` executables, `paired-comparison/Makefile` | code | [MIT](LICENSE) |
| `paired-comparison/data/`, `paired-comparison/protocol/`, `paired-comparison/engine/` non-executable files (specifications, locks, manifests, receipts) | revision-stage saved results and protocol record | [CC BY 4.0](LICENSE-DATA) |
| `paired-comparison/floats/`, `paired-comparison/figures/`, `paired-comparison/tools/key_numbers_v5.csv` | the article's rebuilt tables, figures and ledger | [CC BY 4.0](LICENSE-DATA) |
| `paired-comparison/manuscript-records/` | the manuscript's reproducibility records, which the supplement cites by path | [CC BY 4.0](LICENSE-DATA) |
| `paired-comparison/engine/inventory/empirical-X.rds` | **third-party responses** (the SRS matrix as the engine consumed it) | CC BY 4.0 **upstream** — Caliciuri et al. (2024), OSF `jk9dp`; see [LICENSE-DATA](LICENSE-DATA) |

The release-boundary audit rejects an executable whose per-file register does
not resolve to MIT and rejects any public file missing a classification.

## The one case that is not ours to grant

`data-frozen/empirical/responses/`, and the same response matrix as the
paired-comparison engine consumed it (`paired-comparison/engine/inventory/empirical-X.rds`),
are redistributed under the depositors' own CC BY 4.0 terms. This package adds no restriction and removes none. A user who
redistributes those files inherits the obligation to attribute Caliciuri et al.
(2024), independently of anything this package says.

## What is not here

The `bayesmokken` package is not vendored. It is a separate public repository
with its own licence: <https://github.com/joonho112/bayesmokken>.
