# The publication boundary

What ships, what does not, and why. Every file in the upstream tree has a
verdict in [`ship-ledger.csv`](ship-ledger.csv); this document is the reasoning
behind the verdicts.

## The shape of the decision

The confirmatory run produced **395,113,736 bytes** of raw output. The paper
draws 196 registered numbers from it. Between those two facts sits a choice
about what a replication package is for.

This package ships the tier at which the science happens — and, unusually, the
raw tier underneath it as well, because it compresses to something a reader can
actually download:

| | Raw | Shipped |
|---|---:|---:|
| worker evidence (3 tiers × 12 workers) | 395.1 MB | **34.4 MB** gzipped |
| everything else | ~2.5 MB | 2.6 MB |
| **package total** | | **~37 MB** |

Nothing that is an input to a claim is excluded. The four exclusions below are
containers, scheduling records, and another study's raw tier.

## What ships

| Tier | Why |
|---|---|
| `data-frozen/design/` | the 32-cell design and the truth values it was evaluated against |
| `data-frozen/confirmatory/` | the run's final aggregated output, all 11 files including the gate verdict and result lock |
| `data-frozen/worker-tiers/` | **all 648,000 interval endpoints, all 324,000 threshold scores, and the seeds of all 108,000 replications** |
| `data-frozen/empirical/` | the SRS application's locked artifacts, and the CC-BY response mirror |
| `data-frozen/validation/` | the Phase 8 interval-validation artifacts, including the pre-declared candidate set and selection rules |
| `data-frozen/receipts/` | the theory-verification and application-ready receipts the ledger reads |
| `provenance/governance/` | protocol locks, gate criteria and verdicts, authority releases, addenda, and their digests |
| `provenance/governance/ancestry/` | the seven upstream authorities the v3 receipts name directly |
| `reference-code/` | the pipeline as it ran, annotated, never sourced |
| `verification/oracles/` | the independent checks |

The article's Software statement promises that "the 648,000 stored endpoint
rows" ship. They do, in full.

## What does not ship

### 1. Two transport containers — 35.9 MB

`v3-aws-raw-transfer-bundle-v1.tar.gz` (33 MB, 86 members) and
`v3-local-postprocess-evidence-bundle-v1.tar.gz` (1.3 MB, 46 members).

Their listings were read before the verdict. The first contains exactly the
twelve worker directories; the second exactly the `final/` tier plus governance
receipts. **Both are containers whose contents ship individually**, so shipping
them too would be 35.9 MB of duplication.

What does ship: their `.sha256` sidecars, the transfer manifest (70 entries),
and the transfer and import receipts. The chain from compute node to local disk
therefore still closes on a digest — `verify_governance.R` checks it — and the
excluded digests are registered in [`excluded-digests.csv`](excluded-digests.csv)
so a reference to them resolves to a documented exclusion rather than to
nothing.

### 2. Scheduling metadata — 25 files

Twelve worker logs of 608 bytes each plus a launch terminal receipt, and the
same from the quarantined interrupted attempt.

These record **how the compute was arranged**, not what was decided. The
distinction the package draws throughout: a reader needs to verify that a rule
was fixed before the outcome it governs, not which tmux session ran it.

The per-worker *terminal receipts* — what each worker was asked to compute and
what it completed — do ship, under `data-frozen/worker-tiers/receipts/`.

### 3. The Phase 8 validation raw tier — 255.9 MB

`01_build_key_numbers.R` reads one artifact from that study, and the directory
holding it ships whole (20 files, 100 KB), including the pre-declared candidate
set and selection rules that establish the method was chosen before its
confirmatory outcome existed.

The `raw/`, `engine/`, `prefix-audit/` and `integration/` subtrees are that
study's own evidence. They are outside this paper's boundary, and this package
is not the right home for them.

### 4. Two upstream roots the generators never read — 2.3 MB

`v2/evaluation-charter/dgp/` and `v3/manuscript-positioning/artifacts/` are
declared in the manuscript's `00_common.R` but **no script in the suite reads
them** — established by parsing all eleven scripts for call sites and by grep.

One correction is worth recording. They are dead for the *exhibit* layer but not
for the *governance* chain: two files under the charter root are named by the
protocol build receipt, and those two now ship under
`provenance/governance/ancestry/`. The exclusion was right for the reason it was
made and incomplete for a reason that only appeared when the receipt chain was
checked.

## Where the receipt chain stops

Receipt chains regress. The v3 receipts name the Phase 8 and Phase 10
authorities they inherit; those name their own predecessors; and so on back
through the research programme.

The boundary drawn here: **`verify_governance.R` requires every reference made
by a v3 confirmatory receipt to resolve.** It does — 114 of 114. The direct
ancestry ships as context under `governance/ancestry/`, and the references
*those* files make in turn are out of scope, because they belong to the records
of the studies that produced them.

This is a decision, not a discovery, and it is written into the gate as a named
constant so it is visible rather than implied.

## What is not reproduced

The confirmatory run itself: twelve workers, an AWS `c6a.8xlarge`, roughly 32
core-hours. The pipeline ships as annotated reference code and is documented in
[`../reference-code/PIPELINE.md`](../reference-code/PIPELINE.md) rather than
enabled.

The reasoning is the same one that governs the whole boundary: **395 MB of raw
output is an input to the claims, not a claim.** What a reader needs is to check
that the exhibits follow from the data, that the data follows from a documented
pipeline, and that the pipeline was not tuned after seeing results. All three
are checkable here without re-running anything.

## Two documented departures from byte-identity

Both are recorded rather than absorbed, because a package that silently edits
what it ships cannot be audited.

| What | Where | Why |
|---|---|---|
| Three files redacted | [`redactions.csv`](redactions.csv) | `ppsrs-source-lock-v1.csv` recorded four files by absolute path under the author's home directory; the paths were rewritten project-relative. Two v3 governance files named the local command-line harness in their `cause` string; that name was removed. Every digest, size, status and count untouched, and upstream and shipped SHA-256 both recorded for each. |
| 52 reference-code files bannered | [`../reference-code/ARCHIVAL-DIGESTS.csv`](../reference-code/ARCHIVAL-DIGESTS.csv) | A nine-line "archival, do not run" banner prepended. No code line changed; archival and shipped SHA-256 both recorded, and `tail -n +11` recovers the original exactly. |

`verify_governance.R` accepts the pre-modification digest from either register,
which is what lets both departures coexist with a closed receipt chain.
