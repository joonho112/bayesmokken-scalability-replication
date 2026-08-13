# Reference code — archival, never sourced

This directory holds the pipeline that produced `data-frozen/`, preserved as it
ran. The registered runnable layer may read it as archival text/data, but may
not source, import, or execute it.

```bash
python3 verification/verify_quarantine.py
```

That source/import/subprocess-aware audit is the executable boundary; a raw
string search would incorrectly reject legitimate digest and banner checks.

## Why it is quarantined

The exhibit layer rebuilds every number in the paper from the frozen snapshot in
about five seconds. This code does something different: it *produced* that
snapshot, using a twelve-worker fleet, the research tree's directory layout, and
inputs this package does not ship. It cannot run here, and it should not — a
reader who tried would get a confusing failure rather than a result.

Keeping it unsourced also means it cannot break a build. That matters more than
it sounds: it lets the code stay **faithful to what actually ran**, including
anything about it that is now known to be imperfect, instead of being quietly
modernized until it no longer documents the run it is supposed to document.

So this directory answers one question — *where did these 648,000 endpoint rows
come from?* — and `PIPELINE.md` is the narrative that goes with it.

## Fidelity

Every `.R` file here is byte-identical to the archival original **except for a
nine-line banner** prepended to the top saying what the file is. No code line is
changed, added or removed.

`ARCHIVAL-DIGESTS.csv` records, for all 50 files, the SHA-256 of the archival
original and of the shipped copy. To verify that only the banner differs:

```bash
tail -n +11 reference-code/R/primary/primary-engine.R | shasum -a 256
# compare against sha256_archival in ARCHIVAL-DIGESTS.csv
```

## Layout

```
R/
  dgp/           the four data-generating families
    binary-latent.R      LMCI  -- latent monotone
    binary-discrete.R    HMTC, AQNE, CLDM -- discrete constructions
    registry.R           family ids -> generators
  metrics/       what was measured
    coefficient-metrics.R      H and its components
    coverage-mc.R              coverage with Monte Carlo error
    probability-calibration.R  the threshold-score tier
    registry.R
  primary/       the confirmatory engine
    primary-bootstrap.R        the Bayesian bootstrap over respondent weights
    primary-engine.R           the per-cell driver
    primary-engine-v1.1.R      the revised engine (see PIPELINE.md)
    primary-shard.R            per-shard work unit
    primary-shard-v1.1.R
  comparators/   the six stored intervals' competitors
    nonparametric-bootstrap.R  NPB percentile
    mokken-delta.R             the screened delta-method Wald variant
    mael.R
    README.md                  the comparators' own upstream note

scripts/         32 launch, lock, audit, profile and summarize scripts
```

## The `-v1.1` files

Several engine and script files exist in a base and a `-v1.1` form. The `-v1.1`
set is the one that produced the shipped evidence; the base set is its
predecessor and is kept because the audit scripts that compare them
(`audit-primary-v1.1-execution-path.R`,
`validate-primary-runtime-identity.R`) are part of the record. `PIPELINE.md`
says which ran when.

## What is not here

The scheduling layer — worker launch receipts, the AWS execution
redeclaration, terminal logs. Those record *how the compute was arranged*, not
what was decided, and are excluded under decision D-3. The reasoning is in
[`../provenance/publication-boundary.md`](../provenance/publication-boundary.md)
and the per-file verdicts are in
[`../provenance/ship-ledger.csv`](../provenance/ship-ledger.csv).

The governance layer — protocol locks, gate criteria, receipts, authority
releases — *is* shipped, under
[`../provenance/governance/`](../provenance/governance/). That is the evidence
that the rules were fixed before the outcomes they govern existed, which is a
different question from how the code worked.
