# bayesmokken-scalability-replication 2.0.0

The archive of the article's final version (manuscript v7), by JoonHo Lee and
Stefanie A. Wind. Everything 1.0.0 reproduced is still reproduced, as the
confirmatory-stage layer; the article layer is new.

## The article layer

* `paired-comparison/` holds the article's second simulation stage at the
  manuscript's final bytes: 32 saved-result files, the article's own
  reconstruction scripts, the protocol and its lock, the engine sources and
  cloud record, and the Online Supplement's companion records.
* `exhibits/10_article_v7.R` builds the 27 exhibits the article prints and its
  1,402-key ledger into `outputs/`, in the manuscript's own layout, by running
  the article's scripts unchanged in a scratch copy of the deposit.
* The confirmatory stage's 15 exhibits and 196-key ledger moved to
  `outputs/confirmatory-stage/`; their bytes and renders are unchanged.

## Verification

* `verify_reproduction.R` checks both layers against published manuscript
  builds (28 / 28 and 16 / 16) and the numeric cells of the two
  confirmatory-stage tables the article prints.
* `verify_manuscript_numbers_v7.py` runs the article's own number audit,
  unchanged, against the rebuilt ledger: its 28 regeneration and data checks.
* `verify_semantics.R` covers both layers: the article's captions are tested
  against the data, including colours, shapes, signs and that nothing a panel
  plots falls outside its drawn range.
* `verify_paired_governance.R` (new) walks the paired comparison's lock chain.
* `oracles/package_oracle.R` (new) shows that bayesmokken 0.10.0 gives the
  article's SRS interval from its stored draws, and that the package code the
  engine mirrors is unchanged.
* `oracles/stage2_engine_tests.py` (new) runs the engine's deterministic tests
  from this copy; each rewrites a receipt identical in its checks to the
  deposited one.
* `negative_controls.sh` has six new controls for the article layer, five
  retargeted to the files they were written for, and every plant asserted.
* `cold_start_rehearsal.sh` rebuilds both layers from a bare copy and runs the
  new gates: 19 stages.

## Metadata

* Version 2.0.0; authors JoonHo Lee and Stefanie A. Wind; bayesmokken pinned
  at 0.10.0. `config.yml` gains `article_contract` and
  `frozen_contract.paired_comparison`.
* README, `CITATION.cff`, `DESCRIPTION`, `DATA_ACCESS.md`, `LICENSE-SCOPE.md`
  and the replication guide describe the two-stage article; `sessioninfo.txt`
  records the 2.0.0 verification environment.
* Corrected in the guide: a stress condition the design does not contain, and
  the claim-boundary phrases (seven, not five).

# bayesmokken-scalability-replication 1.0.0 (2026-08-13)

The archive of the manuscript version that reported the confirmatory stage
alone.

## PDF legend correction (B-02)

The paired and historical heatmap colourbars now use vector rectangles. Their
PDF ramps previously ran opposite to their numeric labels; all scientific
values, labels and panel coordinates are retained. Figure F.2 has an explicit
legend-only display exception to v3 render identity: the original parity
manifest is retained as `verification/expected/confirmatory-stage/exhibit-parity-original-v3.csv`.
The corrected reference was rebuilt in the canonical v7 manuscript from the
original historical recipe and saved results before the archive build.
`provenance/pdf-legend-display-correction.json` records the source identities.
`verify_pdf_legends.py` compares actual rendered ramp colours at PDF numeric
label positions and rejects the original PDFs and a ramp-only inversion.

The P0 candidate also restores the documented relative build using an explicit
parent-root handoff and corrects the SRS application evidence boundary in guide
chapter 4. The current rehearsal has 21 stages, the negative suite 25 controls,
and semantics 49 checks; the earlier counts above describe the prior build.

## Documentation corrections (B-03, B-04, D-02)

The archive number-audit wrapper retains its 28-check execution policy and now
distinguishes its 94 omitted checks from the 93 requiring manuscript files;
one deposited-float wording check makes 29 technically possible here. The
paired comparison has six standard intervals in total: calibrated BB and five
alternatives. Export storage is 8.9 GiB (9,590,365,609 bytes in 2,008 files);
the former per-module approximate size breakdown is replaced by that verified
total. The 158 MB production-manifest figure and all scientific values remain
unchanged.
