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
