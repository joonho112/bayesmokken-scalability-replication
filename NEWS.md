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
  `outputs/confirmatory-stage/`. Its tables and ledger are byte-identical, and
  its figures render identically except FigF1's colourbar (below).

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
* `negative_controls.sh` has six new controls for the article layer and three
  for the corrections below, five retargeted to the files they were written
  for, and every plant asserted.
* `cold_start_rehearsal.sh` rebuilds both layers from a bare copy and runs the
  new gates, and the README's relative build too: 21 stages.

## Metadata

* The guide ships only its nine interface icons, with the upstream MIT
  copyright and licence preserved. A post-render step keeps the icon font and
  styles aligned with the guide. Correspondence is listed for JoonHo Lee;
  authorship remains JoonHo Lee and Stefanie A. Wind.
* Version 2.0.0; authors JoonHo Lee and Stefanie A. Wind; bayesmokken pinned
  at 0.10.0. `config.yml` gains `article_contract` and
  `frozen_contract.paired_comparison`.
* README, `CITATION.cff`, `DESCRIPTION`, `DATA_ACCESS.md`, `LICENSE-SCOPE.md`
  and the replication guide describe the two-stage article; `sessioninfo.txt`
  records the 2.0.0 verification environment.
* Corrected in the guide: a stress condition the design does not contain, and
  the claim-boundary phrases (seven, not five).

## Corrections before release

* The PDF colourbars of Figures 6(b), F.4 and F.2 ran opposite to their
  numeric labels; the PNG previews were right. They now draw vector
  rectangles, here and in the manuscript. Only the colourbar strip changes:
  the values, labels and panel coordinates are as before. Figure F.2 is the
  confirmatory stage's FigF1, which therefore departs from its 1.0.0 render in
  its legend alone; the original parity targets are kept in
  `verification/expected/confirmatory-stage/exhibit-parity-original-v3.csv`,
  and `provenance/pdf-legend-display-correction.json` records the sources.
  `verify_pdf_legends.py` (new) reads the rendered ramp at the PDF's label
  positions. It rejects the original PDFs, kept in
  `verification/fixtures/legend-inverted/`, and a ramp-only reversal.
* The README's relative build, `Rscript exhibits/00_build_all.R` from the
  archive root, failed in the article layer. The parent build now passes the
  archive root to the child, and the cold start runs the relative command too.
* Guide chapter 4 said that the SRS application was supported by
  interpolation. It now states the article's evidence boundary.
* Wording: the number-audit wrapper runs 28 of the article's 122 checks, and
  one more, a wording check on the deposited SRS table, could run here; the
  paired comparison has six standard intervals in all, calibrated BB and five
  others; the per-replication exports are 8.9 GiB (9,590,365,609 bytes in
  2,008 files).

# bayesmokken-scalability-replication 1.0.0 (2026-08-13)

The archive of the manuscript version that reported the confirmatory stage
alone.
