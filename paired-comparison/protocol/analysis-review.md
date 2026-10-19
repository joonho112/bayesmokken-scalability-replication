# Phase 5 analysis contract review

Date: 2026-10-06. Result: **PASS after corrections, within the reviewed scope**.

Reviewed `analysis-plan.yaml`, `method-contract.yaml`, `core-comparison.yaml`, `matched-design.csv`, `matched-design-notes.md`, `empirical-job.yaml`, and the relevant runner schema 2 and method-adapter conventions. This was an independent bounded review of the analysis rules before new revision-study outcomes. Historical SF04 results had already been seen; the new study is an internally locked revision study, not an external preregistration or a replacement/rerun of the original confirmatory selection gate.

Three findings were corrected and the revised YAML was checked:

1. Paired joins now require verified outer-sample identity. Two resampling rows match B and inner ID; analytic B=0/inner=0 rows join once per outer sample to the selected resampling row, so Wald/RP comparisons are retained without duplicating outer observations.
2. Technical errors inside method rows now hold dataset finalization, including unavailable/mismatched packages and input, schema, adapter, or unexpected backend errors. Only documented and reproduced data-dependent refusals or numerical failures enter interval-miss denominators. Raw rows are retained, same samples/seeds are reused for investigation, and selective deletion is forbidden.
3. Core groups and weights are explicit: equal cells within family-by-stratum groups; the secondary overall stratum summary uses four equally weighted family means. Coverage, yield, and length use the stated cell weights. Aggregate conditional coverage remains aggregate coverage divided by aggregate yield. Cross-cell outer samples are separate, supporting the stated variance formula without cross-cell covariance terms.

The scheduled-outer denominator, coverage/yield/conditional-coverage identity, paired indicator MCSE, common-defined length interpretation, stratified conditional-ratio MCSE, and finite-draw outer clustering are consistent. The finite-draw module uses inner ID 1 for its 500-outer coverage summaries; the extra inner seeds on the first 50 outers do not increase the independent outer sample size. Pointwise Monte Carlo intervals do not supply simultaneous superiority claims or new hypothesis-test gates. Six primary methods and two historical screened diagnostics remain distinct. Matched N contrasts hold the distribution fixed; matched J contrasts correctly limit their interpretation to the fixed generation rules. The empirical comparison has unknown population truth and makes no coverage-validation claim.

Module C's 12-cell tie design is forthcoming and was not certified by this review. The integrated condition/seed manifest, final freeze hashes, GCP execution, and scientific performance outcomes are outside this review's scope.

No RNG calls, stochastic draws, samplers, cloud operations, or SF03 scientific-outcome access were performed. The only review-authored file is this record.
