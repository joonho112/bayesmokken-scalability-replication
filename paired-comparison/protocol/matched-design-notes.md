# Step 5.2 — Module B matched N/J design

Status: **population design feasible; deterministic validation PASS; stochastic execution pending on GCP**. This is a new revision-stage study, separate from historical SF04 performance evidence. It fixes 10 cells and 40,000 scheduled replications before viewing new study outcomes. No simulation, bootstrap, RNG seed setting, cloud action, or SF03 scientific-outcome access was performed by this module.

## Fixed scope

Each family uses five cells with target population H=.30: (N,J)=(60,10), (200,10), (500,10), (200,3), and (200,20). The anchor is N=200,J=10. Each cell schedules 4,000 replications, with B_draws=2,000 under `method-contract.yaml`. The integrated finite job list and seed namespace are assigned in Step 5.5; this module does not allocate seeds. There is no condition selection, optional stopping, or infeasible-cell replacement based on observed method performance.

The original SF04 constructors are called on the base domain. The fixed profile choices are:

- **LMCI:** `offset_location_and_reverse_quality_fan`, with intercepts `zigzag(seq(-1.45,1.55,length.out=J))`, positive slopes `seq(1.45,.70,length.out=J)`, and a standard normal latent variable. The signal is calibrated separately at each J to H=.30. Calibration uses the original deterministic normal logistic quadrature, relative tolerance 1e-11, and root tolerance 1e-11.
- **CLDM:** `interleaved_residual_factors`, with margins `rev(zigzag(seq(.16,.78,length.out=J)))`, class probability .42, two alternating residual-factor blocks, and item residual loading `seq(1,.70,length.out=J)`. The local strength is fixed at .015 for every J. The global signal is solved by the original closed form after the fixed local covariance contribution. Conditional independence given the global class alone is violated; respondents remain iid complete vectors and the fixed-scale H estimand remains in scope.

These choices reuse the SF04 profile family without changing historical SF04 files or claiming a new external preregistration. The serialized objects contain the complete original constructor outputs, including parameters, truth moments, calibration records, and revision-study labels. They contain no generated response matrices and no sampled bootstrap draws.

## Interpretation of contrasts

For N={60,200,500} at J=10, the population specification, margins, pair moments, signal, and spec hash are identical within each family. These contrasts isolate respondent sample size for this fixed distribution. Replicate randomness and cross-cell pairing will be set by the integrated protocol.

At N=200 across J={3,10,20}, the same profile-generation rule and target H are retained. Changing J changes the entire item set, spacing, profile dimensions, signal calibration, margins, pair structure, and joint distribution. The J contrasts therefore evaluate this family of fixed generation rules. They do not establish a universal scalar effect of J while every other aspect of the population distribution is held fixed. The scales are not presented as nested item subsets.

## Population checks

The H estimand is the ratio of the sum of pair covariances to the sum of pair maximum covariances. A separate scalar pair loop computes A, the scale denominator, H, margin gaps, and Frechet slack without calling the original H oracle.

For LMCI, independent 256- and 512-node Gauss-Legendre rules integrate normal logistic moments over [-10,10], separately from the constructor's adaptive integration over the real line. The omitted standard normal mass is at most 2*pnorm(-10)=1.52397e-23, which bounds the omitted contribution to each marginal and pair moment because the integrands lie in [0,1]. The finite-rule difference is a convergence diagnostic, not a rigorous bound on all quadrature error. Population feasibility follows from finite intercepts and positive slopes/signal: every conditional response probability is strictly inside (0,1) at each finite latent value. The latent limits approach 0 or 1, so no uniform positive conditional interior bound is claimed.

For CLDM, all eight combinations of the Bernoulli global class and two Rademacher factors are enumerated exactly. Their weighted conditional products reconstruct population margins and pair moments independently of the constructor's margin/covariance formula. Every conditional probability is checked to be strictly inside (0,1).

| Family | J | Population H | Minimum margin gap | Scale denominator | Population IF variance |
|---|---:|---:|---:|---:|---:|
| LMCI | 3 | .299999999999949 | .25102732 | .29732297 | 1.4954005 |
| LMCI | 10 | .300000000000000 | .03639707 | 6.7256656 | .20102466 |
| LMCI | 20 | .300000000000000 | .01599308 | 29.988458 | .12436779 |
| CLDM | 3 | .300000000000000 | .31000000 | .22340000 | 2.1080741 |
| CLDM | 10 | .300000000000000 | .06888889 | 5.7219259 | .18155844 |
| CLDM | 20 | .300000000000000 | .03263158 | 25.983053 | .07767951 |

All six distributions have interior population margins, separated population margins, positive pair and scale denominators, positive Frechet slack, and positive population influence-function variance. The latter is evaluated by a conditional quadratic-moment identity and independently checked by enumerating all response patterns at J=3 and J=10. The J=20 variance uses the same analytic identity without enumerating 2^20 response patterns. This is population regularity, not a promise that every finite sample is regular or that every comparison method returns an interval. Observed margin ties and constant items are handled by the method contract, with failures retained.

The maximum absolute target-H calibration residual is 5.12e-14. The maximum independent H disagreement is 1.66e-14. Target calibration residual and independent-oracle disagreement are recorded as distinct quantities. Detailed unrounded moments, convergence checks, conditional probability ranges, IF variance checks, source hashes, and RNG preservation checks are in `tests/matched-design-validation.json`.

## Files and integration

- `R/matched-design.R` defines deterministic construction/validation helpers and an explicit `--build` entry point. Sourcing it alone has no build or RNG side effect. Original DGP functions are loaded into an isolated environment; only their readiness helper is adapted to inspect that environment rather than the global frame. Profile, constructor, calibration, and truth arithmetic remain the original functions.
- `protocol/matched-design.csv` supplies ten conditions, their spec pointers/hashes, planned replications, truth diagnostics, and contrast roles.
- `protocol/matched-specs.rds` stores a `paperA-v4-matched-spec-bundle-1` list: six named population `specs`, their canonical JSON SHA-256 `spec_hashes`, ten named `conditions`, source-file hashes, and `population_validation`. Each J=10 N contrast references the same spec object/hash. An integrated GCP sample factory should use these locked parameters without recalibrating them on the worker.
- `tests/matched-design-validation.json` is the deterministic build receipt. Serialized specs are read back and their canonical hashes rechecked. Original source hashes, RNG kind, and presence/content of `.Random.seed` are unchanged.

Regenerate from the paper root with:

```sh
Rscript codebase/research/v4/revision-study/R/matched-design.R --build
```

All stochastic DGP generation and interval/bootstrap computation must run only through the verified GCP runner. A change to a locked profile, geometry, truth, tolerance, replication count, or B_draws requires a new integrated protocol revision and documented reason before the affected production run.
