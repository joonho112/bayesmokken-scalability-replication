# Step 5.3 — Module C designated-pair gap sensitivity

Status: **all twelve population designs feasible; deterministic validation PASS; stochastic execution pending on GCP**. The finite design fixes LMCI/CLDM × N={100,500} × designated standardized gaps g={0,.5,2}, with J=10, target H=.30, 4,000 outer replications per cell, and B_draws=2,000. This is 48,000 planned outer replications. Methods and diagnostic variants follow `method-contract.yaml`; the integrated protocol owns the eight-method schedule and seed/job allocation. The independent-inner-seed finite-B module and empirical computation are separate assignments.

No new stochastic DGP, interval, bootstrap, or performance computation was run. No sampler or RNG seed setter was called, no `.Random.seed` was created, no cloud action occurred, and no SF03 scientific outcomes were accessed. All profile choices below were declared before calculating the twelve population conditions. Deterministic target-solving does not use method performance.

## Fixed pair and profile choices

The designated pair is selected once per family. Its standardized gap is

\[
g_{ij,N}=\frac{\sqrt N\,|p_i-p_j|}
 {\sqrt{p_i+p_j-2p_{ij}-(p_i-p_j)^2}},
\]

where p_ij=E[X_i X_j] and the denominator is the population standard deviation of X_i-X_j. The pair variance is positive in every cell. This uses population moments, not a finite-sample estimate of the gap or its standard error.

- **LMCI:** the pair is (item_09,item_10), the central intercept pair in the original SF04 J=10 profile. Replace their intercepts with (-d,+d) around zero. Replace both slopes with the mean of their original SF04 slopes, .7416666666666667. Retain every other original SF04 intercept and slope. The standard normal latent distribution and conditional independence given that latent variable remain fixed. For each d, call the original normal logistic constructor with its custom profile supplied in an isolated environment, recalibrating the global signal to H=.30 by deterministic quadrature/root finding.
- **CLDM:** the pair is (item_01,item_02), the central margin pair in the original SF04 J=10 profile. Replace their margins with (.5-d,.5+d). Retain all other original margins, class probability .42, the two interleaved residual-factor blocks and their original loadings, and local strength .015. For each d, call the original CLDM constructor with the custom profile supplied in an isolated environment. Its closed form recalibrates the global signal to H=.30 after the unchanged local covariance contribution.

The family-specific pair definitions avoid removing the extreme-margin items from the CLDM profile. They are locked as part of the design and are not selected independently within each cell. The original SF04 files and the Module B helper source remain unchanged. The custom generation parameters are stored directly in each spec; production workers must use those parameters rather than reconstruct or recalibrate the profile.

For g=0, set d=0 exactly. For g=.5 or 2, solve the equation for d with prespecified numerical brackets [0,1] for LMCI and [0,.20] for CLDM, using root tolerance 1e-12. Every bracket contains its requested target and has feasible endpoint distributions. The achieved gap is then independently verified. Neither a target value nor a pair/profile choice was changed to solve an infeasible cell.

## What this sensitivity establishes

Exact LMCI ties are genuine: the pair has identical intercepts and slopes, hence identical conditional response curves and population margins. Exact CLDM ties are genuine because both population margins are .5 by construction; exact latent-class enumeration confirms their moments. Equal margins do not imply identical respondent responses. Pair-difference variances at the ties are .4305008682 for LMCI and .3621086916 for CLDM.

The tied populations have positive scale and pair denominators, interior item margins, and a well-defined fixed-scale H. They are nonregular at the marginal-order boundary. No smooth influence-function variance or pointwise Wald/BCa validity assertion is assigned to the exact-tie cells. The comparison methods are run according to their actual method contracts; an exact population tie is not an additional per-replication refusal rule.

For positive target gaps, the generation law changes with N to keep the designated standardized gap fixed. Thus these are local-to-tie distribution comparisons. They do not isolate a pure effect of N. In LMCI, global-signal recalibration also changes margins of other items even though their intercept/slope parameters remain fixed. In CLDM, other item margins remain fixed, while global covariance and the relative contribution of the fixed local component change.

The designated gap is **not the universal minimum pair gap**. The designated pair is closest in both absolute-margin and standardized-gap terms for all g=0 and g=.5 cells. It is not globally closest in any g=2 cell: as the designated pair moves apart, other pairs become closer. Those populations remain feasible and have separated margins. This limitation means the three g values cannot be interpreted as a monotone sweep of the entire scale's closest-pair regularity. Both definitions of closest pair and the minimum gaps among all other pairs are recorded per condition in the CSV and validation receipt.

| Family | N | Target g | Solved d | Designated pair variance | Minimum other g | Designated closest? |
|---|---:|---:|---:|---:|---:|---|
| LMCI | 100 | 0 | 0 | .43050087 | .67378880 | Yes |
| LMCI | 100 | .5 | .07617983 | .43029793 | .67431133 | Yes |
| LMCI | 100 | 2 | .30412213 | .42472972 | .37806857 | No |
| LMCI | 500 | 0 | 0 | .43050087 | 1.50663756 | Yes |
| LMCI | 500 | .5 | .03407553 | .43051345 | 1.50721717 | Yes |
| LMCI | 500 | 2 | .13622380 | .42954889 | 1.50840190 | No |
| CLDM | 100 | 0 | 0 | .36210869 | 1.10334045 | Yes |
| CLDM | 100 | .5 | .01504432 | .36213033 | .94487850 | Yes |
| CLDM | 100 | 2 | .05984744 | .35817158 | .21638853 | No |
| CLDM | 500 | 0 | 0 | .36210869 | 2.46714426 | Yes |
| CLDM | 500 | .5 | .00672869 | .36220210 | 2.42038076 | Yes |
| CLDM | 500 | 2 | .02689498 | .36166994 | 1.67776755 | No |

Across all cells, the smallest other absolute margin gap is .0134858960 and the smallest other standardized gap is .2163885335, both in CLDM N=100,g=2. These diagnostics concern the population design. Finite-sample empirical ties can still occur and are evaluated by the method contract.

## Deterministic truth and feasibility evidence

H is the ratio of pair covariance sums to pair maximum-covariance sums, not an average of pair H values. Original constructor moments are checked against the separate scalar pair oracle from the locked Module B helper.

For LMCI, the original adaptive normal integration is compared with 256- and 512-node fixed Gauss-Legendre normal integration over [-10,10]. The omitted normal mass is bounded by 1.52397e-23 for every probability-product integrand. Rule-to-rule differences are convergence diagnostics rather than rigorous total quadrature-error bounds. Conditional probabilities are inside (0,1) at every finite latent value; no uniform interior bound over the unbounded normal support is claimed.

For CLDM, all eight global-class/Rademacher-factor combinations are enumerated exactly. All conditional probabilities remain inside (0,1), the margins and pair moments agree with the original closed-form covariance route, and the designated pair variance/gap agrees independently.

All twelve cells have positive Frechet slack, interior population margins, and positive H denominators. The four g=0 cells have exactly the designated marginal tie, while every other pair has positive gap. The eight positive-gap cells have separated population margins and positive smooth influence-function variance; the latter is also verified by deterministic enumeration of all 2^10 response patterns weighted by their latent-component probabilities.

Maximum absolute diagnostics across the twelve cells are:

- H target-calibration residual: 2.22e-16.
- Designated standardized-gap target residual: 1.35e-13.
- Independent H disagreement: 1.25e-14.
- Independent designated-gap disagreement: 9.89e-15.

The target residuals and independent-oracle disagreements are distinct fields. Every cell retains the target-solving bracket, endpoint standardized gaps, solved d, iterations, truth moments, designated pair variance, regularity label, and independent checks. These are design diagnostics, not interval performance results.

## Locked files and cloud integration

- `R/sensitivity-design.R` contains the fixed profile choices, explicit custom-profile adapters, deterministic nested target solver, and checks. Sourcing alone defines functions; `--build` creates only the owned Module C outputs.
- `protocol/sensitivity-design.csv` contains the twelve conditions. It uses standard integration columns `condition_id,module,family_id,n,J,target_h,truth_h,replications,B_draws,sample_spec_id,sample_spec_hash` plus pair/gap diagnostics. Numerical columns are written with 17 significant digits. The RDS preserves exact doubles; the R CSV parser's gap roundtrip disagreement is 2.22e-16, explicitly verified at machine precision.
- `protocol/sensitivity-specs.rds` is a `paperA-v4-sensitivity-spec-bundle-1` list with twelve named `specs` keyed by `sample_spec_id`, twelve `conditions` keyed by `condition_id`, `spec_hashes`, fixed original/custom profile choices, dependency source hashes, and `population_validation`. At g=0, the generation parameters are identical across N within each family; full spec hashes differ because their design metadata includes N. For positive g, the generation parameters differ with N as intended.
- `tests/sensitivity-design-validation.json` records every check, source hash, output hash, population moment/gap diagnostic, and RNG preservation check. The dependency hashes include the actual Module B hash/oracle helper source, original SF04 truth/generator sources, and method contract. The custom Module C source hash is recorded as well.

The spec hash convention is `SHA256_OF_CANONICAL_JSON_V1`: SHA-256 of `as.character(jsonlite::toJSON(spec,auto_unbox=TRUE,null='null',na='null',digits=17,dataframe='rows',pretty=FALSE))` with `serialize=FALSE`, exactly the Module B helper's convention. Serialization is verified by reading the RDS back and rechecking every spec hash. Population specs contain original-sampler-compatible parameter lists; stochastic generation is permitted only through the verified GCP factory/runner using these locked parameters.

Regenerate from the paper root with:

```sh
Rscript codebase/research/v4/revision-study/R/sensitivity-design.R --build
```

The Step 5.5 integrated lock supplies the complete finite job and seed lists. This is an internal pre-execution protocol lock, not proof of external preregistration. A later scientific design change requires a new protocol revision and documented reason before the affected production run; outcome-driven favorable-cell selection is not allowed.
