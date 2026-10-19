# Phase 4 independent final audit

Status: **PASS** after the single identified finding was corrected.

Audit completed: 2026-10-06T11:16:34Z. Scope: bounded independent review of `R/method-interface.R`, `R/mokken-wald.R`, `R/npb-bca.R`, `R/legacy-adapters.R`, `tests/test-comparators.R`, and `protocol/method-contract.yaml`, plus inspection of the installed `mokken` and `boot` implementations. The actively edited runner was excluded.

## Finding and resolution

The original Mokken adapter rejected both analytic intervals when the difference between package H and common H exceeded a fixed absolute tolerance of 1e-12. This added a refusal for valid large negative H because ordinary floating-point error scales with H. A fixed n=50 matrix containing 49 `(1,0)` rows and one `(0,1)` row has mathematical H=-49; the common calculation returned -49.000000000001144 and `mokken::coefH` returned -48.999999999999993 with finite SE. The previous adapter returned `NUMERIC_ERROR` even though the package returned valid intervals.

The corrected adapter treats parity as a diagnostic. It compares the difference against `1e-12 * max(1, abs(package_H), abs(common_H))`; a discrepancy beyond this tolerance records a warning and retains the package interval. It does not introduce an additional interval refusal. Genuine package errors, invalid numeric returns, undefined common points, nonfinite endpoints, and the H=1 RP transform boundary remain represented by their existing statuses.

Independent fixed-input replay confirmed both intervals are now defined with status `OK` for all five complementary-column regressions:

| n | Absolute H discrepancy | Scale-aware tolerance | Wald / RP |
|---:|---:|---:|---|
| 50 | 1.1510792319313623e-12 | 4.9000000000001143e-11 | OK / OK |
| 100 | 4.0500935938325711e-12 | 9.9000000000004001e-11 | OK / OK |
| 200 | 2.1969981389702298e-11 | 1.9900000000002188e-10 | OK / OK |
| 500 | 2.0452262106118724e-10 | 4.9900000000020435e-10 | OK / OK |
| 1000 | 7.3418959800619632e-10 | 9.9900000000073388e-10 | OK / OK |

A separate deterministic supplied-point discrepancy of 1e-5 exercised the warning branch: both methods returned `OK_WITH_WARNINGS`, and their endpoints were exactly identical to the package endpoints from the unperturbed call. This was an adapter diagnostic probe, not an alternative point-estimation procedure.

## Final verification evidence

- Replayed all integration expressions in memory, omitting only the `jsonlite::write_json` expression: **64/64 checks PASS**. Existing reports were not overwritten by this audit.
- All nine source/report hashes recorded in `tests/comparator-integration.json` match the current files. The saved integration report has status PASS and check count 64; the individual Mokken, BCa, and legacy reports have status PASS.
- The current Mokken module SHA-256 is `a0ce610596e6b342d5137712d12ee8e0cc23c74fdde7598f5ad996f1e4fb709f`, matching `tests/mokken-parity.json` and the integration report.
- Installed source inspection supports the unrounded Mokken H/SE route and RP formula. The BCa adapter matches `boot::boot.ci`/`bca.ci`/`norm.inter` for strict-less bias correction, centered delete-one influence values, acceleration, finite filtering, interpolation, genuine backend refusals, and extreme-order-statistic warnings. BCa has no added 90% finite-draw refusal.
- The percentile finite-draw policy is explicitly labeled as study-specific; the historical screened methods remain diagnostic methods. Common points, interval/status consistency, negative H, unclipped endpoints, and genuine boundary failures are covered by the integrated fixed-input checks.
- R 4.6.0, `mokken` 3.1.2, and `boot` 1.3.32 were used. RNG state presence/content, `RNGkind()`, and session options were unchanged by the deterministic audit.

No further actionable problem was found within this bounded scope. No stochastic calculations, random sampling, bootstrap generation, cloud calls, or SF03 outcome access occurred. PASS establishes deterministic adapter and package parity within the inspected scope; it does not establish coverage, stochastic performance, or the future GCP package stack.
