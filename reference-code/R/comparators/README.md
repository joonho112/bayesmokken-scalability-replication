# Primary comparator adapters

The primary binary comparison uses:

- `mokken-delta.R`: `mokken::coefH` scale estimate/SE with the frozen
  log-\(1-H\) delta transform;
- `nonparametric-bootstrap.R`: complete-respondent resampling and the public
  deterministic `bayesmokken::mokken_h()` functional;
- `mael.R`: a reason-coded `BLOCKED_TARGET_CROSSWALK` audit only.

All adapters must return one terminal status per frozen seed. They use the same
dataset, fixed item set, row target, and 95% confidence level. The primary
protocol raises the nonparametric bootstrap minimum defined fraction from the
pilot’s 0.80 to 0.95; the Phase 10 adapter must receive this threshold as an
explicit frozen argument rather than silently retaining the pilot default.

Polytomous adapters are absent because G2 is `BINARY_ONLY`.
