# Package oracle: bayesmokken 0.10.0, binary procedure

R version 4.6.0 (2026-04-24), scratch library (--lib). Ledger: outputs/key_numbers.csv (the article's rebuilt ledger). Draws: paired-comparison/data/ppsrs-bb-scale-h-draws-v1.rds (50,000 stored BB draws).

| Check | Value | Reference | Absolute difference | Result |
|---|---|---|---|---|
| deterministic scale H | 0.13020592996257491 | 0.13020592996257657 (`ppsrs_h`) | 1.67e-15 | PASS |
| complete cases | 337 | 337 (`srs_n`) | 0.00e+00 | PASS |
| raw equal-tail lower | 0.10291024334766455 | 0.10291024334766456 (`srs_rawbb_lower`) | 1.39e-17 | PASS |
| raw equal-tail upper | 0.1614430587653006 | 0.1614430587653006 (`srs_rawbb_upper`) | 0.00e+00 | PASS |
| calibrated lower | 0.10251168264425019 | 0.1025116826442502 (`srs_calibratedbb_lower`) | 1.39e-17 | PASS |
| calibrated upper | 0.16184161946871498 | 0.16184161946871498 (`srs_calibratedbb_upper`) | 0.00e+00 | PASS |
| width multiplier | 1.0136183677675712 | 1.0136183677675712 (`srs_width_multiplier`) | 0.00e+00 | PASS |
| defined draws | 50000 | 50000 (`srs-comparison.csv defined_draws`) | 0.00e+00 | PASS |
| total draws | 50000 | 50000 (`srs-comparison.csv total_draws`) | 0.00e+00 | PASS |
| the Appendix H call runs | OK | OK (`status`) | — | PASS |
| mirrored bb-interval.R unchanged | 7 / 7 computational functions identical; display method not compared: print.bm_h_interval | 0.9.0 pin (commit 2cfcf40) (`source-manifest.json`) | — | PASS |
| mirrored validate-data.R unchanged | 6 / 6 computational functions identical | 0.9.0 pin (commit 2cfcf40) (`source-manifest.json`) | — | PASS |

12 / 12 checks pass.
