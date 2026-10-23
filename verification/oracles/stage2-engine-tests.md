# Stage-2 engine tests, run from the archive copy

83 deposited engine and protocol files placed back at their recorded source paths (`paired-comparison/SOURCES.csv`) in a temporary directory; each test run as its header says.

| Test | Result | Receipt it rewrites | Checks (rerun / deposited) |
|---|---|---|---|
| `test-comparators.R` | passed | comparator-integration.json | 64 / 64, identical |
| `test-runner.R` | passed | runner-validation.json | 49 / 49, identical |
| `test-runner-extension.R` | passed | runner-extension-validation.json | 57 / 57, identical |
| `test-sample-factory.R` | passed | sample-factory-validation.json | 28 / 28, identical |
| `theory-fixtures.py` | passed | — (prints its fixtures) | — |

5 passed, 0 refused off-cloud, 0 failed.
