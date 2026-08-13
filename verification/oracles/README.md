# The independent oracle lane

Everything else under `verification/` checks this package against itself or
against the paper. This directory checks it against something **outside the
project**: an independent implementation of the same coefficient, published by
other people.

```bash
Rscript verification/oracles/run_oracles.R
```

That distinction is why it gets its own directory. Internal gates can prove the
package is self-consistent and agrees with print. They cannot prove the
computation is right — a faithful package reproduces a wrong number just as
faithfully as a right one.

## What runs here

**`mokken::coefH()` cross-implementation.** Recomputes scale, item and pair H
from the shipped response matrix using the `mokken` package — a separate
codebase by different authors — and compares against the 67 values in
`data-frozen/empirical/artifacts/ppsrs-mokken-concordance-v1.csv`.

Measured on this machine (`mokken` 3.1.2):

| Check | Result |
|---|---|
| scale H reproduces the locked value | \|diff\| = 8.33e-17 |
| 11 item H values | max \|diff\| = 5.00e-16 |
| 55 pair H values | max \|diff\| = 5.00e-16 |
| the locked concordance's own claim | max \|custom − mokken\| = 4.75e-15 |

The last row is worth separating from the others. The first three ask *does
`mokken` still produce what the artifact says it produced?* The fourth asks
*was the artifact telling the truth about the agreement it recorded?* Both are
worth asking, and only the fourth would catch a locked artifact that
overstated its own concordance.

**Non-blocking.** `mokken` is an optional dependency of this package — the
exhibit layer rebuilds without it — so a reader who does not have it installed
gets `skipped`, not `failed`. An absent optional dependency is not a
reproduction failure.

## What ships but does not run

The upstream oracle files came from the research tree's `codebase/oracles/`,
described there as a lane whose code *"must not be imported by `bayesmokken`
and must not duplicate production helpers"*. That rule is what makes them
independent, and it is preserved by shipping them unchanged.

They expect the research tree's layout — `verify-selected-binary.R` opens with
`stopifnot(file.exists(file.path(paper_root, "codebase", "bayesmokken",
"DESCRIPTION")))` — so they cannot execute here. They ship as reference, and
`run_oracles.R` checks that all nine fixtures arrived intact.

| Path | Checks |
|---|---|
| `binary-fixture/` | a golden binary fixture against the frozen expectation |
| `mokken/` | the `mokken::coefH()` comparison, as it ran upstream, with its random-data oracle |
| `derivatives/` | binary derivative cases and the tie-directional example |
| `truth/` | truth-value construction |
| `theory/` | the regular-continuity bound, audited against hand calculation |

`README-upstream.md` is the lane's own charter, copied verbatim.

## Reading a failure

**An oracle failure is a finding about the method, not about the packaging.**

If `mokken` and this project's computation stop agreeing, the useful question is
which one moved and why — a `mokken` release changing a tie convention, say, is
a real and reportable fact about the coefficient's definition. Do not reconcile
the difference against the locked artifact; that would convert an external check
into an internal one and discard the only independent evidence in the package.

The same applies to the Paper B companion package, whose share of this lane
covers finite comonotone transport and a reproduction of published results.
