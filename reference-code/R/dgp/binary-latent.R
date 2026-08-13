# +---------------------------------------------------------------------------+
# | REFERENCE CODE -- ARCHIVAL. NOTHING IN THIS PACKAGE SOURCES THIS FILE.     |
# |                                                                           |
# | This is the pipeline that produced data-frozen/, preserved as it ran. It   |
# | is here to be READ, not executed: it expects the research tree, a twelve-  |
# | worker fleet, and inputs this package does not ship. The exhibit layer     |
# | rebuilds every number from the frozen snapshot instead.                    |
# |                                                                           |
# | Only this banner was added. Every code line below is byte-identical to     |
# | the archival original; reference-code/README.md records the digests.       |
# +---------------------------------------------------------------------------+

latent_monotone_joint <- function(id, intercept, slope,
                                  integration_bound = 9,
                                  rel_tol = 1e-11) {
  stopifnot(
    length(intercept) >= 2,
    length(intercept) == length(slope),
    all(is.finite(intercept)),
    all(is.finite(slope)),
    all(slope > 0)
  )
  j <- length(intercept)
  patterns <- binary_patterns(j)
  probability <- vapply(seq_len(nrow(patterns)), function(r) {
    y <- patterns[r, ]
    integrand <- function(theta) {
      p <- stats::plogis(outer(theta, slope, "*") +
                           rep(intercept, each = length(theta)))
      likelihood <- apply(
        p^rep(y, each = length(theta)) *
          (1 - p)^rep(1 - y, each = length(theta)),
        1L,
        prod
      )
      likelihood * stats::dnorm(theta)
    }
    stats::integrate(
      integrand,
      lower = -integration_bound,
      upper = integration_bound,
      rel.tol = rel_tol,
      subdivisions = 1000L,
      stop.on.error = TRUE
    )$value
  }, numeric(1))
  probability <- probability / sum(probability)
  list(
    id = id,
    family = "normal_logistic_monotone_latent",
    patterns = patterns,
    probability = probability,
    parameters = list(
      j = j,
      intercept = intercept,
      slope = slope,
      integration_bound = integration_bound,
      rel_tol = rel_tol
    )
  )
}
