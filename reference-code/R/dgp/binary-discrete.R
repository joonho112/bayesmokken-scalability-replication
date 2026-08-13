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

binary_patterns <- function(j) {
  grid <- expand.grid(rep(list(c(0, 1)), j))
  out <- as.matrix(grid)
  storage.mode(out) <- "double"
  colnames(out) <- sprintf("item_%02d", seq_len(j))
  out
}

beta_binomial_joint <- function(id, j, marginal, pair_h) {
  stopifnot(
    j >= 2,
    marginal > 0,
    marginal < 1,
    pair_h >= 0,
    pair_h < 1
  )
  patterns <- binary_patterns(j)
  total <- rowSums(patterns)
  if (pair_h == 0) {
    probability <- marginal^total * (1 - marginal)^(j - total)
    parameters <- list(alpha = Inf, beta = Inf)
  } else {
    concentration <- 1 / pair_h - 1
    alpha <- marginal * concentration
    beta <- (1 - marginal) * concentration
    probability <- exp(
      lbeta(alpha + total, beta + j - total) - lbeta(alpha, beta)
    )
    parameters <- list(alpha = alpha, beta = beta)
  }
  probability <- probability / sum(probability)
  list(
    id = id,
    family = "beta_binomial_finite_joint",
    patterns = patterns,
    probability = probability,
    parameters = c(
      list(j = j, marginal = marginal, target_pair_h = pair_h),
      parameters
    )
  )
}

sample_binary_joint <- function(scenario, n, seed) {
  set.seed(as.integer(seed))
  index <- sample.int(
    nrow(scenario$patterns),
    size = n,
    replace = TRUE,
    prob = scenario$probability
  )
  out <- scenario$patterns[index, , drop = FALSE]
  rownames(out) <- NULL
  as.data.frame(out)
}
