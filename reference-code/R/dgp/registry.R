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

paper_a_dgp_registry <- function() {
  list(
    beta_binomial_finite_joint = list(
      constructor = beta_binomial_joint,
      sampler = sample_binary_joint,
      truth = "finite_pattern_enumeration",
      role = c("regular", "threshold", "skew", "near_constant")
    ),
    normal_logistic_monotone_latent = list(
      constructor = latent_monotone_joint,
      sampler = sample_binary_joint,
      truth = "quadrature_then_finite_pattern_enumeration",
      role = c("dgp_misspecification_stress", "heterogeneous_items")
    )
  )
}

construct_registered_binary_dgp <- function(specification) {
  registry <- paper_a_dgp_registry()
  family <- specification$family
  if (!family %in% names(registry)) {
    stop("Unregistered binary DGP family: ", family, call. = FALSE)
  }
  if (family == "beta_binomial_finite_joint") {
    return(beta_binomial_joint(
      specification$condition_id,
      as.integer(specification$j),
      as.numeric(specification$marginal),
      as.numeric(specification$truth_h)
    ))
  }
  if (family == "normal_logistic_monotone_latent") {
    return(latent_monotone_joint(
      specification$condition_id,
      as.numeric(strsplit(
        specification$intercept, ";", fixed = TRUE
      )[[1]]),
      as.numeric(strsplit(
        specification$slope, ";", fixed = TRUE
      )[[1]]),
      integration_bound = 9,
      rel_tol = 1e-11
    ))
  }
  stop("Registry dispatch fell through", call. = FALSE)
}
