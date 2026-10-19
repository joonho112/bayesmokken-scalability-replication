# Phase 5.2 / Module B. Deterministic design construction and validation only.
# Source this file without side effects. Build from PAPER root with:
# Rscript codebase/research/v4/revision-study/R/matched-design.R --build
# No sampler, set.seed(), stochastic bootstrap, or cloud action is called here.

v4_matched_schema <- "paperA-v4-matched-design-1"
v4_matched_source_paths <- c(
  truth = "codebase/research/v3/confirmatory-restart/dgp/R/dgp_truth_oracle_v3_restart_v1.R",
  generators = "codebase/research/v3/confirmatory-restart/dgp/R/dgp_generators_v3_restart_v1.R"
)
v4_matched_json <- function(x) as.character(jsonlite::toJSON(x,
  auto_unbox = TRUE, null = "null", na = "null", digits = 17,
  dataframe = "rows", pretty = FALSE))
v4_matched_spec_hash <- function(spec) digest::digest(
  v4_matched_json(spec), algo = "sha256", serialize = FALSE)
v4_matched_file_hash <- function(path) digest::digest(file = path, algo = "sha256")

v4_matched_load_dgp <- function(paper_root = ".") {
  environment <- new.env(parent = globalenv())
  for (path in v4_matched_source_paths)
    sys.source(file.path(paper_root, path), envir = environment)
  # The legacy readiness helper searches the global frame via vapply(exists).
  # Point that readiness check at the isolated source environment; constructor,
  # profile, calibration and truth arithmetic remain the original functions.
  environment$p6_require_truth_oracle <- function() {
    required <- c("p6_scale_h_from_moments", "p6_truth_from_finite_mixture",
      "p6_truth_from_normal_logistic", "p6_numeric_target_h")
    present <- vapply(required, function(name) exists(name, envir = environment,
      inherits = FALSE, mode = "function"), logical(1))
    if (!all(present)) stop("Original truth oracle is incomplete")
    invisible(TRUE)
  }
  environment
}

# Independent scalar pair loop: deliberately does not call the original oracle,
# its pair index helper, pmin vector aggregation, or its truth status function.
v4_matched_pair_oracle <- function(marginal, joint) {
  J <- length(marginal)
  A <- B <- 0
  denominator <- gap <- lower_slack <- upper_slack <- numeric()
  for (i in seq_len(J - 1L)) for (j in seq.int(i + 1L, J)) {
    product <- marginal[i] * marginal[j]
    minimum <- if (marginal[i] < marginal[j]) marginal[i] else marginal[j]
    A <- A + joint[i, j] - product
    B <- B + minimum - product
    denominator <- c(denominator, minimum - product)
    gap <- c(gap, abs(marginal[i] - marginal[j]))
    lower_slack <- c(lower_slack,
      joint[i, j] - max(0, marginal[i] + marginal[j] - 1))
    upper_slack <- c(upper_slack, minimum - joint[i, j])
  }
  list(H = A / B, A = A, B = B,
    minimum_pair_denominator = min(denominator),
    minimum_marginal_order_gap = min(gap),
    minimum_frechet_slack = min(lower_slack, upper_slack),
    minimum_item_margin = min(marginal), maximum_item_margin = max(marginal),
    normalized_scale_denominator = B / choose(J, 2L))
}

# Fixed Gauss-Legendre rule on [-10,10] is an independent integration route from
# the original infinite-interval adaptive integrate() oracle. The omitted normal
# mass is 2*pnorm(-10); every marginal/joint integrand is bounded by one.
v4_matched_normal_rule <- function(order = 512L, bound = 10) {
  k <- seq_len(order - 1L)
  off_diagonal <- k / sqrt(4 * k^2 - 1)
  jacobi <- matrix(0, order, order)
  jacobi[cbind(k, k + 1L)] <- off_diagonal
  jacobi[cbind(k + 1L, k)] <- off_diagonal
  eig <- eigen(jacobi, symmetric = TRUE)
  theta <- bound * eig$values
  weight <- 2 * bound * eig$vectors[1L, ]^2 * stats::dnorm(theta)
  list(theta = theta, weight = weight, order = order, bound = bound,
    omitted_normal_mass_bound = 2 * stats::pnorm(-bound))
}

v4_matched_lmci_components <- function(spec, rule) {
  p <- stats::plogis(sweep(outer(rule$theta,
    spec$parameters$signal * spec$parameters$positive_slope),
    2L, spec$parameters$intercept, "+"))
  list(weight = rule$weight, probability = p)
}

# Exact enumeration of latent components only, never response samples. The SF04
# CLDM profile has two Rademacher factors, hence 2 * 2^2 = eight latent classes.
v4_matched_cldm_components <- function(spec) {
  parameter <- spec$parameters
  factor_count <- ncol(parameter$local_loading)
  factors <- as.matrix(expand.grid(rep(list(c(-1, 1)), factor_count)))
  grid <- rbind(cbind(L = 0, factors), cbind(L = 1, factors))
  p <- outer(grid[, "L"] - parameter$class_probability,
    parameter$global_signal * parameter$global_loading) +
    parameter$local_strength * grid[, -1L, drop = FALSE] %*%
    t(parameter$local_loading)
  p <- sweep(p, 2L, parameter$marginal, "+")
  weight <- c(rep((1 - parameter$class_probability) / nrow(factors), nrow(factors)),
    rep(parameter$class_probability / nrow(factors), nrow(factors)))
  list(weight = weight, probability = p, latent_class_count = nrow(grid))
}

v4_matched_component_moments <- function(components) {
  p <- components$probability
  weight <- components$weight
  J <- ncol(p)
  q <- vapply(seq_len(J), function(i) sum(weight * p[, i]), numeric(1))
  joint <- diag(q)
  for (i in seq_len(J - 1L)) for (j in seq.int(i + 1L, J)) {
    joint[i, j] <- joint[j, i] <- sum(weight * p[, i] * p[, j])
  }
  list(marginal = q, joint = joint,
    oracle = v4_matched_pair_oracle(q, joint))
}

# Exact conditional-independence identities for the variance of the smooth
# population influence function. T = sum_{i<j} Y_i Y_j. Q = T + sum_i g_i Y_i.
# Var(Q) = E Var(Q|latent) + Var(E[Q|latent]); no 2^J response enumeration needed.
v4_matched_if_variance <- function(spec, components) {
  q <- spec$truth$marginal
  H <- spec$truth$H
  B <- spec$truth$B
  count_larger <- vapply(q, function(value) sum(q > value), integer(1))
  product_gradient <- sum(q) - q
  g <- -product_gradient - H * (count_larger - product_gradient)
  p <- components$probability
  weight <- components$weight / sum(components$weight)
  conditional_mean <- conditional_var <- numeric(nrow(p))
  for (row in seq_len(nrow(p))) {
    probability <- p[row, ]
    total <- sum(probability)
    total2 <- sum(probability^2)
    variance <- probability * (1 - probability)
    pair_mean <- (total^2 - total2) / 2
    edge_variance <- 0
    J <- length(probability)
    for (i in seq_len(J - 1L)) for (j in seq.int(i + 1L, J)) {
      value <- probability[i] * probability[j]
      edge_variance <- edge_variance + value * (1 - value)
    }
    shared_edge <- sum(variance * ((total - probability)^2 -
      (total2 - probability^2)) / 2)
    conditional_mean[row] <- pair_mean + sum(g * probability)
    conditional_var[row] <- edge_variance + 2 * shared_edge +
      sum(g^2 * variance) + 2 * sum(g * variance * (total - probability))
  }
  center <- sum(weight * conditional_mean)
  value <- (sum(weight * conditional_var) +
    sum(weight * (conditional_mean - center)^2)) / B^2
  list(variance = value, asymptotic_sd_sqrt_n = sqrt(value),
    minimum_conditional_variance_Q = min(conditional_var),
    gradient_raw_marginal = g / B,
    route = "conditional_quadratic_IF_variance_identity")
}

# Independent small-J verification by summing every response pattern under the
# latent components (exact finite mixture or numerical normal quadrature).
# Enumeration is deterministic, never a DGP sample.
v4_matched_enumerated_if <- function(spec, components) {
  if (spec$J > 10L) stop("Response enumeration is limited to J <= 10")
  q <- spec$truth$marginal
  count_larger <- vapply(q, function(value) sum(q > value), integer(1))
  product_gradient <- sum(q) - q
  g <- -product_gradient - spec$truth$H * (count_larger - product_gradient)
  center <- sum(spec$truth$joint[upper.tri(spec$truth$joint)]) + sum(g * q)
  patterns <- as.matrix(expand.grid(rep(list(c(0, 1)), spec$J)))
  mass <- psi <- numeric(nrow(patterns))
  for (row in seq_len(nrow(patterns))) {
    y <- patterns[row, ]
    probability <- rep(1, nrow(components$probability))
    for (item in seq_len(spec$J)) probability <- probability *
      if (y[item] == 1) components$probability[, item] else
        (1 - components$probability[, item])
    mass[row] <- sum(components$weight * probability)
    total <- sum(y)
    psi[row] <- ((total^2 - total) / 2 + sum(g * y) - center) / spec$truth$B
  }
  list(response_patterns = nrow(patterns), total_mass = sum(mass),
    IF_mean = sum(mass * psi), IF_variance = sum(mass * psi^2),
    route = "all_response_patterns_with_latent_component_weighting")
}

v4_matched_make_spec <- function(family, J, dgp) {
  if (family == "LMCI") {
    spec <- dgp$p6_make_lmci_spec("DGP-LMCI-v1-SF04", J, .30,
      domain_variant = "base", quadrature_relative_tolerance = 1e-11,
      root_tolerance = 1e-11)
  } else if (family == "CLDM") {
    spec <- dgp$p6_make_cldm_spec("DGP-CLDM-v1-SF04", J, .30,
      local_strength = .015, domain_variant = "base")
  } else stop("Module B permits only LMCI and CLDM")
  spec$revision_design <- list(schema_version = v4_matched_schema,
    module = "B", evidence_layer = "NEW_MATCHED_REVISION_STUDY",
    profile_source = "ORIGINAL_SF04_PROFILE_BASE_DOMAIN",
    target_H_policy = "FIXED_0.30_RECALIBRATE_SIGNAL_FOR_EACH_J",
    N_policy = "IDENTICAL_POPULATION_SPEC_FOR_ALL_N_AT_J10",
    J_policy = "SAME_PROFILE_RULE_J_CHANGES_WHOLE_ITEM_DISTRIBUTION",
    stochastic_execution = "GCP_ONLY")
  spec
}

v4_matched_validate_spec <- function(spec, rule_low, rule_high) {
  LMCI <- identical(spec$family_id, "DGP-LMCI-v1")
  high <- if (LMCI) v4_matched_lmci_components(spec, rule_high) else
    v4_matched_cldm_components(spec)
  moments <- v4_matched_component_moments(high)
  oracle <- moments$oracle
  variance <- v4_matched_if_variance(spec, high)
  low_moments <- low_variance <- NULL
  if (LMCI) {
    low <- v4_matched_lmci_components(spec, rule_low)
    low_moments <- v4_matched_component_moments(low)
    low_variance <- v4_matched_if_variance(spec, low)
  }
  difference <- list(H = abs(oracle$H - spec$truth$H),
    A = abs(oracle$A - spec$truth$A), B = abs(oracle$B - spec$truth$B),
    marginal = max(abs(moments$marginal - spec$truth$marginal)),
    joint = max(abs(moments$joint - spec$truth$joint)))
  convergence <- if (LMCI) list(
    H = abs(oracle$H - low_moments$oracle$H),
    marginal = max(abs(moments$marginal - low_moments$marginal)),
    joint = max(abs(moments$joint - low_moments$joint)),
    IF_variance = abs(variance$variance - low_variance$variance)) else NULL
  enumerated <- if (spec$J <= 10L) v4_matched_enumerated_if(spec, high) else NULL
  enumeration_difference <- if (is.null(enumerated)) NA_real_ else
    abs(enumerated$IF_variance - variance$variance)
  tolerance <- if (LMCI) 1e-10 else 5e-13
  regular <- all(is.finite(unlist(oracle))) &&
    oracle$B > 64 * .Machine$double.eps &&
    oracle$minimum_pair_denominator > 64 * .Machine$double.eps &&
    oracle$minimum_frechet_slack > 64 * .Machine$double.eps &&
    oracle$minimum_marginal_order_gap > 64 * .Machine$double.eps &&
    oracle$minimum_item_margin > 64 * .Machine$double.eps &&
    oracle$maximum_item_margin < 1 - 64 * .Machine$double.eps &&
    is.finite(variance$variance) && variance$variance > 64 * .Machine$double.eps
  feasible <- if (LMCI) all(is.finite(spec$parameters$intercept)) &&
    all(spec$parameters$positive_slope > 0) && spec$parameters$signal > 0 else
    all(high$probability > 0 & high$probability < 1)
  target_ok <- abs(spec$truth$H - .30) <= tolerance
  parity_ok <- max(unlist(difference)) <= tolerance
  convergence_ok <- !LMCI || max(unlist(convergence)) <= tolerance
  enumeration_ok <- is.null(enumerated) || (enumeration_difference <= 1e-10 &&
    abs(enumerated$total_mass - 1) <= 1e-10 && abs(enumerated$IF_mean) <= 1e-10)
  if (!all(regular, feasible, target_ok, parity_ok, convergence_ok, enumeration_ok))
    stop(paste("Matched spec validation failed", spec$family_id, spec$J))
  list(status = "PASS", family_id = spec$family_id, J = spec$J,
    truth_H = spec$truth$H, target_residual = spec$truth$H - .30,
    original_oracle_route = spec$truth$oracle_route,
    independent_route = if (LMCI) "fixed_Gauss_Legendre_normal_pair_loop" else
      "exact_eight_latent_component_pair_loop",
    independent_oracle = oracle, absolute_oracle_difference = difference,
    validation_tolerance = tolerance, convergence_256_to_512 = convergence,
    population_regular = regular, feasible = feasible,
    IF = variance,
    independent_enumerated_IF = enumerated,
    enumerated_IF_variance_absolute_difference = enumeration_difference,
    conditional_probability_minimum = if (LMCI) NA_real_ else min(high$probability),
    conditional_probability_maximum = if (LMCI) NA_real_ else max(high$probability),
    LMCI_conditional_probability_domain = if (LMCI)
      "strictly_between_0_and_1_at_every_finite_theta_no_uniform_interior_bound" else NULL,
    latent_class_count = if (LMCI) NA_integer_ else high$latent_class_count,
    quadrature = if (LMCI) list(independent_orders = c(256L, 512L), bound = 10,
      omitted_normal_mass_bound = rule_high$omitted_normal_mass_bound,
      original_maximum_reported_absolute_error =
        spec$truth$maximum_reported_quadrature_error) else NULL)
}

v4_matched_build <- function(paper_root = ".", study_root =
    file.path(paper_root, "codebase/research/v4/revision-study")) {
  if (!requireNamespace("jsonlite", quietly = TRUE) ||
      !requireNamespace("digest", quietly = TRUE)) stop("jsonlite and digest are required")
  seed_present_before <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed_before <- if (seed_present_before)
    serialize(get(".Random.seed", envir = .GlobalEnv), NULL, version = 3) else NULL
  kind_before <- RNGkind()
  sources_before <- vapply(v4_matched_source_paths,
    function(path) v4_matched_file_hash(file.path(paper_root, path)), character(1))
  dgp <- v4_matched_load_dgp(paper_root)
  low <- v4_matched_normal_rule(256L)
  high <- v4_matched_normal_rule(512L)
  specs <- evidence <- list()
  for (family in c("LMCI", "CLDM")) for (J in c(3L, 10L, 20L)) {
    id <- sprintf("V4B-%s-J%02d-H3000", family, J)
    specs[[id]] <- v4_matched_make_spec(family, J, dgp)
    evidence[[id]] <- v4_matched_validate_spec(specs[[id]], low, high)
  }
  spec_hashes <- vapply(specs, v4_matched_spec_hash, character(1))
  rows <- list()
  for (family in c("LMCI", "CLDM")) {
    geometry <- data.frame(n = c(60L, 200L, 500L, 200L, 200L),
      J = c(10L, 10L, 10L, 3L, 20L),
      contrast_role = c("N_LOW", "ANCHOR", "N_HIGH", "J_LOW", "J_HIGH"))
    for (i in seq_len(nrow(geometry))) {
      N <- geometry$n[i]
      J <- geometry$J[i]
      id <- sprintf("V4B-%s-J%02d-H3000", family, J)
      spec <- specs[[id]]
      validated <- evidence[[id]]
      rows[[length(rows) + 1L]] <- data.frame(schema_version = v4_matched_schema,
        module = "B", condition_id = sprintf("V4B-%s-N%04d-J%02d-H3000", family, N, J),
        family_id = spec$family_id, subfamily_id = spec$subfamily_id,
        evidence_layer = "NEW_MATCHED_REVISION_STUDY", n = N, J = J,
        target_h = .30, truth_h = spec$truth$H,
        target_residual = spec$truth$H - .30,
        profile = spec$parameters$profile, domain_variant = "base",
        local_strength = if (family == "CLDM") .015 else NA_real_,
        contrast_role = geometry$contrast_role[i],
        anchor_condition_id = sprintf("V4B-%s-N0200-J10-H3000", family),
        replications = 4000L, B_draws = 2000L,
        sample_spec_id = id, sample_spec_hash = spec_hashes[[id]],
        truth_status = spec$truth$status, population_regular = validated$population_regular,
        feasible = validated$feasible,
        scale_denominator = spec$truth$B,
        normalized_scale_denominator = spec$truth$normalized_scale_denominator,
        minimum_pair_denominator = spec$truth$minimum_pair_denominator,
        minimum_marginal_order_gap = spec$truth$minimum_marginal_order_gap,
        minimum_item_margin = spec$truth$minimum_item_margin,
        maximum_item_margin = spec$truth$maximum_item_margin,
        population_IF_variance = validated$IF$variance,
        oracle_H_absolute_difference = validated$absolute_oracle_difference$H,
        feasibility_status = if (family == "LMCI")
          "FINITE_LOGIT_ALL_FINITE_LATENT_VALUES" else "EXACT_CONDITIONAL_PROBABILITIES_INTERIOR",
        J_interpretation = "SAME_PROFILE_RULE_CHANGES_WHOLE_ITEM_DISTRIBUTION",
        stochastic_execution = "GCP_ONLY", seed_assignment = "PHASE5_5_FULL_MANIFEST_PENDING",
        stringsAsFactors = FALSE)
    }
  }
  design <- do.call(rbind, rows)
  rownames(design) <- NULL
  conditions <- setNames(lapply(seq_len(nrow(design)), function(i) {
    row <- design[i, ]
    list(condition_id = row$condition_id, module = "B", n = row$n, J = row$J,
      target_h = row$target_h, truth_h = row$truth_h,
      sample_spec_id = row$sample_spec_id, sample_spec_hash = row$sample_spec_hash,
      replications = row$replications, B_draws = row$B_draws)
  }), design$condition_id)
  sources_after <- vapply(v4_matched_source_paths,
    function(path) v4_matched_file_hash(file.path(paper_root, path)), character(1))
  seed_present_after <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed_after <- if (seed_present_after)
    serialize(get(".Random.seed", envir = .GlobalEnv), NULL, version = 3) else NULL
  checks <- list(ten_conditions = nrow(design) == 10L,
    two_families_five_cells_each = all(table(design$family_id) == 5L),
    six_unique_population_specs = length(specs) == 6L,
    scheduled_replications_40000 = sum(design$replications) == 40000L,
    fixed_target_H_0_30 = all(design$target_h == .30),
    fixed_B_2000 = all(design$B_draws == 2000L),
    no_duplicated_condition_ids = !anyDuplicated(design$condition_id),
    N_contrasts_identical_population_spec = all(vapply(c("DGP-LMCI-v1", "DGP-CLDM-v1"),
      function(family) length(unique(design$sample_spec_hash[
        design$family_id == family & design$J == 10L])) == 1L, logical(1))),
    all_population_regular = all(design$population_regular),
    all_feasible = all(design$feasible),
    all_independent_truth_checks_pass = all(vapply(evidence, function(x)
      identical(x$status, "PASS"), logical(1))),
    original_source_bytes_unchanged = identical(sources_before, sources_after),
    RNGkind_unchanged = identical(kind_before, RNGkind()),
    random_seed_unchanged = identical(seed_present_before, seed_present_after) &&
      identical(seed_before, seed_after))
  if (!all(unlist(checks))) stop("Matched design checks failed")
  bundle <- list(schema_version = "paperA-v4-matched-spec-bundle-1",
    module = "B", evidence_layer = "NEW_MATCHED_REVISION_STUDY",
    specs = specs, spec_hashes = spec_hashes, conditions = conditions,
    source_files = data.frame(path = unname(v4_matched_source_paths),
      sha256 = unname(sources_before)),
    population_validation = evidence,
    stochastic_execution = "GCP_ONLY", seed_namespace = "PHASE5_5_PENDING")
  dir.create(file.path(study_root, "protocol"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(study_root, "tests"), recursive = TRUE, showWarnings = FALSE)
  csv_path <- file.path(study_root, "protocol/matched-design.csv")
  rds_path <- file.path(study_root, "protocol/matched-specs.rds")
  # Base write.table formats doubles to about 15 digits. Preserve roundtrippable
  # population truth and diagnostics explicitly at 17 significant digits.
  csv_design <- design
  for (column in names(csv_design)) if (is.double(csv_design[[column]]))
    csv_design[[column]] <- vapply(csv_design[[column]], function(value)
      if (is.na(value)) NA_character_ else sprintf("%.17g", value), character(1))
  utils::write.table(csv_design, csv_path, sep = ",", row.names = FALSE, col.names = TRUE,
    quote = TRUE, na = "", qmethod = "double")
  saveRDS(bundle, rds_path, version = 3, compress = "gzip")
  roundtrip <- readRDS(rds_path)
  checks$serialized_specs_roundtrip <- identical(spec_hashes,
    vapply(roundtrip$specs, v4_matched_spec_hash, character(1)))
  if (!checks$serialized_specs_roundtrip) stop("Serialized spec hash roundtrip failed")
  receipt <- list(schema_version = "paperA-v4-matched-design-validation-1",
    step = "5.2", status = "PASS", module = "B", stochastic_work = FALSE,
    random_draws_generated = 0L, bootstrap_draws_generated = 0L,
    R_version = R.version.string, checks = checks,
    condition_count = 10L, unique_population_specs = 6L,
    planned_replications = 40000L, B_draws = 2000L,
    source_sha256 = as.list(setNames(unname(sources_before), unname(v4_matched_source_paths))),
    output_sha256 = list(matched_design_csv = v4_matched_file_hash(csv_path),
      matched_specs_rds = v4_matched_file_hash(rds_path),
      matched_design_R = v4_matched_file_hash(file.path(study_root, "R/matched-design.R"))),
    specs = evidence,
    interpretation = list(N = "J10_DGP_IDENTICAL_ACROSS_N_60_200_500",
      J = "CONTRAST_OF_FIXED_GENERATION_RULES_AT_N200_TARGET_H0.30_CHANGES_PROFILE_DIMENSION_MARGINS_AND_JOINT_LAW",
      registration = "INTERNAL_PRE_EXECUTION_LOCK_NOT_EXTERNAL_PREREGISTRATION",
      seed_and_job_manifest = "FINALIZED_BY_STEP5_5_INTEGRATION"),
    regeneration_command = "Rscript codebase/research/v4/revision-study/R/matched-design.R --build")
  jsonlite::write_json(receipt, file.path(study_root, "tests/matched-design-validation.json"),
    auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = 17)
  invisible(list(design = design, bundle = bundle, receipt = receipt))
}

if (sys.nframe() == 0L && identical(commandArgs(trailingOnly = TRUE), "--build")) {
  built <- v4_matched_build()
  cat(sprintf("PASS: %d Module B cells, %d locked population specs, %d planned replications; zero random draws.\n",
    nrow(built$design), length(built$bundle$specs), sum(built$design$replications)))
}
