# Step 5.3 / Module C: deterministic local-to-tie population specifications.
# Build from PAPER root:
# Rscript codebase/research/v4/revision-study/R/sensitivity-design.R --build
# Sourcing defines functions only. No local RNG/sampler/bootstrap is called.

v4_sensitivity_schema <- "paperA-v4-gap-sensitivity-design-1"
v4_sensitivity_helper_path <- "codebase/research/v4/revision-study/R/matched-design.R"
v4_sensitivity_load_helpers <- function(paper_root = ".") {
  helpers <- new.env(parent = globalenv())
  sys.source(file.path(paper_root, v4_sensitivity_helper_path), envir = helpers)
  helpers
}

# Fixed choices, declared before solving any condition. Pair definitions differ
# by family to use the central pair in each original SF04 J10 profile.
v4_sensitivity_profiles <- function(helpers, paper_root = ".") {
  dgp <- helpers$v4_matched_load_dgp(paper_root)
  lmci <- dgp$p6_lmci_profile("DGP-LMCI-v1-SF04", 10L)
  cldm <- dgp$p6_cldm_profile("DGP-CLDM-v1-SF04", 10L)
  list(
    LMCI = list(original = lmci, pair = c(9L, 10L), center = 0,
      common_slope = mean(lmci$slope[c(9L, 10L)]), bracket = c(0, 1),
      profile = "SF04_central_pair_equal_slope_symmetric_intercepts"),
    CLDM = list(original = cldm, pair = c(1L, 2L), center = .50,
      class_probability = .42, local_strength = .015, bracket = c(0, .20),
      profile = "SF04_central_pair_symmetric_margins_fixed_residual_factors")
  )
}

v4_sensitivity_pair_gap <- function(spec, N, pair) {
  q <- spec$truth$marginal[pair]
  joint <- spec$truth$joint[pair[1L], pair[2L]]
  variance <- sum(q) - 2 * joint - (q[1L] - q[2L])^2
  if (!is.finite(variance) || variance <= 64 * .Machine$double.eps)
    stop("Designated pair difference must have positive population variance")
  list(pair = pair, pair_id = sprintf("item_%02d__item_%02d", pair[1L], pair[2L]),
    margin_i = q[1L], margin_j = q[2L], joint_11 = joint,
    absolute_margin_gap = abs(q[1L] - q[2L]),
    pair_difference_variance = variance, pair_difference_sd = sqrt(variance),
    standardized_gap = sqrt(N) * abs(q[1L] - q[2L]) / sqrt(variance))
}

v4_sensitivity_other_gaps <- function(spec, N, designated_pair) {
  other <- list()
  for (i in seq_len(spec$J - 1L)) for (j in seq.int(i + 1L, spec$J)) {
    pair <- c(i, j)
    if (!identical(pair, designated_pair)) other[[length(other) + 1L]] <-
      v4_sensitivity_pair_gap(spec, N, pair)
  }
  margin_gaps <- vapply(other, function(x) x$absolute_margin_gap, numeric(1))
  standardized_gaps <- vapply(other, function(x) x$standardized_gap, numeric(1))
  designated <- v4_sensitivity_pair_gap(spec, N, designated_pair)
  list(minimum_other_margin_gap = min(margin_gaps),
    closest_other_margin_pair = other[[which.min(margin_gaps)]]$pair_id,
    minimum_other_standardized_gap = min(standardized_gaps),
    closest_other_standardized_pair = other[[which.min(standardized_gaps)]]$pair_id,
    designated_is_closest_margin_pair = designated$absolute_margin_gap <=
      min(margin_gaps) + 64 * .Machine$double.eps,
    designated_is_closest_standardized_pair = designated$standardized_gap <=
      min(standardized_gaps) + 64 * .Machine$double.eps)
}

v4_sensitivity_construct <- function(family, deviation, profiles, helpers,
    paper_root = ".") {
  if (!family %in% c("LMCI", "CLDM") || length(deviation) != 1L ||
      !is.finite(deviation) || deviation < 0) stop("Invalid sensitivity request")
  selected <- profiles[[family]]
  if (deviation > selected$bracket[2L]) stop("Deviation exceeds prespecified numerical bracket")
  profile <- selected$original
  profile$profile <- selected$profile
  pair <- selected$pair
  dgp <- helpers$v4_matched_load_dgp(paper_root)
  if (family == "LMCI") {
    profile$intercept[pair] <- c(-deviation, deviation)
    profile$slope[pair] <- selected$common_slope
    dgp$p6_lmci_profile <- function(subfamily_id, j) {
      if (!identical(subfamily_id, "DGP-LMCI-v1-SF04") || j != 10L)
        stop("Custom LMCI profile is fixed to SF04 J10")
      profile
    }
    spec <- dgp$p6_make_lmci_spec("DGP-LMCI-v1-SF04", 10L, .30,
      domain_variant = "base", quadrature_relative_tolerance = 1e-11,
      root_tolerance = 1e-11)
  } else {
    profile$marginal[pair] <- c(.50 - deviation, .50 + deviation)
    dgp$p6_cldm_profile <- function(subfamily_id, j) {
      if (!identical(subfamily_id, "DGP-CLDM-v1-SF04") || j != 10L)
        stop("Custom CLDM profile is fixed to SF04 J10")
      profile
    }
    spec <- dgp$p6_make_cldm_spec("DGP-CLDM-v1-SF04", 10L, .30,
      domain_variant = "base", local_strength = .015)
  }
  spec
}

v4_sensitivity_solve <- function(family, N, target_gap, profiles, helpers,
    paper_root = ".") {
  if (!N %in% c(100L, 500L) || !target_gap %in% c(0, .5, 2))
    stop("Module C has a fixed finite N/gap grid")
  pair <- profiles[[family]]$pair
  bracket <- profiles[[family]]$bracket
  cache <- new.env(parent = emptyenv())
  evaluate <- function(deviation) {
    key <- sprintf("%.17g", deviation)
    if (!exists(key, envir = cache, inherits = FALSE)) {
      spec <- v4_sensitivity_construct(family, deviation, profiles, helpers, paper_root)
      value <- list(spec = spec, gap = v4_sensitivity_pair_gap(spec, N, pair))
      assign(key, value, envir = cache)
    }
    get(key, envir = cache, inherits = FALSE)
  }
  if (target_gap == 0) {
    deviation <- 0
    solved <- evaluate(deviation)
    iterations <- 0L
    endpoint_gaps <- c(lower = solved$gap$standardized_gap, upper = NA_real_)
  } else {
    lower <- evaluate(bracket[1L])$gap$standardized_gap
    upper <- evaluate(bracket[2L])$gap$standardized_gap
    if (lower > target_gap || upper < target_gap)
      stop(sprintf("Prespecified %s N%d g%g bracket does not contain target", family, N, target_gap))
    root <- stats::uniroot(function(deviation)
      evaluate(deviation)$gap$standardized_gap - target_gap,
      interval = bracket, tol = 1e-12)
    deviation <- root$root
    solved <- evaluate(deviation)
    iterations <- root$iter
    endpoint_gaps <- c(lower = lower, upper = upper)
  }
  solved$spec$revision_design <- list(schema_version = v4_sensitivity_schema,
    module = "C", evidence_layer = "NEW_LOCAL_TO_TIE_REVISION_STUDY",
    profile_source = "PRESPECIFIED_CUSTOM_CENTRAL_PAIR_ON_ORIGINAL_SF04_J10_BASE_PROFILE",
    N = as.integer(N), J = 10L, target_H = .30,
    designated_pair = pair, target_standardized_gap = target_gap,
    achieved_standardized_gap = solved$gap$standardized_gap,
    gap_definition = "sqrt(N)*abs(p_i-p_j)/sqrt(Var(X_i-X_j))",
    pair_difference_variance_definition = "p_i+p_j-2*p_ij-(p_i-p_j)^2",
    deviation = deviation, deviation_parameter = if (family == "LMCI")
      "symmetric_intercept_offset" else "symmetric_margin_offset",
    gap_calibration = list(method = if (target_gap == 0) "EXACT_CONSTRUCTION" else
      "DETERMINISTIC_NESTED_H_CALIBRATION_AND_UNIROOT",
      bracket = bracket, bracket_standardized_gaps = endpoint_gaps,
      root_tolerance = 1e-12, residual_tolerance = 1e-9,
      iterations = as.integer(iterations),
      residual = solved$gap$standardized_gap - target_gap),
    exact_tie_population_regularity = "NONREGULAR_NO_SMOOTH_WALD_OR_BCA_VALIDITY_CLAIM",
    N_interpretation = "POSITIVE_GAP_TARGETS_CHANGE_LOCAL_TO_TIE_POPULATION_LAW_WITH_N",
    stochastic_execution = "GCP_ONLY")
  solved
}

v4_sensitivity_validate <- function(solved, family, N, target_gap, profiles,
    helpers, low_rule, high_rule) {
  spec <- solved$spec
  pair <- profiles[[family]]$pair
  high <- if (family == "LMCI") helpers$v4_matched_lmci_components(spec, high_rule) else
    helpers$v4_matched_cldm_components(spec)
  moments <- helpers$v4_matched_component_moments(high)
  independent_spec <- spec
  independent_spec$truth$marginal <- moments$marginal
  independent_spec$truth$joint <- moments$joint
  independent_gap <- v4_sensitivity_pair_gap(independent_spec, N, pair)
  original <- solved$gap
  other_gaps <- v4_sensitivity_other_gaps(spec, N, pair)
  differences <- list(H = abs(moments$oracle$H - spec$truth$H),
    A = abs(moments$oracle$A - spec$truth$A),
    B = abs(moments$oracle$B - spec$truth$B),
    marginal = max(abs(moments$marginal - spec$truth$marginal)),
    joint = max(abs(moments$joint - spec$truth$joint)),
    designated_pair_variance = abs(independent_gap$pair_difference_variance -
      original$pair_difference_variance),
    standardized_gap = abs(independent_gap$standardized_gap - original$standardized_gap))
  convergence <- NULL
  if (family == "LMCI") {
    low <- helpers$v4_matched_lmci_components(spec, low_rule)
    low_moments <- helpers$v4_matched_component_moments(low)
    low_spec <- spec
    low_spec$truth$marginal <- low_moments$marginal
    low_spec$truth$joint <- low_moments$joint
    low_gap <- v4_sensitivity_pair_gap(low_spec, N, pair)
    convergence <- list(H = abs(moments$oracle$H - low_moments$oracle$H),
      marginal = max(abs(moments$marginal - low_moments$marginal)),
      joint = max(abs(moments$joint - low_moments$joint)),
      standardized_gap = abs(independent_gap$standardized_gap - low_gap$standardized_gap))
  }
  interior <- min(spec$truth$marginal) > 64 * .Machine$double.eps &&
    max(spec$truth$marginal) < 1 - 64 * .Machine$double.eps &&
    spec$truth$B > 64 * .Machine$double.eps &&
    moments$oracle$minimum_pair_denominator > 64 * .Machine$double.eps &&
    moments$oracle$minimum_frechet_slack > 64 * .Machine$double.eps
  feasible <- if (family == "LMCI") all(spec$parameters$positive_slope > 0) &&
    all(is.finite(spec$parameters$intercept)) && spec$parameters$signal > 0 else
    all(high$probability > 0 & high$probability < 1)
  exact_tie <- target_gap == 0 && identical(unname(spec$truth$marginal[pair[1L]]),
    unname(spec$truth$marginal[pair[2L]])) && original$absolute_margin_gap == 0
  construction_tie <- target_gap != 0 || if (family == "LMCI")
    identical(unname(spec$parameters$intercept[pair]), c(0, 0)) &&
      spec$parameters$positive_slope[pair[1L]] == spec$parameters$positive_slope[pair[2L]] else
    identical(unname(spec$parameters$marginal[pair]), c(.5, .5))
  regular <- spec$truth$minimum_marginal_order_gap > 64 * .Machine$double.eps
  # Smooth influence-function diagnostics are supplied only off the tie.
  IF <- if (target_gap > 0) helpers$v4_matched_if_variance(spec, high) else NULL
  IF_enumerated <- if (target_gap > 0) helpers$v4_matched_enumerated_if(spec, high) else NULL
  IF_difference <- if (is.null(IF)) NA_real_ else abs(IF$variance - IF_enumerated$IF_variance)
  checks <- list(population_H_defined_and_interior = interior,
    generation_feasible = feasible,
    target_H_calibrated = abs(spec$truth$H - .30) <= 1e-10,
    designated_difference_variance_positive = original$pair_difference_variance > 64 * .Machine$double.eps,
    all_other_margin_gaps_positive = other_gaps$minimum_other_margin_gap > 64 * .Machine$double.eps,
    target_standardized_gap_calibrated = abs(original$standardized_gap - target_gap) <= 1e-9,
    independent_truth_and_gap_agreement = max(unlist(differences)) <= 1e-10,
    quadrature_convergence = family != "LMCI" || max(unlist(convergence)) <= 1e-10,
    exact_tie_genuine_or_positive_gap_separated = if (target_gap == 0)
      exact_tie && construction_tie && !regular else regular && original$absolute_margin_gap > 0,
    exact_tie_has_no_smooth_IF_claim = target_gap > 0 || is.null(IF),
    positive_gap_IF_variance_verified = target_gap == 0 ||
      (is.finite(IF$variance) && IF$variance > 64 * .Machine$double.eps && IF_difference <= 1e-10))
  if (!all(unlist(checks))) stop(sprintf("Module C validation failed: %s N%d g%g", family, N, target_gap))
  list(status = "PASS", checks = checks, family = family, N = N, J = 10L,
    target_H = .30, truth_H = spec$truth$H, target_H_residual = spec$truth$H - .30,
    target_standardized_gap = target_gap, achieved_gap = original,
    other_pair_gap_diagnostics = other_gaps,
    independent_gap = independent_gap, absolute_oracle_difference = differences,
    original_oracle_route = spec$truth$oracle_route,
    independent_route = if (family == "LMCI") "fixed_normal_quadrature_pair_loop" else
      "exact_eight_latent_component_pair_loop",
    quadrature_convergence_256_to_512 = convergence,
    omitted_normal_mass_bound = if (family == "LMCI") high_rule$omitted_normal_mass_bound else NULL,
    exact_population_tie = exact_tie, population_regular = regular,
    fixed_scale_H_valid = TRUE, IF = IF, IF_enumerated = IF_enumerated,
    IF_variance_absolute_difference = IF_difference,
    conditional_probability_minimum = if (family == "LMCI") NA_real_ else min(high$probability),
    conditional_probability_maximum = if (family == "LMCI") NA_real_ else max(high$probability),
    minimum_margin_gap = spec$truth$minimum_marginal_order_gap,
    minimum_pair_denominator = spec$truth$minimum_pair_denominator,
    scale_denominator = spec$truth$B, minimum_frechet_slack = moments$oracle$minimum_frechet_slack)
}

v4_sensitivity_build <- function(paper_root = ".", study_root =
    file.path(paper_root, "codebase/research/v4/revision-study")) {
  if (!requireNamespace("jsonlite", quietly = TRUE) ||
      !requireNamespace("digest", quietly = TRUE)) stop("jsonlite and digest are required")
  helpers <- v4_sensitivity_load_helpers(paper_root)
  source_paths <- c(v4_sensitivity_helper_path, unname(helpers$v4_matched_source_paths),
    "codebase/research/v4/revision-study/protocol/method-contract.yaml")
  source_hashes <- vapply(source_paths, function(path)
    helpers$v4_matched_file_hash(file.path(paper_root, path)), character(1))
  seed_present_before <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed_before <- if (seed_present_before)
    serialize(get(".Random.seed", envir = .GlobalEnv), NULL, version = 3) else NULL
  kind_before <- RNGkind()
  profiles <- v4_sensitivity_profiles(helpers, paper_root)
  low <- helpers$v4_matched_normal_rule(256L)
  high <- helpers$v4_matched_normal_rule(512L)
  specs <- evidence <- conditions <- rows <- list()
  for (family in c("LMCI", "CLDM")) for (N in c(100L, 500L))
    for (target_gap in c(0, .5, 2)) {
      id <- sprintf("V4C-%s-N%04d-J10-H3000-G%04d", family, N, round(1000 * target_gap))
      solved <- v4_sensitivity_solve(family, N, target_gap, profiles, helpers, paper_root)
      spec <- solved$spec
      checked <- v4_sensitivity_validate(solved, family, N, target_gap, profiles,
        helpers, low, high)
      spec_hash <- helpers$v4_matched_spec_hash(spec)
      specs[[id]] <- spec
      evidence[[id]] <- checked
      conditions[[id]] <- list(condition_id = id, module = "C", n = N, J = 10L,
        target_h = .30, truth_h = spec$truth$H, sample_spec_id = id,
        sample_spec_hash = spec_hash, replications = 4000L, B_draws = 2000L,
        designated_pair = profiles[[family]]$pair, target_standardized_gap = target_gap)
      rows[[id]] <- data.frame(schema_version = v4_sensitivity_schema, module = "C",
        condition_id = id, family_id = spec$family_id, subfamily_id = spec$subfamily_id,
        evidence_layer = "NEW_LOCAL_TO_TIE_REVISION_STUDY", n = N, J = 10L,
        target_h = .30, truth_h = spec$truth$H, target_H_residual = spec$truth$H - .30,
        profile = spec$parameters$profile, domain_variant = "base",
        designated_pair = solved$gap$pair_id,
        pair_i = solved$gap$pair[1L], pair_j = solved$gap$pair[2L],
        target_standardized_gap = target_gap, achieved_standardized_gap = solved$gap$standardized_gap,
        gap_target_residual = solved$gap$standardized_gap - target_gap,
        pair_margin_i = solved$gap$margin_i, pair_margin_j = solved$gap$margin_j,
        pair_joint_11 = solved$gap$joint_11,
        designated_margin_gap = solved$gap$absolute_margin_gap,
        pair_difference_variance = solved$gap$pair_difference_variance,
        pair_difference_sd = solved$gap$pair_difference_sd,
        minimum_other_margin_gap = checked$other_pair_gap_diagnostics$minimum_other_margin_gap,
        minimum_other_standardized_gap = checked$other_pair_gap_diagnostics$minimum_other_standardized_gap,
        closest_other_margin_pair = checked$other_pair_gap_diagnostics$closest_other_margin_pair,
        closest_other_standardized_pair = checked$other_pair_gap_diagnostics$closest_other_standardized_pair,
        designated_is_closest_margin_pair = checked$other_pair_gap_diagnostics$designated_is_closest_margin_pair,
        designated_is_closest_standardized_pair = checked$other_pair_gap_diagnostics$designated_is_closest_standardized_pair,
        deviation = spec$revision_design$deviation,
        deviation_parameter = spec$revision_design$deviation_parameter,
        local_strength = if (family == "CLDM") .015 else NA_real_,
        exact_population_tie = checked$exact_population_tie,
        population_regular = checked$population_regular,
        fixed_scale_H_valid = TRUE, feasible = TRUE, truth_status = spec$truth$status,
        minimum_marginal_order_gap = spec$truth$minimum_marginal_order_gap,
        minimum_pair_denominator = spec$truth$minimum_pair_denominator,
        scale_denominator = spec$truth$B,
        oracle_H_absolute_difference = checked$absolute_oracle_difference$H,
        oracle_gap_absolute_difference = checked$absolute_oracle_difference$standardized_gap,
        replications = 4000L, B_draws = 2000L,
        sample_spec_id = id, sample_spec_hash = spec_hash,
        spec_hash_convention = "SHA256_OF_CANONICAL_JSON_V1",
        N_interpretation = "POSITIVE_GAP_TARGET_CHANGES_LOCAL_TO_TIE_DISTRIBUTION_WITH_N",
        stochastic_execution = "GCP_ONLY", seed_assignment = "PHASE5_5_FULL_MANIFEST_PENDING",
        stringsAsFactors = FALSE)
    }
  design <- do.call(rbind, rows)
  rownames(design) <- NULL
  spec_hashes <- vapply(specs, helpers$v4_matched_spec_hash, character(1))
  seed_present_after <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed_after <- if (seed_present_after)
    serialize(get(".Random.seed", envir = .GlobalEnv), NULL, version = 3) else NULL
  sources_after <- vapply(source_paths, function(path)
    helpers$v4_matched_file_hash(file.path(paper_root, path)), character(1))
  checks <- list(twelve_conditions = nrow(design) == 12L,
    two_families_six_cells_each = all(table(design$family_id) == 6L),
    scheduled_replications_48000 = sum(design$replications) == 48000L,
    fixed_H_J_B = all(design$target_h == .30 & design$J == 10L & design$B_draws == 2000L),
    four_exact_tie_distributions = sum(design$exact_population_tie) == 4L,
    exact_ties_marked_nonregular = all(!design$population_regular[design$exact_population_tie]),
    eight_positive_gap_regular_distributions = sum(design$population_regular) == 8L,
    all_population_validation_passed = all(vapply(evidence, function(x) identical(x$status, "PASS"), logical(1))),
    no_duplicate_condition_ids = !anyDuplicated(design$condition_id),
    source_bytes_unchanged = identical(source_hashes, sources_after),
    RNGkind_unchanged = identical(kind_before, RNGkind()),
    random_seed_unchanged = identical(seed_present_before, seed_present_after) && identical(seed_before, seed_after))
  for (family in c("LMCI", "CLDM")) {
    ids <- function(N, gap) sprintf("V4C-%s-N%04d-J10-H3000-G%04d", family, N, round(1000 * gap))
    checks[[paste0(family, "_exact_tie_same_parameters_across_N")]] <-
      identical(specs[[ids(100L, 0)]]$parameters, specs[[ids(500L, 0)]]$parameters)
    checks[[paste0(family, "_positive_gap_distribution_changes_with_N")]] <- all(vapply(c(.5, 2),
      function(gap) !identical(specs[[ids(100L, gap)]]$parameters,
        specs[[ids(500L, gap)]]$parameters), logical(1)))
  }
  if (!all(unlist(checks))) stop("Sensitivity schedule validation failed")
  bundle <- list(schema_version = "paperA-v4-sensitivity-spec-bundle-1",
    module = "C", evidence_layer = "NEW_LOCAL_TO_TIE_REVISION_STUDY",
    specs = specs, spec_hashes = spec_hashes, conditions = conditions,
    spec_hash_convention = "SHA256_OF_CANONICAL_JSON_V1",
    fixed_profiles = profiles, source_files = data.frame(path = source_paths, sha256 = unname(source_hashes)),
    population_validation = evidence, stochastic_execution = "GCP_ONLY",
    seed_namespace = "PHASE5_5_PENDING")
  csv_path <- file.path(study_root, "protocol/sensitivity-design.csv")
  rds_path <- file.path(study_root, "protocol/sensitivity-specs.rds")
  csv_design <- design
  for (column in names(csv_design)) if (is.double(csv_design[[column]]))
    csv_design[[column]] <- vapply(csv_design[[column]], function(value)
      if (is.na(value)) NA_character_ else sprintf("%.17g", value), character(1))
  utils::write.table(csv_design, csv_path, sep = ",", row.names = FALSE, col.names = TRUE,
    quote = TRUE, na = "", qmethod = "double")
  saveRDS(bundle, rds_path, version = 3, compress = "gzip")
  roundtrip <- readRDS(rds_path)
  checks$serialized_specs_hash_roundtrip <- identical(spec_hashes,
    vapply(roundtrip$specs, helpers$v4_matched_spec_hash, character(1)))
  csv_roundtrip <- utils::read.csv(csv_path)
  csv_gap_difference <- max(abs(csv_roundtrip$achieved_standardized_gap - design$achieved_standardized_gap))
  # R's scan parser may differ by one ulp on a 17-digit decimal. RDS retains the
  # exact doubles; CSV numeric agreement is checked at that explicit scale.
  checks$CSV_truth_exact_and_gap_machine_precision_roundtrip <-
    identical(csv_roundtrip$truth_h, design$truth_h) &&
    csv_gap_difference <= .Machine$double.eps * max(1, abs(design$achieved_standardized_gap))
  if (!all(unlist(checks))) stop("Sensitivity serialization validation failed")
  receipt <- list(schema_version = "paperA-v4-sensitivity-design-validation-1",
    step = "5.3", module = "C", status = "PASS", stochastic_work = FALSE,
    random_draws_generated = 0L, bootstrap_draws_generated = 0L,
    R_version = R.version.string, checks = checks, condition_count = 12L,
    planned_replications = 48000L, B_draws = 2000L,
    CSV_gap_roundtrip_maximum_absolute_difference = csv_gap_difference,
    pair_definitions = lapply(profiles, function(x) x$pair),
    fixed_profile_choices = profiles,
    source_sha256 = as.list(setNames(unname(source_hashes), source_paths)),
    output_sha256 = list(sensitivity_design_csv = helpers$v4_matched_file_hash(csv_path),
      sensitivity_specs_rds = helpers$v4_matched_file_hash(rds_path),
      sensitivity_design_R = helpers$v4_matched_file_hash(file.path(study_root, "R/sensitivity-design.R"))),
    spec_hash_convention = "SHA256_OF_CANONICAL_JSON_V1",
    spec_hash_definition = "sha256(jsonlite::toJSON(spec,auto_unbox=TRUE,null='null',na='null',digits=17,dataframe='rows',pretty=FALSE),serialize=FALSE)",
    specs = evidence,
    interpretation = list(exact_ties = "NONREGULAR_BUT_FIXED_SCALE_H_DEFINED_POSITIVE_PAIR_DIFFERENCE_VARIANCE",
      N = "POSITIVE_GAP_TARGETS_MODIFY_LOCAL_TO_TIE_DISTRIBUTION_NOT_PURE_SAMPLE_SIZE_CONTRAST",
      other_geometry = "OTHER_PAIR_GAPS_AND_GLOBAL_SIGNAL_MAY_MOVE_AS_DESIGNATED_PAIR_AND_H_CALIBRATION_CHANGE",
      registration = "INTERNAL_PRE_EXECUTION_LOCK_NOT_EXTERNAL_PREREGISTRATION",
      seed_and_jobs = "FINALIZED_BY_STEP5_5_INTEGRATION"),
    regeneration_command = "Rscript codebase/research/v4/revision-study/R/sensitivity-design.R --build")
  jsonlite::write_json(receipt, file.path(study_root, "tests/sensitivity-design-validation.json"),
    auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = 17)
  invisible(list(design = design, bundle = bundle, receipt = receipt))
}

if (sys.nframe() == 0L && identical(commandArgs(trailingOnly = TRUE), "--build")) {
  built <- v4_sensitivity_build()
  cat(sprintf("PASS: %d Module C cells, %d planned replications, four exact ties; zero random draws.\n",
    nrow(built$design), sum(built$design$replications)))
}
