## Paper A minimal-change v3 confirmatory-restart protocol helpers.
##
## This file contains no simulation launcher and no result reader.  It only
## supports construction and validation of the outcome-blind protocol.

options(stringsAsFactors = FALSE, digits = 17, scipen = 100)

p6_protocol_version <- "paperA-v3-confirmatory-restart-protocol-v1"
p6_nominal_coverage <- 0.95
p6_equivalence_lower <- 0.925
p6_equivalence_upper <- 0.975
p6_catastrophic_lcb_minimum <- 0.90
p6_failure_rate_maximum <- 0.01
p6_failure_ucb_maximum <- 0.02
p6_efficiency_ratio_maximum <- 1.10
p6_familywise_alpha <- 0.05
p6_seed_master <- 2026072406L
p6_seed_method_slots <- 16L
p6_seed_cell_capacity <- 128L
p6_seed_replication_capacity <- 4000L
p6_seed_domains <- c(
  "DGP_DATA",
  "BB_OUTER",
  "BB_INNER",
  "AUXILIARY"
)

p6_script_path <- function() {
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg) != 1L) {
    stop("Could not resolve the invoking Phase 6 script.", call. = FALSE)
  }
  normalizePath(
    gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE),
    winslash = "/",
    mustWork = TRUE
  )
}

p6_read_csv <- function(path) {
  utils::read.csv(
    path,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = ""
  )
}

p6_write_csv <- function(value, path) {
  utils::write.csv(value, path, row.names = FALSE, na = "")
}

p6_write_json <- function(value, path) {
  jsonlite::write_json(
    value,
    path,
    pretty = TRUE,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  )
  cat("\n", file = path, append = TRUE)
}

p6_sha256_file <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

p6_assert <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
  invisible(TRUE)
}

p6_binomial_mcse <- function(probability, replications) {
  sqrt(probability * (1 - probability) / replications)
}

p6_wilson_bounds <- function(successes, trials, alpha = 0.05) {
  if (
    length(successes) != 1L || length(trials) != 1L ||
      !is.finite(successes) || !is.finite(trials) ||
      trials <= 0 || successes < 0 || successes > trials
  ) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  p <- successes / trials
  z <- stats::qnorm(1 - alpha / 2)
  denominator <- 1 + z^2 / trials
  centre <- (p + z^2 / (2 * trials)) / denominator
  half <- z * sqrt(
    p * (1 - p) / trials + z^2 / (4 * trials^2)
  ) / denominator
  c(lower = max(0, centre - half), upper = min(1, centre + half))
}

p6_wilson_one_sided_lower <- function(
    successes,
    trials,
    alpha = 0.05
) {
  if (
    length(successes) != 1L || length(trials) != 1L ||
      !is.finite(successes) || !is.finite(trials) ||
      trials <= 0 || successes < 0 || successes > trials ||
      length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1
  ) {
    return(NA_real_)
  }
  p <- successes / trials
  z <- stats::qnorm(1 - alpha)
  denominator <- 1 + z^2 / trials
  centre <- (p + z^2 / (2 * trials)) / denominator
  half <- z * sqrt(
    p * (1 - p) / trials + z^2 / (4 * trials^2)
  ) / denominator
  max(0, centre - half)
}

p6_clopper_pearson_upper <- function(
    failures,
    trials,
    alpha = 0.05
) {
  if (
    length(failures) != 1L || length(trials) != 1L ||
      !is.finite(failures) || !is.finite(trials) ||
      trials <= 0 || failures < 0 || failures > trials
  ) {
    return(NA_real_)
  }
  if (failures == trials) return(1)
  stats::qbeta(1 - alpha, failures + 1, trials - failures)
}

p6_holm_adjust <- function(p_values) {
  stats::p.adjust(p_values, method = "holm")
}

p6_family_coverage_equivalence <- function(
    estimate,
    mcse,
    lower = p6_equivalence_lower,
    upper = p6_equivalence_upper
) {
  valid <- all(vapply(
    list(estimate, mcse, lower, upper),
    function(value) {
      is.numeric(value) && length(value) == 1L &&
        !is.na(value) && is.finite(value)
    },
    logical(1)
  )) && mcse > 0 && lower < upper
  p6_assert(valid, "Invalid family coverage-equivalence inputs.")
  z_lower <- (estimate - lower) / mcse
  z_upper <- (upper - estimate) / mcse
  p_lower <- stats::pnorm(z_lower, lower.tail = FALSE)
  p_upper <- stats::pnorm(z_upper, lower.tail = FALSE)
  list(
    estimate = estimate,
    mcse = mcse,
    lower_margin = lower,
    upper_margin = upper,
    p_lower = p_lower,
    p_upper = p_upper,
    p_equivalence = max(p_lower, p_upper)
  )
}

p6_failure_cell_decision <- function(
    failures,
    trials,
    multiplicity_count,
    familywise_alpha = p6_familywise_alpha
) {
  valid_count <- is.numeric(multiplicity_count) &&
    length(multiplicity_count) == 1L &&
    !is.na(multiplicity_count) &&
    is.finite(multiplicity_count) &&
    multiplicity_count >= 1 &&
    multiplicity_count == floor(multiplicity_count)
  p6_assert(valid_count, "Invalid multiplicity_count.")
  rate <- failures / trials
  upper <- p6_clopper_pearson_upper(
    failures,
    trials,
    alpha = familywise_alpha / multiplicity_count
  )
  list(
    failure_rate = rate,
    adjusted_upper_bound = upper,
    pass = is.finite(rate) && is.finite(upper) &&
      rate <= p6_failure_rate_maximum &&
      upper <= p6_failure_ucb_maximum
  )
}

p6_validate_id_component <- function(value, label = "identifier") {
  ok <- is.character(value) &&
    length(value) > 0L &&
    all(nzchar(value)) &&
    all(grepl("^[A-Za-z0-9][A-Za-z0-9._:-]*$", value)) &&
    !any(grepl("\\|", value))
  p6_assert(ok, sprintf("Invalid %s component.", label))
  invisible(TRUE)
}

p6_seed_key <- function(
    cell_ordinal,
    evidence_stage,
    subfamily_id,
    parent_stratum_id,
    stratum_subtype_id,
    condition_id,
    replication_id,
    method_slot,
    rng_domain,
    draw_index = 0L
) {
  valid_cell <- is.numeric(cell_ordinal) &&
    length(cell_ordinal) == 1L &&
    !is.na(cell_ordinal) &&
    is.finite(cell_ordinal) &&
    cell_ordinal >= 0 &&
    cell_ordinal < p6_seed_cell_capacity &&
    cell_ordinal == floor(cell_ordinal)
  p6_assert(valid_cell, "cell_ordinal is outside the frozen 0:127 range.")
  components <- list(
    evidence_stage = as.character(evidence_stage),
    subfamily_id = as.character(subfamily_id),
    parent_stratum_id = as.character(parent_stratum_id),
    stratum_subtype_id = as.character(stratum_subtype_id),
    condition_id = as.character(condition_id),
    rng_domain = as.character(rng_domain)
  )
  for (name in names(components)) {
    p6_validate_id_component(components[[name]], name)
  }
  valid_replication <- is.numeric(replication_id) &&
    length(replication_id) == 1L &&
    !is.na(replication_id) &&
    is.finite(replication_id) &&
    replication_id >= 1 &&
    replication_id <= p6_seed_replication_capacity &&
    replication_id == floor(replication_id)
  p6_assert(
    valid_replication,
    "replication_id must be a positive integer."
  )
  valid_method_slot <- is.numeric(method_slot) &&
    length(method_slot) == 1L &&
    !is.na(method_slot) &&
    is.finite(method_slot) &&
    method_slot >= 0 &&
    method_slot < p6_seed_method_slots &&
    method_slot == floor(method_slot)
  p6_assert(
    valid_method_slot,
    "method_slot is outside the frozen 0:15 range."
  )
  p6_assert(
    rng_domain %in% p6_seed_domains,
    "rng_domain is not in the frozen domain registry."
  )
  valid_draw_index <- is.numeric(draw_index) &&
    length(draw_index) == 1L &&
    !is.na(draw_index) &&
    is.finite(draw_index) &&
    draw_index >= 0 &&
    draw_index <= 99999999 &&
    draw_index == floor(draw_index)
  p6_assert(
    valid_draw_index,
    "draw_index must be a nonnegative integer."
  )
  paste(
    p6_protocol_version,
    sprintf("C%03.0f", cell_ordinal),
    evidence_stage,
    subfamily_id,
    parent_stratum_id,
    stratum_subtype_id,
    condition_id,
    sprintf("R%06.0f", replication_id),
    sprintf("M%02.0f", method_slot),
    rng_domain,
    sprintf("D%08.0f", draw_index),
    sep = "|"
  )
}

p6_global_rng_rank <- function(
    cell_ordinal,
    replication_id,
    method_slot,
    rng_domain
) {
  domain_ordinal <- match(rng_domain, p6_seed_domains)
  p6_assert(!is.na(domain_ordinal), "Unknown RNG domain.")
  valid_cell <- is.numeric(cell_ordinal) &&
    length(cell_ordinal) == 1L &&
    !is.na(cell_ordinal) &&
    is.finite(cell_ordinal) &&
    cell_ordinal >= 0 &&
    cell_ordinal < p6_seed_cell_capacity &&
    cell_ordinal == floor(cell_ordinal)
  p6_assert(valid_cell, "cell_ordinal is outside the frozen 0:95 range.")
  valid_replication <- is.numeric(replication_id) &&
    length(replication_id) == 1L &&
    !is.na(replication_id) &&
    is.finite(replication_id) &&
    replication_id >= 1 &&
    replication_id <= p6_seed_replication_capacity &&
    replication_id == floor(replication_id)
  p6_assert(
    valid_replication,
    "replication_id is outside the frozen 1:4000 range."
  )
  valid_method_slot <- is.numeric(method_slot) &&
    length(method_slot) == 1L &&
    !is.na(method_slot) &&
    is.finite(method_slot) &&
    method_slot >= 0 &&
    method_slot < p6_seed_method_slots &&
    method_slot == floor(method_slot)
  p6_assert(
    valid_method_slot,
    "method_slot is outside the frozen 0:15 range."
  )
  ((((as.double(cell_ordinal) * p6_seed_replication_capacity) +
        (as.double(replication_id) - 1)) * p6_seed_method_slots) +
      as.double(method_slot)) * length(p6_seed_domains) +
    (domain_ordinal - 1)
}

p6_scalar_seed_from_rank <- function(global_rng_rank) {
  maximum_rank <-
    p6_seed_cell_capacity *
      p6_seed_replication_capacity *
      p6_seed_method_slots *
      length(p6_seed_domains) - 1
  valid_rank <- is.numeric(global_rng_rank) &&
    length(global_rng_rank) == 1L &&
    !is.na(global_rng_rank) &&
    is.finite(global_rng_rank) &&
    global_rng_rank >= 0 &&
    global_rng_rank <= maximum_rank &&
    global_rng_rank == floor(global_rng_rank)
  p6_assert(valid_rank, "global_rng_rank is outside the frozen range.")
  seed <- as.double(p6_seed_master) + global_rng_rank + 1
  p6_assert(
    seed <= .Machine$integer.max,
    "Injective scalar seed exceeds R's supported integer range."
  )
  as.integer(seed)
}

p6_rng_replay_probe <- function(scalar_seed, count = 8L) {
  valid_seed <- is.numeric(scalar_seed) &&
    length(scalar_seed) == 1L &&
    !is.na(scalar_seed) &&
    is.finite(scalar_seed) &&
    scalar_seed >= 1 &&
    scalar_seed <= .Machine$integer.max &&
    scalar_seed == floor(scalar_seed)
  valid_count <- is.numeric(count) &&
    length(count) == 1L &&
    !is.na(count) &&
    is.finite(count) &&
    count >= 1 &&
    count <= 1000 &&
    count == floor(count)
  p6_assert(valid_seed, "scalar_seed is invalid.")
  p6_assert(valid_count, "count is invalid.")
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  old_kind <- RNGkind()
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  RNGkind("L'Ecuyer-CMRG")
  set.seed(as.integer(scalar_seed))
  stats::runif(as.integer(count))
}

p6_seed_key_sha256 <- function(seed_key) {
  ## Audit convenience only.  This digest is never the authoritative identity
  ## and is never used alone to choose an RNG stream.
  digest::digest(seed_key, algo = "sha256", serialize = FALSE)
}

p6_manifest_rows <- function(
    paths,
    project_root,
    artifact_prefix = "phase06-protocol"
) {
  normalized_project <- normalizePath(
    project_root, winslash = "/", mustWork = TRUE
  )
  normalized <- normalizePath(paths, winslash = "/", mustWork = TRUE)
  relative <- substring(normalized, nchar(normalized_project) + 2L)
  data.frame(
    artifact_id = sprintf(
      "%s-%03d",
      artifact_prefix,
      seq_along(paths)
    ),
    project_relative_path = relative,
    bytes = unname(file.info(normalized)$size),
    sha256 = vapply(
      normalized,
      p6_sha256_file,
      FUN.VALUE = character(1)
    ),
    circularity = "NON_CIRCULAR",
    stringsAsFactors = FALSE
  )
}

p6_exact_columns <- function(value, expected) {
  identical(names(value), expected)
}

p6_no_outcome_columns <- function(value) {
  forbidden <- c(
    "coverage", "covered", "interval_lower", "interval_upper",
    "length", "brier", "ece", "utility", "performance",
    "pass_result", "selected_method"
  )
  lowered <- tolower(names(value))
  !any(lowered %in% forbidden)
}
