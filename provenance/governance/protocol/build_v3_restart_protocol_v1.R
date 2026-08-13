#!/usr/bin/env Rscript

options(warn = 2, stringsAsFactors = FALSE, digits = 17, scipen = 100)

v3b_stop <- function(code, detail) {
  stop(sprintf("[%s] %s", code, detail), call. = FALSE)
}

v3b_find_project_root <- function(start = getwd()) {
  cursor <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    marker <- file.path(
      cursor, "log", "blueprint-v2",
      "002_plan-master-paper-a-v2-calibrated-inference.qmd"
    )
    if (file.exists(marker)) return(cursor)
    parent <- dirname(cursor)
    if (identical(parent, cursor)) {
      v3b_stop("PROJECT_ROOT", "Paper A project root not found.")
    }
    cursor <- parent
  }
}

v3b_sha256 <- function(path) {
  if (!file.exists(path)) v3b_stop("FILE_MISSING", path)
  unname(tools::sha256sum(path))
}

v3b_write_csv_c99 <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  serialized <- value
  double_columns <- names(serialized)[vapply(
    serialized, is.double, logical(1L)
  )]
  for (column in double_columns) {
    original <- serialized[[column]]
    encoded <- rep(NA_character_, length(original))
    encoded[is.nan(original)] <- "NaN"
    defined <- !is.na(original)
    encoded[defined] <- sprintf("%a", original[defined])
    serialized[[column]] <- encoded
  }
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  utils::write.csv(serialized, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3b_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

v3b_write_json <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- paste0(path, ".tmp-", Sys.getpid())
  jsonlite::write_json(
    value, temporary, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = temporary, append = TRUE)
  if (!file.rename(temporary, path)) {
    unlink(temporary)
    v3b_stop("ATOMIC_RENAME", path)
  }
  invisible(path)
}

project_root <- v3b_find_project_root()
v2_root <- file.path(project_root, "codebase", "research", "v2")
v3_root <- file.path(
  project_root, "codebase", "research", "v3", "confirmatory-restart"
)
artifact_root <- file.path(v3_root, "protocol", "artifacts")
dgp_artifact_root <- file.path(v3_root, "dgp", "artifacts")
dir.create(artifact_root, recursive = TRUE, showWarnings = FALSE)
dir.create(dgp_artifact_root, recursive = TRUE, showWarnings = FALSE)

v2_allocation_path <- file.path(
  v2_root, "evaluation-charter", "protocol", "registries",
  "cell-evidence-allocation-v1.csv"
)
v2_design_path <- file.path(
  v2_root, "evaluation-charter", "dgp", "registries",
  "design-cell-registry-v1.csv"
)
v2_public_lock_path <- file.path(
  v2_root, "evaluation-runs", "phase08-validation", "protocol",
  "artifacts", "phase08-public-method-semantics-lock-v1.json"
)
v2_interval_decision_path <- file.path(
  v2_root, "evaluation-runs", "phase08-validation", "analysis",
  "interval", "artifacts", "phase08-primary-interval-decision-v1.json"
)
v2_phase9_terminal_path <- file.path(
  v2_root, "evaluation-runs", "phase08-validation", "integration",
  "repair-r03", "artifacts",
  "phase09-g4-single-consolidator-attempt-receipt-v1.json"
)
v2_phase10_terminal_path <- file.path(
  v2_root, "evaluation-runs", "phase10-threshold-score-validation",
  "artifacts", "phase10-defer-terminal-receipt-v1.json"
)
v2_raw_contract_path <- file.path(
  v2_root, "evaluation-runs", "phase08-validation", "protocol",
  "phase09-raw-data-contract-locked-v1.json"
)

required_v2 <- c(
  v2_allocation_path, v2_design_path, v2_public_lock_path,
  v2_interval_decision_path, v2_phase9_terminal_path,
  v2_phase10_terminal_path, v2_raw_contract_path
)
if (!all(file.exists(required_v2))) {
  v3b_stop(
    "V2_AUTHORITY_MISSING",
    paste(required_v2[!file.exists(required_v2)], collapse = ",")
  )
}

allocation_v2 <- utils::read.csv(
  v2_allocation_path, stringsAsFactors = FALSE, check.names = FALSE
)
design_v2 <- utils::read.csv(
  v2_design_path, stringsAsFactors = FALSE, check.names = FALSE
)
test_v2 <- allocation_v2[
  allocation_v2$evidence_state == "UNTOUCHED_TEST",
  ,
  drop = FALSE
]
test_v2 <- test_v2[order(test_v2$cell_ordinal), , drop = FALSE]
if (
  nrow(test_v2) != 32L ||
    !identical(as.integer(test_v2$cell_ordinal), 64:95) ||
    sum(test_v2$replications) != 108000L
) {
  v3b_stop("V2_TEST_DESIGN", "Expected frozen 32-cell SF03 schedule.")
}
design_index <- match(test_v2$cell_id, design_v2$cell_id)
if (anyNA(design_index)) {
  v3b_stop("V2_DESIGN_JOIN", "SF03 design rows are incomplete.")
}
design_test_v2 <- design_v2[design_index, , drop = FALSE]

allocation <- data.frame(
  schema_version =
    "paperA-v3-confirmatory-restart-cell-allocation-v1",
  evidence_state = "UNTOUCHED_TEST",
  cell_ordinal = as.integer(test_v2$cell_ordinal + 32L),
  cell_id = sub("-SF03__", "-SF04__", test_v2$cell_id, fixed = TRUE),
  family_id = as.character(test_v2$family_id),
  subfamily_id = sub("-SF03$", "-SF04", test_v2$subfamily_id),
  original_stratum_id = as.character(test_v2$original_stratum_id),
  parent_stratum_id = as.character(test_v2$parent_stratum_id),
  stratum_subtype_id = as.character(test_v2$stratum_subtype_id),
  evaluation_domain = as.character(test_v2$evaluation_domain),
  domain_variant = as.character(design_test_v2$domain_variant),
  stress_reason = as.character(design_test_v2$stress_reason),
  local_strength = as.double(design_test_v2$local_strength),
  primary_regular_gate_eligible =
    as.logical(test_v2$primary_regular_gate_eligible),
  n = as.integer(test_v2$n),
  j = as.integer(test_v2$j),
  target_h = as.double(test_v2$target_h),
  replications = as.integer(test_v2$replications),
  primary_bb_draws = as.integer(test_v2$primary_bb_draws),
  outcome_information_used = "NONE",
  performance_outcomes_present = FALSE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)
if (
  !identical(allocation$cell_ordinal, 96:127) ||
    sum(allocation$evaluation_domain == "PRIMARY_REGULAR") != 22L ||
    sum(allocation$evaluation_domain == "STRESS_DIAGNOSTIC") != 10L ||
    sum(allocation$replications) != 108000L ||
    anyDuplicated(allocation$cell_id)
) {
  v3b_stop("V3_ALLOCATION", "Fresh SF04 allocation invariant failed.")
}

truth_path <- file.path(
  v3_root, "dgp", "R", "dgp_truth_oracle_v3_restart_v1.R"
)
generator_path <- file.path(
  v3_root, "dgp", "R", "dgp_generators_v3_restart_v1.R"
)
protocol_core_path <- file.path(
  v3_root, "protocol", "R",
  "evaluation_protocol_core_v3_restart_v1.R"
)
source(truth_path, local = globalenv())
source(generator_path, local = globalenv())
source(protocol_core_path, local = globalenv())

make_spec <- function(row) {
  family <- as.character(row$family_id)
  subfamily <- as.character(row$subfamily_id)
  j <- as.integer(row$j)
  target_h <- as.double(row$target_h)
  variant <- as.character(row$domain_variant)
  if (identical(family, "DGP-LMCI-v1")) {
    return(p6_make_lmci_spec(
      subfamily, j, target_h, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-HMTC-v1")) {
    return(p6_make_hmtc_spec(
      subfamily, j, target_h, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-AQNE-v1")) {
    return(p6_make_aqne_spec(
      subfamily, j, target_h, domain_variant = variant
    ))
  }
  if (identical(family, "DGP-CLDM-v1")) {
    return(p6_make_cldm_spec(
      subfamily, j, target_h,
      local_strength = as.double(row$local_strength),
      domain_variant = variant
    ))
  }
  v3b_stop("DGP_FAMILY", family)
}

specs <- lapply(seq_len(nrow(allocation)), function(index) {
  make_spec(allocation[index, , drop = FALSE])
})
truth_h <- vapply(specs, function(spec) as.double(spec$truth$H), numeric(1L))
truth_status <- vapply(
  specs, function(spec) as.character(spec$truth$status), character(1L)
)
truth_residual <- truth_h - allocation$target_h
if (
  any(!is.finite(truth_h)) ||
    any(abs(truth_residual) > 1e-9) ||
    any(truth_status != "OK")
) {
  bad <- which(
    !is.finite(truth_h) |
      abs(truth_residual) > 1e-9 |
      truth_status != "OK"
  )
  v3b_stop(
    "TRUTH_SOLVER",
    paste(allocation$cell_id[bad], collapse = ",")
  )
}

truth_lock <- data.frame(
  schema_version = "paperA-v3-confirmatory-restart-truth-lock-v1",
  allocation,
  truth_h = truth_h,
  truth_h_c99 = sprintf("%a", truth_h),
  truth_residual = truth_residual,
  truth_status = truth_status,
  outcome_information_used = "NONE",
  performance_outcomes_present = FALSE,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

global_key_first <- cumsum(c(1L, head(allocation$replications, -1L)))
global_key_last <- cumsum(allocation$replications)
seed_record <- function(cell_ordinal, replication_id, method_slot, domain) {
  rank <- p6_global_rng_rank(
    cell_ordinal, replication_id, method_slot, domain
  )
  list(rank = as.double(rank), scalar = p6_scalar_seed_from_rank(rank))
}
seed_columns <- lapply(seq_len(nrow(allocation)), function(index) {
  ordinal <- allocation$cell_ordinal[[index]]
  last_replication <- allocation$replications[[index]]
  first_dgp <- seed_record(ordinal, 1L, 0L, "DGP_DATA")
  last_dgp <- seed_record(ordinal, last_replication, 0L, "DGP_DATA")
  first_bb <- seed_record(ordinal, 1L, 0L, "BB_OUTER")
  last_bb <- seed_record(ordinal, last_replication, 0L, "BB_OUTER")
  first_npb <- seed_record(ordinal, 1L, 1L, "AUXILIARY")
  last_npb <- seed_record(ordinal, last_replication, 1L, "AUXILIARY")
  data.frame(
    first_dgp_global_rng_rank = first_dgp$rank,
    first_dgp_scalar_seed = first_dgp$scalar,
    last_dgp_global_rng_rank = last_dgp$rank,
    last_dgp_scalar_seed = last_dgp$scalar,
    first_bb_global_rng_rank = first_bb$rank,
    first_bb_scalar_seed = first_bb$scalar,
    last_bb_global_rng_rank = last_bb$rank,
    last_bb_scalar_seed = last_bb$scalar,
    first_npb_global_rng_rank = first_npb$rank,
    first_npb_scalar_seed = first_npb$scalar,
    last_npb_global_rng_rank = last_npb$rank,
    last_npb_scalar_seed = last_npb$scalar,
    stringsAsFactors = FALSE
  )
})
seed_columns <- do.call(rbind, seed_columns)

launch <- data.frame(
  schema_version =
    "paperA-v3-confirmatory-restart-launch-manifest-v1",
  truth_lock[, setdiff(
    names(truth_lock),
    c("schema_version", "truth_residual", "truth_status")
  ), drop = FALSE],
  worker_count = 12L,
  global_key_first = as.integer(global_key_first),
  global_key_last = as.integer(global_key_last),
  seed_formula_id = "PAPERA_V3_SF04_DISJOINT_ORDINAL_NAMESPACE_V1",
  seed_columns,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

allocation_path <- file.path(
  artifact_root, "v3-restart-cell-allocation-v1.csv"
)
truth_lock_path <- file.path(
  dgp_artifact_root, "v3-restart-sf04-truth-lock-v1.csv"
)
launch_path <- file.path(
  artifact_root, "v3-restart-test-launch-manifest-v1.csv"
)
v3b_write_csv_c99(allocation, allocation_path)
v3b_write_csv_c99(truth_lock, truth_lock_path)
v3b_write_csv_c99(launch, launch_path)

raw_contract <- list(
  schema_version =
    "paperA-v3-confirmatory-restart-raw-data-contract-v1",
  status = "PROSPECTIVELY_FROZEN",
  evidence_state = "UNTOUCHED_TEST",
  scope = list(
    split_id = "SF04_FRESH_UNTOUCHED_TEST_ONLY",
    cells = 32L,
    cell_ordinals = "96:127",
    regular_cells = 22L,
    stress_cells = 10L,
    scheduled_replication_keys = 108000L,
    primary_bb_draws = 2000L
  ),
  primary_expected_rows = list(
    replication_features = 108000L,
    interval_endpoints = 648000L,
    threshold_scores = 324000L
  ),
  required_interval_method_ids = c(
    "CMP-RAW-BB-EQUAL-TAIL-v1",
    "CMP-BASIC-BB-v1",
    "CMP-ANALYTIC-STUDENTIZED-BB-v1",
    "CMP-BCA-BB-v1",
    "CMP-DELTA-IF-WALD-v1",
    "CMP-NPB-PERCENTILE-v1"
  ),
  selected_interval_derived_in_analysis =
    "P7-FS-WIDTH-RAW-G025-v1",
  serialization = "CSV_C99_HEXADECIMAL_BINARY64",
  missing_value = "EMPTY_FIELD",
  status_taxonomy = jsonlite::read_json(
    v2_raw_contract_path,
    simplifyVector = TRUE
  )$status_taxonomy,
  threshold_branch = "DEFERRED_NOT_USED_IN_INTERVAL_GATE",
  existing_v2_r02_outputs_allowed = FALSE
)
raw_contract_path <- file.path(
  artifact_root, "v3-restart-raw-data-contract-v1.json"
)
v3b_write_json(raw_contract, raw_contract_path)

public_lock <- jsonlite::read_json(
  v2_public_lock_path, simplifyVector = TRUE
)
interval_decision <- jsonlite::read_json(
  v2_interval_decision_path, simplifyVector = TRUE
)
if (
  !identical(public_lock$status, "PASS") ||
    !identical(
      public_lock$primary_interval$candidate_id,
      "P7-FS-WIDTH-RAW-G025-v1"
    ) ||
    !identical(
      interval_decision$selected_candidate_id,
      "P7-FS-WIDTH-RAW-G025-v1"
    )
) {
  v3b_stop("METHOD_LOCK", "v2 selected interval lock drifted.")
}

method_lock <- list(
  schema_version = "paperA-v3-minimal-change-method-lock-v1",
  status = "FROZEN_NO_SCIENTIFIC_CHANGE",
  selected_candidate_id = "P7-FS-WIDTH-RAW-G025-v1",
  base_method_id = "CMP-RAW-BB-EQUAL-TAIL-v1",
  fixed_gamma = 0.25,
  interval_level = 0.95,
  endpoint_clipping = "NONE",
  per_replication_method_cascade = "FORBIDDEN",
  test_reselection = FALSE,
  acceptance_threshold_modified = FALSE,
  weighting_modified = FALSE,
  comparator_set_modified = FALSE,
  threshold_branch = "DEFER_THRESHOLD",
  v2_public_semantics_lock = list(
    project_relative_path = sub(
      paste0("^", project_root, "/"), "", v2_public_lock_path
    ),
    sha256 = v3b_sha256(v2_public_lock_path)
  ),
  v2_interval_decision = list(
    project_relative_path = sub(
      paste0("^", project_root, "/"), "", v2_interval_decision_path
    ),
    sha256 = v3b_sha256(v2_interval_decision_path)
  ),
  acceptance = list(
    nominal_coverage = 0.95,
    family_coverage_equivalence_lower = 0.925,
    family_coverage_equivalence_upper = 0.975,
    catastrophic_one_sided_lcb_minimum = 0.90,
    numerical_failure_rate_maximum = 0.01,
    numerical_failure_one_sided_ucb_maximum = 0.02,
    efficiency_ratio_maximum = 1.10,
    familywise_alpha = 0.05
  )
)
method_lock_path <- file.path(
  artifact_root, "v3-restart-method-and-acceptance-lock-v1.json"
)
v3b_write_json(method_lock, method_lock_path)

boundary <- list(
  schema_version = "paperA-v3-restart-evidence-boundary-v1",
  status = "LOCKED",
  v2_phase9_gate = "WITHHELD_NOT_EVALUATED",
  v2_phase9_retry_authorized = FALSE,
  v2_r02_root_policy =
    "SEALED_NONCONFIRMATORY_NO_V3_READ_BEFORE_V3_RESULT_LOCK",
  v2_r02_root_project_relative_path =
    "codebase/research/v2/evaluation-runs/phase09-untouched-test-r02-v1",
  v2_phase9_terminal_receipt = list(
    project_relative_path = sub(
      paste0("^", project_root, "/"), "", v2_phase9_terminal_path
    ),
    sha256 = v3b_sha256(v2_phase9_terminal_path)
  ),
  v2_phase10_threshold = "DEFER_TO_FUTURE_PAPER",
  v2_phase10_terminal_receipt = list(
    project_relative_path = sub(
      paste0("^", project_root, "/"), "", v2_phase10_terminal_path
    ),
    sha256 = v3b_sha256(v2_phase10_terminal_path)
  ),
  v3_fresh_test = list(
    subfamily_suffix = "SF04",
    cell_ordinals = "96:127",
    seed_namespace_disjoint_from_v2 = TRUE,
    output_root_project_relative_path =
      paste0(
        "codebase/research/v3/confirmatory-restart/",
        "evaluation-runs/fresh-untouched-test-v1"
      )
  ),
  scientific_method_changed = FALSE,
  acceptance_criteria_changed = FALSE,
  test_families_changed = TRUE,
  seeds_changed = TRUE
)
boundary_path <- file.path(
  artifact_root, "v3-restart-evidence-boundary-v1.json"
)
v3b_write_json(boundary, boundary_path)

build_inputs <- c(
  v2_allocation_path, v2_design_path, v2_public_lock_path,
  v2_interval_decision_path, v2_phase9_terminal_path,
  v2_phase10_terminal_path, v2_raw_contract_path,
  truth_path, generator_path,
  protocol_core_path
)
build_outputs <- c(
  allocation_path, truth_lock_path, launch_path, raw_contract_path,
  method_lock_path, boundary_path
)
receipt <- list(
  schema_version = "paperA-v3-restart-protocol-build-receipt-v1",
  status = "PASS",
  outcome_rows_read = 0L,
  existing_v2_r02_files_read = 0L,
  fresh_performance_outcomes_generated = 0L,
  allocation_cells = nrow(allocation),
  regular_cells = sum(allocation$evaluation_domain == "PRIMARY_REGULAR"),
  stress_cells = sum(allocation$evaluation_domain == "STRESS_DIAGNOSTIC"),
  scheduled_replication_keys = sum(allocation$replications),
  maximum_absolute_truth_residual = max(abs(truth_residual)),
  seed_rank_minimum = min(seed_columns$first_dgp_global_rng_rank),
  seed_rank_maximum = max(seed_columns$last_npb_global_rng_rank),
  v2_method_reused_without_change = TRUE,
  v2_acceptance_reused_without_change = TRUE,
  inputs = lapply(build_inputs, function(path) list(
    project_relative_path = sub(paste0("^", project_root, "/"), "", path),
    sha256 = v3b_sha256(path)
  )),
  outputs = lapply(build_outputs, function(path) list(
    project_relative_path = sub(paste0("^", project_root, "/"), "", path),
    sha256 = v3b_sha256(path)
  ))
)
receipt_path <- file.path(
  artifact_root, "v3-restart-protocol-build-receipt-v1.json"
)
v3b_write_json(receipt, receipt_path)

cat(jsonlite::toJSON(list(
  status = "PASS",
  allocation_cells = nrow(allocation),
  scheduled_replication_keys = sum(allocation$replications),
  maximum_absolute_truth_residual = max(abs(truth_residual)),
  receipt = receipt_path
), auto_unbox = TRUE, digits = NA), "\n")
