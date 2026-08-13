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

#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(digest)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = FALSE)
script_path <- normalizePath(
  sub("^--file=", "", args[grep("^--file=", args)]),
  mustWork = TRUE
)
research_root <- normalizePath(file.path(dirname(script_path), ".."),
                               mustWork = TRUE)
paper_root <- normalizePath(file.path(research_root, "..", ".."),
                            mustWork = TRUE)
sha <- function(path) digest(file = path, algo = "sha256", serialize = FALSE)
relative_to_paper <- function(path) {
  sub(
    paste0(paper_root, "/"), "",
    normalizePath(path, mustWork = TRUE), fixed = TRUE
  )
}
cell_equal <- function(x, y) {
  (is.na(x) & is.na(y)) |
    (!is.na(x) & !is.na(y) & x == y)
}
data_differences <- function(old, new) {
  stopifnot(identical(names(old), names(new)), nrow(old) == nrow(new))
  rows <- list()
  for (name in names(old)) {
    mismatch <- which(!cell_equal(old[[name]], new[[name]]))
    if (length(mismatch)) {
      rows[[length(rows) + 1L]] <- data.frame(
        row = mismatch,
        condition_id = old$condition_id[mismatch],
        method = old$method[mismatch],
        column = name,
        old = as.character(old[[name]][mismatch]),
        new = as.character(new[[name]][mismatch]),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) {
    return(data.frame(
      row = integer(), condition_id = character(), method = character(),
      column = character(), old = character(), new = character()
    ))
  }
  do.call(rbind, rows)
}

derived_root <- file.path(research_root, "results", "derived")
correction_root <- file.path(
  research_root, "results", "corrections", "strict-threshold-v1.1"
)
manifest_root <- file.path(research_root, "results", "manifest")
old_summary_path <- file.path(
  derived_root, "binary-conditionwise-summary.csv"
)
new_summary_path <- file.path(
  derived_root, "binary-conditionwise-summary-v1.1.csv"
)
old_table_path <- file.path(
  paper_root, "dev", "tables", "simulation", "binary-conditionwise",
  "bb-core-and-stress.csv"
)
new_table_path <- file.path(
  paper_root, "dev", "tables", "simulation", "binary-conditionwise",
  "bb-core-and-stress-v1.1.csv"
)
old_figure_path <- file.path(
  paper_root, "dev", "figures", "simulation", "binary-conditionwise",
  "bb-coverage.png"
)
new_figure_path <- file.path(
  paper_root, "dev", "figures", "simulation", "binary-conditionwise",
  "bb-coverage-v1.1.png"
)
mixture_path <- file.path(
  derived_root, "binary-mixture-calibration-summary.csv"
)
required <- c(
  old_summary_path, new_summary_path, old_table_path, new_table_path,
  old_figure_path, new_figure_path, mixture_path
)
stopifnot(all(file.exists(required)))

old_summary <- read.csv(old_summary_path, stringsAsFactors = FALSE)
new_summary <- read.csv(new_summary_path, stringsAsFactors = FALSE)
delta <- data_differences(old_summary, new_summary)
expected_delta <- data.frame(
  condition_id = rep("pbs04_mod_j10_h30", 6),
  method = rep(c("bb", "delta", "bootstrap"), 2),
  column = rep(c("truth_event", "decision_error_all"), each = 3),
  old = c("1", "1", "1", "0.194", "0.272", "0.27"),
  new = c("0", "0", "0", "0.806", "0.728", "0.73"),
  stringsAsFactors = FALSE
)
observed_key <- delta[c(
  "condition_id", "method", "column", "old", "new"
)]
if (!identical(observed_key, expected_delta)) {
  stop("Unexpected conditionwise derived-result delta", call. = FALSE)
}
delta_path <- file.path(correction_root, "derived-delta-audit.csv")
write.csv(delta, delta_path, row.names = FALSE)

old_table <- read.csv(old_table_path, stringsAsFactors = FALSE)
new_table <- read.csv(new_table_path, stringsAsFactors = FALSE)
table_delta <- data_differences(old_table, new_table)
if (nrow(table_delta) != 2L ||
    !all(table_delta$condition_id == "pbs04_mod_j10_h30") ||
    !identical(
      table_delta$column, c("truth_event", "decision_error_all")
    ) ||
    !identical(table_delta$old, c("1", "0.194")) ||
    !identical(table_delta$new, c("0", "0.806"))) {
  stop("Unexpected manuscript-table delta", call. = FALSE)
}
table_delta_path <- file.path(
  correction_root, "manuscript-table-delta-audit.csv"
)
write.csv(table_delta, table_delta_path, row.names = FALSE)

core <- new_summary[
  new_summary$role == "core" & new_summary$method == "bb", ,
  drop = FALSE
]
if (nrow(core) != 12L ||
    sum(core$core_gate_pass %in% TRUE, na.rm = TRUE) != 1L ||
    !all(core$coverage_all < 0.95)) {
  stop("Frozen core coverage/gate result changed", call. = FALSE)
}

auxiliary_pairs <- list(
  stress_failure = c(
    file.path(derived_root, "binary-stress-failure-map.csv"),
    file.path(derived_root, "binary-stress-failure-map-v1.1.csv")
  ),
  granular = c(
    file.path(derived_root, "binary-granular-summary.csv"),
    file.path(derived_root, "binary-granular-summary-v1.1.csv")
  ),
  validation = c(
    file.path(derived_root, "binary-mc-validation-summary.csv"),
    file.path(derived_root, "binary-mc-validation-summary-v1.1.csv")
  )
)
auxiliary_exact <- vapply(auxiliary_pairs, function(paths) {
  all(file.exists(paths)) && identical(sha(paths[1L]), sha(paths[2L]))
}, logical(1))
if (!all(auxiliary_exact)) {
  stop("An unaffected versioned derived artifact changed", call. = FALSE)
}
if (!identical(sha(old_figure_path), sha(new_figure_path))) {
  stop("Coverage figure changed despite invariant plotted fields", call. = FALSE)
}
if (sha(mixture_path) !=
    "d73da473bbff2e6b015d1fdaea7db2f846a6bb7a0147b200742cc65b15d5bd7c") {
  stop("Frozen mixture summary hash changed", call. = FALSE)
}

manifest <- list(
  schema_version = "primary-threshold-derived-invariance-v1.1",
  status = "PASS",
  conditionwise = list(
    rows = nrow(new_summary),
    changed_cells = nrow(delta),
    changed_rows = length(unique(delta$row)),
    changed_conditions = length(unique(delta$condition_id)),
    changed_columns = unique(delta$column),
    delta_audit_path = relative_to_paper(delta_path),
    delta_audit_sha256 = sha(delta_path),
    parent_sha256 = sha(old_summary_path),
    corrected_sha256 = sha(new_summary_path)
  ),
  core = list(
    conditions = nrow(core),
    point_coverages_below_0_95 = sum(core$coverage_all < 0.95),
    frozen_gate_passes = sum(core$core_gate_pass %in% TRUE, na.rm = TRUE),
    coverage_fields_changed = FALSE,
    gate_fields_changed = FALSE
  ),
  manuscript_table = list(
    changed_cells = nrow(table_delta),
    delta_audit_path = relative_to_paper(table_delta_path),
    delta_audit_sha256 = sha(table_delta_path),
    parent_sha256 = sha(old_table_path),
    corrected_sha256 = sha(new_table_path)
  ),
  coverage_figure = list(
    byte_identical = TRUE,
    parent_sha256 = sha(old_figure_path),
    corrected_sha256 = sha(new_figure_path)
  ),
  auxiliary_outputs = lapply(names(auxiliary_pairs), function(name) {
    paths <- auxiliary_pairs[[name]]
    list(
      id = name,
      byte_identical = unname(auxiliary_exact[[name]]),
      parent_path = relative_to_paper(paths[1L]),
      corrected_path = relative_to_paper(paths[2L]),
      sha256 = sha(paths[1L])
    )
  }),
  calibration_mixture = list(
    changed = FALSE,
    summary_sha256 = sha(mixture_path)
  )
)
manifest_path <- file.path(
  manifest_root, "primary-threshold-derived-invariance-v1.1.json"
)
write_json(
  manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE, digits = NA
)
cat(sprintf(
  "Strict-threshold v1.1 derived audit PASS: %d allowed cells changed\n",
  nrow(delta)
))
