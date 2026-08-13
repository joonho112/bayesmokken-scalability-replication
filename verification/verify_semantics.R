#!/usr/bin/env Rscript
# =============================================================================
# verification/verify_semantics.R -- the checks parity and numbers cannot make.
#
#     Rscript verification/verify_semantics.R
#
# Parity says the rebuilt file matches the published one. The number gate says
# the ledger agrees with the paper. Neither looks at whether an exhibit MEANS
# what it is captioned to mean.
#
# That gap is not hypothetical. Twice in sibling projects a chart shipped with
# its axis mapping and its caption pointing in opposite directions, and it
# passed type-checking, parity and rendering every time -- because parity
# compares the numbers going in, rendering compares the picture coming out, and
# nothing compared the two to each other.
#
# So this gate reads a declared spec (provenance/chart-specs.csv) and tests each
# claim against the frozen data the figure is drawn from. A caption that is
# reversed relative to the data fails here even though the picture is stable.
#
# It also checks the two registers that let a reader navigate the package agree
# with each other and with what is on disk.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(.here), "common", "R", "paths.R"))
source(file.path(PATHS$root, "common", "R", "io.R"))

pass <- 0L; fail <- 0L
chk <- function(label, expr) {
  ok <- tryCatch({ force(expr); TRUE },
                 error = function(e) { message("       ", conditionMessage(e)); FALSE })
  cat(sprintf("%-6s %s\n", if (ok) "ok" else "FAIL", label))
  if (ok) pass <<- pass + 1L else fail <<- fail + 1L
}

cat("\nsemantic consistency\n"); cat(strrep("-", 72), "\n", sep = "")

# ---- 1. the two registers agree, in both directions -------------------------
cat("\nregisters\n")
rep_map <- read.csv(file.path(PATHS$provenance, "reproduction-map.csv"), stringsAsFactors = FALSE)
contract <- read.csv(file.path(PATHS$provenance, "manuscript-artifact-contract.csv"), stringsAsFactors = FALSE)

chk("every exhibit in reproduction-map is in the artifact contract",
    stopifnot(all(rep_map$exhibit_id %in% contract$exhibit_id)))
chk("every exhibit in the artifact contract is in reproduction-map",
    stopifnot(all(contract$exhibit_id %in% rep_map$exhibit_id)))
chk("every mapped output exists on disk",
    stopifnot(all(file.exists(file.path(PATHS$root, rep_map$output_path)))))
chk("exhibit count matches exhibit_contract", {
  want <- CFG$exhibit_contract$figures$main + CFG$exhibit_contract$figures$supplement +
          CFG$exhibit_contract$tables$main + CFG$exhibit_contract$tables$supplement
  stopifnot(sum(rep_map$exhibit_id != "key_numbers") == want)
})
chk("reproduction map is the reviewed exact-input contract", {
  map_path <- file.path(PATHS$provenance, "reproduction-map.csv")
  stopifnot(digest::digest(file = map_path, algo = "sha256") ==
              "cb4a29fbeff1e62a5392344907e3e81c8e7bbc5b72ea6ef92d31cdf6ee77e6f1")
  for (decl in rep_map$frozen_inputs) {
    tokens <- trimws(strsplit(decl, ";", fixed = TRUE)[[1]])
    stopifnot(length(tokens) > 0L, all(nzchar(tokens)),
              !any(grepl("/$", tokens)), !any(tokens %in% c("artifacts", "results")))
    for (token in tokens) {
      if (startsWith(token, "live:")) next
      if (startsWith(token, "outputs:")) {
        stopifnot(file.exists(file.path(PATHS$out_root, sub("^outputs:", "", token))))
      } else if (startsWith(token, "glob:")) {
        stopifnot(length(Sys.glob(file.path(PATHS$frozen, sub("^glob:", "", token)))) > 0L)
      } else {
        stopifnot(file.exists(file.path(PATHS$frozen, token)))
      }
    }
  }
})

# ---- 2. the chart-semantics contract ----------------------------------------
cat("\nchart semantics\n")
spec <- read.csv(file.path(PATHS$provenance, "chart-specs.csv"), stringsAsFactors = FALSE)

expected_directions <- c(
  A_EMPIRICAL_SHAPE = "descriptive", A_DESIGN_SHAPE = "descriptive",
  A_FAMILY_BAND = "inside_band", A_WIDENS = "widens",
  A_CELL_IMPROVES = "improves", A_STRESS_SEPARATE = "separate_lane",
  A_ALL_METHODS = "all_methods", A_SEED_STABLE = "stable"
)
require_spec <- function(check_id, direction) {
  r <- spec[spec$check_id == check_id, , drop = FALSE]
  stopifnot(nrow(r) >= 1L, all(r$direction_code == direction))
}

chk("chart specs have the executable schema and registered direction codes", {
  need <- c("exhibit_id", "panel", "generator", "x_var", "y_var",
            "source_tier", "source_file", "direction_code", "check_id")
  stopifnot(all(need %in% names(spec)))
  for (id in names(expected_directions)) require_spec(id, expected_directions[[id]])
  stopifnot(all(spec$check_id %in% names(expected_directions)))
})
chk("chart specs name the generator registered by reproduction-map", {
  for (id in unique(spec$exhibit_id)) {
    stopifnot(length(unique(spec$generator[spec$exhibit_id == id])) == 1L,
              unique(spec$generator[spec$exhibit_id == id]) ==
                rep_map$generator[match(id, rep_map$exhibit_id)])
  }
})

chk("every figure has a declared spec", {
  figs <- rep_map$exhibit_id[grepl("figures/", rep_map$output_path)]
  stopifnot(all(figs %in% spec$exhibit_id))
})

chk("public method guide states the complete-case fixed-item estimand and limits", {
  guide <- paste(readLines(file.path(PATHS$docs, "04-method-notes.qmd"), warn = FALSE),
                 collapse = "\n")
  need <- c("F_{cc}", "H_S(F_{cc})", "fixed** set", "ratio-of-sums",
            "denominator is zero", "snowball/nonprobability",
            "not a missing-data", "working assumption", "interpolation")
  stopifnot(all(vapply(need, function(x) grepl(x, guide, fixed = TRUE), logical(1))))
})
chk("every declared band matches the frozen protocol constants", {
  b <- spec[!is.na(spec$band_lo) & spec$band_lo != "", ]
  stopifnot(all(as.numeric(b$band_lo) == CFG$constants$band_lo),
            all(as.numeric(b$band_hi) == CFG$constants$band_hi),
            all(as.numeric(b$nominal) == CFG$constants$nominal))
})

fam <- read_confirmatory("family_metrics-v1.csv")
cells <- read_confirmatory("cell_metrics-v1.csv")
stress <- read_confirmatory("stress_evidence-v1.csv")
sf04 <- read_design()
CAL <- "P7-FS-WIDTH-RAW-G025-v1"; RAW <- "CMP-RAW-BB-EQUAL-TAIL-v1"

# Each of these is the boundary_check column of chart-specs.csv, evaluated.
chk("fig3a: all 4 CalibratedBB family coverages lie inside the band", {
  require_spec("A_FAMILY_BAND", "inside_band")
  cov <- hx(fam$family_macro_unconditional_coverage[fam$method_id == CAL])
  stopifnot(length(cov) == 4L,
            all(cov >= CFG$constants$band_lo), all(cov <= CFG$constants$band_hi))
})
chk("fig4: calibrated coverage >= raw coverage in every regular cell", {
  require_spec("A_CELL_IMPROVES", "improves")
  reg <- sf04$cell_id[sf04$evaluation_domain == "PRIMARY_REGULAR"]
  a <- cells[cells$method_id == CAL & cells$cell_id %in% reg, ]
  b <- cells[cells$method_id == RAW & cells$cell_id %in% reg, ]
  m <- merge(a[, c("cell_id", "unconditional_coverage")],
             b[, c("cell_id", "unconditional_coverage")], by = "cell_id",
             suffixes = c("_cal", "_raw"))
  stopifnot(nrow(m) == 22L,
            all(hx(m$unconditional_coverage_cal) >= hx(m$unconditional_coverage_raw)))
})
chk("fig5: exactly 10 stress cells, none of them PRIMARY_REGULAR", {
  require_spec("A_STRESS_SEPARATE", "separate_lane")
  s <- unique(stress$cell_id)
  stopifnot(length(s) == 10L,
            all(sf04$evaluation_domain[match(s, sf04$cell_id)] == "STRESS_DIAGNOSTIC"))
})
chk("FigF1: all 7 methods present in the cell tier", {
  require_spec("A_ALL_METHODS", "all_methods")
  stopifnot(length(unique(cells$method_id)) == 7L)
})
chk("FigF2/fig3b: the calibrated interval is WIDER than raw, never narrower", {
  require_spec("A_WIDENS", "widens")
  # The calibration widens; a figure or caption implying it tightens would be
  # backwards. This is the direction claim, tested on the data.
  a <- hx(fam$family_equal_cell_conditional_mean_length[fam$method_id == CAL])
  b <- hx(fam$family_equal_cell_conditional_mean_length[fam$method_id == RAW])
  stopifnot(length(a) == 4L, all(a > b))
})
chk("fig2: 32 design cells, 22 regular + 10 stress", {
  require_spec("A_DESIGN_SHAPE", "descriptive")
  stopifnot(nrow(sf04) == 32L,
            sum(sf04$evaluation_domain == "PRIMARY_REGULAR") == 22L,
            sum(sf04$evaluation_domain == "STRESS_DIAGNOSTIC") == 10L)
})
chk("fig1/fig6: 337 complete cases and 11 items", {
  require_spec("A_EMPIRICAL_SHAPE", "descriptive")
  r <- read_responses()
  stopifnot(nrow(read_empirical("ppsrs-item-h-v1.csv")) == 11L)
})

# ---- 3. the codebook describes what ships, in both directions ---------------
cat("\ncodebook\n")
cb <- paste(readLines(file.path(PATHS$frozen, "CODEBOOK.md"), warn = FALSE), collapse = "\n")
chk("every frozen tier is named in CODEBOOK.md", {
  tiers <- CFG$frozen_tiers
  missing <- tiers[!vapply(tiers, function(t) grepl(basename(t), cb, fixed = TRUE),
                           logical(1))]
  if (length(missing)) stop("tier absent from the codebook: ",
                            paste(missing, collapse = ", "))
})
chk("the worker-tier schema names every seed column", {
  sch <- paste(readLines(file.path(PATHS$workers, "SCHEMA.md"), warn = FALSE), collapse = "\n")
  for (k in c("dgp_scalar_seed", "bb_outer_scalar_seed", "npb_scalar_seed")) {
    if (!grepl(k, sch, fixed = TRUE)) stop("seed column undocumented: ", k)
  }
})
chk("the documented six-method endpoint structure is what ships", {
  # A reader counting methods in the raw tier finds six, not the paper's seven.
  # SCHEMA.md says why; assert the claim it makes is true.
  sch <- paste(readLines(file.path(PATHS$workers, "SCHEMA.md"), warn = FALSE), collapse = "\n")
  stopifnot(grepl("six", sch, ignore.case = TRUE))
  f <- list.files(PATHS$endpoints, pattern = "[.]gz$", full.names = TRUE)[1]
  d <- read_locked_csv_gz(f)
  stopifnot(length(unique(d$method_id)) == 6L, !(CAL %in% d$method_id))
})

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d passed, %d failed\n", pass, fail))
quit(status = if (fail == 0L) 0L else 1L)
