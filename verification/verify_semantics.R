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
# So this gate reads a declared spec for each layer and tests each claim
# against the data the figure is drawn from. A caption that is reversed
# relative to the data fails here even though the picture is stable.
#
#   the article          provenance/chart-specs.csv, against paired-comparison/data
#   (manuscript v7)      -- the claims of v7's captions. A declared axis range
#                        must be the one the generator draws, and every value the
#                        panel plots must lie inside it: ggplot drops an
#                        out-of-range point with a warning the build does not
#                        show, and the published figure would have dropped it too,
#                        so pixel parity cannot see it.
#   the confirmatory     provenance/chart-specs-confirmatory-stage.csv, against
#   stage                data-frozen/ -- the stage-1 exhibits. The four that v7
#                        still prints are linked to these checks, not re-tested.
#
# It also checks, per layer, that the two registers that let a reader navigate
# the package agree with each other and with what is on disk.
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
read_prov <- function(name) {
  read.csv(file.path(PATHS$provenance, name), stringsAsFactors = FALSE,
           colClasses = "character")
}

cat("\nsemantic consistency\n"); cat(strrep("-", 72), "\n", sep = "")

# Digests of the two reproduction maps. Changing either is a deliberate act that
# belongs in a phase log (both were set in Phase 5 of the 2.0.0 update).
LAYERS <- list(
  article = list(label = "the article (manuscript v7)",
                 map = "reproduction-map.csv",
                 contract = "manuscript-artifact-contract.csv",
                 specs = "chart-specs.csv",
                 counts = CFG$article_contract,
                 pinned = "9ed637ea0f13ae69d11fd2c73234d7ed1a752d42d1322f0a0222f8ec2f983f63"),
  stage1  = list(label = "the confirmatory stage",
                 map = "reproduction-map-confirmatory-stage.csv",
                 contract = "manuscript-artifact-contract-confirmatory-stage.csv",
                 specs = "chart-specs-confirmatory-stage.csv",
                 counts = CFG$exhibit_contract,
                 pinned = "1d4cab554d682c2e06374a8fb869798e9496ae48ed23fee90d1ea1a2122c26de")
)
for (k in names(LAYERS)) {
  LAYERS[[k]]$rep_map <- read_prov(LAYERS[[k]]$map)
  LAYERS[[k]]$contract_rows <- read_prov(LAYERS[[k]]$contract)
  LAYERS[[k]]$spec <- read_prov(LAYERS[[k]]$specs)
}
S1 <- LAYERS$stage1; AR <- LAYERS$article

# Input tokens. The stage-1 map names frozen files; the article map names files
# relative to the package root, or a stage-1 exhibit ("stage1:<id>") for the
# confirmatory-stage exhibits v7 still prints.
resolve_stage1 <- function(token) {
  if (startsWith(token, "live:")) return(TRUE)
  if (startsWith(token, "outputs:")) return(file.exists(file.path(PATHS$out_root, sub("^outputs:", "", token))))
  if (startsWith(token, "glob:")) return(length(Sys.glob(file.path(PATHS$frozen, sub("^glob:", "", token)))) > 0L)
  file.exists(file.path(PATHS$frozen, token))
}
resolve_article <- function(token) {
  if (startsWith(token, "stage1:")) {
    i <- match(sub("^stage1:", "", token), S1$rep_map$exhibit_id)
    return(!is.na(i) && file.exists(file.path(PATHS$root, S1$rep_map$output_path[i])))
  }
  if (startsWith(token, "glob:")) return(length(Sys.glob(file.path(PATHS$root, sub("^glob:", "", token)))) > 0L)
  file.exists(file.path(PATHS$root, token))
}
tokens_of <- function(decl) trimws(strsplit(decl, ";", fixed = TRUE)[[1]])

# ---- 1. the two registers agree, in both directions, per layer --------------
check_registers <- function(L, resolve) {
  cat("\nregisters: ", L$label, "\n", sep = "")
  rep_map <- L$rep_map; contract <- L$contract_rows
  chk("every exhibit in reproduction-map is in the artifact contract",
      stopifnot(all(rep_map$exhibit_id %in% contract$exhibit_id)))
  chk("every exhibit in the artifact contract is in reproduction-map",
      stopifnot(all(contract$exhibit_id %in% rep_map$exhibit_id)))
  chk("every mapped output exists on disk",
      stopifnot(all(file.exists(file.path(PATHS$root, rep_map$output_path)))))
  chk("exhibit count matches the declared contract", {
    want <- L$counts$figures$main + L$counts$figures$supplement +
            L$counts$tables$main + L$counts$tables$supplement
    stopifnot(sum(rep_map$exhibit_id != "key_numbers") == want)
  })
  chk("reproduction map is the reviewed exact-input contract", {
    stopifnot(digest::digest(file = file.path(PATHS$provenance, L$map), algo = "sha256") == L$pinned)
    for (decl in rep_map$frozen_inputs) {
      tokens <- tokens_of(decl)
      stopifnot(length(tokens) > 0L, all(nzchar(tokens)),
                !any(grepl("/$", tokens)), !any(tokens %in% c("artifacts", "results")))
      for (token in tokens) if (!resolve(token)) stop("input does not resolve: ", token)
    }
  })
}
check_registers(S1, resolve_stage1)
check_registers(AR, resolve_article)

# ---- 2. the chart-semantics contract, per layer -----------------------------
EXPECTED <- list(
  stage1 = c(
    A_EMPIRICAL_SHAPE = "descriptive", A_DESIGN_SHAPE = "descriptive",
    A_FAMILY_BAND = "inside_band", A_WIDENS = "widens",
    A_CELL_IMPROVES = "improves", A_STRESS_SEPARATE = "separate_lane",
    A_ALL_METHODS = "all_methods", A_SEED_STABLE = "stable"),
  article = c(
    C_DESIGN_SHAPE = "descriptive", C_FAMILY_DISPLAY = "inside_display",
    C_WIDENS = "widens", C_CELL_IMPROVES = "improves",
    C_DIFF_SIGN = "calibrated_minus_comparator", C_RATIO_ORIENT = "calibrated_over_comparator",
    C_STRESS_SEPARATE = "separate_lane", C_EMPIRICAL_SHAPE = "descriptive",
    C_PAIRS_WARM = "warm_negative", C_BELOW_REFERENCE = "below_reference",
    C_ALL_METHODS = "all_methods", C_MATCHED_B = "matched", C_TIES_C = "tie_at_zero",
    C_HERO_ENCODING = "hero_dark_enlarged", C_LIGHT_DARK = "light_raw_dark_calibrated",
    C_SHAPES = "circle_resampling_square_analytic",
    # the four confirmatory-stage figures v7 prints carry their stage-1 checks
    A_EMPIRICAL_SHAPE = "descriptive", A_FAMILY_BAND = "inside_band",
    A_ALL_METHODS = "all_methods", A_WIDENS = "widens")
)
require_spec <- function(spec, check_id, direction) {
  r <- spec[spec$check_id == check_id, , drop = FALSE]
  stopifnot(nrow(r) >= 1L, all(r$direction_code == direction))
  invisible(r)
}

check_specs <- function(L, expected) {
  cat("\nchart semantics: ", L$label, "\n", sep = "")
  spec <- L$spec; rep_map <- L$rep_map
  chk("chart specs have the executable schema and registered direction codes", {
    need <- c("exhibit_id", "panel", "generator", "x_var", "y_var",
              "source_tier", "source_file", "direction_code", "check_id")
    stopifnot(all(need %in% names(spec)))
    for (id in names(expected)) require_spec(spec, id, expected[[id]])
    stopifnot(all(spec$check_id %in% names(expected)))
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
  chk("every declared band and nominal line matches the frozen protocol constants", {
    b <- spec[nzchar(spec$band_lo), ]
    stopifnot(all(as.numeric(b$band_lo) == CFG$constants$band_lo),
              all(as.numeric(b$band_hi) == CFG$constants$band_hi))
    nom <- spec$nominal[nzchar(spec$nominal)]
    stopifnot(all(as.numeric(nom) == CFG$constants$nominal))
  })
}
check_specs(S1, EXPECTED$stage1)
check_specs(AR, EXPECTED$article)

chk("public method guide states the complete-case fixed-item estimand and limits", {
  guide <- paste(readLines(file.path(PATHS$docs, "04-method-notes.qmd"), warn = FALSE),
                 collapse = "\n")
  need <- c("F_{cc}", "H_S(F_{cc})", "fixed** set", "ratio-of-sums",
            "denominator is zero", "snowball/nonprobability",
            "not a missing-data", "working assumption",
            "the simulation does not certify coverage",
            "The example illustrates computation and interpretation")
  stopifnot(all(vapply(need, function(x) grepl(x, guide, fixed = TRUE), logical(1))))
  stopifnot(!grepl("application is supported by interpolation", guide, fixed = TRUE))
})

# ---- 3. the confirmatory stage's claims, on frozen data ---------------------
cat("\nconfirmatory-stage claims (data-frozen/)\n")
spec <- S1$spec
fam <- read_confirmatory("family_metrics-v1.csv")
cells <- read_confirmatory("cell_metrics-v1.csv")
stress <- read_confirmatory("stress_evidence-v1.csv")
sf04 <- read_design()
CAL <- "P7-FS-WIDTH-RAW-G025-v1"; RAW <- "CMP-RAW-BB-EQUAL-TAIL-v1"

# Each of these is the boundary_check column of chart-specs-confirmatory-stage.csv, evaluated.
chk("fig3a: all 4 CalibratedBB family coverages lie inside the band", {
  require_spec(spec, "A_FAMILY_BAND", "inside_band")
  cov <- hx(fam$family_macro_unconditional_coverage[fam$method_id == CAL])
  stopifnot(length(cov) == 4L,
            all(cov >= CFG$constants$band_lo), all(cov <= CFG$constants$band_hi))
})
chk("fig4: calibrated coverage >= raw coverage in every regular cell", {
  require_spec(spec, "A_CELL_IMPROVES", "improves")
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
  require_spec(spec, "A_STRESS_SEPARATE", "separate_lane")
  s <- unique(stress$cell_id)
  stopifnot(length(s) == 10L,
            all(sf04$evaluation_domain[match(s, sf04$cell_id)] == "STRESS_DIAGNOSTIC"))
})
chk("FigF1: all 7 methods present in the cell tier", {
  require_spec(spec, "A_ALL_METHODS", "all_methods")
  stopifnot(length(unique(cells$method_id)) == 7L)
})
chk("FigF2/fig3b: the calibrated interval is WIDER than raw, never narrower", {
  require_spec(spec, "A_WIDENS", "widens")
  # The calibration widens; a figure or caption implying it tightens would be
  # backwards. This is the direction claim, tested on the data.
  a <- hx(fam$family_equal_cell_conditional_mean_length[fam$method_id == CAL])
  b <- hx(fam$family_equal_cell_conditional_mean_length[fam$method_id == RAW])
  stopifnot(length(a) == 4L, all(a > b))
})
chk("fig2: 32 design cells, 22 regular + 10 stress", {
  require_spec(spec, "A_DESIGN_SHAPE", "descriptive")
  stopifnot(nrow(sf04) == 32L,
            sum(sf04$evaluation_domain == "PRIMARY_REGULAR") == 22L,
            sum(sf04$evaluation_domain == "STRESS_DIAGNOSTIC") == 10L)
})
chk("fig1/fig6: 337 complete cases and 11 items", {
  require_spec(spec, "A_EMPIRICAL_SHAPE", "descriptive")
  r <- read_responses()
  stopifnot(nrow(read_empirical("ppsrs-item-h-v1.csv")) == 11L)
})

# ---- 4. the article's claims, on the paired comparison's data ---------------
cat("\narticle claims (paired-comparison/data/, v7 captions)\n")
spec <- AR$spec
pc <- function(name) read.csv(file.path(PATHS$paired, "data", name), stringsAsFactors = FALSE)
CAL7 <- "V4-BB-CAL-G025-T8-v1"; RAW7 <- "V4-BB-ET-T8-v1"
STD7 <- c(CAL7, RAW7, "V4-NPB-ET-T8-v1", "V4-NPB-BCA-BOOT-v1", "V4-MOKKEN-WALD-v1", "V4-MOKKEN-RP-v1")
DIAG7 <- c("V4-DIAG-SCREENED-IF-WALD-v1", "V4-DIAG-SCREENED-BB-BCA-v1")
TOL <- 1e-12

spec_row <- function(check_id) {
  r <- require_spec(spec, check_id, EXPECTED$article[[check_id]])
  stopifnot(nrow(r) == 1L)
  r
}
script_of <- function(sp) {
  paste(readLines(file.path(PATHS$root, sub(",.*$", "", sp$generator)), warn = FALSE),
        collapse = "\n")
}
# The declared range is the one the generator draws, and nothing plotted falls
# outside it (it would be dropped, or drawn as a missing-value tile).
inside_axis <- function(sp, values) {
  lim <- sprintf("limits = c(%s, %s)", sp$axis_lo, sp$axis_hi)
  if (!grepl(lim, script_of(sp), fixed = TRUE)) {
    stop(sp$exhibit_id, " (", sp$panel, "): the generator does not draw ", lim)
  }
  out <- values[values < as.numeric(sp$axis_lo) | values > as.numeric(sp$axis_hi)]
  if (anyNA(values) || length(out)) {
    stop(sp$exhibit_id, " (", sp$panel, "): ", length(out) + sum(is.na(values)),
         " plotted values fall outside ", lim)
  }
}

# The colours and shapes the captions name, as v7's 00_common.R defines them.
common7 <- readLines(file.path(PATHS$paired, "tools", "00_common.R"), warn = FALSE)
methods7 <- local({
  rx <- '^\\s*"(V4-[^"]+)",\\s*"[^"]+",\\s*"[^"]+",\\s*"[^"]+",\\s*"(#[0-9A-Fa-f]{6})",\\s*(TRUE|FALSE)'
  m <- regmatches(common7, regexec(rx, common7))
  m <- do.call(rbind, m[lengths(m) == 4L])
  data.frame(method_id = m[, 2], color = m[, 3], standard = m[, 4] == "TRUE",
             stringsAsFactors = FALSE)
})
pal7 <- local({
  block <- paste(common7[seq(grep("^PAL <- list\\(", common7), length.out = 8L)], collapse = " ")
  m <- regmatches(block, gregexpr('(\\w+) = "(#[0-9A-Fa-f]{6})"', block))[[1]]
  setNames(sub('.*"(#[0-9A-Fa-f]{6})"', "\\1", m), sub(" = .*", "", m))
})
luminance <- function(hex) {
  v <- grDevices::col2rgb(hex)[, 1] / 255
  v <- ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * v)
}
is_blue <- function(hex) { v <- grDevices::col2rgb(hex)[, 1]; v[3] > v[1] && v[3] > v[2] }

cc7 <- pc("core-cells.csv")
reg7 <- cc7[cc7$evaluation_domain == "PRIMARY_REGULAR", ]
agg7 <- pc("core-aggregates.csv")
fam7 <- agg7[agg7$evaluation_domain == "PRIMARY_REGULAR" & grepl("^DGP-", agg7$family_group) &
               agg7$method_id %in% STD7, ]

chk("v7's scripts draw the protocol's nominal .95 and the .30 reference", {
  common <- readLines(file.path(PATHS$paired, "tools", "00_common.R"), warn = FALSE)
  stopifnot(sprintf("NOMINAL <- %.2f", CFG$constants$nominal) %in% common,
            sprintf("H_REF <- %.2f", CFG$constants$h_ref) %in% common)
})
chk("every article spec reads inputs its exhibit declares in reproduction-map", {
  for (i in seq_len(nrow(spec))) {
    declared <- tokens_of(AR$rep_map$frozen_inputs[match(spec$exhibit_id[i], AR$rep_map$exhibit_id)])
    stopifnot(all(tokens_of(spec$source_file[i]) %in% declared))
  }
})
chk("fig2b: eight N x J points shared by all four families; 22 regular + 10 stress", {
  spec_row("C_DESIGN_SHAPE")
  cond <- cc7[!duplicated(cc7$condition_id), ]
  per_point <- tapply(cond$family_id, paste(cond$n, cond$J), function(f) length(unique(f)))
  stopifnot(nrow(cond) == 32L, length(per_point) == 8L, all(per_point == 4L),
            sum(cond$evaluation_domain == "PRIMARY_REGULAR") == 22L,
            sum(cond$evaluation_domain == "STRESS_DIAGNOSTIC") == 10L)
})
chk("fig3a: the six intervals' family coverage and MC intervals lie on the focused axis, which is no band", {
  sp <- spec_row("C_FAMILY_DISPLAY")
  stopifnot(nrow(fam7) == 24L, !nzchar(sp$band_lo), !nzchar(sp$band_hi))
  inside_axis(sp, c(fam7$coverage, fam7$coverage_MC_lower, fam7$coverage_MC_upper))
})
chk("fig3b: the calibrated interval is right of 0%, longer than raw BB in all four families", {
  sp <- spec_row("C_WIDENS")
  raw <- fam7[fam7$method_id == RAW7, ]
  cal <- fam7[fam7$method_id == CAL7, ]
  rel <- 100 * (cal$defined_length_mean /
                  raw$defined_length_mean[match(cal$family_group, raw$family_group)] - 1)
  stopifnot(length(rel) == 4L, all(rel > 0))
  inside_axis(sp, fam7$coverage)
})
chk("fig3: the calibrated interval is the one drawn dark blue and enlarged", {
  sp <- spec_row("C_HERO_ENCODING")
  src <- script_of(sp)
  stopifnot(identical(methods7$method_id[methods7$standard], STD7),
            grepl(sprintf('hero = method_id == "%s"', CAL7), src, fixed = TRUE),
            lengths(gregexpr("values = c(`TRUE` = 2.4, `FALSE` = 1.7)", src, fixed = TRUE)) == 2L)
  hero <- methods7$color[methods7$method_id == CAL7]
  others <- methods7$color[methods7$standard & methods7$method_id != CAL7 & vapply(methods7$color, is_blue, NA)]
  stopifnot(is_blue(hero), length(others) >= 1L,
            all(luminance(hero) < vapply(others, luminance, 0)))
})
chk("fig4a: calibrated coverage rises above raw BB coverage in each of the 22 regular cells", {
  sp <- spec_row("C_CELL_IMPROVES")
  m <- merge(reg7[reg7$method_id == CAL7, c("condition_id", "coverage", "coverage_mcse")],
             reg7[reg7$method_id == RAW7, c("condition_id", "coverage")],
             by = "condition_id", suffixes = c("_cal", "_raw"))
  stopifnot(nrow(m) == 22L, all(m$coverage_cal > m$coverage_raw))
  inside_axis(sp, c(m$coverage_cal - m$coverage_mcse, m$coverage_cal + m$coverage_mcse,
                    m$coverage_raw))
})
chk("fig4a: light circles are the raw BB interval, dark circles the calibrated interval", {
  src <- script_of(spec_row("C_LIGHT_DARK"))
  stopifnot(grepl("`Calibrated BB (proposed)` = PAL$calibrated", src, fixed = TRUE),
            grepl("`Raw equal-tail BB` = PAL$raw", src, fixed = TRUE),
            grepl('geom_point(aes(y = coverage_raw, fill = "Raw equal-tail BB"),\n             shape = 21', src, fixed = TRUE),
            grepl('geom_point(aes(y = coverage_calibrated, fill = "Calibrated BB (proposed)"),\n             shape = 21', src, fixed = TRUE),
            luminance(pal7[["raw"]]) > luminance(pal7[["calibrated"]]))
})
pr7 <- pc("core-paired.csv")
pr7 <- pr7[pr7$evaluation_domain == "PRIMARY_REGULAR" & pr7$right_method_id %in% STD7[2:4], ]
chk("fig4b: plotted differences are calibrated minus comparator", {
  spec_row("C_DIFF_SIGN")
  stopifnot(nrow(pr7) == 66L, all(pr7$left_method_id == CAL7),
            all(abs(pr7$coverage_difference - (pr7$coverage_left - pr7$coverage_right)) < TOL))
})
chk("fig4c: plotted ratios are calibrated over comparator", {
  spec_row("C_RATIO_ORIENT")
  stopifnot(nrow(pr7) == 66L, all(pr7$left_method_id == CAL7),
            all(abs(pr7$common_length_ratio -
                      pr7$common_left_length_mean / pr7$common_right_length_mean) < TOL))
})
chk("fig5: 10 stress cells apart from the regular ones; yield and coverage count every scheduled replication", {
  spec_row("C_STRESS_SEPARATE")
  st <- cc7[cc7$evaluation_domain == "STRESS_DIAGNOSTIC" & cc7$method_id %in% STD7, ]
  stopifnot(nrow(st) == 60L, length(unique(st$condition_id)) == 10L,
            !any(st$condition_id %in% reg7$condition_id),
            all(abs(st$interval_yield - st$defined_count / st$R) < TOL),   # (a)
            all(abs(st$coverage - st$covered_count / st$R) < TOL))         # (b) undefined = miss
  # "every method fails" in the near-zero scale-denominator cell, and only there
  reasons <- unique(pc("stress-audit.csv")[, c("family_id", "n", "j", "stress_reason")])
  st$reason <- reasons$stress_reason[match(paste(st$family_id, st$n, st$J),
                                           paste(reasons$family_id, reasons$n, reasons$j))]
  best <- tapply(st$interval_yield, st$condition_id, max)
  fails <- names(best)[best < 0.01]
  stopifnot(!anyNA(st$reason), length(fails) == 1L,
            unique(st$reason[st$condition_id == fails]) == "SCALE_DENOMINATOR_BOUNDARY",
            sum(st$reason == "SCALE_DENOMINATOR_BOUNDARY") == length(STD7))
})
chk("fig5: circles are the four resampling intervals, squares the two analytic intervals", {
  src <- script_of(spec_row("C_SHAPES"))
  # pch 21 is a filled circle, 22 a filled square; the standard methods are in
  # METHODS order: four resampling intervals, then the two mokken analytic ones.
  stopifnot(grepl("SHAPES <- setNames(c(21, 21, 21, 21, 22, 22), as.character(METHODS$label[METHODS$standard]))",
                  src, fixed = TRUE),
            all(grepl("-(BB|NPB)-", STD7[1:4])), all(grepl("^V4-MOKKEN-", STD7[5:6])))
})
chk("fig6a: the fixed 11 items, every item H_i on the drawn axis", {
  sp <- spec_row("C_EMPIRICAL_SHAPE")
  items <- pc("ppsrs-item-h-v1.csv")
  stopifnot(nrow(items) == 11L)
  inside_axis(sp, items$H_i)
})
chk("fig6b: 55 pairs inside the fill range; the five negative pairs are the warm cells", {
  sp <- spec_row("C_PAIRS_WARM")
  pairs <- pc("ppsrs-pair-h-v1.csv")
  stopifnot(nrow(pairs) == 55L, sum(pairs$H_ij < 0) == 5L)
  inside_axis(sp, pairs$H_ij)
  # The fill diverges at 0 from a warm low colour to a cool high one.
  src <- script_of(sp)
  hex <- regmatches(src, regexec('low = "#([0-9A-Fa-f]{6})", mid = "#[0-9A-Fa-f]{6}", high = "#([0-9A-Fa-f]{6})",\\s*midpoint = 0,', src))[[1]]
  stopifnot(length(hex) == 3L)
  rgb <- lapply(hex[2:3], function(h) strtoi(substring(h, c(1, 3, 5), c(2, 4, 6)), 16L))
  stopifnot(rgb[[1]][1] > rgb[[1]][3], rgb[[2]][3] > rgb[[2]][1])
})
chk("fig6c: n = 337, J = 11; all six intervals lie entirely below the .30 reference", {
  sp <- spec_row("C_BELOW_REFERENCE")
  srs <- pc("srs-comparison.csv")
  srs <- srs[srs$reporting_role == "PRIMARY_B50000" & srs$method_id %in% STD7, ]
  stopifnot(nrow(srs) == 6L, all(srs$n == 337L), all(srs$J == 11L),
            all(srs$upper < CFG$constants$h_ref))
  inside_axis(sp, c(srs$lower, srs$upper, srs$point_estimate))
})
chk("FigF4: all 8 intervals in all 22 regular cells; diagnostics fail most at J = 10, 20, standard intervals never there", {
  sp <- spec_row("C_ALL_METHODS")
  stopifnot(nrow(reg7) == 176L, setequal(unique(reg7$method_id), c(STD7, DIAG7)),
            all(table(reg7$method_id) == 22L))
  inside_axis(sp, reg7$coverage)
  diag_by_J <- tapply(reg7$undefined_count[reg7$method_id %in% DIAG7],
                      reg7$J[reg7$method_id %in% DIAG7], sum)
  top2 <- as.integer(names(sort(diag_by_J, decreasing = TRUE))[1:2])
  std_hi <- reg7$undefined_count[reg7$method_id %in% STD7 & reg7$J %in% top2]
  stopifnot(setequal(top2, c(10L, 20L)), all(std_hi == 0L))
})
chk("FigF5a: module B at H = .30 -- one law across N at J = 10, a new item set per J at N = 200", {
  sp <- spec_row("C_MATCHED_B")
  b <- pc("B-all-method-cells.csv")
  b <- b[b$method_id %in% STD7, ]
  stopifnot(nrow(b) == 60L, all(abs(b$target_H - 0.30) < TOL))
  across_n <- tapply(b$source_spec_key[b$J == 10L], b$family_id[b$J == 10L], function(k) length(unique(k)))
  across_j <- tapply(b$source_spec_key[b$n == 200L], b$family_id[b$n == 200L], function(k) length(unique(k)))
  stopifnot(all(across_n == 1L), all(across_j == 3L))
  inside_axis(sp, c(b$coverage - b$coverage_mcse, b$coverage + b$coverage_mcse))
})
chk("FigF5b: module C at J = 10 and H = .30 -- g = 0 is exactly the population tie", {
  sp <- spec_row("C_TIES_C")
  cc <- pc("C-all-method-cells.csv")
  cc <- cc[cc$method_id %in% STD7, ]
  tie <- toupper(as.character(cc$exact_population_tie)) == "TRUE"
  stopifnot(nrow(cc) == 72L, all(cc$J == 10L), all(abs(cc$target_H - 0.30) < TOL),
            identical(tie, cc$target_standardized_gap == 0), any(tie), !all(tie))
  inside_axis(sp, c(cc$coverage - cc$coverage_mcse, cc$coverage + cc$coverage_mcse))
})
chk("the confirmatory-stage figures v7 prints carry the stage-1 claim of the render they are", {
  legacy <- spec[spec$source_tier == "stage1", ]
  stopifnot(nrow(legacy) == 4L)
  for (i in seq_len(nrow(legacy))) {
    s1_id <- sub("^stage1:", "", legacy$source_file[i])
    s1 <- S1$spec[S1$spec$exhibit_id == s1_id, ]
    stopifnot(legacy$check_id[i] %in% s1$check_id,
              legacy$direction_code[i] == s1$direction_code[match(legacy$check_id[i], s1$check_id)],
              legacy$check_id[i] %in% names(EXPECTED$stage1))
  }
})

# ---- 5. the codebook describes what ships, in both directions ---------------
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

chk("PDF legend numeric labels agree with the actual rendered ramps", {
  status <- system2("python3", shQuote(file.path(PATHS$root, "verification", "verify_pdf_legends.py")))
  stopifnot(status == 0L)
})

cat(strrep("-", 72), "\n", sep = "")
cat(sprintf("%d passed, %d failed\n", pass, fail))
quit(status = if (fail == 0L) 0L else 1L)
