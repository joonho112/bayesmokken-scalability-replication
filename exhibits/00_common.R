# ============================================================================
# exhibits/00_common.R -- shared infrastructure for the exhibit layer.
#
# Ported from the manuscript's figures-src suite. Two things changed and
# nothing else: the six upstream artifact roots became one frozen snapshot
# (data-frozen/, reached through common/R/paths.R), and reads go through
# common/R/io.R so every tier asserts its shape on load. No statistic is
# recomputed and no display decision is revised -- every headline number is
# still asserted against key_numbers.csv before a file is written.
#
# Run the whole layer with:
#     Rscript exhibits/00_build_all.R
#
# House style (unchanged from the published build): Helvetica, base size 8.3,
# Okabe-Ito palette, patchwork (a)(b) tags, quartz PDF + ragg PNG at 500 dpi,
# 165 mm full text width (APA letter, 1-in margins), no in-figure titles --
# captions do that.
#
# Scientific-claim contract (unchanged):
#   * coverage panels always show the frozen equivalence band [.925, .975]
#     and the nominal .95 line;
#   * undefined intervals count as unconditional misses -- figures never
#     silently condition on definedness (conditional lengths are labeled);
#   * stress cells are displayed separately from primary regular cells;
#   * the 0.30 reference in the SRS panels is descriptive only.
# ============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

# ---- the frozen snapshot ---------------------------------------------------
# paths.R resolves the package root from a .replication-root marker and is the
# only file that knows a location; io.R supplies the typed readers and the
# assertion vocabulary. Between them they replace the six absolute artifact
# roots the manuscript build used.
# Locate this file, then hand off to paths.R. Same three entry styles paths.R
# handles, and the same `~+~` decode: R encodes spaces in --file= that way, so
# any clone under a path containing a space needs it.
.this_file <- local({
  for (i in rev(seq_len(sys.nframe()))) {
    of <- tryCatch(get("ofile", envir = sys.frames()[[i]], inherits = FALSE),
                   error = function(e) NULL)
    if (is.character(of) && length(of) == 1L && nzchar(of)) {
      return(normalizePath(of, mustWork = FALSE))
    }
  }
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) {
    return(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]), fixed = TRUE),
                         mustWork = FALSE))
  }
  file.path(getwd(), "00_common.R")
})
source(file.path(dirname(dirname(.this_file)), "common", "R", "paths.R"))
source(file.path(PATHS$root, "common", "R", "io.R"))

FIG_MAIN <- PATHS$out_fig
FIG_OSM <- FIG_MAIN          # the arXiv build merged main and supplement
FLOAT_DIR <- PATHS$out_float
dir.create(FIG_MAIN, showWarnings = FALSE, recursive = TRUE)
dir.create(FLOAT_DIR, showWarnings = FALSE, recursive = TRUE)

# `hx()` and `read_locked_csv()` are defined in common/R/io.R.

# ---- key-number registry ---------------------------------------------------
KEY_PATH <- file.path(PATHS$out_root, "key_numbers.csv")
if (file.exists(KEY_PATH)) {
  key_numbers <- read_csv(KEY_PATH, show_col_types = FALSE)
  kn <- function(k) {
    v <- key_numbers$value[key_numbers$key == k]
    stopifnot(length(v) == 1L)
    suppressWarnings(as.numeric(v))
  }
} else {
  kn <- function(k) stop("outputs/key_numbers.csv missing -- run exhibits/01_build_key_numbers.R")
}
# `assert()` and `assert_close()` are defined in common/R/io.R.

# ---- frozen evaluation constants (from the locked protocol) ----------------
NOMINAL <- 0.95
BAND_LO <- 0.925      # frozen family-coverage equivalence band
BAND_HI <- 0.975
GAMMA <- 0.25         # frozen width-calibration constant
H_REF <- 0.30         # conventional descriptive reference for PPSRS panels

# ---- method registry: IDs, labels, colors, order ---------------------------
# Colors: Okabe-Ito. The proposed interval is the hero (blue); the screened
# delta-method Wald variant is vermillion; remaining comparators recede.
# "Screened" = strict-regularity-screened variant (Appendix C): ties and
# degenerate transforms yield typed refusals, counted as misses. The labels
# carry the qualifier so no display implies a field-standard implementation.
# `slug` is the STABLE ledger-key fragment (cov_<slug>_*, regcell_undefined_
# <slug>): it must never change when display labels are reworded, or every
# downstream kn() lookup breaks.
METHODS <- tibble::tribble(
  ~method_id,                        ~label,                    ~short,      ~slug,           ~color,
  "P7-FS-WIDTH-RAW-G025-v1",         "Calibrated BB (proposed)", "Calibrated BB", "CalibratedBB", "#0072B2",
  "CMP-RAW-BB-EQUAL-TAIL-v1",        "Raw equal-tail BB",        "Raw BB",        "RawBB",        "#56B4E9",
  "CMP-BASIC-BB-v1",                 "Basic BB",                 "Basic BB",      "BasicBB",      "#E69F00",
  "CMP-ANALYTIC-STUDENTIZED-BB-v1",  "Screened studentized BB",  "Scr. studentized BB", "StudentizedBB", "#CC79A7",
  "CMP-BCA-BB-v1",                   "Screened BCa BB",          "Scr. BCa BB",   "BCaBB",        "#661100",
  "CMP-NPB-PERCENTILE-v1",           "NPB percentile",           "NPB percentile", "NPBpercentile", "#009E73",
  "CMP-DELTA-IF-WALD-v1",            "Screened delta Wald",      "Scr. delta Wald", "DeltaWald",  "#D55E00"
)
METHODS$label <- factor(METHODS$label, levels = METHODS$label)
PAL_METHOD <- setNames(METHODS$color, as.character(METHODS$label))

method_label <- function(id) {
  out <- METHODS$label[match(id, METHODS$method_id)]
  assert(!anyNA(out), paste("unknown method_id:", paste(id[is.na(out)], collapse = ", ")))
  out
}

# ---- family registry -------------------------------------------------------
FAMILIES <- tibble::tribble(
  ~family_id,     ~label,                                   ~short,
  "DGP-LMCI-v1",  "LMCI: latent monotone",                  "LMCI",
  "DGP-HMTC-v1",  "HMTC: heterogeneous margins",            "HMTC",
  "DGP-AQNE-v1",  "AQNE: nonexchangeable items",            "AQNE",
  "DGP-CLDM-v1",  "CLDM: local dependence",                 "CLDM"
)
FAMILIES$short <- factor(FAMILIES$short, levels = FAMILIES$short)
family_short <- function(id) {
  out <- FAMILIES$short[match(id, FAMILIES$family_id)]
  assert(!anyNA(out), "unknown family_id")
  out
}

# ---- ink & furniture -------------------------------------------------------
PAL <- list(
  ink = "#1A1A1A", ink2 = "#4D4D4D", ink3 = "#767676",
  grid = "grey90", band = "#EFF3F8", panel_line = "#D8DDE3",
  blue = "#0072B2", sky = "#56B4E9", green = "#009E73",
  orange = "#E69F00", vermillion = "#D55E00", purple = "#CC79A7",
  charcoal = "#2B2B2B", paper = "#FFFFFF",
  raw = "#56B4E9", calibrated = "#0072B2"
)

# ---- themes ----------------------------------------------------------------
BASE_SIZE <- 8.3
BASE_FAMILY <- "Helvetica"

theme_pa <- function(base_size = BASE_SIZE) {
  theme_minimal(base_size = base_size, base_family = BASE_FAMILY) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = PAL$grid, linewidth = 0.28),
      axis.title = element_text(size = base_size, color = PAL$ink),
      axis.text = element_text(size = base_size - 0.6, color = PAL$ink2),
      axis.ticks = element_blank(),
      strip.text = element_text(size = base_size + 0.2, face = "bold",
                                color = PAL$ink, hjust = 0,
                                margin = margin(b = 3)),
      legend.title = element_text(size = base_size, color = PAL$ink),
      legend.text = element_text(size = base_size - 0.6, color = PAL$ink2),
      legend.key.height = unit(3.2, "mm"),
      legend.key.width = unit(3.2, "mm"),
      plot.margin = margin(2, 5, 2, 2),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.tag = element_text(size = base_size + 1.2, face = "bold",
                              family = BASE_FAMILY)
    )
}

# void panel for schematic/annotation panels
theme_schematic <- function(base_size = BASE_SIZE) {
  theme_void(base_size = base_size, base_family = BASE_FAMILY) +
    theme(
      strip.text = element_text(size = base_size + 0.2, face = "bold",
                                color = PAL$ink, hjust = 0,
                                margin = margin(b = 3)),
      legend.title = element_text(size = base_size, color = PAL$ink),
      legend.text = element_text(size = base_size - 0.6, color = PAL$ink2),
      plot.margin = margin(2, 2, 2, 2),
      plot.title = element_blank(),
      plot.subtitle = element_blank(),
      plot.tag = element_text(size = base_size + 1.2, face = "bold",
                              family = BASE_FAMILY)
    )
}

# ---- output devices --------------------------------------------------------
dev_quartz_pdf <- function(filename, width, height, ...) {
  grDevices::quartz(file = filename, type = "pdf",
                    width = width, height = height, ...)
}
save_fig <- function(plot, name, width_mm, height_mm, dir = FIG_MAIN) {
  w <- width_mm / 25.4
  h <- height_mm / 25.4
  ggsave(file.path(dir, paste0(name, ".pdf")), plot, width = w, height = h,
         device = dev_quartz_pdf)
  ggsave(file.path(dir, paste0(name, ".png")), plot, width = w, height = h,
         dpi = 500, device = ragg::agg_png, bg = "white")
  message("wrote ", name, " (", width_mm, " x ", height_mm, " mm) -> ", dir)
}

# APA letter manuscript: 8.5 in - 2 x 1 in margins = 6.5 in = 165.1 mm
MM_FULL <- 165
MM_MID <- 130
MM_SINGLE <- 85

# ---- canonical locked tables (loaded once) ---------------------------------
family_metrics <- read_confirmatory("family_metrics-v1.csv") |>
  mutate(
    coverage = hx(family_macro_unconditional_coverage),
    mcse = hx(family_macro_coverage_mcse),
    mean_length = hx(family_equal_cell_conditional_mean_length),
    method = method_label(method_id),
    family = family_short(family_id)
  )

cell_metrics <- read_confirmatory("cell_metrics-v1.csv") |>
  mutate(
    coverage = hx(unconditional_coverage),
    mean_length = hx(conditional_mean_length),
    method = method_label(method_id),
    family = family_short(family_id),
    scheduled_n = as.integer(scheduled_n),
    covered_n = as.integer(covered_n),
    defined_n = as.integer(defined_n),
    total_undefined_n = as.integer(total_undefined_n)
  )

sf04 <- read_design() |>
  mutate(
    n = as.integer(n), j = as.integer(j),
    target_h = hx(target_h), truth_h = hx(truth_h),
    family = family_short(family_id)
  )

# attach design coordinates to cells
cell_metrics <- cell_metrics |>
  left_join(sf04 |> select(cell_id, n, j, target_h), by = "cell_id")
assert(!anyNA(cell_metrics$n), "cell design join lost rows")

efficiency_metrics <- read_confirmatory("efficiency_metrics-v1.csv")
eligibility <- read_confirmatory("same_gate_eligibility-v1.csv")
stress_evidence <- read_confirmatory("stress_evidence-v1.csv") |>
  mutate(
    coverage = hx(unconditional_coverage),
    mean_length = hx(conditional_mean_length),
    method = method_label(method_id),
    family = family_short(family_id),
    scheduled_n = as.integer(scheduled_n),
    defined_n = as.integer(defined_n),
    total_undefined_n = as.integer(total_undefined_n)
  ) |>
  left_join(sf04 |> select(cell_id, n, j, target_h), by = "cell_id")

# ---- structural sanity (design integrity, not statistics) ------------------
assert(nrow(family_metrics) == 28L, "family_metrics changed (expect 7 x 4)")
assert(nrow(cell_metrics) == 224L, "cell_metrics changed (expect 7 x 32)")
assert(nrow(sf04) == 32L, "SF04 truth lock changed (expect 32 cells)")
assert(sum(sf04$evaluation_domain == "PRIMARY_REGULAR") == 22L,
       "expected 22 primary regular cells")
assert(sum(sf04$evaluation_domain == "STRESS_DIAGNOSTIC") == 10L,
       "expected 10 stress cells")
assert(nrow(stress_evidence) == 70L, "stress_evidence changed (expect 7 x 10)")

# ---- PPSRS locked artifacts ------------------------------------------------
ppsrs_interval <- read_empirical("ppsrs-calibrated-interval-v1.csv")
# Downstream scripts take ppsrs_interval[1, ]; that positional read is safe
# only while the artifact holds exactly this one primary-method row. Assert
# the key and cardinality here so an appended row fails loudly, not silently.
assert(nrow(ppsrs_interval) == 1L &&
         ppsrs_interval$method_id[1] == "P7-FS-WIDTH-RAW-G025-v1",
       "ppsrs interval artifact must hold exactly the one locked method row")
ppsrs_summary <- read_empirical("ppsrs-classical-h-summary-v1.csv")
ppsrs_items <- read_empirical("ppsrs-item-h-v1.csv")
ppsrs_pairs <- read_empirical("ppsrs-pair-h-v1.csv")
ppsrs_draws_path <- file.path(PATHS$empirical, "ppsrs-bb-scale-h-draws-v1.rds")
ppsrs_seed_sens <- read_empirical("ppsrs-seed-sensitivity-v1.csv")
ppsrs_draw_sens <- read_empirical("ppsrs-draw-count-sensitivity-v1.csv")

assert(nrow(ppsrs_items) == 11L, "PPSRS item table changed (expect 11 items)")
assert(nrow(ppsrs_pairs) == 55L, "PPSRS pair table changed (expect 55 pairs)")

# ---- formatting helpers ----------------------------------------------------
fmt_pct1 <- label_percent(accuracy = 0.1)
fmt_pct2 <- label_percent(accuracy = 0.01)
fmt_num3 <- label_number(accuracy = 0.001)
# APA style: bounded statistics print with no leading zero
fmt_h <- function(x, digits = 3) sub("^(-?)0\\.", "\\1.", formatC(x, format = "f", digits = digits))
