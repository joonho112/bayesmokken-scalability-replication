# ============================================================================
# 00_common.R --- shared figure infrastructure for the v5 manuscript.
#
# Every figure script sources this file. All inputs are the saved-result
# files bundled under data/ (copied byte-for-byte from the revision study and
# the historical SF04 / SRS artifacts; see notes/data-manifest-sha256.txt).
# No scientific statistic is recomputed here: scripts only project saved
# summaries onto the page, and headline numbers are asserted against the
# ledger tools/key_numbers_v5.csv before any file is written.
#
# House style (unchanged from v3): Helvetica, base size 8.3, Okabe-Ito
# palette, patchwork tags (a)(b), quartz PDF + ragg PNG, 165 mm text width,
# no in-figure titles (captions do that).
# ============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
HERE <- if (length(file_arg)) {
  dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", file_arg[1]), fixed = TRUE)))
} else {
  getwd()
}
ROOT <- normalizePath(file.path(HERE, ".."))
DATA <- file.path(ROOT, "data")
FIG_MAIN <- file.path(ROOT, "figures")
dir.create(FIG_MAIN, showWarnings = FALSE, recursive = TRUE)

read_data <- function(name) {
  p <- file.path(DATA, name)
  stopifnot(file.exists(p))
  d <- read.csv(p, stringsAsFactors = FALSE, check.names = FALSE,
                na.strings = c("NA", ""))
  d[, !duplicated(names(d)), drop = FALSE]
}

# Historical SF04 files store doubles as C99 hex floats; R parses them.
hx <- function(x) vapply(as.character(x), function(s) {
  v <- suppressWarnings(as.numeric(s))
  if (is.na(v) && !is.na(s) && nzchar(s)) stop("unparseable numeric: ", s)
  v
}, numeric(1), USE.NAMES = FALSE)

# ---- ledger ------------------------------------------------------------------
KEY_PATH <- file.path(HERE, "key_numbers_v5.csv")
if (file.exists(KEY_PATH)) {
  key_numbers <- read.csv(KEY_PATH, stringsAsFactors = FALSE)
  kn <- function(k) {
    v <- key_numbers$value[key_numbers$key == k]
    if (length(v) != 1L) stop("ledger key missing or duplicated: ", k)
    suppressWarnings(as.numeric(v))
  }
} else {
  kn <- function(k) stop("tools/key_numbers_v5.csv missing -- run build_key_numbers.py")
}
assert <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)
assert_close <- function(x, y, tol = 1e-9, msg = "value drifted from ledger") {
  assert(is.finite(x) && is.finite(y) && abs(x - y) <= tol, msg)
}

# ---- constants -----------------------------------------------------------------
NOMINAL <- 0.95
BAND_LO <- 0.925      # historical family-coverage equivalence band (SF04)
BAND_HI <- 0.975
GAMMA <- 0.25
H_REF <- 0.30

# ---- method registry (fresh paired comparison) -----------------------------------
# Six standard intervals plus two historically screened diagnostics. Colors are
# Okabe-Ito; the proposed interval is the hero. `slug` is the stable ledger-key
# fragment and must not change when display labels are reworded.
METHODS <- tibble::tribble(
  ~method_id,                      ~label,                        ~short,           ~slug,            ~color,    ~standard,
  "V4-BB-CAL-G025-T8-v1",          "Calibrated BB (proposed)",    "Calibrated BB",  "CalibratedBB",   "#0072B2", TRUE,
  "V4-BB-ET-T8-v1",                "Raw equal-tail BB",           "Raw BB",         "RawBB",          "#56B4E9", TRUE,
  "V4-NPB-ET-T8-v1",               "NPB percentile",              "NPB percentile", "NPBpercentile",  "#009E73", TRUE,
  "V4-NPB-BCA-BOOT-v1",            "NPB BCa",                     "NPB BCa",        "NPBBCa",         "#E69F00", TRUE,
  "V4-MOKKEN-WALD-v1",             "Wald (mokken)",               "Wald",           "Wald",           "#D55E00", TRUE,
  "V4-MOKKEN-RP-v1",               "Range-preserving (mokken)",   "RP",             "RP",             "#CC79A7", TRUE,
  "V4-DIAG-SCREENED-IF-WALD-v1",   "Screened IF Wald (diagn.)",   "Scr. IF Wald",   "ScrIFWald",      "#661100", FALSE,
  "V4-DIAG-SCREENED-BB-BCA-v1",    "Screened BB BCa (diagn.)",    "Scr. BB BCa",    "ScrBBBCa",       "#000000", FALSE
)
METHODS$label <- factor(METHODS$label, levels = METHODS$label)
PAL_METHOD <- setNames(METHODS$color, as.character(METHODS$label))
STANDARD_IDS <- METHODS$method_id[METHODS$standard]
method_label <- function(id) {
  out <- METHODS$label[match(id, METHODS$method_id)]
  assert(!anyNA(out), paste("unknown method_id:", paste(id[is.na(out)], collapse = ", ")))
  out
}

FAMILIES <- tibble::tribble(
  ~family_id,     ~short,
  "DGP-LMCI-v1",  "LMCI",
  "DGP-HMTC-v1",  "HMTC",
  "DGP-AQNE-v1",  "AQNE",
  "DGP-CLDM-v1",  "CLDM"
)
FAMILIES$short <- factor(FAMILIES$short, levels = FAMILIES$short)
family_short <- function(id) {
  out <- FAMILIES$short[match(id, FAMILIES$family_id)]
  assert(!anyNA(out), "unknown family_id")
  out
}

# ---- ink & furniture ---------------------------------------------------------------
PAL <- list(
  ink = "#1A1A1A", ink2 = "#4D4D4D", ink3 = "#767676",
  grid = "grey90", band = "#EFF3F8", panel_line = "#D8DDE3",
  blue = "#0072B2", sky = "#56B4E9", green = "#009E73",
  orange = "#E69F00", vermillion = "#D55E00", purple = "#CC79A7",
  charcoal = "#2B2B2B", paper = "#FFFFFF",
  raw = "#56B4E9", calibrated = "#0072B2"
)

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
         dpi = 300, device = ragg::agg_png, bg = "white")
  message("wrote ", name, " (", width_mm, " x ", height_mm, " mm) -> ", dir)
}

MM_FULL <- 165
MM_MID <- 130
MM_SINGLE <- 85

fmt_h <- function(x, digits = 3) sub("^(-?)0\\.", "\\1.", formatC(x, format = "f", digits = digits))

# ---- fresh paired comparison (module A) ----------------------------------------
num <- function(x) suppressWarnings(as.numeric(x))

core_cells <- read_data("core-cells.csv") |>
  mutate(
    n = as.integer(n), J = as.integer(J),
    target_H = num(target_H), truth_H = num(truth_H),
    coverage = num(coverage), coverage_mcse = num(coverage_mcse),
    interval_yield = num(interval_yield),
    conditional_coverage = num(conditional_coverage),
    defined_length_mean = num(defined_length_mean),
    R = as.integer(R), defined_count = as.integer(defined_count),
    covered_count = as.integer(covered_count),
    method = method_label(method_id),
    family = family_short(family_id),
    cell_lab = paste0(n, "·", J)
  )
assert(nrow(core_cells) == 256L, "core-cells changed (expect 32 x 8)")
assert(sum(core_cells$evaluation_domain == "PRIMARY_REGULAR") == 22L * 8L,
       "expected 22 regular cells x 8 methods")

core_agg <- read_data("core-aggregates.csv") |>
  mutate(
    coverage = num(coverage), coverage_mcse = num(coverage_mcse),
    coverage_MC_lower = num(coverage_MC_lower), coverage_MC_upper = num(coverage_MC_upper),
    interval_yield = num(interval_yield),
    defined_length_mean = num(defined_length_mean),
    method = method_label(method_id),
    family = ifelse(grepl("^DGP-", family_group),
                    as.character(family_short(ifelse(grepl("^DGP-", family_group), family_group, "DGP-LMCI-v1"))),
                    "Overall")
  )
assert(nrow(core_agg) == 80L, "core-aggregates changed (expect 80 rows)")

core_paired <- read_data("core-paired.csv") |>
  mutate(
    n = as.integer(n), J = as.integer(J),
    coverage_difference = num(coverage_difference),
    coverage_difference_mcse = num(coverage_difference_mcse),
    coverage_difference_MC_lower = num(coverage_difference_MC_lower),
    coverage_difference_MC_upper = num(coverage_difference_MC_upper),
    common_length_ratio = num(common_length_ratio),
    absolute_nominal_error_difference = num(absolute_nominal_error_difference),
    comparator = method_label(right_method_id),
    family = family_short(family_id),
    cell_lab = paste0(n, "·", J)
  )
assert(nrow(core_paired) == 160L, "core-paired changed (expect 32 x 5)")

core_paired_agg <- read_data("core-paired-aggregates.csv") |>
  mutate(
    coverage_difference = num(coverage_difference),
    coverage_difference_mcse = num(coverage_difference_mcse),
    coverage_difference_MC_lower = num(coverage_difference_MC_lower),
    coverage_difference_MC_upper = num(coverage_difference_MC_upper),
    common_length_ratio = num(common_length_ratio),
    comparator = method_label(right_method_id)
  )
assert(nrow(core_paired_agg) == 50L, "core-paired-aggregates changed (expect 50)")

# stress lane labels (historical registry, keyed by family x N x J)
stress_reasons <- read_data("stress-audit.csv") |>
  distinct(family_id, n, j, stress_reason) |>
  mutate(n = as.integer(n), J = as.integer(j), family = family_short(family_id)) |>
  select(family, n, J, stress_reason)
assert(nrow(stress_reasons) == 10L, "expected 10 stress cells")

# ---- cell ordering helper ----------------------------------------------------------
order_cells <- function(d) {
  lev <- d |>
    distinct(family, cell_lab, n, J) |>
    arrange(family, n, J) |>
    pull(cell_lab) |>
    unique()
  d$cell_lab <- factor(d$cell_lab, levels = lev)
  d
}
