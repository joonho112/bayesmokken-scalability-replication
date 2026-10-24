# Historical display style extracted from the original manuscript recipe.
# Source identities and changes: notes/pdf-legend-correction.json.
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

# ---- hex-float readers -----------------------------------------------------
# Locked CSVs store doubles as C99 hex floats ("0x1.b99...p-1") for exact
# round-tripping. R's as.numeric() parses them natively.
hx <- function(x) vapply(as.character(x), function(s) {
  v <- suppressWarnings(as.numeric(s))
  if (is.na(v) && !is.na(s) && nzchar(s)) stop("unparseable numeric: ", s)
  v
}, numeric(1), USE.NAMES = FALSE)

read_locked_csv <- function(path) {
  stopifnot(file.exists(path))
  d <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  # Some locked files carry duplicated metadata headers (e.g., the SF04 truth
  # lock repeats schema_version). The files are immutable; keep the first
  # occurrence, which Python csv.DictReader also resolves to.
  d[, !duplicated(names(d)), drop = FALSE]
}

# ---- key-number registry ---------------------------------------------------
KEY_PATH <- "key_numbers.csv"
if (file.exists(KEY_PATH)) {
  key_numbers <- read_csv(KEY_PATH, show_col_types = FALSE)
  kn <- function(k) {
    v <- key_numbers$value[key_numbers$key == k]
    stopifnot(length(v) == 1L)
    suppressWarnings(as.numeric(v))
  }
} else {
  kn <- function(k) stop("key_numbers.csv missing -- run 01_build_key_numbers.R")
}
assert <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)
assert_close <- function(x, y, tol = 1e-9, msg = "value drifted from registry") {
  assert(is.finite(x) && is.finite(y) && abs(x - y) <= tol, msg)
}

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

