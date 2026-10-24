#!/usr/bin/env Rscript
# =============================================================================
# exhibits/10_article_v7.R -- build the exhibits the article prints.
#
#     Rscript exhibits/10_article_v7.R      (00_build_all.R runs it last)
#
# Writes outputs/ in the manuscript's own layout: figures/ (with historical/),
# floats/ and key_numbers.csv -- 11 figures, 16 table floats and the 1,402-key
# ledger of manuscript v7.
#
# The paired comparison's exhibits come from paired-comparison/tools, the
# manuscript's own reconstruction scripts, run UNCHANGED. They write next to
# themselves, so they run in a scratch copy of paired-comparison/ and their
# outputs are collected from there; the deposit is never written to.
#
# The six confirmatory-stage exhibits v7 still prints come from stage 1:
#   * the four figures are the stage-1 renders (outputs/confirmatory-stage/),
#     placed under their v7 names -- v7's PDFs are byte-identical to v3's, and
#     verify_reproduction.R checks the renders against v7;
#   * the two tables are v7's own bytes, frozen in paired-comparison/floats/ and
#     pinned in paired-comparison/notes/legacy-assets-v7-sha256.txt (v7 changed
#     their layout and captions, not their numbers; the numbers are checked
#     against the stage-1 tables by verify_reproduction.R).
# =============================================================================

# sys.source() inherits the parent command-line --file, which may be relative
# to a cwd the parent already left. Prefer the root injected before that move.
.archive_root <- if (exists(".build_archive_root", inherits = FALSE)) {
  normalizePath(.build_archive_root, mustWork = TRUE)
} else {
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (!length(fa)) stop("run this entry point with Rscript or the build driver")
  self <- normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]), fixed = TRUE),
                        mustWork = TRUE)
  dirname(dirname(self))
}
source(file.path(.archive_root, "common", "R", "paths.R"))
suppressPackageStartupMessages(library(digest))
cfg <- yaml::read_yaml(PATHS$config)

PY <- Sys.which("python3")
RS <- file.path(R.home("bin"), "Rscript")
if (!nzchar(PY)) stop("python3 is required for the article layer", call. = FALSE)

GENERATED_FIGURES <- c("fig2_design", "fig3_coverage", "fig4_cells", "fig5_stress",
                       "fig6_srs", "FigF4_fresh_cells_all_methods", "FigF5_matched_ties")
FIGURE_SCRIPTS <- c("02_fig2_design.R", "03_fig3_coverage.R", "04_fig4_cells.R",
                    "05_fig5_stress.R", "06_fig6_srs.R", "07_supp_figures.R")
LEGACY_FIGURES <- c(                       # v7 name           <- stage-1 render
  "fig1_concept"                  = "fig1_concept",
  "historical/FigH_family_sf04"   = "fig3_coverage",
  "historical/FigH_cells_sf04"    = "FigF1_cells_all_methods",
  "historical/FigH_lengths_sf04"  = "FigF2_lengths"
)
LEGACY_TABLES <- c("tabF3_stress", "tabG1_items")

run <- function(cmd, args, label) {
  out <- suppressWarnings(system2(cmd, shQuote(args), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status"); if (is.null(status)) status <- 0L
  if (status != 0L) {
    stop(label, " failed:\n", paste(utils::tail(out, 15), collapse = "\n"), call. = FALSE)
  }
  invisible(out)
}

# --- 1. scratch copy of the deposit ------------------------------------------
scratch <- file.path(tempfile("article-v7-"), "paired-comparison")
dir.create(scratch, recursive = TRUE)
for (part in c("data", "tools", "floats", "figures", "notes", "Makefile")) {
  src <- file.path(PATHS$paired, part)
  if (dir.exists(src)) {
    file.copy(src, scratch, recursive = TRUE)
  } else {
    file.copy(src, file.path(scratch, part))
  }
}
# (No on.exit(): 00_build_all.R runs this file with sys.source(), where a
# top-level on.exit() fires as soon as its own expression returns. The scratch
# copy is removed at the end instead.)

# --- 2. the manuscript's reconstruction, unchanged ----------------------------
run(PY, c("-I", file.path(scratch, "tools", "build_key_numbers.py")), "build_key_numbers.py")
run(PY, c("-I", file.path(scratch, "tools", "build_tables.py")), "build_tables.py")
for (s in FIGURE_SCRIPTS) run(RS, file.path(scratch, "tools", s), s)

# --- 3. collect into outputs/ --------------------------------------------------
for (d in c(PATHS$art_fig, file.path(PATHS$art_fig, "historical"), PATHS$art_float)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
stopifnot(file.copy(file.path(scratch, "tools", "key_numbers_v5.csv"),
                    file.path(PATHS$art_root, "key_numbers.csv"), overwrite = TRUE))
bindings <- utils::read.csv(file.path(scratch, "floats", "table-bindings.csv"),
                            stringsAsFactors = FALSE)
generated_tables <- unique(bindings$output)
for (t in generated_tables) {
  stopifnot(file.copy(file.path(scratch, "floats", paste0(t, ".tex")), PATHS$art_float,
                      overwrite = TRUE))
}
stopifnot(file.copy(file.path(scratch, "floats", "table-bindings.csv"), PATHS$art_float,
                    overwrite = TRUE))
for (f in GENERATED_FIGURES) {
  for (ext in c("pdf", "png")) {
    src <- file.path(scratch, "figures", paste0(f, ".", ext))
    if (file.exists(src)) stopifnot(file.copy(src, PATHS$art_fig, overwrite = TRUE))
  }
}

# --- 4. the confirmatory-stage exhibits v7 prints ------------------------------
for (v7 in names(LEGACY_FIGURES)) {
  s1 <- LEGACY_FIGURES[[v7]]
  for (ext in c("pdf", "png")) {
    src <- file.path(PATHS$out_fig, paste0(s1, ".", ext))
    # v7 ships no PNG previews of the historical figures; Figure 1 keeps its PNG
    # because the guide shows it.
    if (ext == "png" && startsWith(v7, "historical/")) next
    if (!file.exists(src)) stop("stage-1 render missing: ", src, call. = FALSE)
    stopifnot(file.copy(src, file.path(PATHS$art_fig, paste0(v7, ".", ext)), overwrite = TRUE))
  }
}
pins <- utils::read.table(file.path(PATHS$paired, "notes", "legacy-assets-v7-sha256.txt"),
                          col.names = c("sha256", "path"), stringsAsFactors = FALSE)
for (t in LEGACY_TABLES) {
  src <- file.path(PATHS$paired, "floats", paste0(t, ".tex"))
  pin <- pins$sha256[pins$path == paste0("floats/", t, ".tex")]
  if (length(pin) != 1L || !identical(digest(file = src, algo = "sha256"), pin)) {
    stop(t, ".tex does not match its v7 pin", call. = FALSE)
  }
  stopifnot(file.copy(src, PATHS$art_float, overwrite = TRUE))
}

# --- 5. counts against the article contract -----------------------------------
n_fig <- length(list.files(PATHS$art_fig, pattern = "[.]pdf$", recursive = TRUE))
n_tex <- length(list.files(PATHS$art_float, pattern = "[.]tex$"))
n_key <- nrow(utils::read.csv(file.path(PATHS$art_root, "key_numbers.csv")))
ac <- cfg$article_contract
want_fig <- ac$figures$main + ac$figures$supplement
want_tex <- ac$tables$main + ac$tables$supplement
cat(sprintf("article   %2d figures / %2d floats / %d ledger keys  (contract %d / %d / %d)\n",
            n_fig, n_tex, n_key, want_fig, want_tex, ac$key_numbers_rows))
unlink(dirname(scratch), recursive = TRUE)
if (n_fig != want_fig || n_tex != want_tex || n_key != ac$key_numbers_rows) {
  stop("the article layer does not match article_contract", call. = FALSE)
}
