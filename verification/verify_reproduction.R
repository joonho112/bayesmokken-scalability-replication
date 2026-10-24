#!/usr/bin/env Rscript
# =============================================================================
# verification/verify_reproduction.R -- did the build reproduce the paper's
# exhibits?
#
#     Rscript exhibits/00_build_all.R          # first
#     Rscript verification/verify_reproduction.R
#
# Two layers, each compared against digests taken from a PUBLISHED manuscript
# build -- not from this package. So a pass means the rebuild agrees with
# print, not merely with itself.
#
#   the article          outputs/ against verification/expected/exhibit-parity.csv
#                        (manuscript v7: 11 figures, 16 floats) and the ledger
#                        against expected/key_numbers-manuscript.csv
#   the confirmatory     outputs/confirmatory-stage/ against
#   stage                verification/expected/confirmatory-stage/ (the v3 build
#                        that first printed the stage's exhibits)
#
# Then one check that no digest can make: the two confirmatory-stage tables v7
# prints are v7's own bytes (their layout and captions changed), so their
# numeric cells are compared with the stage-1 tables rebuilt from frozen data.
#
# TWO PARITY METHODS, AND WHY THEY DIFFER
#
# Floats and the ledger are compared byte for byte. LaTeX has no rendering
# tolerance: if a .tex file differs at all, something real changed, and stopping
# is the intended behaviour rather than a nuisance to normalize away.
#
# Figures are compared by page geometry plus the SHA-256 of a fixed-DPI raster
# render. PDF bytes are NOT usable here: quartz embeds a creation timestamp, so
# every figure's container changes on every run even when every pixel is
# identical. Rendering at a pinned resolution and hashing the pixels tests what
# a reader actually sees.
#
# KNOWN LIMIT. Raster identity depends on the Poppler build doing the
# rendering. A pixel mismatch on a different platform is more likely to be a
# renderer difference than a scientific one; check the geometry line first,
# then compare a rendered PNG by eye before concluding anything. This is stated
# in the guide's reproducibility chapter rather than papered over.
# =============================================================================

.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
source(file.path(dirname(.here), "common", "R", "paths.R"))
suppressPackageStartupMessages(library(digest))

cfg <- yaml::read_yaml(PATHS$config)
DPI <- cfg$gates$render_dpi

# Digests of the two parity manifests. Changing either is a deliberate act that
# belongs in a phase log (both were set in Phase 5 of the 2.0.0 update).
LAYERS <- list(
  list(label    = "article (manuscript v7)",
       manifest = file.path(PATHS$expected, "exhibit-parity.csv"),
       pinned   = "528b6a56b662582738890f0258c48dca8ba4062f4c08a1e35c3f1e2d82c47ae2",
       ledger   = file.path(PATHS$art_root, "key_numbers.csv"),
       ref      = file.path(PATHS$expected, "key_numbers-manuscript.csv")),
  list(label    = "confirmatory stage",
       manifest = file.path(PATHS$expected, "confirmatory-stage", "exhibit-parity.csv"),
       pinned   = "abc784387c0396a8b7dc9670b7d34eeace3f442dfa463601e157af6bc7433f08",
       ledger   = file.path(PATHS$out_root, "key_numbers.csv"),
       ref      = file.path(PATHS$expected, "confirmatory-stage", "key_numbers-manuscript.csv"))
)
LEGACY_TABLES <- c("tabF3_stress", "tabG1_items")

render_digest <- function(pdf) {
  tmp <- tempfile()
  on.exit(unlink(paste0(tmp, ".png")), add = TRUE)
  ok <- system2("pdftoppm", c("-r", DPI, "-png", "-singlefile",
                              shQuote(pdf), shQuote(tmp)),
                stdout = FALSE, stderr = FALSE)
  if (ok != 0L || !file.exists(paste0(tmp, ".png"))) return(NA_character_)
  digest(file = paste0(tmp, ".png"), algo = "sha256")
}

page_geometry <- function(pdf) {
  out <- suppressWarnings(system2("pdfinfo", shQuote(pdf), stdout = TRUE, stderr = FALSE))
  line <- grep("^Page size:", out, value = TRUE)
  if (!length(line)) return(NA_character_)
  trimws(sub("^Page size:\\s*", "", line[1]))
}

check_layer <- function(L) {
  cat("\n", L$label, "\n", strrep("-", 72), "\n", sep = "")
  if (!identical(digest(file = L$manifest, algo = "sha256"), L$pinned)) {
    cat("FAIL  immutable published-manuscript parity manifest changed\n")
    return(c(pass = 0L, fail = 1L))
  }
  exp <- read.csv(L$manifest, stringsAsFactors = FALSE)
  valid_sources <- exp$target_source == "published manuscript build" |
    (L$label == "confirmatory stage" & exp$exhibit_id == "FigF1_cells_all_methods" &
     exp$target_source == "canonical v7 legend-only correction of v3 display")
  if (!all(valid_sources)) {
    cat("FAIL  parity target is not the published manuscript build\n")
    return(c(pass = 0L, fail = 1L))
  }
  pass <- 0L; fail <- 0L; notes <- character()
  for (i in seq_len(nrow(exp))) {
    r <- exp[i, ]
    f <- file.path(PATHS$root, r$output_path)
    if (!file.exists(f)) {
      cat(sprintf("%-6s %-30s %s\n", "MISS", r$exhibit_id, "not built"))
      fail <- fail + 1L; next
    }
    if (grepl("^byte", r$parity_method)) {
      got <- digest(file = f, algo = "sha256")
      ok <- identical(got, r$digest)
      cat(sprintf("%-6s %-30s %s\n", if (ok) "ok" else "FAIL", r$exhibit_id,
                  if (ok) "byte-identical" else paste0("digest ", substr(got, 1, 12), "...")))
    } else {
      geo <- page_geometry(f)
      got <- render_digest(f)
      geo_ok <- identical(geo, r$geometry)
      pix_ok <- identical(got, r$digest)
      ok <- geo_ok && pix_ok
      msg <- if (ok) "geometry + pixels match"
             else if (!geo_ok) paste0("GEOMETRY ", geo, " != ", r$geometry)
             else "pixels differ (see the known-limit note in this file's header)"
      cat(sprintf("%-6s %-30s %s\n", if (ok) "ok" else "FAIL", r$exhibit_id, msg))
      if (!ok && geo_ok) notes <- c(notes, r$exhibit_id)
    }
    if (ok) pass <- pass + 1L else fail <- fail + 1L
  }
  if (file.exists(L$ledger) && file.exists(L$ref)) {
    ok <- identical(digest(file = L$ledger, algo = "sha256"), digest(file = L$ref, algo = "sha256"))
    cat(sprintf("%-6s %-30s %s\n", if (ok) "ok" else "FAIL", "key_numbers",
                if (ok) "byte-identical to the manuscript ledger" else "DIFFERS"))
    if (ok) pass <- pass + 1L else fail <- fail + 1L
  } else {
    cat(sprintf("%-6s %-30s %s\n", "MISS", "key_numbers", "not built"))
    fail <- fail + 1L
  }
  cat(sprintf("%d / %d exhibits reproduce\n", pass, pass + fail))
  if (length(notes)) {
    cat("Pixels differed with matching geometry for: ", paste(notes, collapse = ", "), "\n",
        "That pattern usually means a different Poppler build, not a different figure.\n", sep = "")
  }
  c(pass = pass, fail = fail)
}

cat("\nexhibit reproduction (render: ", DPI, " dpi)\n", sep = "")
totals <- Reduce(`+`, lapply(LAYERS, check_layer))

# The numbers in the two v7-printed confirmatory-stage tables equal those of the
# stage-1 tables rebuilt from frozen data (layout and captions are v7's own).
numbers_of <- function(path) {
  body <- readLines(path, warn = FALSE)
  body <- body[!grepl("^\\s*%", body)]
  # Only table cells carry data: column specifications (v7 widened two columns)
  # and captions do not.
  body <- body[grepl("&", body, fixed = TRUE)]
  unlist(regmatches(body, gregexpr("-?[0-9]*\\.?[0-9]+", body)))
}
cat("\nconfirmatory-stage tables printed by the article\n", strrep("-", 72), "\n", sep = "")
num_fail <- 0L
for (t in LEGACY_TABLES) {
  a <- numbers_of(file.path(PATHS$art_float, paste0(t, ".tex")))
  b <- numbers_of(file.path(PATHS$out_float, paste0(t, ".tex")))
  ok <- identical(a, b)
  cat(sprintf("%-6s %-30s %s\n", if (ok) "ok" else "FAIL", t,
              if (ok) sprintf("%d numeric cells equal the stage-1 rebuild", length(a))
              else sprintf("numeric cells differ (%d vs %d tokens)", length(a), length(b))))
  if (!ok) num_fail <- num_fail + 1L
}

cat(strrep("=", 72), "\n", sep = "")
cat(sprintf("%d / %d exhibits reproduce across both layers; legacy tables %d / %d\n",
            totals[["pass"]], totals[["pass"]] + totals[["fail"]],
            length(LEGACY_TABLES) - num_fail, length(LEGACY_TABLES)))
quit(status = if (totals[["fail"]] == 0L && num_fail == 0L) 0L else 1L)
