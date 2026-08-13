#!/usr/bin/env Rscript
.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
ROOT <- dirname(.here)
source(file.path(.here, "reobtain_ppsrs.R"))
locked_csv <- file.path(ROOT, "data-frozen", "empirical", "responses",
                        "ppsrs_caliciuri_2024.csv")
locked_rds <- file.path(ROOT, "data-frozen", "empirical", "responses",
                        "ppsrs_caliciuri_2024.rds")
order_path <- file.path(ROOT, "provenance", "ppsrs-irw-export-order-v1.csv")
expected <- "0f05a9bdefac02edf13d28132f4c3d6b7894125c40de8c0048cc3a8d9e07c64f"
tmp <- tempfile("ppsrs-reobtain-"); dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
source_csv <- file.path(tmp, "independent-order.csv")
out_csv <- file.path(tmp, "normalized.csv")
out_rds <- file.path(tmp, "normalized.rds")
d <- utils::read.csv(locked_csv, stringsAsFactors = FALSE)
utils::write.csv(d[rev(seq_len(nrow(d))), ], source_csv, row.names = FALSE)
normalized <- normalize_ppsrs(source_csv, out_csv, out_rds, order_path)
ord <- utils::read.csv(order_path, stringsAsFactors = FALSE)
stopifnot(identical(ord$position, seq_len(3707L)),
          identical(ord$id, d$id), identical(ord$item, d$item),
          digest::digest(file = out_csv, algo = "sha256") == expected,
          identical(readLines(out_csv, warn = FALSE), readLines(locked_csv, warn = FALSE)),
          identical(normalized, readRDS(locked_rds)),
          identical(readRDS(out_rds), readRDS(locked_rds)))
cat("PASS  order-independent IRW row multiset reproduces the archived CSV bytes\n")
cat("      RDS object equality is semantic; serialized bytes are runtime-dependent\n")
