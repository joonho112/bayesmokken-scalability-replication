#!/usr/bin/env Rscript
# Normalize an independently obtained IRW PPSRS rendering to the archived
# release order. CSV bytes are reproducible; RDS serialization is checked
# semantically because it may vary across R/zlib versions.
.here <- local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(fa)) dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", fa[1]),
                                             fixed = TRUE), mustWork = FALSE)) else getwd()
})
ROOT <- dirname(.here)

read_irw_rendering <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") return(utils::read.csv(path, stringsAsFactors = FALSE))
  if (ext == "rds") return(readRDS(path))
  if (ext %in% c("rdata", "rda")) {
    env <- new.env(parent = emptyenv())
    objects <- load(path, envir = env)
    candidates <- objects[vapply(objects, function(nm) is.data.frame(env[[nm]]), logical(1))]
    for (nm in candidates) {
      n <- tolower(names(env[[nm]]))
      if (all(c("id", "item", "resp") %in% n)) return(env[[nm]])
    }
    stop("RData contains no data frame with id/item/resp columns")
  }
  stop("supported inputs are .csv, .rds, .RData, and .rda")
}

normalize_ppsrs <- function(input, csv_output, rds_output = NULL,
                            order_path = file.path(ROOT, "provenance",
                                                   "ppsrs-irw-export-order-v1.csv")) {
  d <- read_irw_rendering(input)
  names(d) <- tolower(names(d))
  stopifnot(all(c("id", "item", "resp") %in% names(d)))
  d <- d[, c("id", "item", "resp")]
  d$id <- as.integer(as.character(d$id))
  d$item <- as.character(d$item)
  d$resp <- as.integer(as.character(d$resp))
  stopifnot(nrow(d) == 3707L, length(unique(d$id)) == 337L,
            identical(sort(unique(d$item)), paste0("SRS", c(1L, 10L, 11L, 2:9))),
            all(d$resp %in% c(0L, 1L)))
  key <- paste(d$id, d$item, sep = "\r")
  stopifnot(!anyDuplicated(key))
  ord <- utils::read.csv(order_path, stringsAsFactors = FALSE)
  stopifnot(identical(ord$position, seq_len(nrow(ord))), nrow(ord) == 3707L)
  order_key <- paste(ord$id, ord$item, sep = "\r")
  index <- match(order_key, key)
  stopifnot(!anyNA(index), setequal(key, order_key))
  d <- d[index, , drop = FALSE]
  rownames(d) <- NULL
  utils::write.csv(d, csv_output, row.names = FALSE)
  if (!is.null(rds_output)) saveRDS(d, rds_output)
  invisible(d)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2L || length(args) > 3L) {
    stop("usage: reobtain_ppsrs.R INPUT CSV_OUTPUT [RDS_OUTPUT]")
  }
  d <- normalize_ppsrs(args[1], args[2], if (length(args) == 3L) args[3] else NULL)
  cat("rows:", nrow(d), "respondents:", length(unique(d$id)), "items:",
      length(unique(d$item)), "\n")
  cat("csv sha256:", digest::digest(file = args[2], algo = "sha256"), "\n")
}
