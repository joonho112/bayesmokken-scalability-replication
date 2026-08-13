paper_root <- normalizePath(".", mustWork = TRUE)
stopifnot(
  requireNamespace("mokken", quietly = TRUE),
  requireNamespace("digest", quietly = TRUE),
  requireNamespace("devtools", quietly = TRUE)
)
devtools::load_all(file.path(paper_root, "codebase", "bayesmokken"), quiet = TRUE)

data("transreas", package = "mokken", envir = environment())
items <- setdiff(names(transreas), "Groep")
x <- transreas[, items, drop = FALSE]
source_hash <- digest::digest(transreas, algo = "sha256")
expected_source_hash <-
  "aeb02367d12644c66a975e56ba7387f78563248129922320c1b3972bf2609867"
stopifnot(identical(source_hash, expected_source_hash))

fit <- bayesmokken::mokken_h(x, warn = FALSE)
invisible(utils::capture.output(reference <- mokken::coefH(x)))
display_item <- stats::setNames(as.numeric(reference$Hi[, 1L]), rownames(reference$Hi))
display_scale <- as.numeric(reference$H[[1L]])
j <- ncol(x)
display_pair <- matrix(
  NA_real_, nrow = j, ncol = j,
  dimnames = list(colnames(x), colnames(x))
)
displayed <- reference$Hij[, seq.int(1L, 2L * j, by = 2L), drop = FALSE]
for (row in seq_len(j)) {
  for (column in seq_len(j)) {
    value <- trimws(displayed[row, column])
    if (nzchar(value)) {
      display_pair[row, column] <- as.numeric(value)
    }
  }
}

pair_exact <- matrix(NA_real_, j, j, dimnames = list(colnames(x), colnames(x)))
for (k in seq_len(nrow(fit$pair))) {
  pair_exact[fit$pair$item_i[k], fit$pair$item_j[k]] <- fit$pair$H_ij[k]
  pair_exact[fit$pair$item_j[k], fit$pair$item_i[k]] <- fit$pair$H_ij[k]
}
stopifnot(
  max(abs(pair_exact - display_pair), na.rm = TRUE) <= 0.0005000001,
  max(abs(fit$item$H_i - display_item)) <= 0.0005000001,
  abs(fit$scale$H - display_scale) <= 0.0005000001,
  abs(fit$scale$H - 0.090513993637) < 1e-12
)

golden <- list(
  schema_version = "selected-binary-golden-v1",
  source = "mokken::transreas",
  source_hash = source_hash,
  source_package_version = as.character(utils::packageVersion("mokken")),
  package_version = as.character(utils::packageVersion("bayesmokken")),
  items = items,
  n = nrow(x),
  exact = list(
    pair = pair_exact,
    item = stats::setNames(fit$item$H_i, fit$item$item),
    scale = fit$scale$H
  ),
  mokken_displayed = list(
    pair = display_pair,
    item = display_item,
    scale = display_scale
  ),
  tolerance = 0.0005000001
)
golden$golden_hash <- digest::digest(golden, algo = "sha256")
saveRDS(
  golden,
  file.path(
    paper_root, "codebase", "oracles", "binary-fixture", "fixtures",
    "selected-binary-golden.rds"
  ),
  version = 3
)
cat(sprintf(
  "SELECTED_BINARY_PASS n=%d j=%d H=%.12f hash=%s\n",
  golden$n, length(golden$items), golden$exact$scale, golden$golden_hash
))
