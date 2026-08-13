paper_root <- normalizePath(".", mustWork = TRUE)
stopifnot(
  file.exists(file.path(paper_root, "codebase", "bayesmokken", "DESCRIPTION")),
  requireNamespace("mokken", quietly = TRUE),
  requireNamespace("digest", quietly = TRUE)
)

extract_coefH <- function(object) {
  j <- nrow(object$Hi)
  hij <- matrix(
    NA_real_,
    nrow = j,
    ncol = j,
    dimnames = list(rownames(object$Hi), rownames(object$Hi))
  )
  displayed <- object$Hij[, seq.int(1L, 2L * j, by = 2L), drop = FALSE]
  for (row in seq_len(j)) {
    for (column in seq_len(j)) {
      value <- trimws(displayed[row, column])
      if (nzchar(value)) {
        hij[row, column] <- as.numeric(value)
      }
    }
  }
  list(
    pair = hij,
    item = stats::setNames(as.numeric(object$Hi[, 1L]), rownames(object$Hi)),
    scale = as.numeric(object$H[[1L]])
  )
}

set.seed(20260723)
cases <- vector("list", 48L)
case_index <- 0L
attempt <- 0L
while (case_index < length(cases)) {
  attempt <- attempt + 1L
  n <- sample(24:96, 1L)
  j <- sample(2:8, 1L)
  p <- stats::runif(j, 0.12, 0.88)
  common <- stats::rbinom(n, 1L, stats::runif(1L, 0.25, 0.75))
  loading <- stats::runif(j, 0, 0.65)
  x <- vapply(seq_len(j), function(k) {
    use_common <- stats::runif(n) < loading[k]
    ifelse(use_common, common, stats::rbinom(n, 1L, p[k]))
  }, numeric(n))
  x <- matrix(x, nrow = n, ncol = j)
  colnames(x) <- sprintf("item_%02d", seq_len(j))
  if (any(colSums(x) %in% c(0, n))) {
    next
  }

  case_index <- case_index + 1L
  invisible(utils::capture.output(reference <- mokken::coefH(x)))
  oracle <- extract_coefH(reference)
  cases[[case_index]] <- list(
    id = sprintf("random_%03d", case_index),
    data = x,
    data_hash = digest::digest(x, algo = "sha256"),
    expected_displayed = oracle
  )
}

fixture <- list(
  schema_version = "mokken-random-binary-oracle-v1",
  generated = "2026-07-23",
  seed = 20260723L,
  rng_kind = RNGkind(),
  generator_attempts = attempt,
  n_cases = length(cases),
  mokken_version = as.character(utils::packageVersion("mokken")),
  r_version = R.version.string,
  comparison_tolerance = 0.0005000001,
  supported_scope = list(
    item_type = "binary_0_1",
    missingness = "none_after_complete_scale_filter",
    denominator = "positive"
  ),
  cases = cases
)
fixture$case_set_hash <- digest::digest(cases, algo = "sha256")

external_path <- file.path(
  paper_root, "codebase", "oracles", "mokken", "fixtures",
  "binary-random-oracle.rds"
)
test_path <- file.path(
  paper_root, "codebase", "bayesmokken", "tests", "testthat", "fixtures",
  "oracles", "binary-random-oracle.rds"
)
saveRDS(fixture, external_path, version = 3)
saveRDS(fixture, test_path, version = 3)

cat(sprintf(
  "WROTE %d cases; attempts=%d; case_set_hash=%s\n",
  fixture$n_cases, fixture$generator_attempts, fixture$case_set_hash
))
