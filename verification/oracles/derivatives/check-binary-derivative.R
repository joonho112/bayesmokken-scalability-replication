script_arg <- grep("^--file=", commandArgs(), value = TRUE)
oracle_dir <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[[1]])))
} else {
  normalizePath(getwd())
}

pair_h_from_cells <- function(probability) {
  stopifnot(
    length(probability) == 4L,
    all(probability >= 0),
    abs(sum(probability) - 1) <= 1e-10
  )
  p_i <- probability[3L] + probability[4L]
  p_j <- probability[2L] + probability[4L]
  product <- probability[4L]
  numerator <- product - p_i * p_j
  denominator <- min(p_i, p_j) - p_i * p_j
  numerator / denominator
}

pair_h_directional_derivative <- function(probability, direction) {
  p_i <- probability[3L] + probability[4L]
  p_j <- probability[2L] + probability[4L]
  product <- probability[4L]
  d_i <- direction[3L] + direction[4L]
  d_j <- direction[2L] + direction[4L]
  d_product <- direction[4L]
  numerator <- product - p_i * p_j
  denominator <- min(p_i, p_j) - p_i * p_j
  d_numerator <- d_product - p_j * d_i - p_i * d_j
  d_min <- if (p_i < p_j) {
    d_i
  } else if (p_j < p_i) {
    d_j
  } else {
    min(d_i, d_j)
  }
  d_denominator <- d_min - p_j * d_i - p_i * d_j
  (
    d_numerator * denominator -
      numerator * d_denominator
  ) / denominator^2
}

cases <- utils::read.csv(
  file.path(oracle_dir, "binary-cases.csv"),
  stringsAsFactors = FALSE
)
result <- lapply(seq_len(nrow(cases)), function(row) {
  probability <- as.numeric(cases[row, c("p00", "p01", "p10", "p11")])
  direction <- as.numeric(cases[row, c("h00", "h01", "h10", "h11")])
  epsilon <- cases$epsilon[row]
  stopifnot(abs(sum(direction)) <= 1e-12)
  analytic <- pair_h_directional_derivative(probability, direction)
  base <- pair_h_from_cells(probability)
  numerical <- if (cases$mode[row] == "central") {
    (
      pair_h_from_cells(probability + epsilon * direction) -
        pair_h_from_cells(probability - epsilon * direction)
    ) / (2 * epsilon)
  } else {
    (
      pair_h_from_cells(probability + epsilon * direction) - base
    ) / epsilon
  }
  data.frame(
    case_id = cases$case_id[row],
    mode = cases$mode[row],
    analytic = analytic,
    numerical = numerical,
    absolute_error = abs(analytic - numerical)
  )
})
result <- do.call(rbind, result)
print(result, row.names = FALSE)
stopifnot(max(result$absolute_error) <= 1e-7)
cat(
  "PASS: ", nrow(result),
  " derivative cases; max error=",
  format(max(result$absolute_error), digits = 12), "\n",
  sep = ""
)
