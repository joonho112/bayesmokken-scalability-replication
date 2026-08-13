script_arg <- grep("^--file=", commandArgs(), value = TRUE)
oracle_dir <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[[1]])))
} else {
  normalizePath(getwd())
}

pair_h <- function(probability) {
  p_i <- probability[3L] + probability[4L]
  p_j <- probability[2L] + probability[4L]
  numerator <- probability[4L] - p_i * p_j
  denominator <- min(p_i, p_j) - p_i * p_j
  numerator / denominator
}

directional_formula <- function(probability, direction) {
  p_i <- probability[3L] + probability[4L]
  p_j <- probability[2L] + probability[4L]
  d_i <- direction[3L] + direction[4L]
  d_j <- direction[2L] + direction[4L]
  numerator <- probability[4L] - p_i * p_j
  denominator <- min(p_i, p_j) - p_i * p_j
  d_numerator <- direction[4L] - p_j * d_i - p_i * d_j
  d_denominator <- min(d_i, d_j) - p_j * d_i - p_i * d_j
  (
    d_numerator * denominator -
      numerator * d_denominator
  ) / denominator^2
}

base <- c(p00 = 0.45, p01 = 0.15, p10 = 0.15, p11 = 0.25)
directions <- list(
  h = c(p00 = -1, p01 = 0, p10 = 1, p11 = 0),
  minus_h = c(p00 = 1, p01 = 0, p10 = -1, p11 = 0)
)
epsilon <- 10^seq(-3, -8, by = -1)
rows <- list()
row <- 0L
for (name in names(directions)) {
  direction <- directions[[name]]
  analytic <- directional_formula(base, direction)
  for (value in epsilon) {
    row <- row + 1L
    numerical <- (
      pair_h(base + value * direction) - pair_h(base)
    ) / value
    rows[[row]] <- data.frame(
      direction = name,
      epsilon = value,
      base_p_i = 0.4,
      base_p_j = 0.4,
      base_h = pair_h(base),
      analytic_directional_derivative = analytic,
      numerical_one_sided_derivative = numerical,
      absolute_error = abs(numerical - analytic)
    )
  }
}
output <- do.call(rbind, rows)
utils::write.csv(
  output,
  file.path(oracle_dir, "tie-example-output.csv"),
  row.names = FALSE
)
last <- output[output$epsilon == min(epsilon), ]
stopifnot(
  max(last$absolute_error) <= 1e-7,
  abs(last$analytic_directional_derivative[1] +
        last$analytic_directional_derivative[2]) > 1
)
cat(
  "PASS: directional derivatives h=",
  last$analytic_directional_derivative[last$direction == "h"],
  " and -h=",
  last$analytic_directional_derivative[last$direction == "minus_h"],
  " are not negatives; max final error=",
  max(last$absolute_error), "\n", sep = ""
)
