truth_binary_h <- function(patterns, probability,
                           zero_tol = 64 * .Machine$double.eps) {
  stopifnot(
    is.matrix(patterns),
    is.numeric(patterns),
    all(patterns %in% c(0, 1)),
    length(probability) == nrow(patterns),
    all(probability >= 0),
    abs(sum(probability) - 1) < 1e-10
  )
  probability <- probability / sum(probability)
  marginal <- as.numeric(crossprod(probability, patterns))
  names(marginal) <- colnames(patterns)
  expected_product <- crossprod(patterns, patterns * probability)
  covariance <- expected_product - outer(marginal, marginal)
  denominator <- outer(marginal, marginal, pmin) -
    outer(marginal, marginal)
  pair_index <- utils::combn(seq_along(marginal), 2L)
  pair <- data.frame(
    item_i = colnames(patterns)[pair_index[1L, ]],
    item_j = colnames(patterns)[pair_index[2L, ]],
    covariance = covariance[pair_index[1L, ] +
      (pair_index[2L, ] - 1L) * ncol(patterns)],
    denominator = denominator[pair_index[1L, ] +
      (pair_index[2L, ] - 1L) * ncol(patterns)]
  )
  pair$H <- ifelse(
    pair$denominator <= zero_tol,
    NA_real_,
    pair$covariance / pair$denominator
  )
  item <- lapply(seq_along(marginal), function(i) {
    keep <- pair$item_i == names(marginal)[i] |
      pair$item_j == names(marginal)[i]
    d <- sum(pair$denominator[keep])
    data.frame(
      item = names(marginal)[i],
      numerator = sum(pair$covariance[keep]),
      denominator = d,
      H = if (d <= zero_tol) NA_real_ else
        sum(pair$covariance[keep]) / d
    )
  })
  scale_denominator <- sum(pair$denominator)
  list(
    marginal = marginal,
    pair = pair,
    item = do.call(rbind, item),
    scale = list(
      numerator = sum(pair$covariance),
      denominator = scale_denominator,
      H = if (scale_denominator <= zero_tol) NA_real_ else
        sum(pair$covariance) / scale_denominator
    ),
    truth_method = "direct finite-support enumeration",
    production_core_used = FALSE
  )
}
