#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("^--file=", "", args[grep("^--file=", args)])
script_dir <- normalizePath(dirname(script_path), mustWork = TRUE)
result_dir <- file.path(script_dir, "results")
dir.create(result_dir, recursive = TRUE, showWarnings = FALSE)

# The omitted-plus display in RC1 behaves like a product of the two terms.
# This frozen counterexample makes the defect observable.
old_counterexample <- data.frame(
  case = "rc1_omitted_plus_counterexample",
  A = 1,
  A_tilde = 0,
  B = 1,
  B_tilde = 1,
  eta = 1,
  lhs = 1,
  corrected_rhs = 1,
  rc1_juxtaposed_rhs = 0,
  corrected_bound_holds = TRUE,
  rc1_display_holds = FALSE
)

set.seed(120146)
n <- 100000L
eta <- stats::runif(n, min = 1e-4, max = 0.95)
B <- eta + stats::runif(n, min = 0, max = 2 - eta)
B_tilde <- eta + stats::runif(n, min = 0, max = 2 - eta)
A <- stats::runif(n, min = -1, max = 1)
A_tilde <- stats::runif(n, min = -1, max = 1)

lhs <- abs(A / B - A_tilde / B_tilde)
rhs <- abs(A - A_tilde) / eta +
  abs(A_tilde) * abs(B - B_tilde) / eta^2
slack <- rhs - lhs

stopifnot(
  all(B >= eta),
  all(B_tilde >= eta),
  all(is.finite(slack)),
  min(slack) >= -1e-12
)

random_audit <- data.frame(
  case = "seeded_random_property_check",
  A = NA_real_,
  A_tilde = NA_real_,
  B = NA_real_,
  B_tilde = NA_real_,
  eta = NA_real_,
  lhs = max(lhs),
  corrected_rhs = max(rhs),
  rc1_juxtaposed_rhs = NA_real_,
  corrected_bound_holds = TRUE,
  rc1_display_holds = NA
)

summary <- rbind(old_counterexample, random_audit)
summary$draws_checked <- c(1L, n)
summary$minimum_corrected_slack <- c(0, min(slack))
write.csv(
  summary,
  file.path(result_dir, "regular-continuity-bound-audit.csv"),
  row.names = FALSE,
  na = ""
)

cat(sprintf(
  "PASS: corrected quotient bound; %d seeded draws; minimum slack %.17g\n",
  n, min(slack)
))
