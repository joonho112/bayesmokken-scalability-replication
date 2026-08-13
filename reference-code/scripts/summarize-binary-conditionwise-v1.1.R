# +---------------------------------------------------------------------------+
# | REFERENCE CODE -- ARCHIVAL. NOTHING IN THIS PACKAGE SOURCES THIS FILE.     |
# |                                                                           |
# | This is the pipeline that produced data-frozen/, preserved as it ran. It   |
# | is here to be READ, not executed: it expects the research tree, a twelve-  |
# | worker fleet, and inputs this package does not ship. The exhibit layer     |
# | rebuilds every number from the frozen snapshot instead.                    |
# |                                                                           |
# | Only this banner was added. Every code line below is byte-identical to     |
# | the archival original; reference-code/README.md records the digests.       |
# +---------------------------------------------------------------------------+

source("R/metrics/coverage-mc.R")
scale_input <-
  "results/audit/binary-primary-v1/all-scale-adjudicated-v1.1.rds"
if (!file.exists(scale_input)) {
  stop(
    "The v1.1 strict-threshold adjudication must be built first",
    call. = FALSE
  )
}
data <- readRDS(scale_input)
granular <- readRDS(
  "results/audit/binary-primary-v1/all-granular.rds"
)
rubric <- yaml::read_yaml(
  "config/primary-acceptance-rubric-v1.yml"
)
threshold <- 0.30

method_fields <- list(
  bb = list(
    status = "replication_status", estimate = "bb_median",
    lower = "bb_lower", upper = "bb_upper",
    covered = "bb_covered"
  ),
  delta = list(
    status = "delta_status", estimate = "delta_estimate",
    lower = "delta_lower", upper = "delta_upper",
    covered = "delta_covered"
  ),
  bootstrap = list(
    status = "bootstrap_status", estimate = "bootstrap_estimate",
    lower = "bootstrap_lower", upper = "bootstrap_upper",
    covered = "bootstrap_covered"
  )
)

summarize_method <- function(block, method) {
  fields <- method_fields[[method]]
  status <- block[[fields$status]]
  estimate <- block[[fields$estimate]]
  lower <- block[[fields$lower]]
  upper <- block[[fields$upper]]
  covered <- as.logical(block[[fields$covered]])
  defined <- status == "OK" & is.finite(estimate) &
    is.finite(lower) & is.finite(upper)
  coverage <- coverage_mc_summary(
    covered, total_replications = nrow(block)
  )
  decision <- if (method == "bb") {
    block$bb_probability_gt_threshold > 0.5
  } else {
    estimate > threshold
  }
  truth_event <- block$truth_event == 1L
  data.frame(
    condition_id = block$condition_id[1L],
    role = block$role[1L],
    regularity_class = block$regularity_class[1L],
    family = block$family[1L],
    n = block$n[1L],
    j = block$j[1L],
    truth_H = block$truth_H[1L],
    truth_event = block$truth_event[1L],
    method = method,
    replications = nrow(block),
    defined_replications = sum(defined),
    defined_fraction = mean(defined),
    numerical_failure_rate = 1 - mean(defined),
    bias_defined = if (any(defined)) {
      mean(estimate[defined] - block$truth_H[defined])
    } else {
      NA_real_
    },
    rmse_defined = if (any(defined)) {
      sqrt(mean(
        (estimate[defined] - block$truth_H[defined])^2
      ))
    } else {
      NA_real_
    },
    coverage_all = coverage$coverage,
    coverage_successes = coverage$successes,
    coverage_mcse = coverage$mcse,
    coverage_wilson_lower = coverage$lower,
    coverage_wilson_upper = coverage$upper,
    coverage_given_defined = if (any(defined)) {
      mean(covered[defined])
    } else {
      NA_real_
    },
    mean_interval_length_defined = if (any(defined)) {
      mean(upper[defined] - lower[defined])
    } else {
      NA_real_
    },
    lower_tail_miss_all = mean(
      is.finite(upper) & block$truth_H > upper
    ),
    upper_tail_miss_all = mean(
      is.finite(lower) & block$truth_H < lower
    ),
    decision_error_all = mean(
      !is.finite(decision) | decision != truth_event
    ),
    median_seconds = if (method == "bb") {
      stats::median(block$posterior_seconds)
    } else if (method == "delta") {
      stats::median(block$delta_seconds)
    } else {
      stats::median(block$bootstrap_seconds)
    },
    stringsAsFactors = FALSE
  )
}

condition_ids <- unique(data$condition_id)
summary <- do.call(rbind, lapply(condition_ids, function(id) {
  block <- data[data$condition_id == id, , drop = FALSE]
  do.call(rbind, lapply(
    names(method_fields), function(method) summarize_method(block, method)
  ))
}))

core_rule <- rubric$focal_core_condition
summary$core_gate_pass <- NA
keep <- summary$role == "core" & summary$method == "bb"
summary$core_gate_pass[keep] <- with(
  summary[keep, ],
  defined_fraction >= core_rule$defined_fraction_minimum &
    numerical_failure_rate <=
      core_rule$numerical_failure_rate_maximum &
    coverage_all >= core_rule$coverage_point_minimum &
    coverage_wilson_lower <= 0.95 &
    coverage_wilson_upper >= 0.95 &
    abs(bias_defined) <= core_rule$absolute_bias_maximum
)

status_fields <- c(
  focal = "replication_status",
  delta = "delta_status",
  bootstrap = "bootstrap_status"
)
stress_data <- data[data$role == "stress", , drop = FALSE]
stress_failure <- do.call(rbind, lapply(
  unique(stress_data$condition_id), function(id) {
    block <- stress_data[
      stress_data$condition_id == id, , drop = FALSE
    ]
    do.call(rbind, lapply(names(status_fields), function(method) {
      status <- block[[status_fields[[method]]]]
      table_status <- table(status, useNA = "ifany")
      data.frame(
        condition_id = id,
        regularity_class = block$regularity_class[1L],
        method = method,
        status = names(table_status),
        rows = as.integer(table_status),
        fraction = as.integer(table_status) / nrow(block),
        stringsAsFactors = FALSE
      )
    }))
  }
))

granular_split <- split(
  granular,
  interaction(
    granular$condition_id, granular$grain,
    drop = TRUE, lex.order = TRUE
  )
)
granular_summary <- do.call(rbind, lapply(
  granular_split, function(block) {
    defined <- is.finite(block$bb_median) &
      is.finite(block$bb_lower) & is.finite(block$bb_upper)
    data.frame(
      condition_id = block$condition_id[1L],
      role = block$role[1L],
      grain = block$grain[1L],
      coefficient_replication_rows = nrow(block),
      defined_fraction = mean(defined),
      bias_defined = if (any(defined)) {
        mean(block$bb_median[defined] - block$truth_H[defined])
      } else {
        NA_real_
      },
      rmse_defined = if (any(defined)) {
        sqrt(mean(
          (block$bb_median[defined] - block$truth_H[defined])^2
        ))
      } else {
        NA_real_
      },
      coverage_all = mean(block$bb_covered %in% TRUE),
      mean_interval_length_defined = if (any(defined)) {
        mean(block$bb_upper[defined] - block$bb_lower[defined])
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )
  }
))

validation <- data[data$validation_due, ]
validation_summary <- data.frame(
  validation_rows = nrow(validation),
  successful_validation_rows =
    sum(validation$validation_status == "OK"),
  exact_prefix_rows =
    sum(validation$validation_prefix_identical %in% TRUE),
  all_prefix_identical = all(
    validation$validation_prefix_identical %in% TRUE
  ),
  median_absolute_probability_difference = stats::median(
    validation$validation_probability_difference,
    na.rm = TRUE
  ),
  median_endpoint_max_difference = stats::median(
    validation$validation_endpoint_max_difference,
    na.rm = TRUE
  ),
  maximum_probability_difference = max(
    validation$validation_probability_difference,
    na.rm = TRUE
  ),
  maximum_endpoint_difference = max(
    validation$validation_endpoint_max_difference,
    na.rm = TRUE
  )
)

dir.create("results/derived", showWarnings = FALSE, recursive = TRUE)
write.csv(
  summary,
  "results/derived/binary-conditionwise-summary-v1.1.csv",
  row.names = FALSE
)
write.csv(
  stress_failure,
  "results/derived/binary-stress-failure-map-v1.1.csv",
  row.names = FALSE
)
write.csv(
  granular_summary,
  "results/derived/binary-granular-summary-v1.1.csv",
  row.names = FALSE
)
write.csv(
  validation_summary,
  "results/derived/binary-mc-validation-summary-v1.1.csv",
  row.names = FALSE
)
dir.create(
  "../../dev/tables/simulation/binary-conditionwise",
  recursive = TRUE, showWarnings = FALSE
)
write.csv(
  summary[summary$method == "bb", ],
  paste0(
    "../../dev/tables/simulation/binary-conditionwise/",
    "bb-core-and-stress-v1.1.csv"
  ),
  row.names = FALSE
)

if (requireNamespace("ggplot2", quietly = TRUE)) {
  plot_data <- summary[summary$method == "bb", ]
  plot <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = truth_H, y = coverage_all,
      shape = role, color = regularity_class
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0.95, linetype = 2, color = "grey35"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = coverage_wilson_lower,
        ymax = coverage_wilson_upper
      ),
      width = 0
    ) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::facet_wrap(~j, labeller = "label_both") +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(
      title = "Binary BB condition-wise interval coverage",
      x = "Population scale H",
      y = "Coverage over all frozen replications",
      color = "Predeclared class",
      shape = "Role"
    ) +
    ggplot2::theme_minimal(base_size = 10)
  dir.create(
    "../../dev/figures/simulation/binary-conditionwise",
    recursive = TRUE, showWarnings = FALSE
  )
  ggplot2::ggsave(
    paste0(
      "../../dev/figures/simulation/binary-conditionwise/",
      "bb-coverage-v1.1.png"
    ),
    plot, width = 9, height = 6, dpi = 160
  )
}
cat(
  "Condition-wise summaries: ", nrow(summary),
  " method-condition rows; BB core pass=",
  sum(summary$core_gate_pass %in% TRUE, na.rm = TRUE),
  "/", sum(keep), "\n", sep = ""
)
