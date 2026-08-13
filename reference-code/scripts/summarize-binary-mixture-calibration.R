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

hash_file <- function(path) digest::digest(
  file = path, algo = "sha256", serialize = FALSE
)
data <- readRDS("results/audit/binary-primary-v1/all-scale.rds")
mixture <- read.csv(
  "config/primary-mixture-binary-v1.csv",
  stringsAsFactors = FALSE
)
analysis <- yaml::read_yaml("config/calibration-analysis-v1.yml")
rubric <- yaml::read_yaml(
  "config/primary-acceptance-rubric-v1.yml"
)
protocol <- jsonlite::read_json(
  "results/manifest/primary-protocol-v1.json",
  simplifyVector = TRUE
)
regular_launch <- jsonlite::read_json(
  "results/manifest/binary-regular-launch.json",
  simplifyVector = TRUE
)
stress_launch <- jsonlite::read_json(
  "results/manifest/binary-stress-launch.json",
  simplifyVector = TRUE
)

expected_csv_hash <-
  "f31b98dbaf8fb9a6b2a7d566372fe7a8fa338b06269caf6eb9528bf199d2701c"
expected_yml_hash <-
  "435d907ce8f902c67bb9021d6ea2e1095df8df48382f71b82fc4e00638d9fdf6"
observed_csv_hash <- hash_file(
  "config/primary-mixture-binary-v1.csv"
)
observed_yml_hash <- hash_file(
  "config/primary-mixture-binary-v1.yml"
)
protocol_csv_hash <- protocol$files[[
  "config/primary-mixture-binary-v1.csv"
]]
protocol_yml_hash <- protocol$files[[
  "config/primary-mixture-binary-v1.yml"
]]
protocol_hash <- hash_file(
  "results/manifest/primary-protocol-v1.json"
)
stopifnot(
  identical(observed_csv_hash, expected_csv_hash),
  identical(observed_yml_hash, expected_yml_hash),
  identical(protocol_csv_hash, expected_csv_hash),
  identical(protocol_yml_hash, expected_yml_hash),
  identical(
    regular_launch$protocol_and_input_hashes$protocol_manifest,
    protocol_hash
  ),
  identical(
    stress_launch$protocol_and_input_hashes$protocol_manifest,
    protocol_hash
  )
)

calibration <- data[
  data$condition_id %in% mixture$condition_id,
  , drop = FALSE
]
stopifnot(
  nrow(calibration) == 12000L,
  length(unique(calibration$condition_id)) == 12L,
  !any(grepl("^beta_|^latent_monotone$", calibration$condition_id)),
  all(table(calibration$condition_id) == 1000L)
)
match_row <- match(calibration$condition_id, mixture$condition_id)
calibration$scenario_weight <- mixture$weight[match_row]
calibration$row_weight <- calibration$scenario_weight /
  as.numeric(table(calibration$condition_id)[calibration$condition_id])
stopifnot(abs(sum(calibration$row_weight) - 1) < 1e-12)

calculate_metrics <- function(block) {
  p <- block$bb_probability_gt_threshold
  y <- block$truth_event
  w <- block$row_weight
  defined <- is.finite(p) & is.finite(y) & is.finite(w)
  defined_weight <- sum(w[defined])
  normalized <- w[defined] / defined_weight
  p_defined <- p[defined]
  y_defined <- y[defined]
  brier <- sum(normalized * (p_defined - y_defined)^2)
  climatology <- sum(normalized * y_defined)
  climatology_brier <- sum(
    normalized * (climatology - y_defined)^2
  )
  breaks <- unlist(analysis$bins$breaks)
  bin <- cut(
    p_defined, breaks = breaks,
    right = isTRUE(analysis$bins$right_closed),
    include.lowest = isTRUE(analysis$bins$include_lowest)
  )
  reliability <- do.call(rbind, lapply(levels(bin), function(level) {
    keep <- bin == level
    if (!any(keep)) {
      return(data.frame(
        bin = level, rows = 0L, weight = 0,
        mean_probability = NA_real_,
        event_rate = NA_real_, absolute_gap = NA_real_
      ))
    }
    local <- normalized[keep]
    local <- local / sum(local)
    mean_probability <- sum(local * p_defined[keep])
    event_rate <- sum(local * y_defined[keep])
    data.frame(
      bin = level,
      rows = sum(keep),
      weight = sum(normalized[keep]),
      mean_probability = mean_probability,
      event_rate = event_rate,
      absolute_gap = abs(mean_probability - event_rate)
    )
  }))
  ece <- sum(
    reliability$weight * reliability$absolute_gap,
    na.rm = TRUE
  )
  clip <- unlist(analysis$calibration_model$probability_clip)
  transformed <- qlogis(pmin(pmax(p_defined, clip[1]), clip[2]))
  model <- suppressWarnings(glm(
    y_defined ~ transformed,
    family = binomial(),
    weights = normalized * length(y_defined)
  ))
  coefficient <- coef(model)
  coefficient_finite <- length(coefficient) == 2L &&
    all(is.finite(coefficient))
  list(
    metrics = data.frame(
      rows = nrow(block),
      defined_rows = sum(defined),
      defined_fraction = mean(defined),
      defined_mixture_weight = defined_weight,
      event_prevalence = sum(normalized * y_defined),
      brier_defined = brier,
      brier_worst_case_upper =
        brier * defined_weight + (1 - defined_weight),
      climatology_brier = climatology_brier,
      brier_skill = 1 - brier / climatology_brier,
      log_score_defined = -sum(normalized * (
        y_defined * log(pmin(pmax(p_defined, clip[1]), clip[2])) +
          (1 - y_defined) *
            log(1 - pmin(pmax(p_defined, clip[1]), clip[2]))
      )),
      ece_defined = ece,
      calibration_intercept = if (coefficient_finite) {
        unname(coefficient[1])
      } else {
        NA_real_
      },
      calibration_slope = if (coefficient_finite) {
        unname(coefficient[2])
      } else {
        NA_real_
      },
      calibration_fit_status = if (coefficient_finite) {
        "STANDARD_GLM_FINITE"
      } else {
        "UNAVAILABLE_FIRTH_FALLBACK_NOT_EXECUTED"
      },
      stringsAsFactors = FALSE
    ),
    reliability = reliability
  )
}

point <- calculate_metrics(calibration)
bootstrap_replications <- as.integer(
  analysis$uncertainty$replications
)
set.seed(as.integer(analysis$uncertainty$seed))
bootstrap <- matrix(
  NA_real_, nrow = bootstrap_replications, ncol = 4L,
  dimnames = list(NULL, c(
    "brier_defined", "ece_defined",
    "calibration_intercept", "calibration_slope"
  ))
)
for (iteration in seq_len(bootstrap_replications)) {
  sampled <- do.call(rbind, lapply(
    mixture$condition_id, function(id) {
      block <- calibration[
        calibration$condition_id == id, , drop = FALSE
      ]
      block[
        sample.int(nrow(block), nrow(block), replace = TRUE),
        , drop = FALSE
      ]
    }
  ))
  metric <- calculate_metrics(sampled)$metrics
  bootstrap[iteration, ] <- as.numeric(metric[1, colnames(bootstrap)])
}
interval <- apply(
  bootstrap, 2L, quantile,
  probs = c(0.025, 0.975), type = 8, na.rm = TRUE
)
metric <- point$metrics
metric$brier_lower <- interval[1L, "brier_defined"]
metric$brier_upper <- interval[2L, "brier_defined"]
metric$ece_lower <- interval[1L, "ece_defined"]
metric$ece_upper <- interval[2L, "ece_defined"]
metric$intercept_lower <- interval[1L, "calibration_intercept"]
metric$intercept_upper <- interval[2L, "calibration_intercept"]
metric$slope_lower <- interval[1L, "calibration_slope"]
metric$slope_upper <- interval[2L, "calibration_slope"]

rule <- rubric$probability_calibration
metric$rubric_defined_pass <-
  metric$defined_fraction >= rule$minimum_probability_defined_fraction
metric$rubric_brier_pass <-
  metric$brier_defined <= rule$brier_maximum
metric$rubric_brier_skill_pass <-
  metric$brier_skill >= rule$brier_skill_vs_climatology_minimum
metric$rubric_ece_pass <- metric$ece_defined <= rule$ece_maximum
metric$rubric_intercept_pass <-
  abs(metric$calibration_intercept) <=
    rule$absolute_calibration_intercept_maximum
metric$rubric_slope_pass <-
  metric$calibration_slope >= rule$calibration_slope_range[1] &&
  metric$calibration_slope <= rule$calibration_slope_range[2]
metric$rubric_all_pass <- all(metric[c(
  "rubric_defined_pass", "rubric_brier_pass",
  "rubric_brier_skill_pass", "rubric_ece_pass",
  "rubric_intercept_pass", "rubric_slope_pass"
)])

write.csv(
  metric,
  "results/derived/binary-mixture-calibration-summary.csv",
  row.names = FALSE
)
write.csv(
  point$reliability,
  "results/derived/binary-mixture-reliability.csv",
  row.names = FALSE
)
saveRDS(
  bootstrap,
  "results/derived/binary-mixture-calibration-bootstrap.rds",
  version = 3
)
hash_check <- list(
  schema_version = "binary-primary-mixture-hash-check-v1",
  status = "PASS_WITH_TRANSITIVE_LAUNCH_BINDING",
  pilot_rows = 0L,
  primary_rows = nrow(calibration),
  scenario_count = length(unique(calibration$condition_id)),
  mixture_csv = list(
    expected = expected_csv_hash,
    observed = observed_csv_hash,
    protocol_manifest = protocol_csv_hash,
    match = TRUE
  ),
  mixture_yml = list(
    expected = expected_yml_hash,
    observed = observed_yml_hash,
    protocol_manifest = protocol_yml_hash,
    match = TRUE
  ),
  launch_binding = list(
    direct_mixture_hash_field = FALSE,
    protocol_hash_bound_by_regular_launch = TRUE,
    protocol_hash_bound_by_stress_launch = TRUE,
    protocol_contains_exact_mixture_hashes = TRUE,
    consequence = "cryptographically transitive but direct launch field absent; retained as deviation"
  )
)
jsonlite::write_json(
  hash_check,
  "results/audit/binary-primary-mixture-hash-check.json",
  pretty = TRUE, auto_unbox = TRUE, digits = NA
)

dir.create(
  "../../dev/tables/simulation/binary-calibration",
  recursive = TRUE, showWarnings = FALSE
)
write.csv(
  metric,
  "../../dev/tables/simulation/binary-calibration/summary.csv",
  row.names = FALSE
)
write.csv(
  point$reliability,
  "../../dev/tables/simulation/binary-calibration/reliability.csv",
  row.names = FALSE
)
if (requireNamespace("ggplot2", quietly = TRUE)) {
  reliability <- point$reliability[point$reliability$rows > 0, ]
  plot <- ggplot2::ggplot(
    reliability,
    ggplot2::aes(x = mean_probability, y = event_rate, size = weight)
  ) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
    ggplot2::geom_point(color = "#2C7FB8", alpha = 0.85) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = "Binary primary mixture reliability",
      x = "Mean BB probability",
      y = "Weighted event rate",
      size = "Mixture weight"
    ) +
    ggplot2::theme_minimal(base_size = 11)
  dir.create(
    "../../dev/figures/simulation/binary-calibration",
    recursive = TRUE, showWarnings = FALSE
  )
  ggplot2::ggsave(
    "../../dev/figures/simulation/binary-calibration/reliability.png",
    plot, width = 6, height = 6, dpi = 160
  )
}
cat(
  "Calibration: Brier=", metric$brier_defined,
  " skill=", metric$brier_skill,
  " ECE=", metric$ece_defined,
  " intercept=", metric$calibration_intercept,
  " slope=", metric$calibration_slope,
  " all_pass=", metric$rubric_all_pass, "\n", sep = ""
)
