# ============================================================================
# Figure 5 --- Stress diagnostics for the six standard intervals (paired
# comparison on fresh samples, 10 prespecified stress cells).
#
# (a) share of scheduled replications that produced a defined interval;
# (b) unconditional coverage (undefined intervals count as misses).
#
# Lanes: very small samples with many items; near-zero pair denominators
# (LMCI and AQNE, and the CLDM cell whose historical "combined" label has no
# effective local contribution); a near-zero scale denominator; and strong
# local dependence.
#
# Data: core-cells.csv (module A, STRESS_DIAGNOSTIC) with lane labels from
# the historical stress registry (stress-audit.csv).
# ============================================================================

source(file.path(dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "",
  grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]), fixed = TRUE))),
  "00_common.R"))

REASONS <- tibble::tribble(
  ~stress_reason,                                          ~reason_lab,
  "LOW_N_HIGH_J",                                          "Low N,\nhigh J",
  "PAIR_DENOMINATOR_BOUNDARY",                             "Near-zero\npair denom.",
  "PAIR_DENOMINATOR_BOUNDARY_AND_STRONG_LOCAL_DEPENDENCE", "Pair denom.\n(CLDM)",
  "SCALE_DENOMINATOR_BOUNDARY",                            "Scale\ndenom.",
  "STRONG_LOCAL_DEPENDENCE",                               "Strong local\ndependence"
)

st <- core_cells |>
  filter(evaluation_domain == "STRESS_DIAGNOSTIC", method_id %in% STANDARD_IDS) |>
  left_join(stress_reasons, by = c("family", "n", "J")) |>
  left_join(REASONS, by = "stress_reason") |>
  mutate(
    reason_lab = factor(reason_lab, levels = REASONS$reason_lab),
    cell_lab2 = paste0(family, " ", n, "·", J),
    method = factor(as.character(method), levels = as.character(METHODS$label[METHODS$standard]))
  )
assert(nrow(st) == 60L, "expected 10 stress cells x 6 methods")
assert(!anyNA(st$reason_lab), "stress lane join lost rows")

cell_order <- st |>
  distinct(reason_lab, cell_lab2, n, J) |>
  arrange(reason_lab, n, J) |>
  pull(cell_lab2) |>
  unique()
st$cell_lab2 <- factor(st$cell_lab2, levels = cell_order)

assert_close(
  st$coverage[st$family == "CLDM" & st$n == 120 & st$method_id == "V4-BB-CAL-G025-T8-v1"],
  kn("fresh_stress_CLDM120x3_cov_CalibratedBB"), msg = "CLDM 120x3 calibrated drifted")
assert_close(
  st$interval_yield[st$family == "HMTC" & st$n == 120 & st$method_id == "V4-BB-CAL-G025-T8-v1"],
  kn("fresh_stress_HMTC120x3_yield_CalibratedBB"), msg = "HMTC 120x3 yield drifted")

DODGE <- position_dodge(width = 0.72)
SHAPES <- setNames(c(21, 21, 21, 21, 22, 22), as.character(METHODS$label[METHODS$standard]))

panel_base <- function(d, yvar, ylab, ybreaks, ylabels, nominal = FALSE) {
  p <- ggplot(d, aes(x = cell_lab2, y = .data[[yvar]],
                     fill = method, shape = method, group = method))
  if (nominal) {
    p <- p + geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
                        color = PAL$ink2)
  }
  p +
    geom_point(position = DODGE, size = 1.55, stroke = 0.42, color = PAL$ink) +
    facet_grid(. ~ reason_lab, scales = "free_x", space = "free_x") +
    scale_fill_manual(values = PAL_METHOD, name = NULL,
                      breaks = as.character(METHODS$label[METHODS$standard])) +
    scale_shape_manual(values = SHAPES, name = NULL,
                       breaks = as.character(METHODS$label[METHODS$standard])) +
    scale_y_continuous(breaks = ybreaks, labels = ylabels,
                       limits = range(c(ybreaks, 0, 1)),
                       expand = expansion(mult = c(0.03, 0.04))) +
    labs(x = NULL, y = ylab) +
    theme_pa() +
    theme(
      panel.spacing.x = unit(2.6, "mm"),
      strip.text = element_text(size = BASE_SIZE - 0.6, face = "bold",
                                hjust = 0, lineheight = 0.95),
      axis.text.x = element_text(size = BASE_SIZE - 1.4, angle = 90,
                                 vjust = 0.5, hjust = 1)
    )
}

p_a <- panel_base(
  st, "interval_yield", "Defined-interval share",
  ybreaks = c(0, 0.25, 0.5, 0.75, 1),
  ylabels = c("0", ".25", ".50", ".75", "1")
) +
  theme(axis.text.x = element_blank(), legend.position = "none")

p_b <- panel_base(
  st, "coverage", "Unconditional coverage",
  ybreaks = c(0, 0.25, 0.5, 0.75, 0.95),
  ylabels = c("0", ".25", ".50", ".75", ".95"),
  nominal = TRUE
) +
  theme(legend.position = "bottom",
        legend.margin = margin(t = -1),
        strip.text = element_blank())

fig5 <- p_a / p_b +
  plot_layout(heights = c(1, 1.25)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

save_fig(fig5, "fig5_stress", MM_FULL, 118)
