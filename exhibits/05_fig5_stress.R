# ============================================================================
# Figure 5 --- Stress diagnostics: how interval methods fail at the boundary.
#
# Ten prespecified stress cells probe four failure lanes: very small samples
# with many items, near-zero pair denominators, a near-zero scale
# denominator, and strong local dependence. Two panels share the x axis:
#
# (a) share of scheduled replications that produced a defined interval;
# (b) unconditional coverage (undefined intervals count as misses).
#
# Headline pattern: the BB-based intervals and the NPB percentile stay
# essentially always defined except in the near-zero scale-denominator cell,
# where every method collapses (the estimand itself approaches
# non-definability); the studentized BB, BCa, and delta-method Wald
# additionally collapse in the low-N / high-J cells.
#
# Data: stress_evidence-v1.csv (locked), STRESS_DIAGNOSTIC domain.
# ============================================================================

source("00_common.R")

REASONS <- tibble::tribble(
  ~stress_reason,                                          ~reason_lab,
  "LOW_N_HIGH_J",                                          "Low N,\nhigh J",
  "PAIR_DENOMINATOR_BOUNDARY",                             "Near-zero\npair denom.",
  "PAIR_DENOMINATOR_BOUNDARY_AND_STRONG_LOCAL_DEPENDENCE", "Pair +\ndep.",
  "SCALE_DENOMINATOR_BOUNDARY",                            "Scale\ndenom.",
  "STRONG_LOCAL_DEPENDENCE",                               "Strong local\ndependence"
)

st <- stress_evidence |>
  left_join(REASONS, by = "stress_reason") |>
  mutate(
    reason_lab = factor(reason_lab, levels = REASONS$reason_lab),
    cell_lab = paste0(family, " ", n, "·", j),
    defined_share = defined_n / scheduled_n,
    method = factor(method, levels = levels(METHODS$label))
  )

cell_order <- st |>
  distinct(reason_lab, cell_lab, n, j) |>
  arrange(reason_lab, n, j) |>
  pull(cell_lab) |>
  unique()
st$cell_lab <- factor(st$cell_lab, levels = cell_order)

assert(nrow(st) == 70L, "expected 70 stress rows")
assert_close(min(st$coverage[st$method_id == "P7-FS-WIDTH-RAW-G025-v1"]),
             kn("stress_cal_cov_min"), msg = "stress calibrated min drifted")
assert_close(
  min(st$defined_n[st$method_id == "CMP-ANALYTIC-STUDENTIZED-BB-v1" &
                     st$stress_reason == "LOW_N_HIGH_J"]),
  kn("stress_stud_lownhighj_defined_min"),
  msg = "studentized definedness drifted"
)

DODGE <- position_dodge(width = 0.72)

panel_base <- function(d, yvar, ylab, ybreaks, ylabels, band = FALSE) {
  p <- ggplot(d, aes(x = cell_lab, y = .data[[yvar]],
                     fill = method, shape = method, group = method))
  if (band) {
    p <- p +
      annotate("rect", ymin = BAND_LO, ymax = BAND_HI, xmin = -Inf, xmax = Inf,
               fill = PAL$band, alpha = 0.9) +
      geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
                 color = PAL$ink2)
  }
  p +
    geom_point(position = DODGE, size = 1.45, stroke = 0.42, color = PAL$ink) +
    facet_grid(. ~ reason_lab, scales = "free_x", space = "free_x") +
    scale_fill_manual(values = PAL_METHOD, name = NULL,
                      breaks = as.character(METHODS$label)) +
    scale_shape_manual(
      values = setNames(
        ifelse(METHODS$method_id %in%
                 eligibility$method_id[eligibility$same_gate_eligible], 21, 22),
        as.character(METHODS$label)
      ),
      name = NULL, breaks = as.character(METHODS$label)
    ) +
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
  st, "defined_share", "Defined-interval share",
  ybreaks = c(0, 0.25, 0.5, 0.75, 1),
  ylabels = c("0", ".25", ".50", ".75", "1")
) +
  theme(axis.text.x = element_blank(), legend.position = "none")

p_b <- panel_base(
  st, "coverage", "Unconditional coverage",
  ybreaks = c(0, 0.25, 0.5, 0.75, 0.95),
  ylabels = c("0", ".25", ".50", ".75", ".95"),
  band = TRUE
) +
  theme(legend.position = "bottom",
        legend.margin = margin(t = -1),
        strip.text = element_blank())

fig5 <- p_a / p_b +
  plot_layout(heights = c(1, 1.25)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

save_fig(fig5, "fig5_stress", MM_FULL, 118)
