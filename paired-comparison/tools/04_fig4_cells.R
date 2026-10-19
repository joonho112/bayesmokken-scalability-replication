# ============================================================================
# Figure 4 --- Cell-level behavior in the 22 primary regular cells of the
# paired comparison.
#
# (a) Raw equal-tail BB coverage (open) connected to calibrated coverage
#     (filled), cell by cell; MCSE bars on the calibrated point.
# (b) Paired coverage differences, calibrated minus comparator (raw BB, NPB
#     percentile, NPB BCa), with pointwise 95% Monte Carlo intervals.
# (c) Common-defined mean-length ratios, calibrated / comparator, for the
#     NPB percentile and NPB BCa intervals.
#
# Data: core-cells.csv and core-paired.csv (module A).
# ============================================================================

source(file.path(dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "",
  grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]), fixed = TRUE))),
  "00_common.R"))

reg <- core_cells |>
  filter(evaluation_domain == "PRIMARY_REGULAR",
         method_id %in% c("V4-BB-CAL-G025-T8-v1", "V4-BB-ET-T8-v1")) |>
  mutate(which = ifelse(method_id == "V4-BB-CAL-G025-T8-v1", "calibrated", "raw")) |>
  order_cells()

wide <- reg |>
  select(family, cell_lab, n, J, which, coverage, coverage_mcse) |>
  pivot_wider(names_from = which, values_from = c(coverage, coverage_mcse))
assert(nrow(wide) == 22L, "expected 22 regular cells")
assert_close(min(wide$coverage_calibrated), kn("fresh_regcell_cal_cov_min"),
             msg = "regular-cell calibrated min drifted")
assert_close(min(wide$coverage_raw), kn("fresh_regcell_raw_cov_min"),
             msg = "regular-cell raw min drifted")

# ---- (a) lift plot -----------------------------------------------------------
p_a <- ggplot(wide, aes(x = cell_lab)) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_segment(aes(xend = cell_lab, y = coverage_raw, yend = coverage_calibrated),
               linewidth = 0.7, color = PAL$ink3, alpha = 0.85) +
  geom_errorbar(aes(ymin = coverage_calibrated - coverage_mcse_calibrated,
                    ymax = coverage_calibrated + coverage_mcse_calibrated),
                width = 0, linewidth = 0.35, color = PAL$blue, alpha = 0.45) +
  geom_point(aes(y = coverage_raw, fill = "Raw equal-tail BB"),
             shape = 21, size = 1.7, stroke = 0.5, color = PAL$ink) +
  geom_point(aes(y = coverage_calibrated, fill = "Calibrated BB (proposed)"),
             shape = 21, size = 1.9, stroke = 0.5, color = PAL$ink) +
  facet_grid(. ~ family, scales = "free_x", space = "free_x") +
  scale_fill_manual(
    values = c(`Calibrated BB (proposed)` = PAL$calibrated,
               `Raw equal-tail BB` = PAL$raw),
    breaks = c("Calibrated BB (proposed)", "Raw equal-tail BB"),
    name = NULL
  ) +
  scale_y_continuous(
    limits = c(0.924, 0.962),
    breaks = c(0.93, 0.94, 0.95, 0.96),
    labels = c(".93", ".94", ".95", ".96")
  ) +
  labs(x = expression(paste("Design cell (", italic(N) %.% italic(J), ", ordered by sample size)")),
       y = "Unconditional coverage") +
  theme_pa() +
  theme(
    axis.text.x = element_text(size = BASE_SIZE - 1.4, angle = 90,
                               vjust = 0.5, hjust = 1),
    legend.position = "bottom",
    legend.margin = margin(t = -2),
    panel.spacing.x = unit(3, "mm")
  )

# ---- (b) paired gains and (c) length ratios --------------------------------
CMP <- c("V4-BB-ET-T8-v1", "V4-NPB-ET-T8-v1", "V4-NPB-BCA-BOOT-v1")
pr <- core_paired |>
  filter(evaluation_domain == "PRIMARY_REGULAR", right_method_id %in% CMP) |>
  mutate(
    comparator = factor(as.character(comparator),
                        levels = as.character(method_label(CMP))),
    row_lab = paste0(family, " ", cell_lab)
  )
row_levels <- pr |>
  distinct(family, n, J, row_lab) |>
  arrange(family, n, J) |>
  pull(row_lab)
pr$row_lab <- factor(pr$row_lab, levels = rev(row_levels))
assert(nrow(pr) == 66L, "expected 22 cells x 3 comparators")

gain_overall <- core_paired_agg |>
  filter(evaluation_domain == "PRIMARY_REGULAR", !grepl("^DGP-", family_group),
         right_method_id == "V4-BB-ET-T8-v1")
assert_close(100 * gain_overall$coverage_difference, kn("fresh_gain_RawBB_overall_pp"),
             tol = 1e-6, msg = "overall raw gain drifted")

PAL_CMP <- setNames(METHODS$color[match(CMP, METHODS$method_id)],
                    as.character(method_label(CMP)))
DODGE <- position_dodge(width = 0.62)

p_b <- ggplot(pr, aes(y = row_lab, x = 100 * coverage_difference,
                      color = comparator, group = comparator)) +
  geom_vline(xintercept = 0, linetype = "22", linewidth = 0.35, color = PAL$ink2) +
  geom_errorbar(aes(xmin = 100 * coverage_difference_MC_lower,
                    xmax = 100 * coverage_difference_MC_upper),
                orientation = "y", width = 0, linewidth = 0.4, position = DODGE,
                alpha = 0.8) +
  geom_point(aes(fill = comparator), shape = 21, size = 1.5, stroke = 0.4,
             color = PAL$ink, position = DODGE) +
  scale_color_manual(values = PAL_CMP, name = "Calibrated BB minus") +
  scale_fill_manual(values = PAL_CMP, name = "Calibrated BB minus") +
  scale_x_continuous(breaks = seq(-1.5, 1.5, 0.5),
                     labels = function(z) paste0(ifelse(z > 0, "+", ""), formatC(z, format = "f", digits = 1))) +
  labs(x = "Coverage difference (percentage points)", y = NULL) +
  theme_pa() +
  theme(
    axis.text.y = element_text(size = BASE_SIZE - 1.4, color = PAL$ink),
    legend.position = "bottom",
    legend.title = element_text(size = BASE_SIZE - 0.6),
    legend.margin = margin(t = -2)
  )

lr <- pr |> filter(right_method_id != "V4-BB-ET-T8-v1")
p_c <- ggplot(lr, aes(y = row_lab, x = common_length_ratio,
                      color = comparator, group = comparator)) +
  geom_vline(xintercept = 1, linetype = "22", linewidth = 0.35, color = PAL$ink2) +
  geom_point(aes(fill = comparator), shape = 21, size = 1.5, stroke = 0.4,
             color = PAL$ink, position = position_dodge(width = 0.5)) +
  scale_color_manual(values = PAL_CMP, guide = "none") +
  scale_fill_manual(values = PAL_CMP, guide = "none") +
  scale_x_continuous(breaks = c(0.95, 0.975, 1.0, 1.025),
                     labels = c(".950", ".975", "1.000", "1.025")) +
  labs(x = "Mean length ratio, calibrated / comparator", y = NULL) +
  theme_pa() +
  theme(axis.text.y = element_blank())

bottom <- (p_b + p_c) + plot_layout(widths = c(1.35, 1))
fig4 <- (p_a / bottom) +
  plot_layout(heights = c(0.82, 1.55)) +
  plot_annotation(tag_levels = list(c("(a)", "(b)", "(c)")))

save_fig(fig4, "fig4_cells", MM_FULL, 172)
