# ============================================================================
# Figure 4 --- Where the calibration matters: the 22 primary regular cells.
#
# For each regular design cell (N x J x target H), the raw equal-tail BB
# coverage (open) is connected to the calibrated coverage (filled). The
# lift is largest in the smallest samples and vanishes as N grows -- the
# O(n^-1) geometry of the correction, visible cell by cell.
#
# Comparator cell-level detail lives in the OSM (Figure F2); this figure
# isolates the raw -> calibrated mechanism.
#
# Data: cell_metrics-v1.csv (locked), PRIMARY_REGULAR domain only.
# Cell MCSE for a single coverage proportion at 4,000 replications is
# about .0035 at p = .95; shown as light error bars on the calibrated point.
# ============================================================================

source("00_common.R")

reg <- cell_metrics |>
  filter(evaluation_domain == "PRIMARY_REGULAR",
         method_id %in% c("P7-FS-WIDTH-RAW-G025-v1", "CMP-RAW-BB-EQUAL-TAIL-v1")) |>
  mutate(
    which = ifelse(method_id == "P7-FS-WIDTH-RAW-G025-v1", "calibrated", "raw"),
    cell_lab = paste0(n, "·", j),
    mcse_cell = sqrt(pmax(coverage * (1 - coverage), 1e-12) / scheduled_n)
  )

# order cells within family by N then J
cell_levels <- reg |>
  distinct(family, cell_lab, n, j) |>
  arrange(family, n, j) |>
  pull(cell_lab) |>
  unique()
reg$cell_lab <- factor(reg$cell_lab, levels = cell_levels)

wide <- reg |>
  select(family, cell_lab, n, j, which, coverage, mcse_cell) |>
  pivot_wider(names_from = which, values_from = c(coverage, mcse_cell))

assert(nrow(wide) == 22L, "expected 22 regular cells")
assert_close(min(wide$coverage_calibrated), kn("regcell_cal_cov_min"),
             msg = "regular-cell calibrated min drifted")
assert_close(min(wide$coverage_raw), kn("regcell_raw_cov_min"),
             msg = "regular-cell raw min drifted")

# NOTE: the frozen equivalence band [.925, .975] contains this whole axis
# range, so shading it here would tint the entire panel; the caption states
# that every displayed cell lies inside the band.
fig4 <- ggplot(wide, aes(x = cell_lab)) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_segment(aes(xend = cell_lab, y = coverage_raw, yend = coverage_calibrated),
               linewidth = 0.7, color = PAL$ink3, alpha = 0.85) +
  geom_errorbar(aes(ymin = coverage_calibrated - mcse_cell_calibrated,
                    ymax = coverage_calibrated + mcse_cell_calibrated),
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
    limits = c(0.925, 0.9675),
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

save_fig(fig4, "fig4_cells", MM_FULL, 74)
