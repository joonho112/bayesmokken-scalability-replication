# ============================================================================
# 08_osm_figures.R --- online-supplement figures.
#
#   FigF1_cells_all_methods : cell-level coverage, all 7 methods x 22 cells
#   FigF2_lengths           : cell-level mean length, same-gate methods
#   FigG1_srs_sensitivity   : SRS calibrated endpoints across seeds and
#                             draw-count prefixes
# ============================================================================

source("00_common.R")

# ---- F1: all-method cell-level coverage ------------------------------------
reg <- cell_metrics |>
  filter(evaluation_domain == "PRIMARY_REGULAR") |>
  mutate(
    cell_lab = paste0(n, "·", j),
    method = factor(method, levels = rev(levels(METHODS$label)))
  )
cell_levels <- reg |>
  distinct(family, cell_lab, n, j) |>
  arrange(family, n, j) |>
  pull(cell_lab) |>
  unique()
reg$cell_lab <- factor(reg$cell_lab, levels = cell_levels)

f1 <- ggplot(reg, aes(x = cell_lab, y = method, fill = coverage)) +
  geom_tile(color = "white", linewidth = 0.45) +
  geom_text(aes(label = sub("^0?\\.", ".", sprintf("%.3f", coverage)),
                color = coverage < 0.7),
            family = BASE_FAMILY, size = 1.62, show.legend = FALSE) +
  facet_grid(. ~ family, scales = "free_x", space = "free_x") +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = PAL$ink)) +
  scale_fill_gradientn(
    colours = c("#67001F", "#C74632", "#E8A78F", "#F5D3C8",
                "#CBDEEC", "#6BA3C9", "#16639D"),
    values = scales::rescale(c(0.10, 0.5, 0.8, 0.9, 0.94, 0.95, 0.97)),
    limits = c(0.10, 0.97), name = "Coverage",
    breaks = c(0.25, 0.50, 0.75, 0.95),
    labels = c(".25", ".50", ".75", ".95"),
    guide = guide_colourbar(display = "rectangles")
  ) +
  labs(x = expression("Design cell ("*italic(N) %.% italic(J)*")"), y = NULL) +
  theme_pa() +
  theme(
    panel.grid.major = element_blank(),
    axis.text.x = element_text(size = BASE_SIZE - 1.4, angle = 90,
                               vjust = 0.5, hjust = 1),
    axis.text.y = element_text(size = BASE_SIZE - 0.8, color = PAL$ink),
    legend.position = "right",
    legend.key.height = unit(5.4, "mm"),
    legend.key.width = unit(2.6, "mm")
  )
save_fig(f1, "FigF1_cells_all_methods", MM_FULL, 84, dir = FIG_OSM)

# ---- F2: cell-level mean lengths, same-gate methods ------------------------
sg <- reg |>
  filter(method_id %in% c("P7-FS-WIDTH-RAW-G025-v1", "CMP-RAW-BB-EQUAL-TAIL-v1",
                          "CMP-NPB-PERCENTILE-v1")) |>
  mutate(method = factor(method, levels = levels(METHODS$label)))

f2 <- ggplot(sg, aes(x = cell_lab, y = mean_length, fill = method,
                     group = method)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66,
           color = PAL$ink, linewidth = 0.2) +
  facet_grid(. ~ family, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = PAL_METHOD, name = NULL,
                    breaks = as.character(METHODS$label)) +
  labs(x = expression("Design cell ("*italic(N) %.% italic(J)*")"),
       y = "Conditional mean length") +
  theme_pa() +
  theme(
    axis.text.x = element_text(size = BASE_SIZE - 1.4, angle = 90,
                               vjust = 0.5, hjust = 1),
    legend.position = "bottom",
    panel.spacing.x = unit(3, "mm")
  )
save_fig(f2, "FigF2_lengths", MM_FULL, 74, dir = FIG_OSM)

# ---- G1: SRS sensitivity ----------------------------------------------------
emp <- ppsrs_interval[1, ]
seeds <- ppsrs_seed_sens |>
  transmute(lab = paste0("seed ", seed), lower = calibrated_lower,
            upper = calibrated_upper, group = "Independent seeds (50,000 draws)")
draws_s <- ppsrs_draw_sens |>
  transmute(lab = paste0(format(draws, big.mark = ","), " draws"),
            lower = calibrated_lower, upper = calibrated_upper,
            group = "Draw-count prefixes (seed 2026072611)")
sens <- bind_rows(seeds, draws_s) |>
  mutate(lab = factor(lab, levels = rev(unique(lab))))

f3 <- ggplot(sens, aes(y = lab)) +
  geom_vline(xintercept = c(emp$calibrated_lower, emp$calibrated_upper),
             linetype = "22", linewidth = 0.35, color = PAL$ink3) +
  geom_segment(aes(x = lower, xend = upper, yend = lab),
               linewidth = 1.6, color = PAL$calibrated, lineend = "butt") +
  geom_point(aes(x = lower), shape = "|", size = 2.6, color = PAL$calibrated) +
  geom_point(aes(x = upper), shape = "|", size = 2.6, color = PAL$calibrated) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y",
             labeller = label_wrap_gen(34)) +
  scale_x_continuous(limits = c(0.096, 0.168),
                     breaks = c(0.10, 0.12, 0.14, 0.16),
                     labels = c(".10", ".12", ".14", ".16")) +
  labs(x = expression("Calibrated 95% interval for scale"~italic(H)), y = NULL) +
  theme_pa() +
  theme(strip.text.y = element_text(angle = 0, hjust = 0,
                                    size = BASE_SIZE - 0.8))
save_fig(f3, "FigG1_srs_sensitivity", MM_MID, 66, dir = FIG_OSM)
