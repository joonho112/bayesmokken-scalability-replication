# Rebuild the corrected historical v7 display from manuscript saved results.
# The scientific recipe is the original seven-method heatmap; only its colourbar
# display and portable input/output locations differ. See the provenance record.
self <- normalizePath(gsub("~+~", " ", sub("^--file=", "",
  grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]), fixed = TRUE))
ROOT <- dirname(dirname(self))
source(file.path(ROOT, "tools", "historical-v3-style.R"))
FIG_MAIN <- file.path(ROOT, "figures")
dir.create(file.path(FIG_MAIN, "historical"), recursive = TRUE, showWarnings = FALSE)
cell_metrics <- read_locked_csv(file.path(ROOT, "data", "historical-sf04-cell_metrics-v1.csv")) |>
  mutate(coverage = hx(unconditional_coverage), method = method_label(method_id),
         family = family_short(family_id))
# Coordinates are identifiers recorded in each immutable saved-result row.
cell_metrics$n <- as.integer(sub(".*__N([0-9]+)__J.*", "\\1", cell_metrics$cell_id))
cell_metrics$j <- as.integer(sub(".*__J([0-9]+)__H.*", "\\1", cell_metrics$cell_id))
stopifnot(nrow(cell_metrics) == 224L, !anyNA(cell_metrics$n), !anyNA(cell_metrics$j))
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
save_fig(f1, "FigH_cells_sf04", MM_FULL, 84, dir = file.path(FIG_MAIN, "historical"))

