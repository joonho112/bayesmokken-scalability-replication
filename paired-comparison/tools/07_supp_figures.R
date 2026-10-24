# ============================================================================
# 07_supp_figures.R --- online-supplement figures for the paired comparison.
#
#   FigF4_fresh_cells_all_methods : cell-level coverage, 8 methods x 22 regular
#                                   cells (six standard + two screened
#                                   diagnostics), fresh samples
#   FigF5_matched_ties            : modules B (matched N / J cuts) and C
#                                   (designated-pair gaps, exact ties)
#
# The historical-stage figures (v3 Figures 3, F.1, F.2) are carried over as
# figures/historical/*.pdf without regeneration.
# ============================================================================

source(file.path(dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "",
  grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]), fixed = TRUE))),
  "00_common.R"))

# ---- F4: all-method cell-level coverage (fresh regular) ----------------------
reg <- core_cells |>
  filter(evaluation_domain == "PRIMARY_REGULAR") |>
  order_cells() |>
  mutate(method = factor(as.character(method), levels = rev(as.character(METHODS$label))))

f4 <- ggplot(reg, aes(x = cell_lab, y = method, fill = coverage)) +
  geom_tile(color = "white", linewidth = 0.45) +
  geom_text(aes(label = sub("^0?\\.", ".", sprintf("%.3f", coverage)),
                color = coverage < 0.7),
            family = BASE_FAMILY, size = 1.9, show.legend = FALSE) +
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
# (F4 is written at the end, after every assertion of this script has passed.)

# ---- F5: matched cuts (B) and designated gaps (C) -----------------------------
b <- read_data("B-all-method-cells.csv") |>
  filter(method_id %in% STANDARD_IDS) |>
  mutate(n = as.integer(n), J = as.integer(J), coverage = num(coverage),
         coverage_mcse = num(coverage_mcse),
         family = family_short(family_id), method = method_label(method_id),
         cut = ifelse(J == 10, paste0("N = ", n), paste0("J = ", J)),
         cut = factor(cut, levels = c("N = 60", "N = 200", "N = 500", "J = 3", "J = 20")),
         panel = ifelse(J == 10, "Sample size (J = 10)", "Item count (N = 200)"),
         panel = factor(panel, levels = c("Sample size (J = 10)", "Item count (N = 200)")))
b <- bind_rows(
  b |> filter(J == 10),
  b |> filter(n == 200) |> mutate(cut = factor(paste0("J = ", J), levels = c("J = 3", "J = 10", "J = 20")),
                                  panel = factor("Item count (N = 200)", levels = levels(b$panel)))
) |>
  mutate(method = factor(as.character(method), levels = as.character(METHODS$label[METHODS$standard])),
         cut = factor(as.character(cut), levels = c("N = 60", "N = 200", "N = 500", "J = 3", "J = 10", "J = 20")))
assert(nrow(b) == 72L, "module B rows (6 methods x (6 + 6) cut rows) drifted")

cc <- read_data("C-all-method-cells.csv") |>
  filter(method_id %in% STANDARD_IDS) |>
  mutate(n = as.integer(n), g = num(target_standardized_gap), coverage = num(coverage),
         coverage_mcse = num(coverage_mcse),
         family = family_short(family_id), method = method_label(method_id),
         method = factor(as.character(method), levels = as.character(METHODS$label[METHODS$standard])),
         g_lab = factor(paste0("g = ", fmt_h(g, 1)), levels = c("g = .0", "g = .5", "g = 2.0")),
         n_lab = factor(paste0("N = ", n), levels = c("N = 100", "N = 500")))
assert(nrow(cc) == 72L, "module C rows drifted")

DODGE <- position_dodge(width = 0.62)
SHAPES <- setNames(c(21, 21, 21, 21, 22, 22), as.character(METHODS$label[METHODS$standard]))

p_b <- ggplot(b, aes(x = cut, y = coverage, fill = method, shape = method, group = method)) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35, color = PAL$ink2) +
  geom_errorbar(aes(ymin = coverage - coverage_mcse, ymax = coverage + coverage_mcse,
                    color = method), width = 0, linewidth = 0.35, position = DODGE,
                show.legend = FALSE) +
  geom_point(position = DODGE, size = 1.5, stroke = 0.42, color = PAL$ink) +
  facet_grid(family ~ panel, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = PAL_METHOD, name = NULL) +
  scale_color_manual(values = PAL_METHOD, name = NULL) +
  scale_shape_manual(values = SHAPES, name = NULL) +
  scale_y_continuous(limits = c(0.93, 0.962), breaks = c(0.93, 0.94, 0.95, 0.96),
                     labels = c(".93", ".94", ".95", ".96")) +
  labs(x = NULL, y = "Unconditional coverage") +
  theme_pa() +
  theme(legend.position = "bottom", panel.spacing.x = unit(3, "mm"))

p_c <- ggplot(cc, aes(x = g_lab, y = coverage, fill = method, shape = method, group = method)) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35, color = PAL$ink2) +
  geom_errorbar(aes(ymin = coverage - coverage_mcse, ymax = coverage + coverage_mcse,
                    color = method), width = 0, linewidth = 0.35, position = DODGE,
                show.legend = FALSE) +
  geom_point(position = DODGE, size = 1.5, stroke = 0.42, color = PAL$ink) +
  facet_grid(family ~ n_lab) +
  scale_fill_manual(values = PAL_METHOD, name = NULL) +
  scale_color_manual(values = PAL_METHOD, name = NULL) +
  scale_shape_manual(values = SHAPES, name = NULL) +
  scale_y_continuous(limits = c(0.93, 0.962), breaks = c(0.93, 0.94, 0.95, 0.96),
                     labels = c(".93", ".94", ".95", ".96")) +
  labs(x = "Designated-pair standardized gap", y = NULL) +
  theme_pa() +
  theme(legend.position = "none", panel.spacing.x = unit(3, "mm"))

f5 <- (p_b | p_c) + plot_layout(widths = c(1.25, 1), guides = "collect") &
  theme(legend.position = "bottom")
f5 <- f5 + plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

# ---- write both figures only now: every assertion above has passed ----------
save_fig(f4, "FigF4_fresh_cells_all_methods", MM_FULL, 100)
save_fig(f5, "FigF5_matched_ties", MM_FULL, 100)
