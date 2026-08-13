# ============================================================================
# Figure 6 --- Empirical illustration: the 11-item Scientific Reasoning Scale
# (SRS) Italian administration (n = 337 complete cases).
#
# (a) Fixed-item descriptives: proportion answering in the keyed direction,
#     p(1), and the descriptive item coefficients H_i. No item received a
#     calibrated interval and no item was selected or deleted.
# (b) All 55 descriptive pair coefficients H_ij. Five pairs are negative;
#     SRS8-SRS10 is the strongest pair.
# (c) The 50,000-draw BB distribution of scale H with the raw and calibrated
#     95% intervals. The conventional .30 reference is descriptive only.
#
# Data: locked artifacts in codebase/research/v3/empirical-ppsrs/artifacts.
# ============================================================================

source("00_common.R")

ITEMS <- paste0("SRS", 1:11)

items <- ppsrs_items |>
  mutate(item = factor(item, levels = rev(ITEMS)))
assert_close(max(items$H_i), kn("ppsrs_item_h_max"), msg = "item H max drifted")
assert_close(min(items$H_i), kn("ppsrs_item_h_min"), msg = "item H min drifted")

pairs <- ppsrs_pairs |>
  mutate(
    item_i = factor(item_i, levels = ITEMS),
    item_j = factor(item_j, levels = rev(ITEMS))
  )
assert(sum(pairs$H_ij < 0) == kn("ppsrs_pair_negative_n"), "negative pair count drifted")
assert_close(max(pairs$H_ij), kn("ppsrs_pair_h_max"), msg = "pair H max drifted")

draws <- readRDS(ppsrs_draws_path)
assert(nrow(draws) == 50000L, "draw count changed")
emp <- ppsrs_interval[1, ]
assert_close(emp$point_estimate, kn("ppsrs_h"), msg = "PPSRS point drifted")
assert_close(emp$calibrated_lower, kn("ppsrs_cal_lower"), msg = "cal lower drifted")
assert_close(emp$calibrated_upper, kn("ppsrs_cal_upper"), msg = "cal upper drifted")

# ---- (a) item descriptives --------------------------------------------------
p_margin <- ggplot(items, aes(y = item, x = p_1)) +
  geom_segment(aes(x = 0, xend = p_1, yend = item),
               linewidth = 0.5, color = PAL$ink3) +
  geom_point(size = 1.7, shape = 21, fill = "grey65", color = PAL$ink,
             stroke = 0.45) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = c("0", ".5", "1"),
                     expand = expansion(mult = c(0, 0.04))) +
  labs(x = expression(italic(p)[1]~"(keyed)"), y = NULL) +
  theme_pa() +
  theme(axis.text.y = element_text(size = BASE_SIZE - 0.6, color = PAL$ink))

p_itemh <- ggplot(items, aes(y = item, x = H_i)) +
  geom_vline(xintercept = H_REF, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_segment(aes(x = 0, xend = H_i, yend = item),
               linewidth = 0.5, color = PAL$sky) +
  geom_point(size = 1.9, shape = 21, fill = PAL$blue, color = PAL$ink,
             stroke = 0.45) +
  annotate("text", x = H_REF, y = 11.45, label = ".30",
           family = BASE_FAMILY, size = 2.35, color = PAL$ink2, hjust = -0.15) +
  scale_x_continuous(limits = c(0, 0.35), breaks = c(0, 0.1, 0.2, 0.3),
                     labels = c("0", ".1", ".2", ".3"),
                     expand = expansion(mult = c(0, 0.04))) +
  coord_cartesian(clip = "off") +
  labs(x = expression("Item"~italic(H)[italic(i)]~"(descriptive)"), y = NULL) +
  theme_pa() +
  theme(axis.text.y = element_blank())

# ---- (b) pair heatmap -------------------------------------------------------
p_pairs <- ggplot(pairs, aes(x = item_i, y = item_j, fill = H_ij)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = fmt_h(H_ij, 2),
                color = abs(H_ij) > 0.45),
            family = BASE_FAMILY, size = 1.72, show.legend = FALSE) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = PAL$ink2)) +
  scale_fill_gradient2(
    low = "#8C3B00", mid = "#F7F5F2", high = "#084571",
    midpoint = 0, limits = c(-0.10, 0.66),
    breaks = c(0, 0.3, 0.6), labels = c("0", ".3", ".6"),
    name = expression(italic(H)[italic(ij)])
  ) +
  scale_x_discrete(position = "bottom") +
  labs(x = NULL, y = NULL) +
  theme_pa() +
  theme(
    panel.grid.major = element_blank(),
    axis.text.x = element_text(size = BASE_SIZE - 1.6, angle = 90,
                               vjust = 0.5, hjust = 1),
    axis.text.y = element_text(size = BASE_SIZE - 1.6),
    legend.position = "right",
    legend.key.height = unit(5.2, "mm"),
    legend.key.width = unit(2.6, "mm")
  )

# ---- (c) BB distribution with intervals ------------------------------------
dens <- density(draws$scale_H, adjust = 1.1)
dmax <- max(dens$y)
dd <- data.frame(x = dens$x, y = dens$y) |>
  filter(x >= 0.075, x <= 0.335)

iv <- data.frame(
  which = factor(c("Calibrated 95% CI", "Raw equal-tail 95%"),
                 levels = c("Calibrated 95% CI", "Raw equal-tail 95%")),
  lower = c(emp$calibrated_lower, emp$raw_lower),
  upper = c(emp$calibrated_upper, emp$raw_upper),
  y = c(-0.115, -0.055) * dmax,
  col = c(PAL$calibrated, PAL$raw)
)

p_dens <- ggplot(dd, aes(x, y)) +
  geom_area(fill = PAL$sky, alpha = 0.30) +
  geom_line(color = PAL$blue, linewidth = 0.55) +
  geom_vline(xintercept = emp$point_estimate, linewidth = 0.45,
             color = PAL$ink) +
  geom_vline(xintercept = H_REF, linetype = "22", linewidth = 0.4,
             color = PAL$ink2) +
  geom_segment(data = iv, aes(x = lower, xend = upper, y = y, yend = y),
               linewidth = 1.5, color = iv$col, lineend = "butt") +
  geom_segment(data = iv,
               aes(x = lower, xend = lower, y = y - 0.028 * dmax,
                   yend = y + 0.028 * dmax), linewidth = 0.55, color = iv$col) +
  geom_segment(data = iv,
               aes(x = upper, xend = upper, y = y - 0.028 * dmax,
                   yend = y + 0.028 * dmax), linewidth = 0.55, color = iv$col) +
  annotate("text", x = iv$upper + 0.005, y = iv$y,
           label = as.character(iv$which), family = BASE_FAMILY,
           size = 2.5, hjust = 0, color = iv$col) +
  annotate("text", x = emp$point_estimate + 0.0035, y = 1.045 * dmax,
           label = paste0("hat(italic(H)) == '", fmt_h(emp$point_estimate, 4), "'"),
           parse = TRUE, family = BASE_FAMILY, size = 2.7, color = PAL$ink,
           hjust = 0) +
  annotate("text", x = H_REF, y = 1.045 * dmax,
           label = "conventional .30 reference\n(descriptive only)",
           family = BASE_FAMILY, size = 2.35, color = PAL$ink2, hjust = 0.5,
           lineheight = 0.95) +
  annotate("text", x = 0.232, y = 0.60 * dmax,
           label = paste0(
             "width calibration: each half-width × (1 + .25/√337) = ",
             sprintf("%.4f", emp$width_multiplier)
           ),
           family = BASE_FAMILY, size = 2.45, color = PAL$ink2, hjust = 0.5) +
  scale_x_continuous(limits = c(0.075, 0.335),
                     breaks = c(0.10, 0.15, 0.20, 0.25, 0.30),
                     labels = c(".10", ".15", ".20", ".25", ".30"),
                     expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(expand = expansion(mult = c(0.04, 0.10))) +
  coord_cartesian(clip = "off") +
  labs(x = expression("Scale"~italic(H)),
       y = "BB draw density") +
  theme_pa() +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())

# ---- compose ----------------------------------------------------------------
top <- (p_margin + p_itemh + plot_layout(widths = c(0.8, 1.15))) |
  p_pairs
top <- top + plot_layout(widths = c(1, 1.15))

fig6 <- (top / p_dens) +
  plot_layout(heights = c(1.15, 1)) +
  plot_annotation(tag_levels = list(c("(a)", "", "(b)", "(c)")))

save_fig(fig6, "fig6_srs", MM_FULL, 122)
