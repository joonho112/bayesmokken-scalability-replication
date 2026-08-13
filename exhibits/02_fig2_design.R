# ============================================================================
# Figure 2 --- The confirmatory evaluation design at a glance.
#
# v3 layout revision (2026-08-12, author feedback): panel (b)'s legend moves
# from the right side to the bottom so that all three rows use the full text
# width, and row (a) receives a larger height share. Content unchanged; the
# same locked artifacts and ledger assertions feed every mark.
#
# (a) The four frozen DGP mechanisms (illustrative parameter settings; the
#     locked cell parameters live in the evaluation-charter registries):
#       LMCI  latent monotone conditional independence (2PL-type curves)
#       HMTC  two-class margin-controlled Bernoulli (margins held exactly)
#       AQNE  finite classes with item-specific, nonexchangeable quality
#       CLDM  global class signal + local residual dependence blocks
# (b) The 8 N x J design points shared by all families, with target
#     population H and the regular / stress allocation.
# (c) The frozen chronology: training -> held-out selection -> public lock
#     -> fresh untouched test -> empirical application.
#
# Quantitative claims in the paper never come from panel (a); it is a
# faithful schematic of the registered mechanism classes.
# ============================================================================

source("00_common.R")

# ---------------------------------------------------------------------------
# (a) mechanism gallery
# ---------------------------------------------------------------------------
logit_inv <- function(x) 1 / (1 + exp(-x))

# LMCI: monotone logistic curves, item-specific location/slope
lmci <- expand.grid(theta = seq(-3, 3, length.out = 121), j = 1:5) |>
  mutate(
    b = c(-1.6, -0.8, 0, 0.8, 1.6)[j],
    a = c(0.9, 1.5, 1.1, 1.7, 1.3)[j],
    p = logit_inv(b + a * theta)
  )
p_lmci <- ggplot(lmci, aes(theta, p, group = j, color = factor(j))) +
  geom_line(linewidth = 0.55, show.legend = FALSE) +
  scale_color_manual(values = colorRampPalette(c("#9CC2DC", "#084571"))(5)) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = c("0", ".5", "1")) +
  scale_x_continuous(breaks = c(-2, 0, 2)) +
  labs(x = expression(theta), y = expression(italic(P)(italic(Y)[j] == 1)),
       subtitle = "LMCI") +
  theme_pa() +
  theme(plot.subtitle = element_text(size = BASE_SIZE + 0.2, face = "bold",
                                     color = PAL$ink))

# HMTC: exact margins q_j, two latent classes shift response prob.
hmtc <- tibble::tibble(
  j = 1:6,
  q = c(0.25, 0.38, 0.50, 0.62, 0.74, 0.85),
  d = c(0.14, -0.11, 0.15, -0.12, 0.13, -0.10)
) |>
  mutate(pi = 0.35, p1 = q + d * (1 - pi), p0 = q - d * pi)
p_hmtc <- ggplot(hmtc, aes(x = j)) +
  geom_segment(aes(xend = j, y = p0, yend = p1), linewidth = 0.5,
               color = PAL$ink3) +
  geom_point(aes(y = p1), shape = 24, size = 1.55, fill = "#084571",
             color = PAL$ink, stroke = 0.4) +
  geom_point(aes(y = p0), shape = 25, size = 1.55, fill = "#9CC2DC",
             color = PAL$ink, stroke = 0.4) +
  geom_point(aes(y = q), shape = 21, size = 1.9, fill = "white",
             color = PAL$ink, stroke = 0.55) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = c("0", ".5", "1")) +
  scale_x_continuous(breaks = 1:6) +
  labs(x = "Item", y = expression(italic(P)(italic(Y)[j] == 1)),
       subtitle = "HMTC") +
  theme_pa() +
  theme(plot.subtitle = element_text(size = BASE_SIZE + 0.2, face = "bold",
                                     color = PAL$ink))

# AQNE: class-conditional item profiles, asymmetric quality
aqne <- expand.grid(j = 1:6, c = 1:3) |>
  mutate(
    b = c(-1.2, 0.4, -0.6, 1.0, -0.2, 0.7)[j],
    a = c(1.8, 0.6, 1.2, 0.5, 1.5, 0.8)[j],
    z = c(-1.1, 0.1, 1.2)[c],
    p = logit_inv(b + a * z)
  )
p_aqne <- ggplot(aqne, aes(j, p, group = c)) +
  geom_line(aes(color = factor(c)), linewidth = 0.55, show.legend = FALSE) +
  geom_point(aes(fill = factor(c)), shape = 21, size = 1.55,
             color = PAL$ink, stroke = 0.4, show.legend = FALSE) +
  scale_color_manual(values = c("#9CC2DC", "#3D82B4", "#084571")) +
  scale_fill_manual(values = c("#9CC2DC", "#3D82B4", "#084571")) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = c("0", ".5", "1")) +
  scale_x_continuous(breaks = 1:6) +
  labs(x = "Item", y = expression(italic(P)(italic(Y)[j] == 1~"|"~italic(C))),
       subtitle = "AQNE") +
  theme_pa() +
  theme(plot.subtitle = element_text(size = BASE_SIZE + 0.2, face = "bold",
                                     color = PAL$ink))

# CLDM: global signal + local residual blocks (adjacency schematic)
cldm_grid <- expand.grid(i = 1:8, j = 1:8) |>
  filter(i < j) |>
  mutate(
    block = case_when(
      (i == 1 & j == 2) | (i == 3 & j == 4) | (i == 4 & j == 5) |
        (i == 3 & j == 5) | (i == 6 & j == 7) | (i == 7 & j == 8) |
        (i == 6 & j == 8) ~ "Global + local factor",
      TRUE ~ "Global class only"
    )
  )
p_cldm <- ggplot(cldm_grid, aes(i, j, fill = block)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_manual(values = c(`Global class only` = "#D5E2EC",
                               `Global + local factor` = "#084571"),
                    name = NULL) +
  scale_x_continuous(breaks = c(1, 4, 8)) +
  scale_y_continuous(breaks = c(2, 5, 8)) +
  coord_fixed() +
  labs(x = "Item", y = "Item", subtitle = "CLDM") +
  theme_pa() +
  theme(
    panel.grid.major = element_blank(),
    plot.subtitle = element_text(size = BASE_SIZE + 0.2, face = "bold",
                                 color = PAL$ink),
    legend.position = "none"
  )

# ---------------------------------------------------------------------------
# (b) design grid with regular / stress allocation
# ---------------------------------------------------------------------------
grid_cells <- sf04 |>
  group_by(n, j, target_h) |>
  summarise(
    stress_families = sum(evaluation_domain == "STRESS_DIAGNOSTIC"),
    .groups = "drop"
  ) |>
  mutate(
    status = case_when(
      stress_families == 0L ~ "Primary regular (all 4 families)",
      stress_families == 4L ~ "Stress diagnostic (all 4 families)",
      TRUE ~ "Regular; stress in CLDM"
    ),
    h_lab = paste0("H = ", fmt_h(target_h, 3)),
    n_f = factor(n), j_f = factor(j)
  )
assert(nrow(grid_cells) == 8L, "expected 8 shared design points")
assert(sum(grid_cells$stress_families) == 10L, "stress allocation drifted")

lattice <- expand.grid(n_f = factor(c(60, 120, 250, 500)),
                       j_f = factor(c(3, 5, 10, 20)))

p_grid <- ggplot(grid_cells, aes(n_f, j_f)) +
  geom_tile(data = lattice, fill = NA, color = "grey88", linewidth = 0.35,
            width = 0.94, height = 0.94) +
  geom_tile(aes(fill = status), color = "white", linewidth = 1.1,
            width = 0.94, height = 0.94) +
  geom_text(aes(label = h_lab), family = BASE_FAMILY, size = 2.3,
            color = PAL$ink, vjust = -0.4) +
  geom_text(aes(label = paste0(4 - stress_families, "R",
                               ifelse(stress_families > 0,
                                      paste0(" · ", stress_families, "S"), ""))),
            family = BASE_FAMILY, size = 2.05, color = PAL$ink2, vjust = 1.55) +
  scale_fill_manual(
    values = c(`Primary regular (all 4 families)` = "#CBDEEC",
               `Regular; stress in CLDM` = "#F5DEB8",
               `Stress diagnostic (all 4 families)` = "#F2C6A0"),
    name = NULL
  ) +
  labs(x = expression("Sample size"~italic(N)),
       y = expression("Items"~italic(J))) +
  guides(fill = guide_legend(nrow = 1)) +
  theme_pa() +
  theme(
    panel.grid.major = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.key.height = unit(2.6, "mm"),
    legend.key.width = unit(3.4, "mm"),
    legend.margin = margin(t = 0),
    legend.box.margin = margin(t = -3),
    legend.text = element_text(size = BASE_SIZE - 0.8)
  )

# ---------------------------------------------------------------------------
# (c) frozen chronology
# ---------------------------------------------------------------------------
chain <- tibble::tibble(
  x = 1:5,
  lab = c(
    "Training\nfrozen γ grid,\nSF01–SF03 cells",
    "Held-out validation\nselect γ = .25\namong eligible",
    "Public lock\nalgorithm, failure\nrules, gates",
    "Fresh untouched test\nSF04 cells,\n108,000 replications",
    "Application\nSRS, n = 337,\nfrozen method"
  ),
  phase = c("Development", "Development", "Lock", "Confirmation", "Application")
)
p_chain <- ggplot(chain, aes(x, 0)) +
  geom_segment(
    data = tibble::tibble(x = 1:4),
    aes(x = x + 0.37, xend = x + 0.63, y = 0, yend = 0),
    linewidth = 0.5, color = PAL$ink2,
    arrow = arrow(length = unit(1.9, "mm"), type = "closed")
  ) +
  geom_label(aes(label = lab, fill = phase),
             family = BASE_FAMILY, size = 1.98, lineheight = 1.0,
             label.padding = unit(1.35, "mm"), label.size = 0.25,
             color = PAL$ink, show.legend = FALSE) +
  scale_fill_manual(values = c(
    Development = "#EDF3F8", Lock = "#DCE8F2",
    Confirmation = "#CBDEEC", Application = "#B7D2E5"
  )) +
  scale_x_continuous(limits = c(0.42, 5.58), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.45, 0.45)) +
  theme_schematic() +
  theme(plot.margin = margin(0, 2, 0, 2))

# ---------------------------------------------------------------------------
# compose: (a) mechanisms / (b) grid / (c) full-width chronology strip
# ---------------------------------------------------------------------------
row_a <- p_lmci + p_hmtc + p_aqne + p_cldm + plot_layout(nrow = 1)

fig2 <- (row_a / p_grid / p_chain) +
  plot_layout(heights = c(1.12, 1.42, 0.42)) +
  plot_annotation(tag_levels = list(c("(a)", "", "", "", "(b)", "(c)")))

save_fig(fig2, "fig2_design", MM_FULL, 120)
