# ============================================================================
# Figure 1 --- The calibrated Bayesian bootstrap interval, end to end.
#
# Four stages, illustrated with the SRS application data (n = 337, J = 11):
#   1. the observed binary response matrix (first 26 respondents shown);
#   2. respondent Dirichlet(1, ..., 1) weights -- three illustrative draws;
#   3. the induced BB distribution of scale H (the locked 50,000 draws);
#   4. the raw equal-tail 95% interval and its deterministic width
#      calibration (zoomed; midpoint preserved, each half-width x k_n).
#
# The weight draws in stage 2 are generated with a display-only seed and
# are illustrative; every reported statistic comes from locked artifacts.
# ============================================================================

source("00_common.R")

# The observed-data panel is drawn from the response matrix itself, which is
# why the CC-BY mirror in data-frozen/empirical/responses/ is a hard dependency
# of this figure rather than a convenience. read_responses() asserts the 337
# complete cases and 11 items before returning.
ITEMS <- paste0("SRS", 1:11)
N_SHOW <- 26

resp <- read_responses() |>
  mutate(item = factor(item, levels = ITEMS)) |>
  group_by(id) |>
  filter(n() == 11L) |>
  ungroup()
ids <- sort(unique(resp$id))
assert(length(ids) == 337L, "SRS complete-case count changed")

show_ids <- ids[seq_len(N_SHOW)]
mat <- resp |>
  filter(id %in% show_ids) |>
  mutate(row = match(id, show_ids))

emp <- ppsrs_interval[1, ]
draws <- readRDS(ppsrs_draws_path)

# ---- (1) observed data matrix ----------------------------------------------
p1 <- ggplot(mat, aes(x = item, y = row, fill = factor(resp))) +
  geom_tile(color = "white", linewidth = 0.28) +
  annotate("text", x = 6, y = N_SHOW + 3.4,
           label = paste0("n = 337 respondents  ·  J = 11 fixed items\n(first ",
                          N_SHOW, " respondents shown)"),
           family = BASE_FAMILY, size = 2.1, color = PAL$ink2, lineheight = 1) +
  scale_fill_manual(values = c(`0` = "#E8EDF2", `1` = "#3D82B4"),
                    labels = c("0", "1"), name = NULL) +
  scale_y_reverse() +
  coord_cartesian(clip = "off") +
  labs(subtitle = "1 · Binary data") +
  theme_schematic() +
  theme(
    legend.position = "none",
    plot.subtitle = element_text(size = BASE_SIZE + 0.1, face = "bold",
                                 color = PAL$ink, margin = margin(b = 2)),
    plot.margin = margin(2, 3, 10, 3)
  )

# ---- (2) Dirichlet weight draws --------------------------------------------
set.seed(20260727)  # display only
wdraws <- lapply(1:3, function(k) {
  g <- rgamma(N_SHOW, 1, 1)
  tibble::tibble(row = seq_len(N_SHOW), w = g / sum(g), draw = k)
}) |> bind_rows()

p2 <- ggplot(wdraws, aes(x = row, y = w)) +
  geom_col(fill = PAL$sky, color = NA, width = 0.78) +
  geom_hline(yintercept = 1 / N_SHOW, linetype = "dotted",
             linewidth = 0.3, color = PAL$ink3) +
  facet_wrap(~draw, ncol = 1,
             labeller = as_labeller(function(z) paste0("draw ", z))) +
  annotate("text", x = N_SHOW / 2, y = Inf,
           label = "", family = BASE_FAMILY, size = 2.1) +
  labs(subtitle = "2 · Dirichlet weights",
       x = NULL, y = NULL) +
  theme_schematic() +
  theme(
    strip.text = element_text(size = BASE_SIZE - 1.6, color = PAL$ink2,
                              hjust = 0, margin = margin(b = 0.6)),
    plot.subtitle = element_text(size = BASE_SIZE + 0.1, face = "bold",
                                 color = PAL$ink, margin = margin(b = 2)),
    panel.spacing.y = unit(1.4, "mm"),
    plot.margin = margin(2, 3, 10, 3)
  )

# ---- (3) BB distribution of H ----------------------------------------------
dens <- density(draws$scale_H, adjust = 1.1)
dd <- data.frame(x = dens$x, y = dens$y)
dmax <- max(dens$y)

p3 <- ggplot(dd, aes(x, y)) +
  geom_area(fill = PAL$sky, alpha = 0.30) +
  geom_line(color = PAL$blue, linewidth = 0.55) +
  geom_vline(xintercept = emp$point_estimate, linewidth = 0.4,
             color = PAL$ink) +
  annotate("text", x = 0.0875, y = 0.90 * dmax,
           label = "50,000 draws of",
           family = BASE_FAMILY, size = 2.05, color = PAL$ink2, hjust = 0) +
  annotate("text", x = 0.0875, y = 0.78 * dmax,
           label = "italic(H)(italic(P)[italic(n)]^italic(W))",
           parse = TRUE, family = BASE_FAMILY, size = 2.3,
           color = PAL$ink2, hjust = 0) +
  scale_x_continuous(limits = c(0.085, 0.185),
                     breaks = c(0.10, 0.13, 0.16),
                     labels = c(".10", ".13", ".16")) +
  labs(subtitle = "3 · BB distribution of H",
       x = expression("Scale"~italic(H)), y = NULL) +
  theme_pa() +
  theme(
    axis.text.y = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.subtitle = element_text(size = BASE_SIZE + 0.1, face = "bold",
                                 color = PAL$ink, margin = margin(b = 2)),
    plot.margin = margin(2, 3, 4, 3)
  )

# ---- (4) interval calibration (zoom) ---------------------------------------
zoom <- tibble::tibble(
  which = c("raw", "cal"),
  lower = c(emp$raw_lower, emp$calibrated_lower),
  upper = c(emp$raw_upper, emp$calibrated_upper),
  y = c(2, 1),
  col = c(PAL$raw, PAL$calibrated),
  lab = c("raw equal-tail 95%", "calibrated 95% CI")
)
mid <- (emp$raw_lower + emp$raw_upper) / 2

p4 <- ggplot(zoom) +
  geom_vline(xintercept = mid, linetype = "dotted", linewidth = 0.35,
             color = PAL$ink3) +
  geom_segment(aes(x = lower, xend = upper, y = y, yend = y),
               linewidth = 2.1, color = zoom$col, lineend = "butt") +
  geom_segment(aes(x = lower, xend = lower, y = y - 0.16, yend = y + 0.16),
               linewidth = 0.6, color = zoom$col) +
  geom_segment(aes(x = upper, xend = upper, y = y - 0.16, yend = y + 0.16),
               linewidth = 0.6, color = zoom$col) +
  geom_text(aes(x = mid, y = y + 0.32, label = lab),
            family = BASE_FAMILY, size = 2.25, color = zoom$col) +
  annotate("segment", x = emp$raw_lower, xend = emp$calibrated_lower,
           y = 1.62, yend = 1.62, linewidth = 0.4, color = PAL$ink,
           arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
  annotate("segment", x = emp$raw_upper, xend = emp$calibrated_upper,
           y = 1.62, yend = 1.62, linewidth = 0.4, color = PAL$ink,
           arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
  annotate("text", x = mid, y = 0.52,
           label = "midpoint preserved",
           family = BASE_FAMILY, size = 2.05, color = PAL$ink2) +
  annotate("text", x = mid, y = 0.26,
           label = "'each half-width' %*% ~ italic(k)[italic(n)] == 1 + gamma/sqrt(italic(n))",
           parse = TRUE, family = BASE_FAMILY, size = 2.05, color = PAL$ink2) +
  scale_x_continuous(limits = c(0.096, 0.168),
                     breaks = c(0.10, 0.13, 0.16),
                     labels = c(".10", ".13", ".16")) +
  scale_y_continuous(limits = c(0.02, 2.65)) +
  labs(subtitle = "4 · Calibrated interval",
       x = expression("Scale"~italic(H)), y = NULL) +
  theme_pa() +
  theme(
    axis.text.y = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.subtitle = element_text(size = BASE_SIZE + 0.1, face = "bold",
                                 color = PAL$ink, margin = margin(b = 2)),
    plot.margin = margin(2, 3, 4, 3)
  )

# ---- compose ----------------------------------------------------------------
fig1 <- p1 + p2 + p3 + p4 + plot_layout(nrow = 1, widths = c(1, 0.95, 1.1, 1.1))

save_fig(fig1, "fig1_concept", MM_FULL, 58)
