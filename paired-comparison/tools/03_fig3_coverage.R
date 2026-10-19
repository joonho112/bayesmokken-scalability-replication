# ============================================================================
# Figure 3 --- Family-level evidence from the paired comparison on fresh
# samples (six standard intervals, 22 primary regular cells).
#
# (a) Unconditional family-level coverage (undefined intervals count as
#     misses) with pointwise 95% Monte Carlo intervals and the nominal .95
#     line. Equal-cell family means; focused axis .925--.975.
# (b) The coverage-length trade-off: family mean length relative to the raw
#     equal-tail BB interval (x) against coverage (y).
#
# Data: core-aggregates.csv (module A, PRIMARY_REGULAR, family rows).
# ============================================================================

source(file.path(dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "",
  grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]), fixed = TRUE))),
  "00_common.R"))

fam <- core_agg |>
  filter(evaluation_domain == "PRIMARY_REGULAR", grepl("^DGP-", family_group),
         method_id %in% STANDARD_IDS) |>
  mutate(
    family = factor(family, levels = levels(FAMILIES$short)),
    method = factor(as.character(method), levels = rev(as.character(METHODS$label[METHODS$standard]))),
    hero = method_id == "V4-BB-CAL-G025-T8-v1"
  )
assert(nrow(fam) == 24L, "expected 6 methods x 4 families")

for (f in c("LMCI", "HMTC", "AQNE", "CLDM")) {
  assert_close(fam$coverage[fam$hero & fam$family == f],
               kn(paste0("fresh_cov_CalibratedBB_", f)),
               msg = paste("fresh calibrated coverage drifted:", f))
}

# ---- (a) coverage dot plot --------------------------------------------------
p_a <- ggplot(fam, aes(x = coverage, y = method, color = method)) +
  geom_vline(xintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_errorbar(aes(xmin = coverage_MC_lower, xmax = coverage_MC_upper),
                orientation = "y", width = 0, linewidth = 0.55, na.rm = TRUE) +
  geom_point(aes(fill = method, size = hero), shape = 21,
             stroke = 0.55, color = PAL$ink) +
  facet_wrap(~family, nrow = 1) +
  scale_size_manual(values = c(`TRUE` = 2.4, `FALSE` = 1.7), guide = "none") +
  scale_color_manual(values = PAL_METHOD, guide = "none") +
  scale_fill_manual(values = PAL_METHOD, guide = "none") +
  scale_x_continuous(
    limits = c(0.924, 0.976),
    breaks = c(0.93, 0.95, 0.97),
    labels = c(".93", ".95", ".97"),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(x = "Family-level unconditional coverage", y = NULL) +
  theme_pa() +
  theme(
    axis.text.y = element_text(size = BASE_SIZE - 0.6, color = PAL$ink),
    axis.text.x = element_text(size = BASE_SIZE - 1.2),
    panel.spacing.x = unit(3.5, "mm")
  )

# ---- (b) coverage vs relative length ---------------------------------------
rel <- fam |>
  group_by(family) |>
  mutate(rel_length = 100 * (defined_length_mean /
           defined_length_mean[method_id == "V4-BB-ET-T8-v1"] - 1)) |>
  ungroup() |>
  mutate(method = factor(as.character(method), levels = as.character(METHODS$label[METHODS$standard])))

assert_close(max(rel$rel_length[rel$hero]), kn("fresh_len_incr_pct_max"),
             tol = 1e-6, msg = "calibrated relative length drifted")

p_b <- ggplot(rel, aes(x = rel_length, y = coverage)) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_vline(xintercept = 0, linetype = "dotted", linewidth = 0.3,
             color = PAL$ink3) +
  geom_point(aes(fill = method, size = hero), shape = 21,
             stroke = 0.55, color = PAL$ink) +
  scale_size_manual(values = c(`TRUE` = 2.4, `FALSE` = 1.7), guide = "none") +
  scale_fill_manual(
    values = PAL_METHOD, name = NULL,
    breaks = as.character(METHODS$label[METHODS$standard]),
    guide = guide_legend(override.aes = list(size = 1.9, stroke = 0.55), ncol = 1)
  ) +
  scale_x_continuous(
    breaks = seq(-1, 5, 1),
    labels = function(z) paste0(ifelse(z > 0, "+", ""), z, "%")
  ) +
  scale_y_continuous(
    limits = c(0.934, 0.958),
    breaks = c(0.935, 0.94, 0.945, 0.95, 0.955),
    labels = c(".935", ".940", ".945", ".950", ".955")
  ) +
  labs(
    x = "Family mean length, relative to raw equal-tail BB",
    y = "Family-level unconditional coverage"
  ) +
  theme_pa() +
  theme(legend.position = "right",
        legend.text = element_text(size = BASE_SIZE - 0.4))

fig3 <- p_a / p_b +
  plot_layout(heights = c(1, 1.05)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

save_fig(fig3, "fig3_coverage", MM_FULL, 116)
