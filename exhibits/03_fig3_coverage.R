# ============================================================================
# Figure 3 --- Confirmatory family-level evidence (the money figure).
#
# (a) Unconditional family-level coverage for all seven interval methods in
#     the fresh, untouched v3 test, with the frozen equivalence band
#     [.925, .975] and the nominal .95 line. Solid points: methods that
#     passed all blocking same-gate criteria; open points: failed.
# (b) The coverage-length trade-off: family mean interval length relative to
#     the raw equal-tail BB interval (x) against coverage (y).
#
# Data: family_metrics-v1.csv + same_gate_eligibility-v1.csv (locked).
# ============================================================================

source("00_common.R")

# ---- assemble ---------------------------------------------------------------
elig <- eligibility |>
  transmute(method_id, eligible = same_gate_eligible)

fam <- family_metrics |>
  left_join(elig, by = "method_id") |>
  mutate(
    method = factor(method, levels = rev(levels(METHODS$label))),
    hero = method_id == "P7-FS-WIDTH-RAW-G025-v1"
  )

# ledger asserts: the four displayed calibrated coverages match the registry
for (f in c("LMCI", "HMTC", "AQNE", "CLDM")) {
  assert_close(
    fam$coverage[fam$hero & fam$family == f],
    kn(paste0("cov_CalibratedBB_", f)),
    msg = paste("calibrated coverage drifted:", f)
  )
}
assert_close(min(fam$coverage), kn("cov_BCaBB_min"), msg = "min coverage drifted")

# ---- panel (a): coverage dot plot ------------------------------------------
p_a <- ggplot(fam, aes(x = coverage, y = method, color = method)) +
  annotate("rect", xmin = BAND_LO, xmax = BAND_HI, ymin = -Inf, ymax = Inf,
           fill = PAL$band, alpha = 0.9) +
  geom_vline(xintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_vline(xintercept = c(BAND_LO, BAND_HI), linetype = "dotted",
             linewidth = 0.3, color = PAL$ink3) +
  geom_errorbar(aes(xmin = coverage - mcse, xmax = coverage + mcse),
                orientation = "y", width = 0, linewidth = 0.55, na.rm = TRUE) +
  geom_point(aes(fill = method, shape = eligible, size = hero),
             stroke = 0.55, color = PAL$ink) +
  facet_wrap(~family, nrow = 1) +
  scale_shape_manual(values = c(`TRUE` = 21, `FALSE` = 22), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 1.55, `FALSE` = 2.3), guide = "none") +
  scale_color_manual(values = PAL_METHOD, guide = "none") +
  scale_fill_manual(values = PAL_METHOD, guide = "none") +
  scale_x_continuous(
    limits = c(0.70, 0.98),
    breaks = c(0.75, 0.85, 0.95),
    labels = c(".75", ".85", ".95"),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(x = "Family-level unconditional coverage", y = NULL) +
  theme_pa() +
  theme(
    axis.text.y = element_text(size = BASE_SIZE - 0.6, color = PAL$ink),
    panel.spacing.x = unit(3.5, "mm")
  )

# ---- panel (b): coverage vs relative length --------------------------------
rel <- fam |>
  select(method_id, method, family, coverage, mean_length, eligible, hero) |>
  group_by(family) |>
  mutate(rel_length = 100 * (mean_length /
           mean_length[method_id == "CMP-RAW-BB-EQUAL-TAIL-v1"] - 1)) |>
  ungroup()

assert_close(
  max(rel$rel_length[rel$hero]), kn("len_incr_pct_max"),
  tol = 1e-6, msg = "calibrated relative length drifted"
)

# legend follows the canonical METHODS order (proposed first); the override
# shapes must be aligned with those breaks, not with the panel factor levels
legend_breaks <- as.character(METHODS$label)
legend_shapes <- ifelse(
  METHODS$method_id %in% elig$method_id[elig$eligible], 21, 22
)

p_b <- ggplot(rel, aes(x = rel_length, y = coverage)) +
  annotate("rect", ymin = BAND_LO, ymax = BAND_HI, xmin = -Inf, xmax = Inf,
           fill = PAL$band, alpha = 0.9) +
  geom_hline(yintercept = NOMINAL, linetype = "22", linewidth = 0.35,
             color = PAL$ink2) +
  geom_vline(xintercept = 0, linetype = "dotted", linewidth = 0.3,
             color = PAL$ink3) +
  geom_point(aes(fill = method, shape = eligible, size = hero),
             stroke = 0.55, color = PAL$ink) +
  scale_shape_manual(values = c(`TRUE` = 21, `FALSE` = 22), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 1.55, `FALSE` = 2.3), guide = "none") +
  scale_fill_manual(
    values = PAL_METHOD, name = NULL, breaks = legend_breaks,
    guide = guide_legend(
      override.aes = list(shape = legend_shapes, size = 1.9, stroke = 0.55),
      ncol = 1
    )
  ) +
  scale_x_continuous(
    breaks = seq(-2, 8, 2),
    labels = function(z) paste0(ifelse(z > 0, "+", ""), z, "%")
  ) +
  scale_y_continuous(
    limits = c(0.70, 0.98),
    breaks = c(0.70, 0.80, 0.90, 0.95),
    labels = c(".70", ".80", ".90", ".95")
  ) +
  labs(
    x = "Family mean length, relative to raw equal-tail BB",
    y = "Family-level unconditional coverage"
  ) +
  theme_pa() +
  theme(legend.position = "right",
        legend.text = element_text(size = BASE_SIZE - 0.4))

# ---- compose ----------------------------------------------------------------
fig3 <- p_a / p_b +
  plot_layout(heights = c(1.05, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

save_fig(fig3, "fig3_coverage", MM_FULL, 118)
