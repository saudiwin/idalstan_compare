#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 07_plot_discrim_corr_comparison.R
#
# Compares observed vs. missingness item discrimination parameters for GP models
# fitted WITHOUT vs. WITH Gaussian-copula correlation (discrim_corr = FALSE vs.
# TRUE), excluding all_abs / all_abs + corr and RW models:
#   - Strict same-day strategic (GP)           [discrim_corr = FALSE]
#   - Strict same-day strategic + corr (GP)    [discrim_corr = TRUE]
#   - Strategic (drop Art.19/instab.) + corr (GP) [discrim_corr = TRUE]
#
# Outputs written to unga_replication/plots/grace/:
#   - fig6_discrim_corr_scatter_paired.png
#   - fig7_discrim_corr_by_absence_count.png
#   - fig8_discrim_paired_shift.png
#   - discrim_corr_item_comparison.csv
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(ggplot2)
  library(scales)
})

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) args[1] else "results/gp"
plots_dir   <- if (length(args) >= 2) args[2] else "unga_replication/plots/grace"

dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

# Normal score under symmetric GenBeta(2, 2) on (-b, +b)
gb_score <- function(y, b = 5, a = 2, beta = 2) {
  x <- pmin(pmax((y + b) / (2 * b), 1e-6), 1 - 1e-6)
  qnorm(pbeta(x, a, beta))
}

# Fisher-z 95% CI for Pearson correlation
cor_ci <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  n <- sum(ok)
  if (n < 4) return(c(r = NA_real_, lo = NA_real_, hi = NA_real_, n = n))
  r <- cor(x[ok], y[ok])
  z <- atanh(pmin(pmax(r, -0.9999), 0.9999))
  se <- 1 / sqrt(n - 3)
  c(r = r, lo = tanh(z - 1.96 * se), hi = tanh(z + 1.96 * se), n = n)
}

# Load the 3 kept inflated GP models
model_specs <- list(
  list(
    key   = "strict_indep",
    file  = file.path(results_dir, "unga_full_grmmix_strict_strategic_indep_gp_mcmc_summary.rds"),
    label = "Strict same-day strategic (GP)\nWithout correlation (discrim_corr = FALSE)",
    short = "Without correlation (discrim_corr = FALSE)",
    corr  = FALSE,
    abs_col = "n_abs_strat"
  ),
  list(
    key   = "strict_corr",
    file  = file.path(results_dir, "unga_full_grmmix_strict_strategic_corr_gp_mcmc_summary.rds"),
    label = "Strict same-day strategic + corr (GP)\nWith correlation (discrim_corr = TRUE)",
    short = "With correlation (discrim_corr = TRUE)",
    corr  = TRUE,
    abs_col = "n_abs_strat"
  ),
  list(
    key   = "strat_corr",
    file  = file.path(results_dir, "unga_full_grmmix_strategic_abs_corr_gp_mcmc_summary.rds"),
    label = "Strategic (drop Art.19/instab.) + corr (GP)\nWith correlation (discrim_corr = TRUE)",
    short = "Strategic (drop Art.19/instab.) + corr",
    corr  = TRUE,
    abs_col = "n_abs_modeled"
  )
)

fits <- map(model_specs, function(ms) {
  stopifnot(file.exists(ms$file))
  s <- readRDS(ms$file)
  b <- if (!is.null(s$settings$discrim_bound)) s$settings$discrim_bound else 5
  it <- s$item_summary %>%
    mutate(
      n_abs_modeled = n_abs_strat + n_abs_unexp,
      abs_count_use = if (ms$abs_col == "n_abs_strat") n_abs_strat else n_abs_modeled,
      abs_rate_use  = abs_count_use / pmax(n_total, 1),
      abs_ci_width  = abs_discrim_hi - abs_discrim_lo,
      obs_ci_width  = obs_discrim_hi - obs_discrim_lo,
      z_obs         = gb_score(obs_discrim_med, b = b),
      z_abs         = gb_score(abs_discrim_med, b = b),
      model_key     = ms$key,
      model_label   = ms$label,
      model_short   = ms$short,
      has_corr      = ms$corr
    )
  list(spec = ms, summary = s, items = it)
})
names(fits) <- map_chr(model_specs, "key")

# ------------------------------------------------------------------------------
# Summary table across the 3 models
# ------------------------------------------------------------------------------
panel_order <- map_chr(model_specs, "label")

stats_tbl <- map_dfr(fits, function(f) {
  it_pos <- f$items %>% filter(!is.na(obs_discrim_med), !is.na(abs_discrim_med), abs_count_use > 0)
  it_5   <- it_pos %>% filter(abs_count_use >= 5)
  rho <- f$summary$discrim_rho
  tibble(
    model_key    = f$spec$key,
    model_label  = factor(f$spec$label, levels = panel_order),
    has_corr     = f$spec$corr,
    J_pos        = nrow(it_pos),
    r_pos        = cor(it_pos$obs_discrim_med, it_pos$abs_discrim_med),
    rz_pos       = cor(it_pos$z_obs, it_pos$z_abs),
    J_ge5        = nrow(it_5),
    r_ge5        = cor(it_5$obs_discrim_med, it_5$abs_discrim_med),
    rz_ge5       = cor(it_5$z_obs, it_5$z_abs),
    med_abs_ciw  = median(it_pos$abs_ci_width, na.rm = TRUE),
    rho_med      = if (!is.null(rho)) rho$`Posterior Median`[1] else NA_real_,
    rho_lo       = if (!is.null(rho)) rho$`Low Posterior Interval`[1] else NA_real_,
    rho_hi       = if (!is.null(rho)) rho$`High Posterior Interval`[1] else NA_real_
  )
}) %>%
  mutate(
    ann_txt = ifelse(
      has_corr,
      sprintf("r = %+.3f (normal-score r = %+.3f)\nItems >= 5 abs.: r = %+.3f (J = %s)\nCopula rho = %+.3f [%+.3f, %+.3f]\nMedian 90%% CI width (abs.): %.2f",
              r_pos, rz_pos, r_ge5, format(J_ge5, big.mark = ","), rho_med, rho_lo, rho_hi, med_abs_ciw),
      sprintf("r = %+.3f (normal-score r = %+.3f)\nItems >= 5 abs.: r = %+.3f (J = %s)\nCopula rho: fixed at 0 (uncorrelated)\nMedian 90%% CI width (abs.): %.2f",
              r_pos, rz_pos, r_ge5, format(J_ge5, big.mark = ","), med_abs_ciw)
    )
  )

write_csv(stats_tbl %>% select(-ann_txt), file.path(plots_dir, "discrim_corr_item_comparison.csv"))
cat("\n=== Observed vs. Missingness Item Discrimination Correlation Summary ===\n")
print(stats_tbl %>% select(model_key, J_pos, r_pos, rz_pos, J_ge5, r_ge5, rho_med, med_abs_ciw))

# ------------------------------------------------------------------------------
# Plot 1 (fig6_discrim_corr_scatter_paired.png):
#   Side-by-side scatter of Observed vs. Missingness item discriminations
#   for GP models WITHOUT vs. WITH copula correlation (items with >= 1 modeled absence)
# ------------------------------------------------------------------------------
scatter_all <- bind_rows(map(fits, "items")) %>%
  filter(!is.na(obs_discrim_med), !is.na(abs_discrim_med), abs_count_use > 0) %>%
  mutate(
    model_label = factor(model_label, levels = panel_order),
    abs_rate_cap = pmin(abs_rate_use, 0.25)
  )

p6 <- ggplot(scatter_all, aes(x = obs_discrim_med, y = abs_discrim_med)) +
  geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.35) +
  geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.35) +
  geom_point(aes(colour = abs_rate_cap), alpha = 0.42, size = 1.0) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "#1a202c", fill = "#718096",
              linewidth = 0.85, alpha = 0.25) +
  geom_label(
    data = stats_tbl,
    aes(x = -4.95, y = 4.65, label = ann_txt),
    hjust = 0, vjust = 1, size = 2.85, lineheight = 1.15,
    fill = alpha("white", 0.88), colour = "#1a202c", linewidth = 0.25,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ model_label, ncol = 3) +
  scale_colour_viridis_c(
    option = "magma", direction = -1,
    limits = c(0, 0.25),
    labels = function(x) ifelse(x >= 0.25, ">=25%", percent(x, accuracy = 1))
  ) +
  coord_cartesian(xlim = c(-5, 5), ylim = c(-4.8, 4.8)) +
  labs(
    title = "Observed Vote vs. Missingness Item Discriminations: Uncorrelated vs. Correlated GP Models",
    subtitle = "Bridged UNGA resolutions with >= 1 modeled absence; black line = OLS fit (95% CI). Enabling discrim_corr = TRUE strengthens negative correlation and shrinks absence-parameter uncertainty.",
    x = "Observed Vote Discrimination (posterior median)",
    y = "Missingness / Absence Discrimination (posterior median)",
    colour = "Modeled\nAbsence %"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold", size = 9.5),
    panel.grid.minor = element_blank()
  )

ggsave(file.path(plots_dir, "fig6_discrim_corr_scatter_paired.png"),
       p6, width = 14.2, height = 5.4, dpi = 220)

# ------------------------------------------------------------------------------
# Plot 2 (fig7_discrim_corr_by_absence_count.png):
#   Direct paired comparison (Strict same-day strategic GP: Without vs. With Correlation)
#   binned by strategic absence count per resolution:
#     Left:  Pearson correlation r(obs, abs) with 95% Fisher-z CIs
#     Right: Median 90% credible interval width of abs_discrim (borrowing strength)
# ------------------------------------------------------------------------------
paired_bins <- bind_rows(fits$strict_indep$items, fits$strict_corr$items) %>%
  filter(!is.na(obs_discrim_med), !is.na(abs_discrim_med)) %>%
  mutate(
    abs_bin = cut(
      n_abs_strat,
      breaks = c(-1, 0, 2, 5, 15, Inf),
      labels = c("0\n(no strat. abs.)", "1-2", "3-5", "6-15", "16+")
    ),
    model_short = factor(model_short, levels = c(
      "Without correlation (discrim_corr = FALSE)",
      "With correlation (discrim_corr = TRUE)"
    ))
  )

bin_cor <- paired_bins %>%
  group_by(model_short, abs_bin) %>%
  summarise(
    res = list(cor_ci(obs_discrim_med, abs_discrim_med)),
    ciw_med = median(abs_ci_width, na.rm = TRUE),
    ciw_q25 = quantile(abs_ci_width, 0.25, na.rm = TRUE),
    ciw_q75 = quantile(abs_ci_width, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    r  = map_dbl(res, "r"),
    lo = map_dbl(res, "lo"),
    hi = map_dbl(res, "hi"),
    n  = map_dbl(res, "n")
  ) %>%
  select(-res)

# Build clean two-panel long data for faceted comparison (avoids extra patchwork dependency)
bin_long <- bind_rows(
  bin_cor %>% transmute(
    model_short, abs_bin, n,
    panel = "A. Observed-Missingness Discrimination Correlation (r, 95% CI)",
    val = r, lo = lo, hi = hi, ref_zero = 0
  ),
  bin_cor %>% transmute(
    model_short, abs_bin, n,
    panel = "B. Absence Discrimination 90% CI Width (Median & IQR)",
    val = ciw_med, lo = ciw_q25, hi = ciw_q75, ref_zero = NA_real_
  )
)

pal_pair <- c(
  "Without correlation (discrim_corr = FALSE)" = "#2b6cb0",
  "With correlation (discrim_corr = TRUE)"     = "#c53030"
)

p7 <- ggplot(bin_long, aes(x = abs_bin, y = val, colour = model_short, group = model_short)) +
  geom_hline(aes(yintercept = ref_zero), linetype = "dashed", colour = "grey55", na.rm = TRUE) +
  geom_line(position = position_dodge(0.25), linewidth = 0.85, alpha = 0.85) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.16, linewidth = 0.8,
                position = position_dodge(0.25)) +
  geom_point(size = 2.7, position = position_dodge(0.25)) +
  facet_wrap(~ panel, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = pal_pair) +
  labs(
    title = "Effect of Modeling Discrimination Correlation Across Resolution Absence Counts",
    subtitle = "Paired comparison on identical UNGA data: Strict Same-Day Strategic (GP) with discrim_corr = FALSE vs. TRUE (J = 4,349 bridged resolutions)",
    x = "Number of Same-Day Strategic Absences on Resolution",
    y = NULL,
    colour = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 10),
    panel.grid.minor = element_blank()
  )

ggsave(file.path(plots_dir, "fig7_discrim_corr_by_absence_count.png"),
       p7, width = 12, height = 5.2, dpi = 220)

# ------------------------------------------------------------------------------
# Plot 3 (fig8_discrim_paired_shift.png):
#   Item-by-item scatter: Uncorrelated (x) vs. Correlated (y) for
#   (A) Observed discriminations and (B) Missingness discriminations
# ------------------------------------------------------------------------------
paired_wide <- inner_join(
  fits$strict_indep$items %>%
    select(bridged_item_id, n_abs_strat,
           obs_indep = obs_discrim_med, abs_indep = abs_discrim_med),
  fits$strict_corr$items %>%
    select(bridged_item_id,
           obs_corr = obs_discrim_med, abs_corr = abs_discrim_med),
  by = "bridged_item_id"
) %>%
  filter(n_abs_strat > 0, is.finite(obs_indep), is.finite(obs_corr),
         is.finite(abs_indep), is.finite(abs_corr))

r_obs_pair <- cor(paired_wide$obs_indep, paired_wide$obs_corr)
r_abs_pair <- cor(paired_wide$abs_indep, paired_wide$abs_corr)

shift_long <- bind_rows(
  paired_wide %>% transmute(
    panel = sprintf("A. Observed Vote Discrimination (r = %.3f)", r_obs_pair),
    x = obs_indep, y = obs_corr, obs_sign = obs_corr
  ),
  paired_wide %>% transmute(
    panel = sprintf("B. Missingness Discrimination (r = %.3f)", r_abs_pair),
    x = abs_indep, y = abs_corr, obs_sign = obs_corr
  )
)

p8 <- ggplot(shift_long, aes(x = x, y = y, colour = obs_sign)) +
  geom_hline(yintercept = 0, colour = "grey80", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "grey80", linewidth = 0.3) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey35", linewidth = 0.6) +
  geom_point(alpha = 0.38, size = 1.0) +
  facet_wrap(~ panel, scales = "free", ncol = 2) +
  scale_colour_gradient2(low = "#2b6cb0", mid = "#cbd5e0", high = "#c53030", midpoint = 0) +
  labs(
    title = "Item-Level Parameter Comparison: Without vs. With Discrimination Correlation",
    subtitle = "Strict same-day strategic (GP) on bridged resolutions with >= 1 strategic absence (J = 3,894); coloured by observed vote discrimination",
    x = "Posterior Median — Without Correlation (discrim_corr = FALSE)",
    y = "Posterior Median — With Correlation (discrim_corr = TRUE)",
    colour = "Observed\nDiscrim."
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    legend.position = "right",
    strip.text = element_text(face = "bold", size = 10),
    panel.grid.minor = element_blank()
  )

ggsave(file.path(plots_dir, "fig8_discrim_paired_shift.png"),
       p8, width = 11.5, height = 5.2, dpi = 220)

cat(sprintf("\nSaved discrimination-correlation comparison plots to %s/\n", plots_dir))
