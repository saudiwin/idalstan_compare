#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 09_make_paper_unga_figures.R
#
# Creates publication-ready UNGA country trajectory overlay figures (.rds + .png)
# comparing Re-estimated Voeten BSV (2017) Probit RW against idealstan RW (MAR),
# idealstan GP (MAR), and idealstan GP (Strict Same-Day Strategic Absences + corr)
# for inclusion in kubinec_dynmiss_idealpts_v3.qmd.
#
# Standardization note:
#   Extreme unanimous Cold War outliers (e.g., Hoxha-era Albania in 1966-1979)
#   inflate raw global standard deviations in logistic GRM models by ~3-5x.
#   We align every model to a common reference scale using the post-1990
#   (1990-2022) common-panel mean and SD (preserving full over-time drift while
#   keeping USA/UK/Israel/China/Brazil/etc. on identical 1-to-1 scales).
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(ggplot2)
  library(ggthemes)
})

out_rds_dir  <- "data/unga_summary"
out_plot_dir <- "unga_replication/plots/grace"
dir.create(out_rds_dir,  recursive = TRUE, showWarnings = FALSE)
dir.create(out_plot_dir, recursive = TRUE, showWarnings = FALSE)

# Load converged model summaries
bsv <- readRDS("unga_replication/results/grace/voeten_bsv/unga_full_bsv2017_mar_mcmc_summary.rds")
rw  <- readRDS("unga_replication/results/grace/rw/unga_full_grmmix_mar_indep_rw_mcmc_summary.rds")
gp  <- readRDS("unga_replication/results/grace/gp/unga_full_grmmix_mar_indep_gp_mcmc_summary.rds")
gps <- readRDS("unga_replication/results/grace/gp/unga_full_grmmix_strict_strategic_corr_gp_mcmc_summary.rds")

# Reference anchor table (1990-2022 common country-sessions) for sign & scale alignment
ref_90 <- bsv$ideal_pts %>%
  filter(session_num >= 45L, session_num <= 77L) %>%
  select(country_id, session_num, bsv_med = ip_median)

align_series <- function(fit_obj, series_label) {
  d <- fit_obj$ideal_pts %>%
    mutate(year = 1945L + as.integer(session_num))
  m90 <- d %>%
    inner_join(ref_90, by = c("country_id", "session_num"))
  sgn <- sign(cor(m90$ip_median, m90$bsv_med, use = "complete.obs"))
  if (!is.finite(sgn) || sgn == 0) sgn <- 1
  mu  <- mean(sgn * m90$ip_median, na.rm = TRUE)
  sdv <- sd(sgn * m90$ip_median, na.rm = TRUE)

  lo_raw <- if ("ip_low" %in% names(d)) d$ip_low else d$ip_lo05
  hi_raw <- if ("ip_high" %in% names(d)) d$ip_high else d$ip_hi95
  z_med <- (sgn * d$ip_median - mu) / sdv
  z_a   <- (sgn * lo_raw      - mu) / sdv
  z_b   <- (sgn * hi_raw      - mu) / sdv
  d %>%
    transmute(
      country_id,
      country_name,
      session_num,
      year,
      z_med  = z_med,
      z_low  = pmin(z_a, z_b),
      z_high = pmax(z_a, z_b),
      series = series_label
    )
}

lbl_bsv <- "Voeten BSV (2017) RW (MAR)"
lbl_rw  <- "idealstan RW (MAR)"
lbl_gp  <- "idealstan GP (MAR)"
lbl_gps <- "idealstan GP (Strategic Abs. + corr)"

all_traj <- bind_rows(
  align_series(bsv, lbl_bsv),
  align_series(rw,  lbl_rw),
  align_series(gp,  lbl_gp),
  align_series(gps, lbl_gps)
)

series_levels <- c(lbl_bsv, lbl_rw, lbl_gp, lbl_gps)
all_traj$series <- factor(all_traj$series, levels = series_levels)

pal_4 <- c(
  "Voeten BSV (2017) RW (MAR)"           = "#1a1a1a",
  "idealstan RW (MAR)"                   = "#1b9e77",
  "idealstan GP (MAR)"                   = "#2b6cb0",
  "idealstan GP (Strategic Abs. + corr)" = "#d95f02"
)
ltype_4 <- c(
  "Voeten BSV (2017) RW (MAR)"           = "dashed",
  "idealstan RW (MAR)"                   = "solid",
  "idealstan GP (MAR)"                   = "solid",
  "idealstan GP (Strategic Abs. + corr)" = "solid"
)

# ------------------------------------------------------------------------------
# Figure 1: Landmark Country Trajectories (1946-2023), 12 countries (4 x 3)
# ------------------------------------------------------------------------------
full_countries <- c(
  "2_USA", "365_RUS", "710_CHN",
  "200_GBR", "220_FRA", "666_ISR",
  "750_IND", "140_BRA", "630_IRN",
  "40_CUB", "369_UKR", "560_ZAF"
)
full_order <- c(
  "United States", "Russia", "China",
  "United Kingdom", "France", "Israel",
  "India", "Brazil", "Iran",
  "Cuba", "Ukraine", "South Africa"
)

df_full <- all_traj %>%
  filter(country_id %in% full_countries) %>%
  mutate(country_name = factor(country_name, levels = full_order))

# Trim extreme Cold War unanimous-bloc tail strictly for display readability?
# Check actual range first — keep raw aligned values without artificial clipping!
cat("=== Figure 1 country y-ranges (1946-2023, 1990-2022 aligned scale) ===\n")
df_full %>%
  group_by(country_name) %>%
  summarise(min_z = round(min(z_med), 2), max_z = round(max(z_med), 2), .groups = "drop") %>%
  print(n = 15)

p_unga_full <- ggplot(df_full, aes(x = year, y = z_med, colour = series, linetype = series)) +
  geom_vline(xintercept = 1990, linetype = "dotted", colour = "grey55", linewidth = 0.45) +
  geom_line(linewidth = 0.65, alpha = 0.9) +
  facet_wrap(~ country_name, ncol = 3, scales = "free_y") +
  scale_colour_manual(name = NULL, values = pal_4) +
  scale_linetype_manual(name = NULL, values = ltype_4) +
  guides(
    colour   = guide_legend(nrow = 2, byrow = TRUE),
    linetype = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  labs(
    x = "UNGA Session Year",
    y = "Standardized Ideal Point (1990-2022 Scale)",
    caption = str_wrap("Dynamic UNGA ideal point trajectories (1946-2023) comparing re-estimated Bailey, Strezhnev, and Voeten (2017) probit random-walk scores (dashed black, 1946-2022) against idealstan ordinal GRM random-walk, Gaussian process (MAR), and correlated strict same-day strategic-absence Gaussian process models. Series are sign-aligned and standardized to the 1990-2022 common-panel mean and SD; dotted line marks 1990.", 100)
  ) +
  ggthemes::theme_clean() +
  theme(
    legend.position  = "top",
    legend.key.width = unit(1.6, "lines"),
    plot.caption     = element_text(size = 8),
    plot.background  = element_rect(fill = "white", colour = NA),
    strip.text       = element_text(face = "bold", size = 9),
    panel.spacing    = unit(0.7, "lines")
  )

saveRDS(p_unga_full, file.path(out_rds_dir, "unga_country_trajectories_full.rds"))
ggsave(file.path(out_plot_dir, "paper_fig_unga_trajectories_full.png"),
       p_unga_full, width = 10, height = 8.2, dpi = 300)

# ------------------------------------------------------------------------------
# Figure 2: Modern Era (1990-2023) with 90% Credible Intervals (3 x 3)
# Focuses on major powers & countries with clear strategic-absence shifts
# ------------------------------------------------------------------------------
modern_countries <- c(
  "2_USA", "666_ISR", "200_GBR",
  "365_RUS", "710_CHN", "630_IRN",
  "140_BRA", "750_IND", "517_RWA"
)
modern_order <- c(
  "United States", "Israel", "United Kingdom",
  "Russia", "China", "Iran",
  "Brazil", "India", "Rwanda"
)

df_mod <- all_traj %>%
  filter(
    country_id %in% modern_countries,
    year >= 1990L,
    series %in% c(lbl_bsv, lbl_gp, lbl_gps)
  ) %>%
  mutate(
    country_name = factor(country_name, levels = modern_order),
    series       = droplevels(series)
  )

pal_3 <- pal_4[c(lbl_bsv, lbl_gp, lbl_gps)]
ltype_3 <- ltype_4[c(lbl_bsv, lbl_gp, lbl_gps)]

p_unga_modern <- ggplot(df_mod, aes(x = year, y = z_med, colour = series, linetype = series)) +
  geom_ribbon(
    data = filter(df_mod, series != lbl_bsv),
    aes(x = year, ymin = z_low, ymax = z_high, fill = series),
    inherit.aes = FALSE,
    alpha = 0.17, colour = NA, show.legend = FALSE
  ) +
  geom_line(linewidth = 0.72, alpha = 0.92) +
  facet_wrap(~ country_name, ncol = 3, scales = "free_y") +
  scale_colour_manual(name = NULL, values = pal_3) +
  scale_fill_manual(values = pal_3, guide = "none") +
  scale_linetype_manual(name = NULL, values = ltype_3) +
  guides(
    colour   = guide_legend(nrow = 1, byrow = TRUE),
    linetype = guide_legend(nrow = 1, byrow = TRUE)
  ) +
  labs(
    x = "UNGA Session Year",
    y = "Standardized Ideal Point (1990-2022 Scale)",
    caption = str_wrap("Post-Cold War UNGA ideal point trajectories (1990-2023) with 90% posterior credible intervals for idealstan Gaussian process models (MAR vs. correlated strict same-day strategic absences) overlaid on re-estimated Voeten BSV (2017) probit random-walk scores (dashed black). All series are sign-aligned and standardized to the 1990-2022 common-panel mean and SD.", 100)
  ) +
  ggthemes::theme_clean() +
  theme(
    legend.position  = "top",
    legend.key.width = unit(1.6, "lines"),
    plot.caption     = element_text(size = 8),
    plot.background  = element_rect(fill = "white", colour = NA),
    strip.text       = element_text(face = "bold", size = 9),
    panel.spacing    = unit(0.7, "lines")
  )

saveRDS(p_unga_modern, file.path(out_rds_dir, "unga_country_trajectories_modern.rds"))
ggsave(file.path(out_plot_dir, "paper_fig_unga_trajectories_modern.png"),
       p_unga_modern, width = 10, height = 7.2, dpi = 300)

# Copy LOO+PCC summary RDS into data/unga_summary/ for fast QMD loading
loo_pcc_path <- "unga_replication/results/grace/loo_cache/mar_psis_loo_pcc_summary.rds"
if (file.exists(loo_pcc_path)) {
  file.copy(loo_pcc_path, file.path(out_rds_dir, "mar_psis_loo_pcc_summary.rds"), overwrite = TRUE)
}

cat("Saved paper UNGA figure RDS objects and PNG previews to", out_rds_dir, "and", out_plot_dir, "\n")
