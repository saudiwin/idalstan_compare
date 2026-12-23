#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# analyze_sims.R
#
# Aggregates and plots results from sim_compare_irt_dyn.R, comparing:
#   - idealstan >= 1.1 (HMC, Pathfinder, Laplace) with discrim_corr = FALSE & TRUE
#   - MCMCpack, emIRT, DW-NOMINATE (observed-only MAR)
#   - MCMCpack_miss, emIRT_miss, DW-NOMINATE_miss (augmented with missingness
#     indicator items: 1 = absent, 0 = present)
# across missingness regimes and true discrimination correlations (0, 0.5, 0.8).
#
# Usage:
#   Rscript analyze_sims.R [sim_dir] [plots_dir] [out_data_dir] [grid_csv]
#   (defaults: data/sim_v2  plots/sim_v2  data/sim_v2_summary  sim_faster/sim_grid.csv)
# ------------------------------------------------------------------------------

r_libs_user <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(r_libs_user) && dir.exists(r_libs_user)) {
  .libPaths(unique(c(r_libs_user, .libPaths())))
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggplot2)
  library(stringr)
  library(ggthemes)
})

args <- commandArgs(trailingOnly = TRUE)
sim_dir      <- if (length(args) >= 1 && nzchar(args[1])) args[1] else Sys.getenv("SIM_DIR", "data/sim_v2")
plots_dir    <- if (length(args) >= 2 && nzchar(args[2])) args[2] else Sys.getenv("PLOTS_DIR", "plots/sim_v2")
out_data_dir <- if (length(args) >= 3 && nzchar(args[3])) args[3] else Sys.getenv("OUT_DATA_DIR", "data/sim_v2_summary")
grid_csv     <- if (length(args) >= 4 && nzchar(args[4])) args[4] else Sys.getenv("GRID_CSV", "sim_faster/sim_grid.csv")

dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_data_dir, recursive = TRUE, showWarnings = FALSE)

# Fast Kendall's tau (uses pcaPP::cor.fk when available, base fallback otherwise)
has_pcapp <- requireNamespace("pcaPP", quietly = TRUE)
fast_kendall <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3 || sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  if (has_pcapp) pcaPP::cor.fk(x[ok], y[ok]) else suppressWarnings(cor(x[ok], y[ok], method = "kendall"))
}

# Normal 95% CI helper (optional bounds clamping for correlations/proportions)
mean_ci_normal <- function(x, lower = -Inf, upper = Inf) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n == 0) return(c(mean = NA_real_, low = NA_real_, high = NA_real_))
  m <- mean(x)
  if (n == 1) return(c(mean = m, low = m, high = m))
  se <- sd(x) / sqrt(n)
  ci <- qt(0.975, df = n - 1) * se
  c(mean = m, low = max(lower, m - ci), high = min(upper, m + ci))
}

# ------------------------------------------------------------------------------
# 1. Load simulation grid (if available) and all completed RDS files
# ------------------------------------------------------------------------------
all_sims <- list.files(sim_dir, pattern = "sim_models_iter[0-9]+\\.rds$", full.names = TRUE)
if (length(all_sims) == 0) {
  stop("No sim_models_iter*.rds files found in: ", sim_dir)
}
cat(sprintf("Found %d simulation RDS file(s) in %s\n", length(all_sims), sim_dir))

sim_grid <- NULL
if (file.exists(grid_csv)) {
  sim_grid <- read_csv(grid_csv, show_col_types = FALSE)
  done_iters <- as.integer(str_extract(basename(all_sims), "[0-9]+"))
  miss_sims <- filter(sim_grid, !(iter %in% done_iters))
  saveRDS(miss_sims, file.path(out_data_dir, "miss_sims.rds"))
  cat(sprintf("Grid rows: %d total | %d completed | %d remaining\n",
              nrow(sim_grid), sum(sim_grid$iter %in% done_iters), nrow(miss_sims)))
}

read_sim_file <- function(filename) {
  iter_num <- as.integer(str_extract(basename(filename), "[0-9]+"))
  obj <- readRDS(filename)
  if (is.data.frame(obj)) obj <- list(obj)
  df <- lapply(obj, function(x) {
    if (is.null(x) || inherits(x, "try-error") || !is.data.frame(x)) return(NULL)
    x
  }) %>% bind_rows()
  if (nrow(df) == 0) return(NULL)
  if (!("iter" %in% names(df))) df$iter <- iter_num
  # Backfill metadata columns if reading legacy (v1) RDS files
  if (!("true_discrim_corr" %in% names(df))) df$true_discrim_corr <- 0
  if (!("uses_miss_items" %in% names(df))) df$uses_miss_items <- FALSE
  if (!("fits_discrim_corr" %in% names(df))) df$fits_discrim_corr <- FALSE
  if (!("fit_failed" %in% names(df))) df$fit_failed <- is.na(df$ideal_point)
  if (!("est_discrim_rho" %in% names(df))) {
    df$est_discrim_rho <- NA_real_
    df$est_discrim_rho_low <- NA_real_
    df$est_discrim_rho_high <- NA_real_
    df$rho_in_interval <- NA_real_
  }
  if (!("cor_reg_discrim" %in% names(df))) {
    df$cor_reg_discrim <- NA_real_
    df$rmse_reg_discrim <- NA_real_
    df$cor_abs_discrim <- NA_real_
    df$rmse_abs_discrim <- NA_real_
  }
  if (!("missingness" %in% names(df)) && !is.null(sim_grid)) {
    df <- left_join(
      select(df, -any_of(c("true_coef"))),
      sim_grid,
      by = "iter"
    )
  }
  df$true_ideal_point <- as.numeric(df$true_ideal_point)
  df$true_ideal_point_raw <- as.numeric(df$true_ideal_point_raw)
  df
}

sim_draws <- lapply(all_sims, read_sim_file) %>% bind_rows() %>% ungroup()
cat(sprintf("Loaded %s person-time-model rows across %d unique (iter, sim) draws.\n",
            format(nrow(sim_draws), big.mark = ","),
            n_distinct(paste(sim_draws$iter, sim_draws$sim))))

# ------------------------------------------------------------------------------
# 2. Label models & conditions, compute sign-corrected metrics
# ------------------------------------------------------------------------------
model_levels <- c(
  "idealstan_corr", "idealstan",
  "pathfinder_corr", "pathfinder",
  "laplace_corr", "laplace",
  "MCMCpack_miss", "MCMCpack",
  "emIRT_miss", "emIRT",
  "DW-NOMINATE_miss", "DW-NOMINATE"
)

model_labels <- c(
  idealstan_corr     = "idealstan (HMC, corr)",
  idealstan          = "idealstan (HMC)",
  pathfinder_corr    = "Pathfinder (corr)",
  pathfinder         = "Pathfinder",
  laplace_corr       = "Laplace (corr)",
  laplace            = "Laplace",
  MCMCpack_miss      = "MCMCpack (+ miss ind.)",
  MCMCpack           = "MCMCpack",
  emIRT_miss         = "emIRT (+ miss ind.)",
  emIRT              = "emIRT",
  `DW-NOMINATE_miss` = "DW-NOMINATE (+ miss ind.)",
  `DW-NOMINATE`      = "DW-NOMINATE"
)

rse <- function(a, b) sqrt((a - b)^2)

sim_draws <- sim_draws %>%
  mutate(
    missingness = as.logical(missingness),
    true_discrim_corr = ifelse(missingness, as.numeric(true_discrim_corr), 0),
    miss_corr_label = case_when(
      !missingness ~ "No missingness",
      TRUE         ~ paste0("Missing (rho = ", true_discrim_corr, ")")
    ),
    miss_corr_label = factor(
      miss_corr_label,
      levels = unique(c("No missingness",
                        paste0("Missing (rho = ", sort(unique(true_discrim_corr[missingness])), ")")))
    ),
    time_process_label = factor(
      time_process,
      levels = c("AR", "GP", "random", "splines"),
      labels = c("AR(1)", "Gaussian Process", "Random Walk", "Spline")
    ),
    model_label = factor(
      model_labels[as.character(model)],
      levels = unname(model_labels[model_levels])
    ),
    model_group = case_when(
      fits_discrim_corr ~ "idealstan (discrim_corr = TRUE)",
      str_detect(model, "^(idealstan|pathfinder|laplace)") ~ "idealstan (discrim_corr = FALSE)",
      uses_miss_items   ~ "Naive (+ missingness indicator)",
      TRUE              ~ "Naive (observed only)"
    ),
    time_elapsed_min = as.numeric(time_elapsed, units = "secs") / 60
  ) %>%
  group_by(model, sim, iter) %>%
  mutate(
    sign_rotation = {
      ok <- is.finite(ideal_point) & is.finite(true_ideal_point)
      if (!any(ok)) NA_real_ else {
        as.numeric(sum(rse(ideal_point[ok], true_ideal_point[ok])) >
                     sum(1.2 * rse(-1 * ideal_point[ok], true_ideal_point[ok])))
      }
    }
  ) %>%
  ungroup() %>%
  mutate(
    ideal_point_aligned = ifelse(sign_rotation == 1, -1 * ideal_point, ideal_point),
    rmse_corrected      = rse(ideal_point_aligned, true_ideal_point),
    coef_rmse_corrected = ifelse(
      sign_rotation == 1,
      rse(-1 * as.numeric(true_est_coef), as.numeric(est_coef)),
      rse(as.numeric(true_est_coef), as.numeric(est_coef))
    ),
    coverage_correct = ifelse(
      sign_rotation == 1,
      as.numeric((-1 * true_ideal_point > ideal_point_low) & (-1 * true_ideal_point < ideal_point_high)),
      as.numeric((true_ideal_point > ideal_point_low) & (true_ideal_point < ideal_point_high))
    ),
    s_error_est = ifelse(
      sign_rotation == 1,
      as.numeric(est_coef_pval < 0.05 & sign(est_coef) == sign(true_est_coef)),
      as.numeric(est_coef_pval < 0.05 & sign(est_coef) != sign(true_est_coef))
    ),
    m_error = ifelse(est_coef_pval < 0.05, abs(est_coef) / abs(true_est_coef), NA_real_),
    sig_power = as.numeric(est_coef_pval < 0.05)
  )

# Per-replication summary table (1 row per iter x sim x model)
rep_summary <- sim_draws %>%
  group_by(iter, sim, model, model_label, model_group,
           time_process, time_process_label,
           missingness, true_discrim_corr, miss_corr_label,
           n_persons, n_items, time_points, time_sd,
           uses_miss_items, fits_discrim_corr) %>%
  summarise(
    fit_failed       = all(is.na(ideal_point)) || any(fit_failed, na.rm = TRUE),
    sign_rotation    = first(sign_rotation),
    rmse_corrected   = mean(rmse_corrected, na.rm = TRUE),
    kendall_tau      = fast_kendall(ideal_point_aligned, true_ideal_point),
    pearson_r        = {
      ok <- is.finite(ideal_point_aligned) & is.finite(true_ideal_point)
      if (sum(ok) >= 3 && sd(ideal_point_aligned[ok]) > 0) cor(ideal_point_aligned[ok], true_ideal_point[ok]) else NA_real_
    },
    coverage         = mean(coverage_correct, na.rm = TRUE),
    coef_rmse        = first(coef_rmse_corrected),
    s_error          = first(s_error_est),
    m_error          = first(m_error),
    power            = first(sig_power),
    cor_reg_discrim  = first(cor_reg_discrim),
    rmse_reg_discrim = first(rmse_reg_discrim),
    cor_abs_discrim  = first(cor_abs_discrim),
    rmse_abs_discrim = first(rmse_abs_discrim),
    est_discrim_rho  = first(est_discrim_rho),
    est_discrim_rho_low  = first(est_discrim_rho_low),
    est_discrim_rho_high = first(est_discrim_rho_high),
    rho_in_interval  = first(rho_in_interval),
    time_elapsed_min = first(time_elapsed_min),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x)))

# Aggregated summary across replications
cond_summary <- rep_summary %>%
  group_by(model, model_label, model_group, miss_corr_label, missingness,
           true_discrim_corr, time_process_label) %>%
  summarise(
    n_reps             = n(),
    failure_rate       = mean(fit_failed, na.rm = TRUE),
    rmse_mean          = mean_ci_normal(rmse_corrected)["mean"],
    rmse_lo            = mean_ci_normal(rmse_corrected)["low"],
    rmse_hi            = mean_ci_normal(rmse_corrected)["high"],
    kendall_mean       = mean_ci_normal(kendall_tau, -1, 1)["mean"],
    kendall_lo         = mean_ci_normal(kendall_tau, -1, 1)["low"],
    kendall_hi         = mean_ci_normal(kendall_tau, -1, 1)["high"],
    pearson_mean       = mean_ci_normal(pearson_r, -1, 1)["mean"],
    coverage_mean      = mean_ci_normal(coverage, 0, 1)["mean"],
    coverage_lo        = mean_ci_normal(coverage, 0, 1)["low"],
    coverage_hi        = mean_ci_normal(coverage, 0, 1)["high"],
    sign_rot_mean      = mean_ci_normal(sign_rotation, 0, 1)["mean"],
    sign_rot_lo        = mean_ci_normal(sign_rotation, 0, 1)["low"],
    sign_rot_hi        = mean_ci_normal(sign_rotation, 0, 1)["high"],
    coef_rmse_mean     = mean_ci_normal(coef_rmse, 0, Inf)["mean"],
    coef_rmse_lo       = mean_ci_normal(coef_rmse, 0, Inf)["low"],
    coef_rmse_hi       = mean_ci_normal(coef_rmse, 0, Inf)["high"],
    s_error_mean       = mean_ci_normal(s_error, 0, 1)["mean"],
    s_error_lo         = mean_ci_normal(s_error, 0, 1)["low"],
    s_error_hi         = mean_ci_normal(s_error, 0, 1)["high"],
    m_error_mean       = mean_ci_normal(m_error, 0, Inf)["mean"],
    m_error_lo         = mean_ci_normal(m_error, 0, Inf)["low"],
    m_error_hi         = mean_ci_normal(m_error, 0, Inf)["high"],
    power_mean         = mean_ci_normal(power, 0, 1)["mean"],
    power_lo           = mean_ci_normal(power, 0, 1)["low"],
    power_hi           = mean_ci_normal(power, 0, 1)["high"],
    cor_reg_mean       = mean_ci_normal(cor_reg_discrim, -1, 1)["mean"],
    cor_reg_lo         = mean_ci_normal(cor_reg_discrim, -1, 1)["low"],
    cor_reg_hi         = mean_ci_normal(cor_reg_discrim, -1, 1)["high"],
    cor_abs_mean       = mean_ci_normal(cor_abs_discrim, -1, 1)["mean"],
    cor_abs_lo         = mean_ci_normal(cor_abs_discrim, -1, 1)["low"],
    cor_abs_hi         = mean_ci_normal(cor_abs_discrim, -1, 1)["high"],
    time_min_mean      = mean(time_elapsed_min, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(rep_summary, file.path(out_data_dir, "rep_summary.csv"))
write_csv(cond_summary, file.path(out_data_dir, "summary_by_condition.csv"))
saveRDS(list(rep_summary = rep_summary, cond_summary = cond_summary),
        file.path(out_data_dir, "sim_summaries.rds"))

# discrim_rho recovery table (for discrim_corr = TRUE models)
rho_summary <- rep_summary %>%
  filter(fits_discrim_corr) %>%
  group_by(model, model_label, true_discrim_corr, time_process_label) %>%
  summarise(
    n_reps       = n(),
    failure_rate = mean(fit_failed, na.rm = TRUE),
    rho_mean     = mean_ci_normal(est_discrim_rho, -1, 1)["mean"],
    rho_lo       = mean_ci_normal(est_discrim_rho, -1, 1)["low"],
    rho_hi       = mean_ci_normal(est_discrim_rho, -1, 1)["high"],
    rho_bias     = mean(est_discrim_rho - true_discrim_corr, na.rm = TRUE),
    rho_rmse     = sqrt(mean((est_discrim_rho - true_discrim_corr)^2, na.rm = TRUE)),
    rho_coverage = mean(rho_in_interval, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(rho_summary, file.path(out_data_dir, "summary_discrim_rho.csv"))

# ------------------------------------------------------------------------------
# 3. Helper for saving plots cleanly
# ------------------------------------------------------------------------------
save_plot <- function(p, stem, width = 10, height = 6.5) {
  saveRDS(p, file.path(out_data_dir, paste0(stem, ".rds")))
  ggsave(file.path(plots_dir, paste0(stem, ".png")), plot = p,
         width = width, height = height, dpi = 300)
}

base_theme <- function() {
  ggthemes::theme_clean() +
    theme(
      legend.position = "top",
      plot.caption    = element_text(size = 8),
      axis.text.x     = element_text(angle = 30, hjust = 1, size = 8)
    )
}

# ------------------------------------------------------------------------------
# 4. Plots
# ------------------------------------------------------------------------------

# Plot 1: Kendall's tau by model, time process, and missingness/rho
p_kendall <- cond_summary %>%
  filter(!is.na(kendall_mean)) %>%
  ggplot(aes(y = kendall_mean, x = reorder(model_label, kendall_mean))) +
  geom_pointrange(aes(ymin = kendall_lo, ymax = kendall_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Kendall's Tau",
    x = NULL,
    caption = str_wrap("Mean Kendall's tau (with 95% CIs) between estimated and true dynamic ideal points across missingness regimes and true observed/missingness discrimination correlations (rho).", 85)
  ) +
  base_theme()
save_plot(p_kendall, "kendall_tau_by_corr")

# Plot 2: Ideal-point RMSE by model, time process, and missingness/rho
p_rmse <- cond_summary %>%
  filter(!is.na(rmse_mean)) %>%
  ggplot(aes(y = rmse_mean, x = reorder(model_label, rmse_mean))) +
  geom_pointrange(aes(ymin = rmse_lo, ymax = rmse_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Ideal Point RMSE (Sign-Aligned)",
    x = NULL,
    caption = str_wrap("Mean sign-aligned RMSE (with 95% CIs) of standardized estimated vs. true dynamic ideal points.", 85)
  ) +
  base_theme()
save_plot(p_rmse, "rmse_by_corr")

# Plot 3: Head-to-head missingness comparison faceted by true rho (pooled over time processes)
if (any(rep_summary$missingness)) {
  miss_by_rho <- rep_summary %>%
    filter(missingness) %>%
    group_by(model_label, model_group, true_discrim_corr) %>%
    summarise(
      rmse_mean    = mean_ci_normal(rmse_corrected, 0, Inf)["mean"],
      rmse_lo      = mean_ci_normal(rmse_corrected, 0, Inf)["low"],
      rmse_hi      = mean_ci_normal(rmse_corrected, 0, Inf)["high"],
      kendall_mean = mean_ci_normal(kendall_tau, -1, 1)["mean"],
      kendall_lo   = mean_ci_normal(kendall_tau, -1, 1)["low"],
      kendall_hi   = mean_ci_normal(kendall_tau, -1, 1)["high"],
      .groups = "drop"
    ) %>%
    mutate(rho_facet = factor(paste0("True rho = ", true_discrim_corr)))

  p_miss_rmse <- miss_by_rho %>%
    filter(!is.na(rmse_mean)) %>%
    ggplot(aes(x = rmse_mean, y = fct_rev(model_label), colour = model_group)) +
    geom_pointrange(aes(xmin = rmse_lo, xmax = rmse_hi)) +
    facet_wrap(~rho_facet, nrow = 1) +
    scale_colour_viridis_d(name = "Model Class", end = 0.85) +
    labs(
      x = "Ideal Point RMSE (Lower is Better)",
      y = NULL,
      caption = str_wrap("Comparison under non-ignorable missingness: naive observed-only models, naive models augmented with missingness indicator items, and idealstan with independent vs. Gaussian-copula correlated discriminations.", 90)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_miss_rmse, "missing_rmse_by_rho", width = 11, height = 5.5)

  p_miss_tau <- miss_by_rho %>%
    filter(!is.na(kendall_mean)) %>%
    ggplot(aes(x = kendall_mean, y = fct_rev(model_label), colour = model_group)) +
    geom_pointrange(aes(xmin = kendall_lo, xmax = kendall_hi)) +
    facet_wrap(~rho_facet, nrow = 1) +
    scale_colour_viridis_d(name = "Model Class", end = 0.85) +
    labs(
      x = "Kendall's Tau (Higher is Better)",
      y = NULL,
      caption = str_wrap("Rank-order recovery under non-ignorable missingness across true discrimination correlation values (rho).", 90)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_miss_tau, "missing_kendall_by_rho", width = 11, height = 5.5)
}

# Plot 4: Item discrimination recovery (observed & missingness) by true rho
discrim_long <- rep_summary %>%
  filter(missingness) %>%
  select(model_label, model_group, true_discrim_corr, cor_reg_discrim, cor_abs_discrim) %>%
  pivot_longer(c(cor_reg_discrim, cor_abs_discrim), names_to = "stage", values_to = "r") %>%
  filter(!is.na(r)) %>%
  mutate(
    stage = recode(stage,
                   cor_reg_discrim = "Observed Vote Discrimination (gamma)",
                   cor_abs_discrim = "Missingness Discrimination (nu)")
  ) %>%
  group_by(model_label, model_group, true_discrim_corr, stage) %>%
  summarise(
    r_mean = mean_ci_normal(r, -1, 1)["mean"],
    r_lo   = mean_ci_normal(r, -1, 1)["low"],
    r_hi   = mean_ci_normal(r, -1, 1)["high"],
    .groups = "drop"
  )

if (nrow(discrim_long) > 0) {
  p_discrim <- discrim_long %>%
    ggplot(aes(x = factor(true_discrim_corr), y = r_mean,
               colour = model_label, group = model_label)) +
    geom_pointrange(aes(ymin = r_lo, ymax = r_hi), position = position_dodge(0.45)) +
    geom_line(position = position_dodge(0.45), alpha = 0.6) +
    facet_wrap(~stage) +
    scale_colour_viridis_d(name = "Model") +
    labs(
      x = "True Discrimination Correlation (rho)",
      y = "Correlation with True Item Discrimination",
      caption = str_wrap("Sign-aligned correlation between estimated and true item discriminations for observed outcomes and missingness indicators.", 85)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_discrim, "discrim_recovery_by_rho", width = 10.5, height = 5.5)
}

# Plot 5: Recovery of discrim_rho in idealstan (discrim_corr = TRUE)
if (nrow(rho_summary) > 0 && any(!is.na(rho_summary$rho_mean))) {
  p_rho <- rho_summary %>%
    filter(!is.na(rho_mean)) %>%
    ggplot(aes(x = factor(true_discrim_corr), y = rho_mean, colour = model_label)) +
    geom_hline(data = distinct(rho_summary, true_discrim_corr),
               aes(yintercept = true_discrim_corr),
               linetype = "dashed", colour = "grey50", alpha = 0.7) +
    geom_pointrange(aes(ymin = rho_lo, ymax = rho_hi), position = position_dodge(0.45)) +
    facet_wrap(~time_process_label) +
    scale_colour_viridis_d(name = "Model", end = 0.85) +
    labs(
      x = "True Discrimination Correlation (rho)",
      y = "Estimated discrim_rho (Posterior Median)",
      caption = str_wrap("Recovery of the Gaussian-copula discrimination correlation (discrim_rho) across idealstan estimation methods. Dashed lines mark true rho values.", 85)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_rho, "discrim_rho_recovery", width = 9.5, height = 6)
}

# Plot 6: 95% CI coverage
p_cov <- cond_summary %>%
  filter(!is.na(coverage_mean)) %>%
  ggplot(aes(y = coverage_mean, x = reorder(model_label, coverage_mean))) +
  geom_pointrange(aes(ymin = coverage_lo, ymax = coverage_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  geom_hline(yintercept = 0.95, linetype = 2) +
  facet_wrap(~time_process_label, scales = "free_y") +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "95% Interval Coverage",
    x = NULL,
    caption = str_wrap("Average 95% posterior / parametric-bootstrap interval coverage of true standardized ideal points.", 85)
  ) +
  base_theme()
save_plot(p_cov, "coverage_corrected")

# Plot 7: Sign rotations
p_rot <- cond_summary %>%
  filter(!is.na(sign_rot_mean)) %>%
  ggplot(aes(y = sign_rot_mean, x = reorder(model_label, sign_rot_mean))) +
  geom_pointrange(aes(ymin = sign_rot_lo, ymax = sign_rot_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Proportion of Sign Rotations",
    x = NULL,
    caption = str_wrap("Share of replications where reversing the sign of estimated ideal points reduced RMSE relative to truth by >20%.", 85)
  ) +
  base_theme()
save_plot(p_rot, "sign_rotate")

# Plot 8: Downstream regression coefficient RMSE
p_coef <- cond_summary %>%
  filter(!is.na(coef_rmse_mean)) %>%
  ggplot(aes(y = coef_rmse_mean, x = reorder(model_label, coef_rmse_mean))) +
  geom_pointrange(aes(ymin = coef_rmse_lo, ymax = coef_rmse_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Downstream Regression Coef. RMSE",
    x = NULL,
    caption = str_wrap("RMSE of the interaction coefficient estimated from downstream OLS using each model's ideal points.", 85)
  ) +
  base_theme()
save_plot(p_coef, "coef_corrected")

# Plot 9: S errors
p_serr <- cond_summary %>%
  filter(!is.na(s_error_mean)) %>%
  ggplot(aes(y = s_error_mean, x = reorder(model_label, s_error_mean))) +
  geom_pointrange(aes(ymin = s_error_lo, ymax = s_error_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label) +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Proportion of S-Errors",
    x = NULL,
    caption = str_wrap("Proportion of statistically significant (p < 0.05) downstream interaction estimates having the wrong sign.", 85)
  ) +
  base_theme()
save_plot(p_serr, "s_errors")

# Plot 10: M errors (pooled over time processes, matching original paper)
m_err_pooled <- rep_summary %>%
  group_by(model_label, miss_corr_label) %>%
  summarise(
    mean_est = mean_ci_normal(m_error)["mean"],
    low_ci   = mean_ci_normal(m_error)["low"],
    high_ci  = mean_ci_normal(m_error)["high"],
    .groups = "drop"
  ) %>%
  filter(!is.na(mean_est))

if (nrow(m_err_pooled) > 0) {
  p_merr <- m_err_pooled %>%
    ggplot(aes(y = mean_est, x = reorder(model_label, mean_est))) +
    geom_pointrange(aes(ymin = low_ci, ymax = high_ci,
                        colour = miss_corr_label, linetype = miss_corr_label),
                    position = position_dodge(0.6)) +
    scale_colour_viridis_d(name = "Missingness / True rho") +
    scale_linetype_discrete(name = "Missingness / True rho") +
    labs(
      y = "Average M-Error (|est| / |true|)",
      x = NULL,
      caption = str_wrap("Exaggeration ratio (M-error) for statistically significant (p < 0.05) downstream regression coefficients.", 85)
    ) +
    base_theme()
  save_plot(p_merr, "m_errors", width = 9.5, height = 5.5)
}

# Plot 11: Statistical power
p_power <- cond_summary %>%
  filter(!is.na(power_mean)) %>%
  ggplot(aes(y = power_mean, x = reorder(model_label, power_mean))) +
  geom_pointrange(aes(ymin = power_lo, ymax = power_hi,
                      colour = miss_corr_label, linetype = miss_corr_label),
                  position = position_dodge(0.6)) +
  facet_wrap(~time_process_label) +
  scale_colour_viridis_d(name = "Missingness / True rho") +
  scale_linetype_discrete(name = "Missingness / True rho") +
  labs(
    y = "Statistical Power (Pr[p < 0.05])",
    x = NULL,
    caption = str_wrap("Share of replications rejecting H0 at p < 0.05 in the downstream interaction regression.", 85)
  ) +
  base_theme()
save_plot(p_power, "power")

# Plot 12: Estimation runtime
p_time <- rep_summary %>%
  group_by(time_process_label, model_label) %>%
  summarise(mean_time = mean(time_elapsed_min, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(mean_time)) %>%
  mutate(time_label = round(mean_time, 2)) %>%
  ggplot(aes(y = mean_time, x = reorder(model_label, mean_time))) +
  geom_col() +
  geom_text(aes(label = time_label), vjust = -0.35, size = 2.8) +
  facet_wrap(~time_process_label, scales = "free_y") +
  labs(
    y = "Average Minutes per Replication",
    x = NULL,
    caption = str_wrap("Mean wall-clock minutes per replication, including parametric bootstrap for emIRT and DW-NOMINATE.", 85)
  ) +
  base_theme()
save_plot(p_time, "time_elapsed")

# Plot 13: Fit failure rate (especially informative for Laplace/Pathfinder with discrim_corr=TRUE & DW-NOMINATE)
p_fail <- cond_summary %>%
  ggplot(aes(y = failure_rate, x = reorder(model_label, failure_rate),
             fill = miss_corr_label)) +
  geom_col(position = position_dodge(0.8)) +
  facet_wrap(~time_process_label) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_fill_viridis_d(name = "Missingness / True rho") +
  labs(
    y = "Fit Failure Rate",
    x = NULL,
    caption = str_wrap("Share of replications in which an estimator failed to converge or returned all-NA ideal points.", 85)
  ) +
  base_theme()
save_plot(p_fail, "fit_failure_rate")

cat("\n=== Summary of key metrics (pooled over time processes) ===\n")
rep_summary %>%
  group_by(miss_corr_label, model_label) %>%
  summarise(
    n = n(),
    fail_pct = round(100 * mean(fit_failed), 1),
    rmse = round(mean(rmse_corrected, na.rm = TRUE), 3),
    tau  = round(mean(kendall_tau, na.rm = TRUE), 3),
    cov  = round(mean(coverage, na.rm = TRUE), 3),
    r_reg = round(mean(cor_reg_discrim, na.rm = TRUE), 3),
    r_abs = round(mean(cor_abs_discrim, na.rm = TRUE), 3),
    rho_hat = round(mean(est_discrim_rho, na.rm = TRUE), 3),
    min_run = round(mean(time_elapsed_min, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)

cat(sprintf("\nSaved summaries to %s and plots to %s\n", out_data_dir, plots_dir))
