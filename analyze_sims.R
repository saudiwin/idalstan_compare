#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# analyze_sims.R
#
# Aggregates and plots results from sim_compare_irt_dyn.R, comparing:
#   - idealstan >= 1.1 (HMC, Pathfinder, Laplace) with discrim_corr = FALSE & TRUE
#   - MCMCpack, emIRT (observed-only MAR)
#   - MCMCpack_miss, emIRT_miss (augmented with missingness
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
  library(patchwork)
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
  loo_num_cols <- c(
    "n_obs_loo", "elpd_loo_obs", "se_elpd_loo_obs", "looic_obs",
    "p_loo_obs", "waic_obs", "pareto_k_bad_obs", "mean_elpd_obs",
    "n_joint_loo", "elpd_loo_joint", "se_elpd_loo_joint", "looic_joint",
    "p_loo_joint", "waic_joint", "pareto_k_bad_joint", "mean_elpd_joint",
    "elpd_loo_abs", "looic_abs", "mean_elpd_abs",
    "elpd_diff_obs_vs_is", "se_diff_obs_vs_is", "looic_diff_obs_vs_is",
    "elpd_diff_joint_vs_is", "se_diff_joint_vs_is", "looic_diff_joint_vs_is",
    "elpd_diff_abs_vs_is", "se_diff_abs_vs_is",
    "looic_rank_obs", "looic_rank_joint",
    "elpd_diff_corr_vs_indep_obs", "se_diff_corr_vs_indep_obs",
    "elpd_diff_corr_vs_indep_joint", "se_diff_corr_vs_indep_joint",
    "elpd_diff_miss_vs_mar_obs", "se_diff_miss_vs_mar_obs",
    "oracle_elpd_obs", "kl_div_obs", "pcc_obs",
    "oracle_elpd_joint", "kl_div_joint", "pcc_joint",
    "loo_bias_obs", "loo_bias_joint",
    "ess_bulk_median", "ess_bulk_q10", "ess_bulk_min",
    "ess_tail_median", "ess_per_sec", "ess_min_per_sec"
  )
  for (lc in loo_num_cols) {
    if (!(lc %in% names(df))) df[[lc]] <- NA_real_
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

sim_draws <- lapply(all_sims, read_sim_file) %>%
  bind_rows() %>%
  ungroup() %>%
  dplyr::filter(!(model %in% c("DW-NOMINATE", "DW-NOMINATE_miss")))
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
  "emIRT_miss", "emIRT"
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
  emIRT              = "emIRT"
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
    ess_bulk_median  = first(ess_bulk_median),
    ess_bulk_q10     = first(ess_bulk_q10),
    ess_bulk_min     = first(ess_bulk_min),
    ess_tail_median  = first(ess_tail_median),
    ess_per_sec      = first(ess_per_sec),
    ess_min_per_sec  = first(ess_min_per_sec),
    # Exact PSIS-LOO & WAIC metrics (observed votes, joint vote+missingness, absence stage)
    n_obs_loo                     = first(n_obs_loo),
    elpd_loo_obs                  = first(elpd_loo_obs),
    se_elpd_loo_obs               = first(se_elpd_loo_obs),
    looic_obs                     = first(looic_obs),
    p_loo_obs                     = first(p_loo_obs),
    waic_obs                      = first(waic_obs),
    pareto_k_bad_obs              = first(pareto_k_bad_obs),
    mean_elpd_obs                 = first(mean_elpd_obs),
    n_joint_loo                   = first(n_joint_loo),
    elpd_loo_joint                = first(elpd_loo_joint),
    se_elpd_loo_joint             = first(se_elpd_loo_joint),
    looic_joint                   = first(looic_joint),
    p_loo_joint                   = first(p_loo_joint),
    waic_joint                    = first(waic_joint),
    pareto_k_bad_joint            = first(pareto_k_bad_joint),
    mean_elpd_joint               = first(mean_elpd_joint),
    elpd_loo_abs                  = first(elpd_loo_abs),
    looic_abs                     = first(looic_abs),
    mean_elpd_abs                 = first(mean_elpd_abs),
    elpd_diff_obs_vs_is           = first(elpd_diff_obs_vs_is),
    se_diff_obs_vs_is             = first(se_diff_obs_vs_is),
    looic_diff_obs_vs_is          = first(looic_diff_obs_vs_is),
    elpd_diff_joint_vs_is         = first(elpd_diff_joint_vs_is),
    se_diff_joint_vs_is           = first(se_diff_joint_vs_is),
    looic_diff_joint_vs_is        = first(looic_diff_joint_vs_is),
    elpd_diff_abs_vs_is           = first(elpd_diff_abs_vs_is),
    se_diff_abs_vs_is             = first(se_diff_abs_vs_is),
    looic_rank_obs                = first(looic_rank_obs),
    looic_rank_joint              = first(looic_rank_joint),
    elpd_diff_corr_vs_indep_obs   = first(elpd_diff_corr_vs_indep_obs),
    se_diff_corr_vs_indep_obs     = first(se_diff_corr_vs_indep_obs),
    elpd_diff_corr_vs_indep_joint = first(elpd_diff_corr_vs_indep_joint),
    se_diff_corr_vs_indep_joint   = first(se_diff_corr_vs_indep_joint),
    elpd_diff_miss_vs_mar_obs     = first(elpd_diff_miss_vs_mar_obs),
    se_diff_miss_vs_mar_obs       = first(se_diff_miss_vs_mar_obs),
    oracle_elpd_obs               = first(oracle_elpd_obs),
    kl_div_obs                    = first(kl_div_obs),
    pcc_obs                       = first(pcc_obs),
    oracle_elpd_joint             = first(oracle_elpd_joint),
    kl_div_joint                  = first(kl_div_joint),
    pcc_joint                     = first(pcc_joint),
    loo_bias_obs                  = first(loo_bias_obs),
    loo_bias_joint                = first(loo_bias_joint),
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
    mean_elpd_obs_mean = mean_ci_normal(mean_elpd_obs)["mean"],
    mean_elpd_obs_lo   = mean_ci_normal(mean_elpd_obs)["low"],
    mean_elpd_obs_hi   = mean_ci_normal(mean_elpd_obs)["high"],
    elpd_diff_obs_mean = mean_ci_normal(elpd_diff_obs_vs_is)["mean"],
    elpd_diff_obs_lo   = mean_ci_normal(elpd_diff_obs_vs_is)["low"],
    elpd_diff_obs_hi   = mean_ci_normal(elpd_diff_obs_vs_is)["high"],
    looic_obs_mean     = mean(looic_obs, na.rm = TRUE),
    looic_rank_obs_mean = mean(looic_rank_obs, na.rm = TRUE),
    pareto_k_obs_mean  = mean_ci_normal(pareto_k_bad_obs, 0, 1)["mean"],
    mean_elpd_joint_mean = mean_ci_normal(mean_elpd_joint)["mean"],
    elpd_diff_joint_mean = mean_ci_normal(elpd_diff_joint_vs_is)["mean"],
    elpd_diff_joint_lo   = mean_ci_normal(elpd_diff_joint_vs_is)["low"],
    elpd_diff_joint_hi   = mean_ci_normal(elpd_diff_joint_vs_is)["high"],
    looic_joint_mean     = mean(looic_joint, na.rm = TRUE),
    looic_rank_joint_mean = mean(looic_rank_joint, na.rm = TRUE),
    pareto_k_joint_mean  = mean_ci_normal(pareto_k_bad_joint, 0, 1)["mean"],
    kl_div_obs_mean      = mean_ci_normal(kl_div_obs, 0, Inf)["mean"],
    kl_div_obs_lo        = mean_ci_normal(kl_div_obs, 0, Inf)["low"],
    kl_div_obs_hi        = mean_ci_normal(kl_div_obs, 0, Inf)["high"],
    pcc_obs_mean         = mean_ci_normal(pcc_obs, 0, 1)["mean"],
    pcc_obs_lo           = mean_ci_normal(pcc_obs, 0, 1)["low"],
    pcc_obs_hi           = mean_ci_normal(pcc_obs, 0, 1)["high"],
    kl_div_joint_mean    = mean_ci_normal(kl_div_joint, 0, Inf)["mean"],
    kl_div_joint_lo      = mean_ci_normal(kl_div_joint, 0, Inf)["low"],
    kl_div_joint_hi      = mean_ci_normal(kl_div_joint, 0, Inf)["high"],
    pcc_joint_mean       = mean_ci_normal(pcc_joint, 0, 1)["mean"],
    pcc_joint_lo         = mean_ci_normal(pcc_joint, 0, 1)["low"],
    pcc_joint_hi         = mean_ci_normal(pcc_joint, 0, 1)["high"],
    loo_bias_obs_mean    = mean(loo_bias_obs, na.rm = TRUE),
    loo_bias_joint_mean  = mean(loo_bias_joint, na.rm = TRUE),
    time_min_mean        = mean(time_elapsed_min, na.rm = TRUE),
    ess_bulk_mean        = mean_ci_normal(ess_bulk_median, 0, Inf)["mean"],
    ess_bulk_lo          = mean_ci_normal(ess_bulk_median, 0, Inf)["low"],
    ess_bulk_hi          = mean_ci_normal(ess_bulk_median, 0, Inf)["high"],
    ess_bulk_min_mean    = mean_ci_normal(ess_bulk_min, 0, Inf)["mean"],
    ess_tail_mean        = mean_ci_normal(ess_tail_median, 0, Inf)["mean"],
    ess_per_sec_mean     = mean_ci_normal(ess_per_sec, 0, Inf)["mean"],
    ess_per_sec_lo       = mean_ci_normal(ess_per_sec, 0, Inf)["low"],
    ess_per_sec_hi       = mean_ci_normal(ess_per_sec, 0, Inf)["high"],
    ess_min_per_sec_mean = mean_ci_normal(ess_min_per_sec, 0, Inf)["mean"],
    .groups = "drop"
  )

# Dedicated PSIS-LOO & WAIC summary tables
loo_cond_summary <- rep_summary %>%
  group_by(model, model_label, model_group, miss_corr_label, missingness,
           true_discrim_corr, time_process_label) %>%
  summarise(
    n_loo_obs            = sum(is.finite(elpd_loo_obs)),
    mean_elpd_obs        = mean(mean_elpd_obs, na.rm = TRUE),
    looic_obs_mean       = mean(looic_obs, na.rm = TRUE),
    waic_obs_mean        = mean(waic_obs, na.rm = TRUE),
    p_loo_obs_mean       = mean(p_loo_obs, na.rm = TRUE),
    elpd_diff_obs_vs_is  = mean(elpd_diff_obs_vs_is, na.rm = TRUE),
    looic_diff_obs_vs_is = mean(looic_diff_obs_vs_is, na.rm = TRUE),
    pct_beat_is_obs      = mean(elpd_diff_obs_vs_is > 0, na.rm = TRUE),
    looic_rank_obs_mean  = mean(looic_rank_obs, na.rm = TRUE),
    pct_k_bad_obs        = 100 * mean(pareto_k_bad_obs, na.rm = TRUE),
    n_loo_joint          = sum(is.finite(elpd_loo_joint)),
    mean_elpd_joint      = mean(mean_elpd_joint, na.rm = TRUE),
    looic_joint_mean     = mean(looic_joint, na.rm = TRUE),
    waic_joint_mean      = mean(waic_joint, na.rm = TRUE),
    p_loo_joint_mean     = mean(p_loo_joint, na.rm = TRUE),
    elpd_diff_joint_vs_is  = mean(elpd_diff_joint_vs_is, na.rm = TRUE),
    looic_diff_joint_vs_is = mean(looic_diff_joint_vs_is, na.rm = TRUE),
    pct_beat_is_joint    = mean(elpd_diff_joint_vs_is > 0, na.rm = TRUE),
    looic_rank_joint_mean = mean(looic_rank_joint, na.rm = TRUE),
    pct_k_bad_joint      = 100 * mean(pareto_k_bad_joint, na.rm = TRUE),
    mean_elpd_abs        = mean(mean_elpd_abs, na.rm = TRUE),
    elpd_diff_abs_vs_is  = mean(elpd_diff_abs_vs_is, na.rm = TRUE),
    oracle_elpd_obs_mean = mean(oracle_elpd_obs, na.rm = TRUE),
    kl_div_obs_mean      = mean(kl_div_obs, na.rm = TRUE),
    pcc_obs_mean         = mean(pcc_obs, na.rm = TRUE),
    loo_bias_obs_mean    = mean(loo_bias_obs, na.rm = TRUE),
    oracle_elpd_jnt_mean = mean(oracle_elpd_joint, na.rm = TRUE),
    kl_div_joint_mean    = mean(kl_div_joint, na.rm = TRUE),
    pcc_joint_mean       = mean(pcc_joint, na.rm = TRUE),
    loo_bias_joint_mean  = mean(loo_bias_joint, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x)))

loo_corr_selection <- rep_summary %>%
  filter(fits_discrim_corr, is.finite(elpd_diff_corr_vs_indep_joint) | is.finite(elpd_diff_corr_vs_indep_obs)) %>%
  mutate(
    z_corr_obs   = ifelse(se_diff_corr_vs_indep_obs > 0, elpd_diff_corr_vs_indep_obs / se_diff_corr_vs_indep_obs, NA_real_),
    z_corr_joint = ifelse(se_diff_corr_vs_indep_joint > 0, elpd_diff_corr_vs_indep_joint / se_diff_corr_vs_indep_joint, NA_real_)
  ) %>%
  group_by(model, model_label, true_discrim_corr, time_process_label) %>%
  summarise(
    n_pairs                   = n(),
    elpd_diff_obs_mean        = mean_ci_normal(elpd_diff_corr_vs_indep_obs)["mean"],
    elpd_diff_obs_lo          = mean_ci_normal(elpd_diff_corr_vs_indep_obs)["low"],
    elpd_diff_obs_hi          = mean_ci_normal(elpd_diff_corr_vs_indep_obs)["high"],
    pct_corr_wins_obs         = mean(elpd_diff_corr_vs_indep_obs > 0, na.rm = TRUE),
    pct_corr_sig_obs          = mean(z_corr_obs > 1.96, na.rm = TRUE),
    elpd_diff_joint_mean      = mean_ci_normal(elpd_diff_corr_vs_indep_joint)["mean"],
    elpd_diff_joint_lo        = mean_ci_normal(elpd_diff_corr_vs_indep_joint)["low"],
    elpd_diff_joint_hi        = mean_ci_normal(elpd_diff_corr_vs_indep_joint)["high"],
    looic_diff_joint_mean     = -2 * mean(elpd_diff_corr_vs_indep_joint, na.rm = TRUE),
    pct_corr_wins_joint       = mean(elpd_diff_corr_vs_indep_joint > 0, na.rm = TRUE),
    pct_corr_sig_joint        = mean(z_corr_joint > 1.96, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x)))

loo_miss_ind_summary <- rep_summary %>%
  filter(uses_miss_items, is.finite(elpd_diff_miss_vs_mar_obs)) %>%
  mutate(
    z_miss_obs = ifelse(se_diff_miss_vs_mar_obs > 0, elpd_diff_miss_vs_mar_obs / se_diff_miss_vs_mar_obs, NA_real_)
  ) %>%
  group_by(model, model_label, true_discrim_corr, time_process_label) %>%
  summarise(
    n_pairs                 = n(),
    elpd_diff_miss_vs_mar   = mean_ci_normal(elpd_diff_miss_vs_mar_obs)["mean"],
    elpd_diff_miss_lo       = mean_ci_normal(elpd_diff_miss_vs_mar_obs)["low"],
    elpd_diff_miss_hi       = mean_ci_normal(elpd_diff_miss_vs_mar_obs)["high"],
    pct_miss_ind_improves   = mean(elpd_diff_miss_vs_mar_obs > 0, na.rm = TRUE),
    pct_miss_ind_sig_better = mean(z_miss_obs > 1.96, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x)))

write_csv(rep_summary, file.path(out_data_dir, "rep_summary.csv"))
write_csv(cond_summary, file.path(out_data_dir, "summary_by_condition.csv"))
write_csv(loo_cond_summary, file.path(out_data_dir, "summary_loo_by_condition.csv"))
write_csv(loo_corr_selection, file.path(out_data_dir, "summary_loo_corr_selection.csv"))
write_csv(loo_miss_ind_summary, file.path(out_data_dir, "summary_loo_miss_ind.csv"))
saveRDS(
  list(
    rep_summary          = rep_summary,
    cond_summary         = cond_summary,
    loo_cond_summary     = loo_cond_summary,
    loo_corr_selection   = loo_corr_selection,
    loo_miss_ind_summary = loo_miss_ind_summary
  ),
  file.path(out_data_dir, "sim_summaries.rds")
)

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

# Main results plots focus on the correlated non-ignorable missingness regime
# (true rho = 0.8), where all 10 estimators are evaluated under the strongest
# selection dependence. Fall back gracefully if a partial run lacks rho = 0.8.
has_rho08 <- any(cond_summary$missingness & cond_summary$true_discrim_corr == 0.8, na.rm = TRUE)
cond_summary_main <- if (has_rho08) {
  cond_summary %>% filter(missingness, true_discrim_corr == 0.8)
} else {
  cond_summary
}
rep_summary_main <- if (has_rho08) {
  rep_summary %>% filter(missingness, true_discrim_corr == 0.8)
} else {
  rep_summary
}

model_class_scale <- function() {
  list(
    scale_colour_viridis_d(name = "Model Class", end = 0.85),
    guides(colour = guide_legend(nrow = 2, byrow = TRUE))
  )
}

main_plot_theme <- function() {
  base_theme() +
    theme(plot.margin = margin(t = 6, r = 10, b = 6, l = 28))
}

# Plot 1: Kendall's tau by model and time process (Missing, rho = 0.8)
p_kendall <- cond_summary_main %>%
  filter(!is.na(kendall_mean)) %>%
  ggplot(aes(y = kendall_mean, x = reorder(model_label, kendall_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = kendall_lo, ymax = kendall_hi)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  model_class_scale() +
  labs(
    y = "Kendall's Tau",
    x = NULL,
    caption = str_wrap("Mean Kendall's tau (with 95% CIs) between estimated and true dynamic ideal points under correlated non-ignorable missingness (true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_kendall, "kendall_tau_by_corr")

# Plot 2: Ideal-point RMSE by model and time process (Missing, rho = 0.8)
p_rmse <- cond_summary_main %>%
  filter(!is.na(rmse_mean)) %>%
  ggplot(aes(y = rmse_mean, x = reorder(model_label, rmse_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = rmse_lo, ymax = rmse_hi)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  model_class_scale() +
  labs(
    y = "Ideal Point RMSE (Sign-Aligned)",
    x = NULL,
    caption = str_wrap("Mean sign-aligned RMSE (with 95% CIs) of standardized estimated vs. true dynamic ideal points under correlated non-ignorable missingness (true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_rmse, "rmse_by_corr")

# Plot 3: Regime comparison plots (No missingness, rho = 0, 0.5, 0.8)
#   3a/3b: Faceted by missingness regime (all 4 regimes) for RMSE and S-errors
#   3c/3d: Faceted by model family (5 families) across all 4 regimes for RMSE and S-errors
regime_all_summary <- rep_summary %>%
  group_by(model, model_label, model_group, miss_corr_label, missingness, true_discrim_corr) %>%
  summarise(
    n_reps       = n(),
    rmse_mean    = mean_ci_normal(rmse_corrected, 0, Inf)["mean"],
    rmse_lo      = mean_ci_normal(rmse_corrected, 0, Inf)["low"],
    rmse_hi      = mean_ci_normal(rmse_corrected, 0, Inf)["high"],
    kendall_mean = mean_ci_normal(kendall_tau, -1, 1)["mean"],
    kendall_lo   = mean_ci_normal(kendall_tau, -1, 1)["low"],
    kendall_hi   = mean_ci_normal(kendall_tau, -1, 1)["high"],
    s_err_mean   = mean_ci_normal(s_error, 0, 1)["mean"],
    s_err_lo     = mean_ci_normal(s_error, 0, 1)["low"],
    s_err_hi     = mean_ci_normal(s_error, 0, 1)["high"],
    .groups = "drop"
  ) %>%
  mutate(
    regime_short = factor(
      case_when(
        !missingness ~ "No missing",
        TRUE         ~ paste0("rho = ", true_discrim_corr)
      ),
      levels = unique(c("No missing", paste0("rho = ", sort(unique(true_discrim_corr[missingness])))))
    ),
    model_family = factor(
      case_when(
        str_detect(model, "^idealstan")  ~ "idealstan (HMC)",
        str_detect(model, "^pathfinder") ~ "Pathfinder",
        str_detect(model, "^laplace")    ~ "Laplace",
        str_detect(model, "^MCMCpack")   ~ "MCMCpack",
        str_detect(model, "^emIRT")      ~ "emIRT",
        TRUE                             ~ as.character(model_label)
      ),
      levels = c("idealstan (HMC)", "Pathfinder", "Laplace", "MCMCpack", "emIRT")
    ),
    spec_variant = factor(
      case_when(
        str_detect(model, "_corr$") ~ "Correlated discrim. (corr)",
        str_detect(model, "_miss$") ~ "Augmented (+ miss ind.)",
        TRUE                        ~ "Baseline / Independent"
      ),
      levels = c("Baseline / Independent", "Correlated discrim. (corr)", "Augmented (+ miss ind.)")
    )
  )

# Plot 3a: RMSE across all 4 regimes (regimes as facets)
p_regime_rmse <- regime_all_summary %>%
  filter(!is.na(rmse_mean)) %>%
  ggplot(aes(x = rmse_mean, y = fct_rev(model_label), colour = model_group)) +
  geom_pointrange(aes(xmin = rmse_lo, xmax = rmse_hi)) +
  facet_wrap(~miss_corr_label, nrow = 1) +
  model_class_scale() +
  labs(
    x = "Ideal Point RMSE (Lower is Better)",
    y = NULL,
    caption = str_wrap("Ideal point RMSE (with 95% CIs, pooled across time processes) comparing all estimators across complete data (no missingness) and non-ignorable missingness regimes (rho = 0, 0.5, 0.8).", 95)
  ) +
  ggthemes::theme_clean() +
  theme(legend.position = "top", plot.caption = element_text(size = 8))
save_plot(p_regime_rmse, "rmse_by_regime_facets", width = 12, height = 5.6)

# Plot 3b: S-errors across all 4 regimes (regimes as facets)
p_regime_serr <- regime_all_summary %>%
  filter(!is.na(s_err_mean)) %>%
  ggplot(aes(x = s_err_mean, y = fct_rev(model_label), colour = model_group)) +
  geom_pointrange(aes(xmin = s_err_lo, xmax = s_err_hi)) +
  facet_wrap(~miss_corr_label, nrow = 1) +
  model_class_scale() +
  labs(
    x = "Proportion of S-Errors (Lower is Better)",
    y = NULL,
    caption = str_wrap("Downstream regression S-error rate (with 95% CIs, pooled across time processes) comparing all estimators across complete data (no missingness) and non-ignorable missingness regimes (rho = 0, 0.5, 0.8).", 95)
  ) +
  ggthemes::theme_clean() +
  theme(legend.position = "top", plot.caption = element_text(size = 8))
save_plot(p_regime_serr, "s_errors_by_regime_facets", width = 12, height = 5.6)

# Plot 3c: RMSE across regimes with model types (families) as facets
p_modelfac_rmse <- regime_all_summary %>%
  filter(!is.na(rmse_mean)) %>%
  ggplot(aes(x = regime_short, y = rmse_mean, colour = spec_variant, group = spec_variant)) +
  geom_line(position = position_dodge(0.35), alpha = 0.65, linewidth = 0.6) +
  geom_pointrange(aes(ymin = rmse_lo, ymax = rmse_hi),
                  position = position_dodge(0.35), size = 0.45) +
  facet_wrap(~model_family, nrow = 1) +
  scale_colour_viridis_d(name = "Specification", end = 0.82) +
  labs(
    x = "Missingness Regime",
    y = "Ideal Point RMSE (Lower is Better)",
    caption = str_wrap("Ideal point RMSE (with 95% CIs, pooled across time processes) across complete data (no missing) and non-ignorable missingness (rho = 0, 0.5, 0.8), faceted by estimator family.", 95)
  ) +
  base_theme() +
  theme(plot.margin = margin(t = 6, r = 10, b = 6, l = 14))
save_plot(p_modelfac_rmse, "rmse_by_model_facets", width = 12, height = 5.0)

# Plot 3d: S-errors across regimes with model types (families) as facets
p_modelfac_serr <- regime_all_summary %>%
  filter(!is.na(s_err_mean)) %>%
  ggplot(aes(x = regime_short, y = s_err_mean, colour = spec_variant, group = spec_variant)) +
  geom_line(position = position_dodge(0.35), alpha = 0.65, linewidth = 0.6) +
  geom_pointrange(aes(ymin = s_err_lo, ymax = s_err_hi),
                  position = position_dodge(0.35), size = 0.45) +
  facet_wrap(~model_family, nrow = 1) +
  scale_colour_viridis_d(name = "Specification", end = 0.82) +
  labs(
    x = "Missingness Regime",
    y = "Proportion of S-Errors (Lower is Better)",
    caption = str_wrap("Downstream regression S-error rate (with 95% CIs, pooled across time processes) across complete data (no missing) and non-ignorable missingness (rho = 0, 0.5, 0.8), faceted by estimator family.", 95)
  ) +
  base_theme() +
  theme(plot.margin = margin(t = 6, r = 10, b = 6, l = 14))
save_plot(p_modelfac_serr, "s_errors_by_model_facets", width = 12, height = 5.0)

# Keep backward-compatible missing-only plots (with fixed 2-row legend)
if (any(rep_summary$missingness)) {
  miss_by_rho <- regime_all_summary %>%
    filter(missingness) %>%
    mutate(rho_facet = factor(paste0("True rho = ", true_discrim_corr)))

  p_miss_rmse <- miss_by_rho %>%
    filter(!is.na(rmse_mean)) %>%
    ggplot(aes(x = rmse_mean, y = fct_rev(model_label), colour = model_group)) +
    geom_pointrange(aes(xmin = rmse_lo, xmax = rmse_hi)) +
    facet_wrap(~rho_facet, nrow = 1) +
    model_class_scale() +
    labs(
      x = "Ideal Point RMSE (Lower is Better)",
      y = NULL,
      caption = str_wrap("Comparison under non-ignorable missingness: naive observed-only models, naive models augmented with missingness indicator items, and idealstan with independent vs. Gaussian-copula correlated discriminations.", 90)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_miss_rmse, "missing_rmse_by_rho", width = 11, height = 5.6)

  p_miss_tau <- miss_by_rho %>%
    filter(!is.na(kendall_mean)) %>%
    ggplot(aes(x = kendall_mean, y = fct_rev(model_label), colour = model_group)) +
    geom_pointrange(aes(xmin = kendall_lo, xmax = kendall_hi)) +
    facet_wrap(~rho_facet, nrow = 1) +
    model_class_scale() +
    labs(
      x = "Kendall's Tau (Higher is Better)",
      y = NULL,
      caption = str_wrap("Rank-order recovery under non-ignorable missingness across true discrimination correlation values (rho).", 90)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_miss_tau, "missing_kendall_by_rho", width = 11, height = 5.6)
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

# Plot 6: 95% CI coverage (Missing, rho = 0.8)
p_cov <- cond_summary_main %>%
  filter(!is.na(coverage_mean)) %>%
  ggplot(aes(y = coverage_mean, x = reorder(model_label, coverage_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = coverage_lo, ymax = coverage_hi)) +
  geom_hline(yintercept = 0.95, linetype = 2) +
  facet_wrap(~time_process_label, scales = "free_y") +
  model_class_scale() +
  labs(
    y = "95% Interval Coverage",
    x = NULL,
    caption = str_wrap("Average 95% posterior / parametric-bootstrap interval coverage of true standardized ideal points under correlated non-ignorable missingness (true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_cov, "coverage_corrected")

# Plot 7: Sign rotations (Missing, rho = 0.8)
p_rot <- cond_summary_main %>%
  filter(!is.na(sign_rot_mean)) %>%
  ggplot(aes(y = sign_rot_mean, x = reorder(model_label, sign_rot_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = sign_rot_lo, ymax = sign_rot_hi)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  model_class_scale() +
  labs(
    y = "Proportion of Sign Rotations",
    x = NULL,
    caption = str_wrap("Share of replications where reversing the sign of estimated ideal points reduced RMSE relative to truth by >20% (correlated non-ignorable missingness, true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_rot, "sign_rotate")

# Plot 8: Downstream regression coefficient RMSE (Missing, rho = 0.8)
p_coef <- cond_summary_main %>%
  filter(!is.na(coef_rmse_mean)) %>%
  ggplot(aes(y = coef_rmse_mean, x = reorder(model_label, coef_rmse_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = coef_rmse_lo, ymax = coef_rmse_hi)) +
  facet_wrap(~time_process_label, scales = "free_y") +
  model_class_scale() +
  labs(
    y = "Downstream Regression Coef. RMSE",
    x = NULL,
    caption = str_wrap("RMSE of the interaction coefficient estimated from downstream OLS using each model's ideal points (correlated non-ignorable missingness, true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_coef, "coef_corrected")

# Plot 9: S errors (Missing, rho = 0.8)
p_serr <- cond_summary_main %>%
  filter(!is.na(s_error_mean)) %>%
  ggplot(aes(y = s_error_mean, x = reorder(model_label, s_error_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = s_error_lo, ymax = s_error_hi)) +
  facet_wrap(~time_process_label) +
  model_class_scale() +
  labs(
    y = "Proportion of S-Errors",
    x = NULL,
    caption = str_wrap("Proportion of statistically significant (p < 0.05) downstream interaction estimates having the wrong sign (correlated non-ignorable missingness, true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_serr, "s_errors")

# Plot 10: M errors (pooled over time processes, Missing, rho = 0.8)
m_err_pooled <- rep_summary_main %>%
  group_by(model_label, model_group) %>%
  summarise(
    mean_est = mean_ci_normal(m_error)["mean"],
    low_ci   = mean_ci_normal(m_error)["low"],
    high_ci  = mean_ci_normal(m_error)["high"],
    .groups = "drop"
  ) %>%
  filter(!is.na(mean_est))

if (nrow(m_err_pooled) > 0) {
  p_merr <- m_err_pooled %>%
    ggplot(aes(y = mean_est, x = reorder(model_label, mean_est),
               colour = model_group)) +
    geom_pointrange(aes(ymin = low_ci, ymax = high_ci)) +
    model_class_scale() +
    labs(
      y = "Average M-Error (|est| / |true|)",
      x = NULL,
      caption = str_wrap("Exaggeration ratio (M-error) for statistically significant (p < 0.05) downstream regression coefficients (correlated non-ignorable missingness, true rho = 0.8).", 88)
    ) +
    main_plot_theme()
  save_plot(p_merr, "m_errors", width = 9.5, height = 5.5)
}

# Plot 11: Statistical power (Missing, rho = 0.8)
p_power <- cond_summary_main %>%
  filter(!is.na(power_mean)) %>%
  ggplot(aes(y = power_mean, x = reorder(model_label, power_mean),
             colour = model_group)) +
  geom_pointrange(aes(ymin = power_lo, ymax = power_hi)) +
  facet_wrap(~time_process_label) +
  model_class_scale() +
  labs(
    y = "Statistical Power (Pr[p < 0.05])",
    x = NULL,
    caption = str_wrap("Share of replications rejecting H0 at p < 0.05 in the downstream interaction regression (correlated non-ignorable missingness, true rho = 0.8).", 88)
  ) +
  main_plot_theme()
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
    caption = str_wrap("Mean wall-clock minutes per replication, including parametric bootstrap for emIRT.", 85)
  ) +
  base_theme()
save_plot(p_time, "time_elapsed")

# Plot 12b & 12c: MCMC Effective Sample Size & Time to 1,000 Bulk ESS
# (Random Walk only, broken out by item count and split into two apples-to-apples
# panels: MAR vs. Missing-Data Adjusted)
if (any(is.finite(rep_summary$ess_bulk_median))) {
  ess_mar_levels  <- c("MCMCpack", "idealstan (HMC)")
  ess_miss_levels <- c("MCMCpack (+ miss ind.)", "idealstan (HMC, corr)", "idealstan (HMC)")

  ess_plot_df <- rep_summary %>%
    filter(
      time_process == "random",
      is.finite(ess_bulk_median), ess_bulk_median > 0, is.finite(time_elapsed_min),
      (!missingness & model %in% c("MCMCpack", "idealstan")) |
        (missingness & model %in% c("MCMCpack_miss", "idealstan", "idealstan_corr"))
    ) %>%
    mutate(
      regime_panel = ifelse(
        !missingness,
        "A. MAR (Complete Data)",
        "B. Missing-Data Adjusted (Missingness Indicator / idealstan Hurdle)"
      ),
      time_to_1000_ess_min = time_elapsed_min * (1000 / ess_bulk_median)
    ) %>%
    group_by(regime_panel, missingness, n_items, time_points, model_label) %>%
    summarise(
      n_reps            = n(),
      ess_mean          = mean_ci_normal(ess_bulk_median, 0, Inf)["mean"],
      ess_lo            = mean_ci_normal(ess_bulk_median, 0, Inf)["low"],
      ess_hi            = mean_ci_normal(ess_bulk_median, 0, Inf)["high"],
      ess_min_mean      = mean(ess_bulk_min, na.rm = TRUE),
      eps_mean          = mean_ci_normal(ess_per_sec, 0, Inf)["mean"],
      eps_lo            = mean_ci_normal(ess_per_sec, 0, Inf)["low"],
      eps_hi            = mean_ci_normal(ess_per_sec, 0, Inf)["high"],
      t1000_min_mean    = mean_ci_normal(time_to_1000_ess_min, 0, Inf)["mean"],
      t1000_min_lo      = mean_ci_normal(time_to_1000_ess_min, 0, Inf)["low"],
      t1000_min_hi      = mean_ci_normal(time_to_1000_ess_min, 0, Inf)["high"],
      t1000_min_median  = median(time_to_1000_ess_min, na.rm = TRUE),
      time_min          = mean(time_elapsed_min, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(missingness, n_items, time_points) %>%
    mutate(
      item_label = paste0(n_items, " Items (T = ", time_points, ")"),
      item_label = factor(item_label, levels = unique(item_label))
    )

  write_csv(ess_plot_df, file.path(out_data_dir, "summary_ess_rw_by_items.csv"))

  make_ess_subpanel <- function(df_sub, levels_vec, y_col, lbl_fmt, y_lab,
                                panel_title, y_lim) {
    df_sub <- df_sub %>%
      filter(is.finite(.data[[y_col]])) %>%
      mutate(
        model_label = factor(as.character(model_label),
                             levels = levels_vec[levels_vec %in% as.character(model_label)]),
        bar_label   = sprintf(lbl_fmt, .data[[y_col]])
      )
    ggplot(df_sub, aes(y = .data[[y_col]], x = model_label)) +
      geom_col(fill = "grey35", width = 0.68) +
      geom_text(aes(label = bar_label), vjust = -0.35, size = 2.8) +
      facet_wrap(~item_label, nrow = 1, scales = "fixed") +
      scale_y_continuous(limits = y_lim, expand = expansion(mult = c(0, 0.04))) +
      labs(title = panel_title, y = y_lab, x = NULL) +
      base_theme() +
      theme(
        plot.title       = element_text(size = 10, face = "bold", hjust = 0),
        plot.background  = element_blank(),
        panel.border     = element_blank(),
        plot.margin      = margin(t = 6, r = 10, b = 4, l = 28)
      )
  }

  ess_mar_df  <- filter(ess_plot_df, !missingness)
  ess_miss_df <- filter(ess_plot_df, missingness)

  ess_ylim   <- c(0, max(ess_plot_df$ess_mean, na.rm = TRUE) * 1.14)
  t1000_ylim <- c(0, max(ess_plot_df$t1000_min_mean, na.rm = TRUE) * 1.14)

  p_ess_mar <- make_ess_subpanel(
    ess_mar_df, ess_mar_levels,
    "ess_mean", "%.0f",
    "Median Bulk ESS", "A. MAR (Complete Data)", ess_ylim
  )
  p_ess_miss <- make_ess_subpanel(
    ess_miss_df, ess_miss_levels,
    "ess_mean", "%.0f",
    "Median Bulk ESS",
    "B. Missing-Data Adjusted (MCMCpack + Miss. Ind. vs. idealstan Hurdle)", ess_ylim
  )
  p_ess <- (p_ess_mar / p_ess_miss) +
    plot_annotation(
      caption = str_wrap("Random walk specification only. Mean across replications of the median rank-normalized split bulk ESS (posterior::ess_bulk) across standardized person-time ideal points, by item count. Panel A compares MAR samplers on complete data; Panel B compares missing-data-adjusted samplers under non-ignorable missingness.", 96),
      theme = theme(
        plot.caption    = element_text(size = 8, hjust = 1),
        plot.background = element_rect(fill = "white", colour = NA)
      )
    )
  save_plot(p_ess, "ess_bulk", width = 10, height = 7.4)

  p_t1000_mar <- make_ess_subpanel(
    ess_mar_df, ess_mar_levels,
    "t1000_min_mean", "%.2f",
    "Minutes to 1,000 Bulk ESS", "A. MAR (Complete Data)", t1000_ylim
  )
  p_t1000_miss <- make_ess_subpanel(
    ess_miss_df, ess_miss_levels,
    "t1000_min_mean", "%.2f",
    "Minutes to 1,000 Bulk ESS",
    "B. Missing-Data Adjusted (MCMCpack + Miss. Ind. vs. idealstan Hurdle)", t1000_ylim
  )
  p_time_1000_ess <- (p_t1000_mar / p_t1000_miss) +
    plot_annotation(
      caption = str_wrap("Random walk specification only (lower is faster). Mean estimated wall-clock minutes required to obtain 1,000 median rank-normalized split bulk ESS across standardized person-time ideal points, by item count. Panel A compares MAR samplers on complete data; Panel B compares missing-data-adjusted samplers under non-ignorable missingness.", 96),
      theme = theme(
        plot.caption    = element_text(size = 8, hjust = 1),
        plot.background = element_rect(fill = "white", colour = NA)
      )
    )
  save_plot(p_time_1000_ess, "time_to_1000_ess", width = 10, height = 7.4)
}

# Plot 13: Fit failure rate (Missing, rho = 0.8)
p_fail <- cond_summary_main %>%
  ggplot(aes(y = failure_rate, x = reorder(model_label, failure_rate),
             fill = model_group)) +
  geom_col() +
  facet_wrap(~time_process_label) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_fill_viridis_d(name = "Model Class", end = 0.85) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    y = "Fit Failure Rate",
    x = NULL,
    caption = str_wrap("Share of replications in which an estimator failed to converge or returned all-NA ideal points (correlated non-ignorable missingness, true rho = 0.8).", 88)
  ) +
  main_plot_theme()
save_plot(p_fail, "fit_failure_rate")

# ------------------------------------------------------------------------------
# 5. PSIS-LOO & WAIC comparison plots (when LOO metrics are present)
# ------------------------------------------------------------------------------
has_loo_obs   <- any(is.finite(rep_summary$elpd_loo_obs))
has_loo_joint <- any(is.finite(rep_summary$elpd_loo_joint))

if (has_loo_obs) {
  # Plot 14: Mean out-of-sample ELPD per observed vote by model & time process (rho = 0.8)
  p_loo_mean <- cond_summary_main %>%
    filter(!is.na(mean_elpd_obs_mean)) %>%
    ggplot(aes(y = mean_elpd_obs_mean, x = reorder(model_label, mean_elpd_obs_mean),
               colour = model_group)) +
    geom_pointrange(aes(ymin = mean_elpd_obs_lo, ymax = mean_elpd_obs_hi)) +
    facet_wrap(~time_process_label, scales = "free_y") +
    model_class_scale() +
    labs(
      y = "Mean ELPD_LOO per Observed Vote (Higher is Better)",
      x = NULL,
      caption = str_wrap("Exact PSIS-LOO expected log predictive density per observed roll-call vote (with 95% CIs across replications), aligned 1-to-1 on identical observed votes (correlated non-ignorable missingness, true rho = 0.8).", 90)
    ) +
    main_plot_theme()
  save_plot(p_loo_mean, "loo_mean_elpd_obs_by_corr")

  # Plot 15: Paired Delta-ELPD_LOO (observed votes) relative to idealstan (HMC) (rho = 0.8)
  if (any(is.finite(cond_summary_main$elpd_diff_obs_mean))) {
    p_loo_diff_obs <- cond_summary_main %>%
      filter(!is.na(elpd_diff_obs_mean)) %>%
      ggplot(aes(y = elpd_diff_obs_mean, x = reorder(model_label, elpd_diff_obs_mean),
                 colour = model_group)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
      geom_pointrange(aes(ymin = elpd_diff_obs_lo, ymax = elpd_diff_obs_hi)) +
      facet_wrap(~time_process_label, scales = "free_y") +
      model_class_scale() +
      labs(
        y = "Paired Delta ELPD_LOO vs. idealstan HMC (Observed Votes)",
        x = NULL,
        caption = str_wrap("Within-replication paired PSIS-LOO difference (Model - idealstan HMC) on identical observed votes (correlated non-ignorable missingness, true rho = 0.8).", 90)
      ) +
      main_plot_theme()
    save_plot(p_loo_diff_obs, "loo_elpd_diff_obs_by_corr")
  }

  # Plot 16: Pareto-k > 0.7 diagnostic share by estimator
  p_pk <- rep_summary_main %>%
    filter(is.finite(pareto_k_bad_obs)) %>%
    group_by(model_label, model_group, time_process_label) %>%
    summarise(
      pk_mean = mean_ci_normal(pareto_k_bad_obs, 0, 1)["mean"],
      pk_lo   = mean_ci_normal(pareto_k_bad_obs, 0, 1)["low"],
      pk_hi   = mean_ci_normal(pareto_k_bad_obs, 0, 1)["high"],
      .groups = "drop"
    ) %>%
    ggplot(aes(x = pk_mean, y = fct_rev(model_label), colour = model_group)) +
    geom_pointrange(aes(xmin = pk_lo, xmax = pk_hi)) +
    facet_wrap(~time_process_label) +
    scale_x_continuous(labels = scales::percent) +
    model_class_scale() +
    labs(
      x = "Share of Observed Votes with Pareto-k > 0.7 (Lower is Better)",
      y = NULL,
      caption = str_wrap("PSIS-LOO Pareto-k > 0.7 diagnostic share across estimators under correlated non-ignorable missingness (true rho = 0.8).", 90)
    ) +
    ggthemes::theme_clean() +
    theme(legend.position = "top", plot.caption = element_text(size = 8))
  save_plot(p_pk, "loo_pareto_k_diagnostics", width = 10.5, height = 6)

  # Plot 16b: Exact Oracle Out-of-Sample KL Divergence per Vote (rho = 0.8)
  if (any(is.finite(cond_summary_main$kl_div_obs_mean))) {
    p_kl <- cond_summary_main %>%
      filter(!is.na(kl_div_obs_mean)) %>%
      ggplot(aes(y = kl_div_obs_mean, x = reorder(model_label, kl_div_obs_mean),
                 colour = model_group)) +
      geom_pointrange(aes(ymin = kl_div_obs_lo, ymax = kl_div_obs_hi)) +
      facet_wrap(~time_process_label, scales = "free_y") +
      model_class_scale() +
      labs(
        y = "Exact Out-of-Sample KL Divergence per Vote (Lower is Better)",
        x = NULL,
        caption = str_wrap("Exact ground-truth KL divergence between each model's posterior predictive vote probabilities and the true DGP (correlated non-ignorable missingness, true rho = 0.8).", 90)
      ) +
      main_plot_theme()
    save_plot(p_kl, "loo_oracle_kl_obs_by_corr")
  }
}

if (has_loo_joint) {
  # Plot 17: Paired Delta-ELPD_LOO (joint vote + missingness) faceted by true rho
  loo_joint_rho <- rep_summary %>%
    filter(missingness, is.finite(elpd_diff_joint_vs_is)) %>%
    group_by(model_label, model_group, true_discrim_corr) %>%
    summarise(
      d_mean = mean_ci_normal(elpd_diff_joint_vs_is)["mean"],
      d_lo   = mean_ci_normal(elpd_diff_joint_vs_is)["low"],
      d_hi   = mean_ci_normal(elpd_diff_joint_vs_is)["high"],
      .groups = "drop"
    ) %>%
    mutate(rho_facet = factor(paste0("True rho = ", true_discrim_corr)))

  if (nrow(loo_joint_rho) > 0) {
    p_loo_joint <- loo_joint_rho %>%
      ggplot(aes(x = d_mean, y = fct_rev(model_label), colour = model_group)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey45") +
      geom_pointrange(aes(xmin = d_lo, xmax = d_hi)) +
      facet_wrap(~rho_facet, nrow = 1, scales = "free_x") +
      scale_colour_viridis_d(name = "Model Class", end = 0.85) +
      labs(
        x = "Paired Delta ELPD_LOO vs. idealstan HMC (Joint Vote + Missingness)",
        y = NULL,
        caption = str_wrap("Within-replication paired joint PSIS-LOO difference (Model - idealstan HMC) across all missingness-aware models evaluated on identical vote + absence cells.", 90)
      ) +
      ggthemes::theme_clean() +
      theme(legend.position = "top", plot.caption = element_text(size = 8))
    save_plot(p_loo_joint, "loo_elpd_diff_joint_by_rho", width = 11, height = 5.5)
  }

  # Plot 18: Paired corr vs indep LOO selection across true rho (obs & joint)
  corr_sel_long <- rep_summary %>%
    filter(fits_discrim_corr) %>%
    select(model_label, true_discrim_corr,
           elpd_diff_corr_vs_indep_obs, elpd_diff_corr_vs_indep_joint) %>%
    pivot_longer(
      c(elpd_diff_corr_vs_indep_obs, elpd_diff_corr_vs_indep_joint),
      names_to = "stage", values_to = "elpd_diff"
    ) %>%
    filter(is.finite(elpd_diff)) %>%
    mutate(
      stage = recode(
        stage,
        elpd_diff_corr_vs_indep_obs   = "Observed Votes Only",
        elpd_diff_corr_vs_indep_joint = "Joint (Observed + Missingness)"
      )
    ) %>%
    group_by(model_label, true_discrim_corr, stage) %>%
    summarise(
      d_mean = mean_ci_normal(elpd_diff)["mean"],
      d_lo   = mean_ci_normal(elpd_diff)["low"],
      d_hi   = mean_ci_normal(elpd_diff)["high"],
      .groups = "drop"
    )

  if (nrow(corr_sel_long) > 0) {
    p_corr_sel <- corr_sel_long %>%
      ggplot(aes(x = factor(true_discrim_corr), y = d_mean,
                 colour = model_label, group = model_label)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
      geom_pointrange(aes(ymin = d_lo, ymax = d_hi), position = position_dodge(0.4)) +
      geom_line(position = position_dodge(0.4), alpha = 0.65) +
      facet_wrap(~stage, scales = "free_y") +
      scale_colour_viridis_d(name = "Model", end = 0.85) +
      labs(
        x = "True Discrimination Correlation (rho)",
        y = "Paired Delta ELPD_LOO (discrim_corr = TRUE minus FALSE)",
        caption = str_wrap("Out-of-sample predictive gain of Gaussian-copula correlated discriminations over independent discriminations by matched estimation method. Values > 0 favor discrim_corr = TRUE.", 90)
      ) +
      ggthemes::theme_clean() +
      theme(legend.position = "top", plot.caption = element_text(size = 8))
    save_plot(p_corr_sel, "loo_corr_vs_indep_selection", width = 10.5, height = 5.5)
  }
}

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
    elpd_obs = round(mean(mean_elpd_obs, na.rm = TRUE), 4),
    kl_obs   = round(mean(kl_div_obs, na.rm = TRUE), 4),
    pcc_obs  = round(100 * mean(pcc_obs, na.rm = TRUE), 1),
    pcc_jnt  = round(100 * mean(pcc_joint, na.rm = TRUE), 1),
    d_elpd_obs = round(mean(elpd_diff_obs_vs_is, na.rm = TRUE), 1),
    d_elpd_jnt = round(mean(elpd_diff_joint_vs_is, na.rm = TRUE), 1),
    loo_bias = round(mean(loo_bias_obs, na.rm = TRUE), 1),
    min_run = round(mean(time_elapsed_min, na.rm = TRUE), 2),
    ess_med = round(mean(ess_bulk_median, na.rm = TRUE), 0),
    ess_sec = round(mean(ess_per_sec, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)

if (nrow(loo_corr_selection) > 0) {
  cat("\n=== PSIS-LOO model selection: discrim_corr = TRUE vs FALSE (pooled over time processes) ===\n")
  rep_summary %>%
    filter(fits_discrim_corr, is.finite(elpd_diff_corr_vs_indep_joint)) %>%
    group_by(model_label, true_discrim_corr) %>%
    summarise(
      n = n(),
      d_elpd_obs   = round(mean(elpd_diff_corr_vs_indep_obs, na.rm = TRUE), 1),
      d_elpd_joint = round(mean(elpd_diff_corr_vs_indep_joint, na.rm = TRUE), 1),
      d_looic_jnt  = round(-2 * mean(elpd_diff_corr_vs_indep_joint, na.rm = TRUE), 1),
      pct_win_jnt  = round(100 * mean(elpd_diff_corr_vs_indep_joint > 0, na.rm = TRUE), 1),
      pct_sig_jnt  = round(100 * mean((elpd_diff_corr_vs_indep_joint / se_diff_corr_vs_indep_joint) > 1.96, na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    print(n = Inf, width = Inf)
}

cat(sprintf("\nSaved summaries to %s and plots to %s\n", out_data_dir, plots_dir))
