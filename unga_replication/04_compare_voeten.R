#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 04_compare_voeten.R
#
# Aggregates completed idealstan UNGA summaries (Pathfinder pilot or GRACE MCMC),
# compares them against published Bailey/Strezhnev/Voeten scores (1946-2019),
# inspects discrim_rho posteriors, identifies biggest country shifts under
# strategic-absence modeling, and exports diagnostic plots and CSV tables.
#
# Usage:
#   Rscript unga_replication/04_compare_voeten.R [results_dir] [plots_dir]
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(purrr)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) args[1] else "unga_replication/results"
plots_dir   <- if (length(args) >= 2) args[2] else "unga_replication/plots"
data_rds    <- "data/unga/unga_merged_1946_2023.rds"

dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

bundle <- readRDS(data_rds)
summary_files <- list.files(results_dir, pattern = "_summary\\.rds$",
                            full.names = TRUE, recursive = TRUE)

if (length(summary_files) == 0) {
  stop("No *_summary.rds files found in ", results_dir)
}

cat(sprintf("Found %d model summaries in %s\n", length(summary_files), results_dir))
fits_all <- map(summary_files, readRDS)
names(fits_all) <- map_chr(fits_all, "run_tag")

# Optionally restrict plotted idealstan models to GP models excluding all_abs / all_abs + corr
gp_main_only <- tolower(Sys.getenv("PLOT_GP_MAIN_ONLY", "1")) %in% c("1", "true", "yes")

# Detect re-estimated BSV (2017) MCMC fit to use as primary reference benchmark
bsv_override <- Sys.getenv("BSV_SUMMARY", unset = "")
bsv_fit <- NULL
if (nzchar(bsv_override) && file.exists(bsv_override)) {
  bsv_fit <- readRDS(bsv_override)
} else {
  bsv_idx <- which(map_chr(fits_all, ~ .x$settings$time_proc) == "BSV2017_RW")
  if (length(bsv_idx) >= 1L) bsv_fit <- fits_all[[bsv_idx[1]]]
}

use_reest_bsv <- !is.null(bsv_fit)
if (use_reest_bsv) {
  ref_scores <- bsv_fit$ideal_pts %>%
    transmute(country_id, session_num, ref_ip = ip_median) %>%
    distinct(country_id, session_num, .keep_all = TRUE)
  ref_span   <- sprintf("%d-%d", 1945L + min(ref_scores$session_num), 1945L + max(ref_scores$session_num))
  ref_short  <- "Re-estimated Voeten BSV (2017)"
  ref_series <- sprintf("Re-estimated Voeten BSV (2017) (%s)", ref_span)
  cat(sprintf("Benchmarking all models against RE-ESTIMATED BSV (2017) MCMC (%s, N = %s country-sessions)\n",
              ref_span, format(nrow(ref_scores), big.mark = ",")))
} else {
  ref_scores <- bundle$voeten_scores %>%
    transmute(country_id, session_num, ref_ip = voeten_ip) %>%
    distinct(country_id, session_num, .keep_all = TRUE)
  ref_span   <- "1946-2019"
  ref_short  <- "Published Voeten/Bailey"
  ref_series <- "Published Voeten/Bailey (1946-2019)"
  cat(sprintf("Benchmarking all models against PUBLISHED Voeten/Bailey Apr 2020 (%s, N = %s country-sessions)\n",
              ref_span, format(nrow(ref_scores), big.mark = ",")))
}

# Candidate idealstan models for plotting (exclude BSV benchmark from candidate series)
fits_candidates <- fits_all[map_chr(fits_all, ~ .x$settings$time_proc) != "BSV2017_RW"]
fits <- if (gp_main_only) {
  keep_idx <- map_lgl(fits_candidates, ~ .x$settings$time_proc == "GP" && .x$settings$spec != "all_abs")
  cat(sprintf("Filtering figures to %d GP models (excluding RW and all_abs specifications)\n", sum(keep_idx)))
  fits_candidates[keep_idx]
} else {
  fits_candidates
}

# Clean display labels
make_label <- function(s) {
  if (identical(s$time_proc, "BSV2017_RW")) {
    return("Re-estimated Voeten BSV (2017) Probit RW (MAR)")
  }
  spec_lbl <- recode(
    s$spec,
    mar                  = "Observed only (MAR)",
    all_abs              = "All absences",
    strategic_abs        = "Strategic absences (drop Art.19/instab.)",
    strict_strategic_abs = "Strict same-day strategic only"
  )
  corr_lbl <- if (isTRUE(s$discrim_corr)) " + corr" else ""
  tp_lbl   <- recode(s$time_proc, random_walk = "RW", GP = "GP", AR1 = "AR1",
                     splines = "Splines", none = "Static")
  if (identical(s$time_proc, "GP") && identical(s$gp_kernel, "matern52")) {
    tp_lbl <- "GP Matern 5/2"
  }
  era_lbl  <- if (s$era == "modern") " [1990-2023]" else ""
  paste0(spec_lbl, corr_lbl, " (", tp_lbl, ")", era_lbl)
}

# Compute benchmark metrics of any fit against ref_scores
compute_ref_metrics <- function(f, ref_df) {
  if (is.null(f$ideal_pts) || !("session_num" %in% names(f$ideal_pts))) return(NULL)
  comp <- f$ideal_pts %>%
    inner_join(ref_df, by = c("country_id", "session_num"))
  if (nrow(comp) <= 10) return(NULL)
  cor_p <- cor(comp$ip_median, comp$ref_ip, method = "pearson")
  cor_s <- cor(comp$ip_median, comp$ref_ip, method = "spearman")
  z_est <- as.numeric(scale(comp$ip_median))
  z_ref <- as.numeric(scale(comp$ref_ip))
  rmse_z <- sqrt(mean((z_est - sign(cor_p) * z_ref)^2))
  by_session <- comp %>%
    group_by(session_num) %>%
    summarise(
      n_countries  = n(),
      cor_pearson  = cor(ip_median, ref_ip),
      cor_spearman = cor(ip_median, ref_ip, method = "spearman"),
      .groups = "drop"
    )
  list(
    n_matched         = nrow(comp),
    cor_pearson       = cor_p,
    cor_spearman      = cor_s,
    rmse_standardized = rmse_z,
    median_session_r  = median(by_session$cor_pearson, na.rm = TRUE),
    min_session_r     = min(by_session$cor_pearson, na.rm = TRUE),
    by_session        = by_session
  )
}

# ------------------------------------------------------------------------------
# 1. Master benchmark table (against primary ref_scores + published Voeten audit)
# ------------------------------------------------------------------------------
master_tbl <- map_dfr(fits_all, function(f) {
  s <- f$settings
  rm_ref <- compute_ref_metrics(f, ref_scores)
  vm_pub <- f$voeten_metrics
  rho <- f$discrim_rho
  tibble(
    run_tag          = f$run_tag,
    label            = make_label(s),
    benchmark_ref    = ref_short,
    era              = s$era,
    method           = s$fit_method,
    time_proc        = s$time_proc,
    gp_kernel        = if (!is.null(s$gp_kernel)) s$gp_kernel else NA_character_,
    spec             = s$spec,
    discrim_corr     = s$discrim_corr,
    discrim_bound    = if (!is.null(s$discrim_bound)) s$discrim_bound else NA_real_,
    const_type       = if (!is.null(s$const_type)) s$const_type else "persons",
    elapsed_min      = f$diagnostics$elapsed_sec / 60,
    n_matched_ref    = if (!is.null(rm_ref)) rm_ref$n_matched else NA_integer_,
    cor_pearson      = if (!is.null(rm_ref)) rm_ref$cor_pearson else NA_real_,
    cor_spearman     = if (!is.null(rm_ref)) rm_ref$cor_spearman else NA_real_,
    median_sess_r    = if (!is.null(rm_ref)) rm_ref$median_session_r else NA_real_,
    min_sess_r       = if (!is.null(rm_ref)) rm_ref$min_session_r else NA_real_,
    rmse_std         = if (!is.null(rm_ref)) rm_ref$rmse_standardized else NA_real_,
    cor_pub_voeten   = if (!is.null(vm_pub)) vm_pub$cor_pearson else NA_real_,
    spearman_pub_voe = if (!is.null(vm_pub)) vm_pub$cor_spearman else NA_real_,
    rho_median       = if (!is.null(rho)) rho$`Posterior Median`[1] else NA_real_,
    rho_lo05         = if (!is.null(rho)) rho$`Low Posterior Interval`[1] else NA_real_,
    rho_hi95         = if (!is.null(rho)) rho$`High Posterior Interval`[1] else NA_real_,
    max_rhat         = if (!is.null(f$diagnostics$max_rhat)) f$diagnostics$max_rhat else NA_real_
  )
}) %>%
  arrange(era, time_proc, spec, discrim_corr)

cat(sprintf("\n=== MASTER COMPARISON TABLE (Benchmark: %s, %s) ===\n", ref_short, ref_span))
print(master_tbl %>% select(label, method, elapsed_min, cor_pearson, cor_spearman,
                            median_sess_r, rmse_std, cor_pub_voeten, rho_median, max_rhat),
      n = 50, width = 160)
write_csv(master_tbl, file.path(plots_dir, "model_comparison_summary.csv"))

# ------------------------------------------------------------------------------
# 2. Plot 1: Session-by-session correlation with benchmark scores
# ------------------------------------------------------------------------------
sess_df <- map_dfr(fits, function(f) {
  rm_ref <- compute_ref_metrics(f, ref_scores)
  if (is.null(rm_ref)) return(NULL)
  rm_ref$by_session %>%
    mutate(
      run_tag = f$run_tag,
      label   = make_label(f$settings),
      year    = 1945L + session_num
    )
})

if (nrow(sess_df) > 0) {
  p1 <- ggplot(sess_df, aes(x = year, y = cor_pearson, colour = label)) +
    geom_line(linewidth = 0.7, alpha = 0.85) +
    geom_hline(yintercept = 0.90, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
    scale_y_continuous(limits = c(min(0.65, min(sess_df$cor_pearson, na.rm = TRUE) - 0.02), 1.0)) +
    labs(
      title = sprintf("Within-Session Agreement with %s Ideal Points", ref_short),
      subtitle = sprintf("Pearson r by UNGA session (%s), ordinal GRM models in idealstan 1.1", ref_span),
      x = "UNGA Session Year",
      y = sprintf("Pearson r with %s Ideal Points", ref_short),
      colour = "Model Specification"
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", legend.direction = "vertical")

  ggsave(file.path(plots_dir, "fig1_voeten_correlation_over_time.png"),
         p1, width = 10, height = 6.5, dpi = 200)
}

# ------------------------------------------------------------------------------
# 3. Plot 2: Standardized scatter against benchmark scores
# ------------------------------------------------------------------------------
scatter_df <- map_dfr(fits, function(f) {
  if (is.null(f$ideal_pts) || !("session_num" %in% names(f$ideal_pts))) return(NULL)
  f$ideal_pts %>%
    inner_join(ref_scores, by = c("country_id", "session_num")) %>%
    mutate(
      label   = make_label(f$settings),
      z_est   = as.numeric(scale(ip_median)),
      z_ref   = as.numeric(scale(ref_ip)),
      r_val   = cor(ip_median, ref_ip),
      rho_val = cor(ip_median, ref_ip, method = "spearman")
    ) %>%
    mutate(z_est = sign(r_val) * z_est)
})

if (nrow(scatter_df) > 0) {
  r_ann <- scatter_df %>%
    group_by(label) %>%
    summarise(r_txt = sprintf("r = %.3f | rho = %.3f (n = %s)",
                              first(r_val), first(rho_val), format(n(), big.mark = ",")),
              .groups = "drop")

  p2 <- ggplot(scatter_df, aes(x = z_ref, y = z_est)) +
    geom_point(alpha = 0.12, size = 0.5, colour = "#2055a8") +
    geom_abline(slope = 1, intercept = 0, colour = "firebrick", linetype = "dashed", linewidth = 0.5) +
    geom_text(data = r_ann, aes(x = -Inf, y = Inf, label = r_txt),
              hjust = -0.08, vjust = 1.4, size = 3.1, inherit.aes = FALSE) +
    facet_wrap(~ label, ncol = 2) +
    labs(
      title = sprintf("idealstan vs. %s Ideal Points (%s)", ref_short, ref_span),
      subtitle = "All country-sessions standardized within model (mean 0, SD 1)",
      x = sprintf("%s Ideal Point (standardized)", ref_short),
      y = "idealstan Posterior Median (standardized)"
    ) +
    theme_minimal(base_size = 10)

  ggsave(file.path(plots_dir, "fig2_voeten_scatter.png"),
         p2, width = 10, height = 3.8 * ceiling(n_distinct(scatter_df$label) / 2), dpi = 200)
}

# ------------------------------------------------------------------------------
# 4. Plot 3: Landmark country trajectories (1946-2023)
# ------------------------------------------------------------------------------
key_countries <- c("2_USA", "365_RUS", "710_CHN", "200_GBR", "750_IND",
                   "140_BRA", "40_CUB", "666_ISR", "560_ZAF", "630_IRN",
                   "369_UKR", "370_BLR")

traj_est <- map_dfr(fits, function(f) {
  if (is.null(f$ideal_pts) || !("session_num" %in% names(f$ideal_pts))) return(NULL)
  rm_ref <- compute_ref_metrics(f, ref_scores)
  r_sign <- if (!is.null(rm_ref)) sign(rm_ref$cor_pearson) else 1
  # Standardize across all country-sessions of the fit so scales match benchmark
  mu <- mean(f$ideal_pts$ip_median, na.rm = TRUE)
  sdv <- sd(f$ideal_pts$ip_median, na.rm = TRUE)
  f$ideal_pts %>%
    filter(country_id %in% key_countries) %>%
    transmute(
      country_name, country_id,
      year = 1945L + session_num,
      z_ip = r_sign * (ip_median - mu) / sdv,
      series = make_label(f$settings)
    )
})

# Normalize reference series using full benchmark mean/sd rather than 12-country subset
v_mu <- mean(ref_scores$ref_ip, na.rm = TRUE)
v_sd <- sd(ref_scores$ref_ip, na.rm = TRUE)
traj_ref <- ref_scores %>%
  filter(country_id %in% key_countries, !is.na(session_num)) %>%
  left_join(bundle$countries %>% select(country_id, country_name), by = "country_id") %>%
  transmute(
    country_name, country_id,
    year = 1945L + session_num,
    z_ip = (ref_ip - v_mu) / v_sd,
    series = ref_series
  )

if (nrow(traj_est) > 0) {
  traj_all <- bind_rows(traj_est, traj_ref)
  est_series <- unique(traj_est$series)
  traj_pal <- setNames(
    c("#2b6cb0", "#2f855a", "#d97706", "#c53030", "#6b46c1", "#0d9488")[seq_along(est_series)],
    est_series
  )
  traj_pal <- c(setNames("#1b1b1b", ref_series), traj_pal)
  traj_all$series <- factor(traj_all$series, levels = names(traj_pal))

  p3 <- ggplot(traj_all, aes(x = year, y = z_ip, colour = series, linetype = series == ref_series)) +
    geom_line(linewidth = 0.65, alpha = 0.88) +
    geom_vline(xintercept = 1990, linetype = "dotted", colour = "grey55") +
    facet_wrap(~ country_name, ncol = 3, scales = "free_y") +
    scale_colour_manual(values = traj_pal) +
    scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dashed"), guide = "none") +
    labs(
      title = "Dynamic UNGA Ideal Point Trajectories (1946-2023)",
      subtitle = sprintf("Standardized scores; dashed black curve = %s; dotted line marks UNGAInsight start (1990)", ref_series),
      x = "Year", y = "Standardized Ideal Point", colour = NULL
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom", legend.direction = "vertical")

  ggsave(file.path(plots_dir, "fig3_country_trajectories.png"),
         p3, width = 12, height = 9, dpi = 200)
}

# ------------------------------------------------------------------------------
# 5. Plot 4: discrim_rho posterior distributions across correlated specs
# ------------------------------------------------------------------------------
rho_df <- map_dfr(fits, function(f) {
  if (is.null(f$rho_draws)) return(NULL)
  tibble(
    label = make_label(f$settings),
    rho   = f$rho_draws
  )
})

if (nrow(rho_df) > 0) {
  prior_grid <- tibble(
    rho = seq(-0.99, 0.99, length.out = 400),
    dens = dbeta((rho + 1) / 2, 2, 2) / 2
  )
  p4 <- ggplot(rho_df, aes(x = rho, colour = label, fill = label)) +
    geom_density(alpha = 0.22, linewidth = 0.8) +
    geom_line(data = prior_grid, aes(x = rho, y = dens),
              inherit.aes = FALSE, linetype = "dashed", colour = "grey30", linewidth = 0.7) +
    annotate("text", x = -0.82, y = 2.0, label = "Prior: LKJ(2) / Beta(2,2)",
             colour = "grey30", size = 3.2, hjust = 0) +
    geom_vline(xintercept = 0, colour = "grey50", linetype = "dotted") +
    xlim(-1, 1) +
    labs(
      title = "Posterior Correlation Between Observed and Missingness Item Discriminations",
      subtitle = "Gaussian copula correlation (discrim_rho) across missingness definitions (dashed curve = LKJ(2) prior)",
      x = expression(rho[discrim] ~ "(Observed vs. Missingness Discrimination)"),
      y = "Density", colour = NULL, fill = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", legend.direction = "vertical")

  ggsave(file.path(plots_dir, "fig4_discrim_rho_posteriors.png"),
         p4, width = 9.5, height = 5.8, dpi = 200)
}

# ------------------------------------------------------------------------------
# 6. Plot 5: Biggest country shifts (MAR vs. Correlated Strategic Absences, 1990-2023)
# ------------------------------------------------------------------------------
for (tp_target in c("GP", "random_walk")) {
  mar_idx <- which(map_chr(fits, ~ .x$settings$spec) == "mar" &
                   map_chr(fits, ~ .x$settings$time_proc) == tp_target)[1]
  if (is.na(mar_idx)) next

  for (strat_spec in c("strict_strategic_abs", "strategic_abs")) {
    strat_idx <- which(map_chr(fits, ~ .x$settings$spec) == strat_spec &
                       map_lgl(fits, ~ isTRUE(.x$settings$discrim_corr)) &
                       map_chr(fits, ~ .x$settings$time_proc) == tp_target)[1]
    if (is.na(strat_idx)) next

    f_mar   <- fits[[mar_idx]]
    f_strat <- fits[[strat_idx]]
    s_mar   <- if (!is.null(f_mar$voeten_metrics)) sign(f_mar$voeten_metrics$cor_pearson) else 1
    s_strat <- if (!is.null(f_strat$voeten_metrics)) sign(f_strat$voeten_metrics$cor_pearson) else 1

    d_mar <- f_mar$ideal_pts %>%
      mutate(z_mar = s_mar * as.numeric(scale(ip_median))) %>%
      select(country_id, country_name, session_num, z_mar, n_res_total, n_abs_total, n_abs_strat, n_abs_art19)
    d_strat <- f_strat$ideal_pts %>%
      mutate(z_strat = s_strat * as.numeric(scale(ip_median))) %>%
      select(country_id, session_num, z_strat)

    shifts <- inner_join(d_mar, d_strat, by = c("country_id", "session_num")) %>%
      filter(session_num >= 45L) %>%
      mutate(diff = z_strat - z_mar) %>%
      group_by(country_id, country_name) %>%
      summarise(
        mean_shift     = mean(diff),
        mean_abs_shift = mean(abs(diff)),
        pct_abs_total  = 100 * sum(n_abs_total) / sum(n_res_total),
        pct_abs_strat  = 100 * sum(n_abs_strat) / sum(n_res_total),
        pct_abs_art19  = 100 * sum(n_abs_art19) / sum(n_res_total),
        .groups = "drop"
      ) %>%
      arrange(desc(mean_abs_shift))

    tp_slug <- paste0(strat_spec, "_", tolower(tp_target))
    write_csv(shifts, file.path(plots_dir, paste0("country_shifts_mar_vs_", tp_slug, "_1990_2023.csv")))

    cat(sprintf("\n=== Top 12 Country Shifts (%s, %s vs. MAR, 1990-2023) ===\n", tp_target, strat_spec))
    print(head(shifts, 12))

    p5 <- shifts %>%
      slice_max(mean_abs_shift, n = 25) %>%
      ggplot(aes(x = mean_shift, y = reorder(country_name, mean_shift), colour = pct_abs_strat)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_segment(aes(x = 0, xend = mean_shift, yend = country_name), linewidth = 0.7) +
      geom_point(size = 2.6) +
      scale_colour_viridis_c(option = "plasma", end = 0.88) +
      labs(
        title = sprintf("Largest Ideal Point Shifts: %s vs. MAR (%s, 1990-2023)", strat_spec, tp_target),
        subtitle = "Mean standardized shift (Correlated hurdle minus Observed-only MAR)",
        x = "Mean Standardized Ideal Point Shift (Correlated Hurdle - MAR)",
        y = NULL,
        colour = "% Same-Day\nStrategic Abs."
      ) +
      theme_minimal(base_size = 10)

    ggsave(file.path(plots_dir, paste0("fig5_biggest_movers_", tp_slug, "_1990_2023.png")),
           p5, width = 9.5, height = 7, dpi = 200)
  }
}

# ------------------------------------------------------------------------------
# 7. Plot 6: Item observed vs. missingness discrimination scatter (strict strategic corr GP)
# ------------------------------------------------------------------------------
strat_idx <- which(map_chr(fits, ~ .x$settings$spec) == "strict_strategic_abs" &
                   map_lgl(fits, ~ isTRUE(.x$settings$discrim_corr)) &
                   map_chr(fits, ~ .x$settings$time_proc) == "GP")[1]
if (is.na(strat_idx)) {
  strat_idx <- which(map_lgl(fits, ~ isTRUE(.x$settings$discrim_corr)))[1]
}
if (!is.na(strat_idx)) {
  items_s <- fits[[strat_idx]]$item_summary %>%
    filter(!is.na(obs_discrim_med), !is.na(abs_discrim_med), n_abs_total > 0) %>%
    mutate(
      strat_rate = n_abs_strat / pmax(n_total, 1),
      top_topic  = ifelse(is.na(primary_topic_name), "Pre-1990 (Voeten)", primary_topic_name)
    )

  p6 <- ggplot(items_s, aes(x = obs_discrim_med, y = abs_discrim_med, colour = strat_rate)) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_vline(xintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_point(alpha = 0.45, size = 1.1) +
    scale_colour_viridis_c(option = "magma", direction = -1, labels = scales::percent_format(accuracy = 1)) +
    labs(
      title = "Observed Vote vs. Absence Item Discriminations (Strategic-Absence Correlated GRM)",
      subtitle = sprintf("Bridged UNGA resolutions with absences (J = %s); coloured by same-day strategic absence share",
                         format(nrow(items_s), big.mark = ",")),
      x = "Observed Vote Discrimination (median)",
      y = "Absence Discrimination (median)",
      colour = "Strategic\nAbsence %"
    ) +
    theme_minimal(base_size = 11)

  ggsave(file.path(plots_dir, "fig6_item_discrim_scatter.png"),
         p6, width = 9, height = 6.5, dpi = 200)
}

cat(sprintf("\nAll comparison tables and plots written to %s/\n", plots_dir))
