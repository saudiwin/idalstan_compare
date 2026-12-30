#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 07_replicate_steinwand2026.R
#
# Re-estimates headline outcome (DV) models from:
#   Steinwand, Martin C. (2026, Review of International Organizations):
#   "Shifting political influence? UN General Assembly behavior during debt crisis"
#   DOI: 10.1007/s11558-026-09636-4 | Dataverse: doi:10.7910/dvn/69kuzv
#
# Models replicated (exact 2000-2020 published sample, country-clustered SEs):
#   - Table 3 (Models 1-6): DV = ideal_dst_usa, DebtCrisis x Debt Balance Tilt
#     (Low-income & Low+Low-Middle income x Pooled, Country FE, 2-Way FE)
#   - Table 4 (Models 1-6): DV = ideal_dst_usa, Arrears (100m USD) x Debt Balance Tilt
#     (Low-income & Low+Low-Middle income x Pooled, Country FE, 2-Way FE)
#   - Appendix Tables A18-A19 (2WFE): DV = monadic ideal point level (`ideal`)
#   - Marginal effects of DebtCrisis and Arrears at 100% China tilt (Figures 5 & 6)
#
# Aligns all idealstan series to the re-estimated Voeten BSV (2017) MCMC scale
# when present (matching 06_replicate_open_papers.R) and excludes non-strategic
# all-absences (`all_abs`) models.
#
# Usage:
#   Rscript unga_replication/07_replicate_steinwand2026.R [results_dir] [outdir]
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(countrycode)
  library(estimatr)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) args[1] else "unga_replication/results/grace"
outdir      <- if (length(args) >= 2) args[2] else "unga_replication/plots/replications_steinwand2026"
data_rds    <- "data/unga/unga_merged_1946_2023.rds"
rep_rdata   <- "data/unga/replications/steinward_2026/replication_data.RData"
voe25_csv   <- "data/unga/replications/mehmetcik_2026/Idealpointestimates1946-2025.csv"

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Load Voeten benchmark + Grace HMC MCMC summaries (excluding all_abs)
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
voe_base <- bundle$voeten_scores %>%
  mutate(year = 1945L + session_num) %>%
  select(ccode, year, voeten_ip) %>%
  distinct(ccode, year, .keep_all = TRUE)

voe_mu <- mean(voe_base$voeten_ip, na.rm = TRUE)
voe_sd <- sd(voe_base$voeten_ip, na.rm = TRUE)

ccode_to_iso3 <- function(cc) {
  countrycode(
    cc, "cown", "iso3c", warn = FALSE,
    custom_match = c(
      "255" = "DEU", "260" = "DEU", "265" = "DDR",
      "315" = "CZE", "345" = "SRB", "340" = "SRB",
      "678" = "YEM", "680" = "YMD"
    )
  )
}

add_iso3 <- function(df) {
  df %>%
    mutate(iso3 = ccode_to_iso3(ccode)) %>%
    filter(!is.na(iso3)) %>%
    distinct(iso3, year, .keep_all = TRUE)
}

voe_2025 <- read_csv(voe25_csv, show_col_types = FALSE) %>%
  transmute(iso3 = as.character(iso3c), year = as.integer(year), ip = as.numeric(IdealPointFP)) %>%
  filter(!is.na(iso3), !is.na(ip)) %>%
  distinct(iso3, year, .keep_all = TRUE)

summary_files <- list.files(results_dir, pattern = "_summary[.]rds$",
                            full.names = TRUE, recursive = TRUE)
if (length(summary_files) == 0) stop("No *_summary.rds files found in ", results_dir)
fits <- map(summary_files, readRDS) %>%
  keep(~ !identical(.x$settings$spec, "all_abs"))

# Detect re-estimated BSV (2017) MCMC summary if present in results_dir
bsv_idx <- which(map_chr(fits, ~ .x$settings$time_proc) == "BSV2017_RW")
has_reest_bsv <- length(bsv_idx) >= 1L
if (has_reest_bsv) {
  bsv_fit <- fits[[bsv_idx[1]]]
  ref_base <- bsv_fit$ideal_pts %>%
    mutate(year = 1945L + session_num) %>%
    select(ccode, year, ref_ip = ip_median) %>%
    distinct(ccode, year, .keep_all = TRUE)
  ref_mu <- mean(ref_base$ref_ip, na.rm = TRUE)
  ref_sd <- sd(ref_base$ref_ip, na.rm = TRUE)
  cat("Aligning all idealstan scores to RE-ESTIMATED Voeten BSV (2017) MCMC scale.\n")
} else {
  ref_base <- voe_base %>% rename(ref_ip = voeten_ip)
  ref_mu <- voe_mu
  ref_sd <- voe_sd
}

make_label <- function(s) {
  if (identical(s$time_proc, "BSV2017_RW")) {
    return("Re-estimated Voeten BSV (2017)")
  }
  spec_lbl <- recode(
    s$spec,
    mar                  = "Observed only (MAR)",
    all_abs              = "All absences",
    strategic_abs        = "Strategic (drop Art.19/instab.)",
    strict_strategic_abs = "Strict same-day strategic"
  )
  corr_lbl <- if (isTRUE(s$discrim_corr)) " + corr" else ""
  tp_lbl   <- recode(s$time_proc, random_walk = "RW", GP = "GP", AR1 = "AR1",
                     splines = "Splines", none = "Static")
  paste0("idealstan: ", spec_lbl, corr_lbl, " (", tp_lbl, ")")
}

score_series <- list()

score_series[["voeten_2025"]] <- list(
  key = "voeten_2025", label = "Voeten/Bailey (FP 2025, 1946-2025)",
  time_proc = "Voeten", spec = "voeten", discrim_corr = FALSE,
  panel_iso = voe_2025
)

for (f in fits) {
  s <- f$settings
  ip_df <- f$ideal_pts %>%
    mutate(year = 1945L + session_num) %>%
    select(ccode, year, ip_median) %>%
    distinct(ccode, year, .keep_all = TRUE)

  if (identical(s$time_proc, "BSV2017_RW")) {
    ip_bsv <- ip_df %>% rename(ip = ip_median)
    score_series[[f$run_tag]] <- list(
      key = f$run_tag, label = make_label(s),
      time_proc = s$time_proc, spec = "bsv2017", discrim_corr = FALSE,
      panel_iso = add_iso3(ip_bsv)
    )
    next
  }

  matched <- inner_join(ip_df, ref_base, by = c("ccode", "year"))
  r_sign <- sign(cor(matched$ip_median, matched$ref_ip))
  mu_est <- mean(matched$ip_median, na.rm = TRUE)
  sd_est <- sd(matched$ip_median, na.rm = TRUE)

  ip_std <- ip_df %>%
    mutate(ip = ref_mu + ref_sd * (r_sign * (ip_median - mu_est) / sd_est)) %>%
    select(ccode, year, ip)

  score_series[[f$run_tag]] <- list(
    key = f$run_tag, label = make_label(s),
    time_proc = s$time_proc, spec = s$spec, discrim_corr = isTRUE(s$discrim_corr),
    panel_iso = add_iso3(ip_std)
  )
}

ordered_keys_pref <- c(
  "original",
  "unga_full_bsv2017_mar_mcmc",
  "voeten_2025",
  "unga_full_grmmix_mar_indep_gp_mcmc",
  "unga_full_grmmix_strict_strategic_indep_gp_mcmc",
  "unga_full_grmmix_strict_strategic_corr_gp_mcmc",
  "unga_full_grmmix_strategic_abs_corr_gp_mcmc",
  "unga_full_grmmix_mar_indep_rw_mcmc",
  "unga_full_grmmix_strict_strategic_indep_rw_mcmc",
  "unga_full_grmmix_mar_indep_gp_pf",
  "unga_full_grmmix_strict_strategic_indep_gp_pf",
  "unga_full_grmmix_strict_strategic_corr_gp_pf",
  "unga_full_grmmix_strategic_abs_corr_gp_pf",
  "unga_full_grmmix_mar_indep_rw_pf",
  "unga_full_grmmix_strict_strategic_corr_rw_pf",
  "unga_full_grmmix_strategic_abs_corr_rw_pf"
)
avail <- c("original", names(score_series))
ordered_keys <- c(intersect(ordered_keys_pref, avail), setdiff(avail, ordered_keys_pref))

sig_stars <- function(p) {
  case_when(
    is.na(p)  ~ "",
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    p < 0.10  ~ "+",
    TRUE      ~ ""
  )
}

# ------------------------------------------------------------------------------
# 2. Load Steinwand (2026) replication datasets
# ------------------------------------------------------------------------------
env_st <- new.env()
load(rep_rdata, envir = env_st)
dlow_orig <- env_st$debtors_work_low_narrow %>% ungroup()
dmid_orig <- env_st$debtors_work_lowmid_narrow %>% ungroup()

prep_dataset <- function(df_orig, key) {
  if (key == "original") {
    d <- df_orig %>%
      mutate(ip_use = ideal, dus_use = ideal_dst_usa)
  } else {
    p_iso <- score_series[[key]]$panel_iso
    us_ip <- p_iso %>% filter(iso3 == "USA") %>% select(year, us_ip = ip) %>% distinct(year, .keep_all = TRUE)
    d <- df_orig %>%
      left_join(p_iso, by = c("iso3", "year")) %>%
      left_join(us_ip, by = "year") %>%
      mutate(
        ip_use  = ifelse(!is.na(ideal), ip, NA_real_),
        dus_use = ifelse(!is.na(ideal_dst_usa), abs(ip - us_ip), NA_real_)
      )
  }
  d %>%
    group_by(iso3) %>%
    mutate(
      lag_dus = dplyr::lag(dus_use),
      lag_ip  = dplyr::lag(ip_use)
    ) %>%
    ungroup()
}

fit_and_extract <- function(df, dv_var, lag_var, shock_var, fe_fml, model_name, key, meta) {
  fml <- as.formula(paste0(
    dv_var, " ~ debtlinear_ChinaHigh_ParisPlus * ", shock_var,
    " + ", lag_var, " + debtstock_bil + usdexp + gdppc_k + population_mil"
  ))
  mod <- if (is.null(fe_fml)) {
    lm_robust(fml, clusters = iso3, se_type = "stata", data = df)
  } else {
    lm_robust(fml, fixed_effects = fe_fml, clusters = iso3, se_type = "stata", data = df)
  }

  ct <- summary(mod)$coefficients
  V  <- vcov(mod)
  int_nm <- paste0("debtlinear_ChinaHigh_ParisPlus:", shock_var)

  r_int <- tibble(
    paper = "Steinwand (2026, RIO)", model = model_name, dv = dv_var,
    term  = paste0(shock_var, " x China Tilt"),
    score_key = key, score_label = meta$label, time_proc = meta$time_proc,
    spec = meta$spec, discrim_corr = meta$discrim_corr,
    n_obs = as.integer(mod$nobs), n_clusters = as.integer(mod$nclusters),
    estimate = ct[int_nm, 1], se = ct[int_nm, 2], t_stat = ct[int_nm, 3], p_val = ct[int_nm, 4]
  )

  r_me0 <- tibble(
    paper = "Steinwand (2026, RIO)", model = model_name, dv = dv_var,
    term  = paste0("ME(", shock_var, " | China Tilt = 0)"),
    score_key = key, score_label = meta$label, time_proc = meta$time_proc,
    spec = meta$spec, discrim_corr = meta$discrim_corr,
    n_obs = as.integer(mod$nobs), n_clusters = as.integer(mod$nclusters),
    estimate = ct[shock_var, 1], se = ct[shock_var, 2], t_stat = ct[shock_var, 3], p_val = ct[shock_var, 4]
  )

  b1  <- ct[shock_var, 1] + ct[int_nm, 1]
  se1 <- sqrt(V[shock_var, shock_var] + V[int_nm, int_nm] + 2 * V[shock_var, int_nm])
  df_t <- mod$df[shock_var]
  t1  <- b1 / se1
  p1  <- 2 * pt(-abs(t1), df = df_t)
  r_me1 <- tibble(
    paper = "Steinwand (2026, RIO)", model = model_name, dv = dv_var,
    term  = paste0("ME(", shock_var, " | China Tilt = 1)"),
    score_key = key, score_label = meta$label, time_proc = meta$time_proc,
    spec = meta$spec, discrim_corr = meta$discrim_corr,
    n_obs = as.integer(mod$nobs), n_clusters = as.integer(mod$nclusters),
    estimate = b1, se = se1, t_stat = t1, p_val = p1
  )

  bind_rows(r_int, r_me0, r_me1)
}

run_steinwand <- function(key) {
  meta <- if (key == "original") {
    list(label = "Original Published (Voeten/Bailey)", time_proc = "Original", spec = "original", discrim_corr = FALSE)
  } else {
    obj <- score_series[[key]]
    list(label = obj$label, time_proc = obj$time_proc, spec = obj$spec, discrim_corr = obj$discrim_corr)
  }
  dl <- prep_dataset(dlow_orig, key)
  dm <- prep_dataset(dmid_orig, key)

  bind_rows(
    fit_and_extract(dl, "dus_use", "lag_dus", "DebtCrisis", NULL,          "T3 M1: DebtCrisis (Low, Pooled)",      key, meta),
    fit_and_extract(dl, "dus_use", "lag_dus", "DebtCrisis", ~ iso3,        "T3 M2: DebtCrisis (Low, Country FE)",  key, meta),
    fit_and_extract(dl, "dus_use", "lag_dus", "DebtCrisis", ~ iso3 + year, "T3 M3: DebtCrisis (Low, 2-Way FE)",    key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "DebtCrisis", NULL,          "T3 M4: DebtCrisis (LowMid, Pooled)",   key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "DebtCrisis", ~ iso3,        "T3 M5: DebtCrisis (LowMid, Country FE)", key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "DebtCrisis", ~ iso3 + year, "T3 M6: DebtCrisis (LowMid, 2-Way FE)", key, meta),
    fit_and_extract(dl, "dus_use", "lag_dus", "arrear_real_100mil", NULL,          "T4 M1: Arrears (Low, Pooled)",         key, meta),
    fit_and_extract(dl, "dus_use", "lag_dus", "arrear_real_100mil", ~ iso3,        "T4 M2: Arrears (Low, Country FE)",     key, meta),
    fit_and_extract(dl, "dus_use", "lag_dus", "arrear_real_100mil", ~ iso3 + year, "T4 M3: Arrears (Low, 2-Way FE)",       key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "arrear_real_100mil", NULL,          "T4 M4: Arrears (LowMid, Pooled)",      key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "arrear_real_100mil", ~ iso3,        "T4 M5: Arrears (LowMid, Country FE)",  key, meta),
    fit_and_extract(dm, "dus_use", "lag_dus", "arrear_real_100mil", ~ iso3 + year, "T4 M6: Arrears (LowMid, 2-Way FE)",    key, meta),
    fit_and_extract(dm, "ip_use",  "lag_ip",  "DebtCrisis",         ~ iso3 + year, "TA19: DebtCrisis -> Monadic IP (LowMid, 2WFE)", key, meta),
    fit_and_extract(dl, "ip_use",  "lag_ip",  "arrear_real_100mil", ~ iso3 + year, "TA18: Arrears -> Monadic IP (Low, 2WFE)",       key, meta)
  )
}

res_all <- map_dfr(ordered_keys, run_steinwand)
write_csv(res_all, file.path(outdir, "replication_steinwand2026_all_models.csv"))

# ------------------------------------------------------------------------------
# 3. Plots (matching 06_replicate_open_papers.R default: Original + Re-estimated
#    BSV 2017 + GP MAR/strict/strategic, excluding all_abs)
# ------------------------------------------------------------------------------
plot_all_models <- tolower(Sys.getenv("PLOT_ALL_MODELS", "0")) %in% c("1", "true", "yes")
filter_plot_df <- function(df) {
  if (plot_all_models) return(df)
  if (has_reest_bsv) {
    df %>% filter(spec %in% c("original", "bsv2017") | (time_proc == "GP" & spec != "all_abs"))
  } else {
    df %>% filter(spec == "original" | (time_proc == "GP" & spec != "all_abs"))
  }
}

preferred_order <- c(
  "Original Published (Voeten/Bailey)",
  "Re-estimated Voeten BSV (2017)",
  "Voeten/Bailey (FP 2025, 1946-2025)",
  "idealstan: Observed only (MAR) (GP)",
  "idealstan: Strict same-day strategic (GP)",
  "idealstan: Strict same-day strategic + corr (GP)",
  "idealstan: Strategic (drop Art.19/instab.) + corr (GP)"
)
plot_res_all <- filter_plot_df(res_all)
present_labels <- unique(plot_res_all$score_label)
label_levels <- rev(c(intersect(preferred_order, present_labels),
                      setdiff(present_labels, preferred_order)))

add_grp <- function(df) {
  df %>%
    filter_plot_df() %>%
    mutate(
      score_label = factor(score_label, levels = label_levels),
      grp = case_when(
        spec %in% c("original", "voeten") ~ "Published Voeten/Bailey",
        spec == "bsv2017"                 ~ "Re-estimated Voeten BSV (2017)",
        spec == "mar"                     ~ "idealstan: MAR (Observed only)",
        spec == "strict_strategic_abs"    ~ "idealstan: Strict Same-Day Strategic",
        TRUE                              ~ "idealstan: Strategic (drop Art.19/instab.)"
      ),
      grp = factor(grp, levels = c(
        "Published Voeten/Bailey",
        "Re-estimated Voeten BSV (2017)",
        "idealstan: MAR (Observed only)",
        "idealstan: Strict Same-Day Strategic",
        "idealstan: Strategic (drop Art.19/instab.)"
      ))
    )
}

pal <- c(
  "Published Voeten/Bailey"                    = "#1b1b1b",
  "Re-estimated Voeten BSV (2017)"             = "#6b46c1",
  "idealstan: MAR (Observed only)"             = "#2b6cb0",
  "idealstan: Strict Same-Day Strategic"       = "#2f855a",
  "idealstan: Strategic (drop Art.19/instab.)" = "#c53030"
)

# Plot 1: Headline 4 Interaction Terms
p1_df <- res_all %>%
  filter(
    (model == "T3 M6: DebtCrisis (LowMid, 2-Way FE)" & term == "DebtCrisis x China Tilt") |
    (model == "T3 M1: DebtCrisis (Low, Pooled)"      & term == "DebtCrisis x China Tilt") |
    (model == "T4 M3: Arrears (Low, 2-Way FE)"       & term == "arrear_real_100mil x China Tilt") |
    (model == "TA19: DebtCrisis -> Monadic IP (LowMid, 2WFE)" & term == "DebtCrisis x China Tilt")
  ) %>%
  mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>%
  add_grp()

g1 <- ggplot(p1_df, aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se, xmax = estimate + 1.96 * se),
                width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Steinwand (2026, RIO) — UNGA Behavior During Debt Crises (Outcome / DV)",
    subtitle = "Interaction effects (Debt Crisis / Arrears x China Debt Tilt); country-clustered 95% CIs (BSV 2017 MCMC scale)",
    x = "Estimated Interaction Coefficient", y = NULL, colour = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_steinwand2026_interactions.png"), g1, width = 11.8, height = 6.2, dpi = 200)

# Plot 2: Marginal Effects at 100% China Tilt (Figures 5 & 6)
p2_df <- res_all %>%
  filter(
    (model == "T3 M6: DebtCrisis (LowMid, 2-Way FE)" & term == "ME(DebtCrisis | China Tilt = 1)") |
    (model == "T4 M3: Arrears (Low, 2-Way FE)"       & term == "ME(arrear_real_100mil | China Tilt = 1)")
  ) %>%
  mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>%
  add_grp()

g2 <- ggplot(p2_df, aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se, xmax = estimate + 1.96 * se),
                width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Steinwand (2026, RIO) — Marginal Effect at 100% China Debt Tilt (Figs. 5 & 6)",
    subtitle = "Effect of Debt Crisis / Arrears on |IP_debtor - IP_USA| at full China debt tilt; country-clustered 95% CIs",
    x = "Marginal Effect on |IP_debtor - IP_USA|", y = NULL, colour = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_steinwand2026_margeff_china100.png"), g2, width = 11.8, height = 4.7, dpi = 200)

# Plot 3: t-statistic Stability Heatmap
hm_df <- res_all %>%
  filter_plot_df() %>%
  filter(
    term %in% c("DebtCrisis x China Tilt", "arrear_real_100mil x China Tilt",
                "ME(DebtCrisis | China Tilt = 1)", "ME(arrear_real_100mil | China Tilt = 1)"),
    model %in% c(
      "T3 M1: DebtCrisis (Low, Pooled)",
      "T3 M3: DebtCrisis (Low, 2-Way FE)",
      "T3 M5: DebtCrisis (LowMid, Country FE)",
      "T3 M6: DebtCrisis (LowMid, 2-Way FE)",
      "T4 M2: Arrears (Low, Country FE)",
      "T4 M3: Arrears (Low, 2-Way FE)",
      "T4 M6: Arrears (LowMid, 2-Way FE)",
      "TA19: DebtCrisis -> Monadic IP (LowMid, 2WFE)",
      "TA18: Arrears -> Monadic IP (Low, 2WFE)"
    )
  ) %>%
  filter(
    !(term %in% c("ME(DebtCrisis | China Tilt = 1)", "ME(arrear_real_100mil | China Tilt = 1)") &
      !(model %in% c("T3 M6: DebtCrisis (LowMid, 2-Way FE)", "T4 M3: Arrears (Low, 2-Way FE)")))
  ) %>%
  mutate(
    col_lbl = case_when(
      model == "T3 M1: DebtCrisis (Low, Pooled)"               ~ "T3 M1: Crisis x Tilt\n(Low, Pooled)",
      model == "T3 M3: DebtCrisis (Low, 2-Way FE)"             ~ "T3 M3: Crisis x Tilt\n(Low, 2WFE)",
      model == "T3 M5: DebtCrisis (LowMid, Country FE)"        ~ "T3 M5: Crisis x Tilt\n(LowMid, CFE)",
      model == "T3 M6: DebtCrisis (LowMid, 2-Way FE)" & grepl("ME\\(", term) ~ "Fig 5: ME(Crisis)\nTilt=1 (LowMid 2WFE)",
      model == "T3 M6: DebtCrisis (LowMid, 2-Way FE)"          ~ "T3 M6: Crisis x Tilt\n(LowMid, 2WFE)",
      model == "T4 M2: Arrears (Low, Country FE)"              ~ "T4 M2: Arrears x Tilt\n(Low, CFE)",
      model == "T4 M3: Arrears (Low, 2-Way FE)" & grepl("ME\\(", term) ~ "Fig 6: ME(Arrears)\nTilt=1 (Low 2WFE)",
      model == "T4 M3: Arrears (Low, 2-Way FE)"                ~ "T4 M3: Arrears x Tilt\n(Low, 2WFE)",
      model == "T4 M6: Arrears (LowMid, 2-Way FE)"             ~ "T4 M6: Arrears x Tilt\n(LowMid, 2WFE)",
      model == "TA19: DebtCrisis -> Monadic IP (LowMid, 2WFE)" ~ "TA19: Crisis x Tilt\n(Monadic IP, 2WFE)",
      model == "TA18: Arrears -> Monadic IP (Low, 2WFE)"       ~ "TA18: Arrears x Tilt\n(Monadic IP, 2WFE)"
    ),
    score_label = factor(score_label, levels = label_levels),
    abs_t = abs(t_stat),
    sig_cat = case_when(
      abs_t >= 2.576 ~ "p < 0.01",
      abs_t >= 1.960 ~ "p < 0.05",
      abs_t >= 1.645 ~ "p < 0.10",
      TRUE           ~ "n.s. (p >= 0.10)"
    ),
    sig_cat = factor(sig_cat, levels = c("p < 0.01", "p < 0.05", "p < 0.10", "n.s. (p >= 0.10)"))
  )

col_order <- c(
  "T3 M1: Crisis x Tilt\n(Low, Pooled)",
  "T3 M3: Crisis x Tilt\n(Low, 2WFE)",
  "T3 M5: Crisis x Tilt\n(LowMid, CFE)",
  "T3 M6: Crisis x Tilt\n(LowMid, 2WFE)",
  "Fig 5: ME(Crisis)\nTilt=1 (LowMid 2WFE)",
  "T4 M2: Arrears x Tilt\n(Low, CFE)",
  "T4 M3: Arrears x Tilt\n(Low, 2WFE)",
  "Fig 6: ME(Arrears)\nTilt=1 (Low 2WFE)",
  "T4 M6: Arrears x Tilt\n(LowMid, 2WFE)",
  "TA19: Crisis x Tilt\n(Monadic IP, 2WFE)",
  "TA18: Arrears x Tilt\n(Monadic IP, 2WFE)"
)
hm_df$col_lbl <- factor(hm_df$col_lbl, levels = col_order)

g3 <- ggplot(hm_df, aes(x = col_lbl, y = score_label, fill = sig_cat)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f", t_stat)), size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c(
    "p < 0.01"         = "#2b6cb0",
    "p < 0.05"         = "#63b3ed",
    "p < 0.10"         = "#fbd38d",
    "n.s. (p >= 0.10)" = "#fed7d7"
  )) +
  labs(
    title = "Steinwand (2026, RIO) — Inference Stability Across Grace HMC MCMC Specifications",
    subtitle = "Cell labels show country-clustered t-statistics (sign + magnitude); shading reflects two-sided significance threshold",
    x = NULL, y = NULL, fill = "Significance"
  ) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 22, hjust = 1), legend.position = "bottom")
ggsave(file.path(outdir, "fig_steinwand2026_tstats_heatmap.png"), g3, width = 13.8, height = 5.3, dpi = 200)

cat(sprintf("\nSteinwand (2026) tables and plots written to %s/\n", outdir))
