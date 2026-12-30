#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 05_replicate_published_papers.R
#
# Re-estimates headline models from three published Review of International
# Organizations papers that rely on Bailey, Strezhnev, & Voeten (2017) UNGA
# ideal points, substituting our item-pinned idealstan 1.1 ideal points
# (observed-only MAR, strict same-day strategic absences, strategic absences,
# and all absences — with and without Gaussian-copula correlated discriminations):
#
#   Paper 1 (DV = UNGA ideal point):
#     Destradi & Vullers (2024, RIO): "Populism and the liberal international
#     order: An analysis of UN voting patterns"
#     -> Table 1 (A1, A3, A5, A6) & Table A7 (First-difference)
#
#   Paper 2 (IV = UNGA ideal point divergence from IGO average):
#     Von Borzyskowski & Vabulas (2019, RIO): "Hello, goodbye: When do states
#     withdraw from international organizations?"
#     -> Table 1 (Models 3 & 4, clustered logit on 418k / 152k IGO-country-years)
#
#   Paper 3 (IV = UNGA ideal point distance to China and USA):
#     Kaya & Woo (2022, RIO): "China and the Asian Infrastructure Investment
#     Bank (AIIB): Chinese Influence Over Membership Shares"
#     -> Table 1 (Models 2, 4, 7), Table 2 (Selection Probit), Appendix F3 (2018)
#
# Usage:
#   Rscript unga_replication/05_replicate_published_papers.R [results_dir] [outdir]
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(fixest)
  library(sandwich)
  library(lmtest)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) args[1] else "unga_replication/results/pathfinder_pilot"
outdir      <- if (length(args) >= 2) args[2] else "unga_replication/plots/replications"
data_rds    <- "data/unga/unga_merged_1946_2023.rds"

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Load Voeten benchmark + all idealstan summaries and align to Voeten's scale
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
voe_base <- bundle$voeten_scores %>%
  mutate(year = 1945L + session_num) %>%
  select(ccode, year, voeten_ip) %>%
  distinct(ccode, year, .keep_all = TRUE)

voe_mu <- mean(voe_base$voeten_ip, na.rm = TRUE)
voe_sd <- sd(voe_base$voeten_ip, na.rm = TRUE)

summary_files <- list.files(results_dir, pattern = "_summary[.]rds$",
                            full.names = TRUE, recursive = TRUE)
if (length(summary_files) == 0) stop("No *_summary.rds files found in ", results_dir)

fits <- map(summary_files, readRDS)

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
  ref_scale_lbl <- "Re-estimated Voeten BSV (2017) scale"
  cat("Aligning all idealstan scores to RE-ESTIMATED Voeten BSV (2017) MCMC scale (1946-2023).\n")
} else {
  ref_base <- voe_base %>% rename(ref_ip = voeten_ip)
  ref_mu <- voe_mu
  ref_sd <- voe_sd
  ref_scale_lbl <- "Voeten scale"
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

# Build standardized panel (ccode, year -> ip aligned to reference mean/SD)
score_series <- list()

score_series[["voeten_2020"]] <- list(
  key      = "voeten_2020",
  label    = "Voeten/Bailey (Apr 2020, published)",
  category = "Benchmark",
  time_proc = "Voeten",
  spec     = "voeten",
  discrim_corr = FALSE,
  panel    = voe_base %>% rename(ip = voeten_ip)
)

for (f in fits) {
  s <- f$settings
  ip_df <- f$ideal_pts %>%
    mutate(year = 1945L + session_num) %>%
    select(ccode, year, ip_median) %>%
    distinct(ccode, year, .keep_all = TRUE)

  if (identical(s$time_proc, "BSV2017_RW")) {
    score_series[[f$run_tag]] <- list(
      key          = f$run_tag,
      label        = make_label(s),
      category     = "Benchmark",
      time_proc    = s$time_proc,
      spec         = "bsv2017",
      discrim_corr = FALSE,
      panel        = ip_df %>% rename(ip = ip_median)
    )
    next
  }

  # Standardize over country-sessions matched to active reference (Re-estimated BSV or Voeten)
  matched <- inner_join(ip_df, ref_base, by = c("ccode", "year"))
  r_sign <- sign(cor(matched$ip_median, matched$ref_ip))
  mu_est <- mean(matched$ip_median, na.rm = TRUE)
  sd_est <- sd(matched$ip_median, na.rm = TRUE)

  ip_std <- ip_df %>%
    mutate(ip = ref_mu + ref_sd * (r_sign * (ip_median - mu_est) / sd_est)) %>%
    select(ccode, year, ip)

  score_series[[f$run_tag]] <- list(
    key          = f$run_tag,
    label        = make_label(s),
    category     = paste0(recode(s$time_proc, GP = "GP", random_walk = "RW"),
                          ifelse(s$spec == "mar", " (MAR)", " (Hurdle)")),
    time_proc    = s$time_proc,
    spec         = s$spec,
    discrim_corr = isTRUE(s$discrim_corr),
    panel        = ip_std
  )
}

# Desired display order for tables & plots
ordered_keys <- c(
  "original",
  "unga_full_bsv2017_mar_mcmc",
  "voeten_2020",
  "unga_full_grmmix_mar_indep_gp_mcmc",
  "unga_full_grmmix_strict_strategic_indep_gp_mcmc",
  "unga_full_grmmix_strict_strategic_corr_gp_mcmc",
  "unga_full_grmmix_strategic_abs_corr_gp_mcmc",
  "unga_full_grmmix_all_abs_indep_gp_mcmc",
  "unga_full_grmmix_all_abs_corr_gp_mcmc",
  "unga_full_grmmix_mar_indep_rw_mcmc",
  "unga_full_grmmix_strict_strategic_indep_rw_mcmc",
  "unga_full_grmmix_mar_indep_gp_pf",
  "unga_full_grmmix_strict_strategic_indep_gp_pf",
  "unga_full_grmmix_strict_strategic_corr_gp_pf",
  "unga_full_grmmix_strategic_abs_corr_gp_pf",
  "unga_full_grmmix_all_abs_corr_gp_pf",
  "unga_full_grmmix_mar_indep_rw_pf",
  "unga_full_grmmix_strict_strategic_corr_rw_pf",
  "unga_full_grmmix_strategic_abs_corr_rw_pf",
  "unga_full_grmmix_all_abs_corr_rw_pf"
)
# Also handle Grace MCMC tags if present
avail_keys <- c("original", names(score_series))
ordered_keys <- c(intersect(ordered_keys, avail_keys), setdiff(avail_keys, ordered_keys))

harmonize_ccode <- function(ccode, year) {
  case_when(
    ccode == 260 & year >= 1990 ~ 255L,
    ccode == 340                ~ 345L,
    TRUE                        ~ as.integer(ccode)
  )
}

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

# ==============================================================================
# PAPER 1: Destradi & Vullers (2024, RIO) — Populism & UNGA Voting (DV)
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 1: Destradi & Vullers (2024, RIO) — Populism & UNGA Ideal Points\n")
cat("==========================================================================\n")

dv_raw <- read_dta("data/unga/replications/destradi_2024/ESM2/Destradi_Vullers.dta") %>%
  zap_labels() %>%
  arrange(ccode, year) %>%
  mutate(ccode_h = harmonize_ccode(ccode, year)) %>%
  group_by(ccode) %>%
  mutate(
    gap             = year - dplyr::lag(year),
    l_Populism      = ifelse(gap == 1, dplyr::lag(Populism), NA_real_),
    l_ideology      = ifelse(gap == 1, dplyr::lag(ideology), NA_real_),
    l_v2x_polyarchy = ifelse(gap == 1, dplyr::lag(v2x_polyarchy), NA_real_),
    l_term          = ifelse(gap == 1, dplyr::lag(term), NA_real_),
    l_log_milaid    = ifelse(gap == 1, dplyr::lag(log_milaid), NA_real_),
    l_log_ecoaid    = ifelse(gap == 1, dplyr::lag(log_ecoaid), NA_real_),
    l_log_gdppc     = ifelse(gap == 1, dplyr::lag(log_gdppc), NA_real_),
    l_KOFTrGIdf     = ifelse(gap == 1, dplyr::lag(KOFTrGIdf), NA_real_)
  ) %>%
  ungroup() %>%
  mutate(l_ideology_f = factor(l_ideology, levels = c(0, 1, 2),
                               labels = c("centrist", "left", "right")))

run_destradi <- function(key) {
  if (key == "original") {
    d <- dv_raw %>% mutate(ip_use = idealpoint, diff_ip_use = diff_idealpoint)
    lbl <- "Original Published (Voeten/Bailey)"
    tp  <- "Original"; sp <- "original"; cc <- FALSE
  } else {
    obj <- score_series[[key]]
    lbl <- obj$label; tp <- obj$time_proc; sp <- obj$spec; cc <- obj$discrim_corr
    d <- dv_raw %>%
      left_join(obj$panel, by = c("ccode_h" = "ccode", "year" = "year")) %>%
      arrange(ccode, year) %>%
      group_by(ccode) %>%
      mutate(
        ip_use      = ip,
        diff_ip_use = ifelse(year - dplyr::lag(year) == 1, ip - dplyr::lag(ip), NA_real_)
      ) %>%
      ungroup()
  }

  m_a1 <- feols(ip_use ~ l_Populism | ccode + year, data = d)
  m_a3 <- feols(ip_use ~ l_Populism + l_ideology_f + l_v2x_polyarchy + l_term +
                  l_log_milaid + l_log_ecoaid + l_log_gdppc + l_KOFTrGIdf | ccode + year, data = d)
  m_a5 <- feols(ip_use ~ l_Populism * l_ideology_f + l_v2x_polyarchy + l_term +
                  l_log_milaid + l_log_ecoaid + l_log_gdppc + l_KOFTrGIdf | ccode + year, data = d)
  m_a6 <- feols(ip_use ~ l_Populism * l_v2x_polyarchy + l_ideology_f + l_term +
                  l_log_milaid + l_log_ecoaid + l_log_gdppc + l_KOFTrGIdf | ccode + year, data = d)
  m_fd <- feols(diff_ip_use ~ diff_pop + l_ideology_f + l_v2x_polyarchy + l_term +
                  l_log_milaid + l_log_ecoaid + l_log_gdppc + l_KOFTrGIdf | ccode + year, data = d)

  extract_row <- function(mod, model_name, term_name, term_label) {
    ct_iid <- coeftable(mod, vcov = "iid")
    ct_cl  <- coeftable(mod, vcov = ~ccode)
    r <- which(rownames(ct_iid) == term_name)
    tibble(
      paper = "Destradi & Vullers (2024, RIO)",
      model = model_name,
      term  = term_label,
      score_key = key,
      score_label = lbl,
      time_proc = tp,
      spec = sp,
      discrim_corr = cc,
      n_obs = as.integer(nobs(mod)),
      estimate = ct_iid[r, 1],
      se_orig  = ct_iid[r, 2],      # Paper's exact Stata xtreg ..., fe SE
      stat_orig = ct_iid[r, 3],
      p_orig   = ct_iid[r, 4],
      se_alt   = ct_cl[r, 2],       # Country-clustered SE (robust check)
      stat_alt = ct_cl[r, 3],
      p_alt    = ct_cl[r, 4]
    )
  }

  bind_rows(
    extract_row(m_a1, "T1 A1: Bivariate FE",     "l_Populism",                 "Populism (t-1)"),
    extract_row(m_a3, "T1 A3: Main Controls FE", "l_Populism",                 "Populism (t-1)"),
    extract_row(m_a5, "T1 A5: Ideology Int.",    "l_Populism:l_ideology_fleft","Populism x Left-Wing"),
    extract_row(m_a5, "T1 A5: Ideology Int.",    "l_Populism:l_ideology_fright","Populism x Right-Wing"),
    extract_row(m_a6, "T1 A6: Democracy Int.",   "l_Populism",                 "Populism (Dem=0)"),
    extract_row(m_a6, "T1 A6: Democracy Int.",   "l_Populism:l_v2x_polyarchy", "Populism x Democracy"),
    extract_row(m_fd, "TA7: First-Diff FE",      "diff_pop",                   "Delta Populism")
  )
}

res_p1 <- map_dfr(ordered_keys, run_destradi)
write_csv(res_p1, file.path(outdir, "replication_paper1_destradi2024.csv"))

cat("\n--- Paper 1 Headline Model T1 A3 (Populism -> UNGA Ideal Point, country+year FE) ---\n")
res_p1 %>%
  filter(model == "T1 A3: Main Controls FE") %>%
  transmute(
    score_label, n_obs,
    est = round(estimate, 4),
    se_fe = round(se_orig, 4), p_fe = signif(p_orig, 3), sig_fe = sig_stars(p_orig),
    se_cl = round(se_alt, 4),  p_cl = signif(p_alt, 3),  sig_cl = sig_stars(p_alt)
  ) %>% print(n = 20, width = 140)

cat("\n--- Paper 1 Model T1 A5 (Populism x Left-Wing Interaction) ---\n")
res_p1 %>%
  filter(term == "Populism x Left-Wing") %>%
  transmute(
    score_label, n_obs,
    est = round(estimate, 4),
    se_fe = round(se_orig, 4), p_fe = signif(p_orig, 3), sig_fe = sig_stars(p_orig),
    se_cl = round(se_alt, 4),  p_cl = signif(p_alt, 3),  sig_cl = sig_stars(p_alt)
  ) %>% print(n = 20, width = 140)

cat("\n--- Paper 1 Model TA7 (First Differences: Delta Populism -> Delta Ideal Point) ---\n")
res_p1 %>%
  filter(model == "TA7: First-Diff FE") %>%
  transmute(
    score_label, n_obs,
    est = round(estimate, 4),
    se_fe = round(se_orig, 4), p_fe = signif(p_orig, 3), sig_fe = sig_stars(p_orig),
    se_cl = round(se_alt, 4),  p_cl = signif(p_alt, 3),  sig_cl = sig_stars(p_alt)
  ) %>% print(n = 20, width = 140)

# ==============================================================================
# PAPER 2: Von Borzyskowski & Vabulas (2019, RIO) — IGO Withdrawals (IV)
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 2: Von Borzyskowski & Vabulas (2019, RIO) — IGO Withdrawals\n")
cat("==========================================================================\n")

vb_raw <- read_dta("data/unga/replications/vonborzyskowski_2019/data.dta") %>%
  zap_labels() %>%
  select(IGO_num, cowcode, year, Withdrawal, Democracy_Lag1, GovmtOrientChange, Nationalist_Lag1,
         Institutionalization_Lag1, IOavgDemScore, IOissuePolitics, IOissueEcon,
         StatePowerChange, PrefDiversionFromIOavg_Lag1, WithdrawalLeadState_Lag1,
         IOMembershipDuration_Lag1Log, IOsize_Lag1Log, time, time2, time3) %>%
  mutate(
    year_lag  = as.integer(year) - 1L,
    ccode_h   = harmonize_ccode(cowcode, year_lag)
  )

# Base sample masks matching original published Table 1 Models 3 & 4
m3_vars <- c("Withdrawal", "StatePowerChange", "PrefDiversionFromIOavg_Lag1",
             "WithdrawalLeadState_Lag1", "IOMembershipDuration_Lag1Log",
             "IOsize_Lag1Log", "time", "time2", "time3")
m4_vars <- c(m3_vars, "Democracy_Lag1", "GovmtOrientChange", "Nationalist_Lag1",
             "Institutionalization_Lag1", "IOavgDemScore", "IOissuePolitics", "IOissueEcon")

run_vonborz <- function(key) {
  if (key == "original") {
    d <- vb_raw %>% mutate(pref_div = PrefDiversionFromIOavg_Lag1)
    lbl <- "Original Published (Voeten/Bailey)"
    tp  <- "Original"; sp <- "original"; cc <- FALSE
  } else {
    obj <- score_series[[key]]
    lbl <- obj$label; tp <- obj$time_proc; sp <- obj$spec; cc <- obj$discrim_corr
    # Compute IGO-year average ideal point across all members in that IGO-year
    d <- vb_raw %>%
      left_join(obj$panel, by = c("ccode_h" = "ccode", "year_lag" = "year")) %>%
      group_by(IGO_num, year) %>%
      mutate(io_mean = mean(ip, na.rm = TRUE)) %>%
      ungroup() %>%
      mutate(pref_div = abs(ip - io_mean))
  }

  # Fit Model 3 (International Politics) and Model 4 (Full model) via fast fixest::feglm
  fit_vb <- function(formula_obj, model_name, dat_sub) {
    m <- feglm(formula_obj, data = dat_sub, family = binomial(), vcov = ~IGO_num)
    ct <- coeftable(m)
    r <- which(rownames(ct) == "pref_div")
    tibble(
      paper = "Von Borzyskowski & Vabulas (2019, RIO)",
      model = model_name,
      term  = "Pref. Divergence from IGO Avg (t-1)",
      score_key = key,
      score_label = lbl,
      time_proc = tp,
      spec = sp,
      discrim_corr = cc,
      n_obs = as.integer(nobs(m)),
      estimate  = ct[r, 1],
      se_orig   = ct[r, 2],
      stat_orig = ct[r, 3],
      p_orig    = ct[r, 4],
      se_alt    = NA_real_,
      stat_alt  = NA_real_,
      p_alt     = NA_real_
    )
  }

  # Keep same IGO-country-year universe where original variable was observed (avoids sample-shift confound)
  d3 <- d %>% filter(!is.na(PrefDiversionFromIOavg_Lag1))
  f3 <- Withdrawal ~ StatePowerChange + pref_div + WithdrawalLeadState_Lag1 +
    IOMembershipDuration_Lag1Log + IOsize_Lag1Log + time + time2 + time3
  f4 <- Withdrawal ~ Democracy_Lag1 + GovmtOrientChange + Nationalist_Lag1 +
    Institutionalization_Lag1 + IOavgDemScore + IOissuePolitics + IOissueEcon +
    StatePowerChange + pref_div + WithdrawalLeadState_Lag1 +
    IOMembershipDuration_Lag1Log + IOsize_Lag1Log + time + time2 + time3

  bind_rows(
    fit_vb(f3, "T1 M3: Intl. Politics", d3),
    fit_vb(f4, "T1 M4: Full Model",     d3)
  )
}

res_p2 <- map_dfr(ordered_keys, run_vonborz)
write_csv(res_p2, file.path(outdir, "replication_paper2_vonborzyskowski2019.csv"))

cat("\n--- Paper 2 Model T1 M3 & M4 (Preference Divergence from IGO Mean -> IGO Withdrawal) ---\n")
res_p2 %>%
  transmute(
    model, score_label, n_obs,
    est = round(estimate, 4),
    se_cl = round(se_orig, 4), z = round(stat_orig, 3),
    p = signif(p_orig, 3), sig = sig_stars(p_orig)
  ) %>% print(n = 30, width = 140)

# ==============================================================================
# PAPER 3: Kaya & Woo (2022, RIO) — China & AIIB Membership Shares (IV)
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 3: Kaya & Woo (2022, RIO) — China & AIIB Voting Shares\n")
cat("==========================================================================\n")

kw_raw <- read_dta("data/unga/replications/kaya_woo_2022/data.dta") %>%
  zap_labels() %>%
  arrange(ccode, year) %>%
  mutate(ccode_h = harmonize_ccode(ccode, year))

run_kayawoo <- function(key) {
  if (key == "original") {
    d <- kw_raw %>%
      mutate(dist_chn = china_abs_idealpointdist, dist_usa = us_abs_idealpointdist)
    lbl <- "Original Published (Voeten/Bailey)"
    tp  <- "Original"; sp <- "original"; cc <- FALSE
  } else {
    obj <- score_series[[key]]
    lbl <- obj$label; tp <- obj$time_proc; sp <- obj$spec; cc <- obj$discrim_corr
    chn_s <- obj$panel %>% filter(ccode == 710L) %>% select(year, ip_chn = ip)
    usa_s <- obj$panel %>% filter(ccode == 2L)   %>% select(year, ip_usa = ip)
    pan_d <- obj$panel %>%
      left_join(chn_s, by = "year") %>%
      left_join(usa_s, by = "year") %>%
      mutate(dist_chn = abs(ip - ip_chn), dist_usa = abs(ip - ip_usa)) %>%
      select(ccode, year, dist_chn, dist_usa)

    d <- kw_raw %>%
      left_join(pan_d, by = c("ccode_h" = "ccode", "year" = "year"))
  }

  d <- d %>%
    arrange(ccode, year) %>%
    group_by(ccode) %>%
    mutate(
      gap      = year - dplyr::lag(year),
      l_gdp    = ifelse(gap == 1, dplyr::lag(ln_gdp_cap_pppcon2011), NA_real_),
      l_chn    = ifelse(gap == 1, dplyr::lag(dist_chn), NA_real_),
      l_usa    = ifelse(gap == 1, dplyr::lag(dist_usa), NA_real_),
      l_polity = ifelse(gap == 1, dplyr::lag(fh_ipolity2), NA_real_),
      l_imp    = ifelse(gap == 1, dplyr::lag(lnimportshare), NA_real_),
      l_exp    = ifelse(gap == 1, dplyr::lag(lnexportshare), NA_real_)
    ) %>%
    ungroup()

  d15 <- d %>% filter(year == 2015, country_code != "CHN")
  d18 <- d %>% filter(year == 2018, country_code != "CHN")

  fit_kw <- function(mod, model_name, term_col, term_lbl) {
    V <- vcovHC(mod, type = "HC1")
    ct <- coeftest(mod, vcov = V)
    r <- which(rownames(ct) == term_col)
    tibble(
      paper = "Kaya & Woo (2022, RIO)",
      model = model_name,
      term  = term_lbl,
      score_key = key,
      score_label = lbl,
      time_proc = tp,
      spec = sp,
      discrim_corr = cc,
      n_obs = as.integer(nobs(mod)),
      estimate  = ct[r, 1],
      se_orig   = ct[r, 2],
      stat_orig = ct[r, 3],
      p_orig    = ct[r, 4],
      se_alt    = NA_real_,
      stat_alt  = NA_real_,
      p_alt     = NA_real_
    )
  }

  bind_rows(
    fit_kw(lm(DVratio ~ l_gdp + regionalmember + l_chn, data = d15),
           "T1 M2 (2015): Baseline", "l_chn", "Dist. to China (t-1)"),
    fit_kw(lm(DVratio ~ l_gdp + regionalmember + l_chn + taiwanrel + l_polity, data = d15),
           "T1 M4 (2015): +Taiwan/Polity", "l_chn", "Dist. to China (t-1)"),
    fit_kw(lm(DVratio ~ l_gdp + regionalmember + l_chn + taiwanrel + l_polity + bri + l_imp + l_exp, data = d15),
           "T1 M7 (2015): Comprehensive", "l_chn", "Dist. to China (t-1)"),
    fit_kw(glm(Membership ~ l_gdp + asiapacific + l_polity + iomembership + l_chn + taiwanrel + bri,
               data = d15, family = binomial(link = "probit")),
           "T2 (2015): Membership Probit", "l_chn", "Dist. to China (t-1)"),
    fit_kw(lm(DVratio ~ l_gdp + regionalmember + l_chn + taiwanrel + l_polity + bri + l_imp + l_exp, data = d18),
           "App F3 M7 (2018): Comprehensive", "l_chn", "Dist. to China (t-1)"),
    fit_kw(lm(DVratio ~ l_gdp + regionalmember + l_usa + taiwanrel + l_polity, data = d18),
           "App F3 (2018): US Distance", "l_usa", "Dist. to USA (t-1)")
  )
}

res_p3 <- map_dfr(ordered_keys, run_kayawoo)
write_csv(res_p3, file.path(outdir, "replication_paper3_kayawoo2022.csv"))

cat("\n--- Paper 3 Headline Models (Distance to China / USA -> AIIB Voting Shares) ---\n")
res_p3 %>%
  filter(model %in% c("T1 M7 (2015): Comprehensive", "App F3 M7 (2018): Comprehensive", "App F3 (2018): US Distance")) %>%
  transmute(
    model, score_label, n_obs,
    est = round(estimate, 3),
    se = round(se_orig, 3), t = round(stat_orig, 3),
    p = signif(p_orig, 3), sig = sig_stars(p_orig)
  ) %>% print(n = 40, width = 140)

# Combined master CSV (keeps all estimated models)
all_res <- bind_rows(res_p1, res_p2, res_p3)
write_csv(all_res, file.path(outdir, "replication_all_models.csv"))

# ==============================================================================
# PLOTS: Coefficient & Inference Comparison Plots across All Three Papers
# ==============================================================================
# By default, show Re-estimated Voeten BSV (2017) (or Original Published if BSV
# is absent) + GP models excluding all_abs and all_abs + corr (set PLOT_ALL_MODELS=1 for all).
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
  "Voeten/Bailey (Apr 2020, published)",
  "idealstan: Observed only (MAR) (GP)",
  "idealstan: Strict same-day strategic (GP)",
  "idealstan: Strict same-day strategic + corr (GP)",
  "idealstan: Strategic (drop Art.19/instab.) + corr (GP)"
)
plot_res_all <- filter_plot_df(all_res)
present_labels <- unique(plot_res_all$score_label)
label_levels <- rev(c(intersect(preferred_order, present_labels),
                      setdiff(present_labels, preferred_order)))

make_color_group <- function(df) {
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

# Plot 1: Destradi & Vullers (2024) — 4 headline specs (using country-clustered 95% CI + iid inner bar)
p1_df <- res_p1 %>%
  filter(
    (model == "T1 A3: Main Controls FE" & term == "Populism (t-1)") |
    (model == "T1 A5: Ideology Int."    & term == "Populism x Left-Wing") |
    (model == "T1 A6: Democracy Int."   & term == "Populism x Democracy") |
    (model == "TA7: First-Diff FE"      & term == "Delta Populism")
  ) %>%
  mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>%
  make_color_group()

g1 <- ggplot(p1_df, aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_alt, xmax = estimate + 1.96 * se_alt),
                width = 0, linewidth = 0.55, alpha = 0.65, orientation = "y") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig),
                width = 0.22, linewidth = 1.15, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Paper 1: Destradi & Vullers (2024, RIO) — Populism & UNGA Ideal Points (DV)",
    subtitle = sprintf("Thick bars = 95%% CI using paper's conventional FE SEs; thin bars = country-clustered 95%% CIs (%s)", ref_scale_lbl),
    x = "Estimated Effect on UNGA Ideal Point (BSV SD Units)", y = NULL, colour = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

ggsave(file.path(outdir, "fig_rep1_destradi2024.png"), g1, width = 11.8, height = 6.2, dpi = 200)

# Plot 2: Von Borzyskowski & Vabulas (2019) — Table 1 Models 3 & 4
p2_df <- res_p2 %>% make_color_group()

g2 <- ggplot(p2_df, aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig),
                width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.5) +
  facet_wrap(~ model, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Paper 2: Von Borzyskowski & Vabulas (2019, RIO) — IGO Withdrawals (IV)",
    subtitle = "Log-odds effect of Preference Divergence from IGO Mean (t-1); 95% CIs clustered by IGO",
    x = "Log-Odds Coefficient (Pref. Divergence from IGO Avg)", y = NULL, colour = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

ggsave(file.path(outdir, "fig_rep2_vonborzyskowski2019.png"), g2, width = 11.5, height = 4.7, dpi = 200)

# Plot 3: Kaya & Woo (2022) — 2015 & 2018 AIIB Voting Shares + Membership Selection
p3_df <- res_p3 %>%
  filter(model %in% c("T1 M2 (2015): Baseline", "T1 M7 (2015): Comprehensive",
                      "App F3 M7 (2018): Comprehensive", "App F3 (2018): US Distance")) %>%
  mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>%
  make_color_group()

g3 <- ggplot(p3_df, aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig),
                width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.5) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Paper 3: Kaya & Woo (2022, RIO) — China & AIIB Voting Shares (IV)",
    subtitle = "OLS effect of UNGA Ideal Point Distance on AIIB Share Ratio (DVratio); HC1 robust 95% CIs",
    x = "OLS Coefficient (AIIB Representation Ratio Points per Voeten Distance Unit)", y = NULL, colour = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

ggsave(file.path(outdir, "fig_rep3_kayawoo2022.png"), g3, width = 11.8, height = 6.2, dpi = 200)

# Plot 4: Cross-paper t/z-statistic heatmap / comparison across key tests
key_tests <- bind_rows(
  res_p1 %>% filter(model == "T1 A3: Main Controls FE") %>% mutate(test = "P1: Populism -> IP\n(T1 A3, cl. SE)", stat = stat_alt),
  res_p1 %>% filter(term == "Populism x Left-Wing")     %>% mutate(test = "P1: Pop x Left\n(T1 A5, cl. SE)",   stat = stat_alt),
  res_p1 %>% filter(model == "TA7: First-Diff FE")      %>% mutate(test = "P1: dPop -> dIP\n(TA7, cl. SE)",    stat = stat_alt),
  res_p2 %>% filter(model == "T1 M3: Intl. Politics")   %>% mutate(test = "P2: IGO Div -> Exit\n(T1 M3)",      stat = stat_orig),
  res_p2 %>% filter(model == "T1 M4: Full Model")       %>% mutate(test = "P2: IGO Div -> Exit\n(T1 M4)",      stat = stat_orig),
  res_p3 %>% filter(model == "T1 M7 (2015): Comprehensive")    %>% mutate(test = "P3: ChnDist -> AIIB\n(2015 M7)", stat = stat_orig),
  res_p3 %>% filter(model == "App F3 M7 (2018): Comprehensive")%>% mutate(test = "P3: ChnDist -> AIIB\n(2018 M7)", stat = stat_orig),
  res_p3 %>% filter(model == "App F3 (2018): US Distance")     %>% mutate(test = "P3: USDist -> AIIB\n(2018 F3)",  stat = stat_orig)
) %>%
  filter_plot_df() %>%
  mutate(
    score_label = factor(score_label, levels = label_levels),
    abs_stat = abs(stat),
    sig_cat = case_when(
      abs_stat >= 2.576 ~ "p < 0.01",
      abs_stat >= 1.960 ~ "p < 0.05",
      abs_stat >= 1.645 ~ "p < 0.10",
      TRUE              ~ "n.s. (p >= 0.10)"
    ),
    sig_cat = factor(sig_cat, levels = c("p < 0.01", "p < 0.05", "p < 0.10", "n.s. (p >= 0.10)"))
  )

g4 <- ggplot(key_tests, aes(x = test, y = score_label, fill = sig_cat)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f", stat)), size = 3.2, fontface = "bold") +
  scale_fill_manual(values = c(
    "p < 0.01"         = "#2b6cb0",
    "p < 0.05"         = "#63b3ed",
    "p < 0.10"         = "#fbd38d",
    "n.s. (p >= 0.10)" = "#fed7d7"
  )) +
  labs(
    title = "Inference Stability Across Three Published RIO Papers & Missingness Specifications",
    subtitle = "Cell labels show t/z-statistics (sign + magnitude); shading reflects two-sided significance threshold",
    x = NULL, y = NULL, fill = "Significance"
  ) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1), legend.position = "bottom")

ggsave(file.path(outdir, "fig_rep_overview_tstats.png"), g4, width = 12.2, height = 5.1, dpi = 200)

cat(sprintf("\nAll replication tables and plots written to %s/\n", outdir))
