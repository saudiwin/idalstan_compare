#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 06_replicate_open_papers.R
#
# Re-estimates headline models from five openly accessible published / preprint
# papers citing Bailey, Strezhnev, & Voeten (2017) UNGA ideal points (all
# downloaded from Zenodo, PRIO JPR, and GitHub while Harvard Dataverse is in
# winter-break outage), substituting our item-pinned idealstan 1.1 UNGA ideal
# points across MAR and strategic/all-absence specifications (GP & RW):
#
#   Paper 4 (Main IV = spatial lag via 1 - |IP_i - IP_j|):
#     Van Coppenolle (2025, Climate Policy): "The Power of Peers: a spatial
#     analysis of nationally determined contributions"
#     -> Spatial SLX regression (Table 2 Col 3: Geopolitical Affinity peer lag)
#
#   Paper 5 (Control = IP_i - IP_US & leave-one-out regional average):
#     Dimant, Krieger, & Meierrieks (2024, The Economic Journal): "Paying Them
#     to Hate US: The Effect of US Military Aid on Anti-American Terrorism"
#     -> Table D3 (2SLS + idealpoint_distance) & Table C3 (2SLS + region_affin)
#
#   Paper 6 (Control = P5 UNGA ideal point SD, 1-month lag):
#     Smidt, Ruhe, & Otto (2024, Journal of Peace Research): "Many hurdles to
#     take: Explaining peacekeepers' ability to implement human rights activities"
#     -> Table 1 Model 1c (HR Mandate) & Table 2 Model 2c (PKO HR Ability)
#        exact Swamy-Arora RE-GLS with mission-clustered robust SEs
#
#   Paper 7 (Control = dyadic |IP_i - IP_j| & resolution co-sponsor IP SD):
#     Knapp (2025, Review of International Organizations): "Twin diplomacy:
#     Strategic co-author selection and resolution outcomes at the UNSC"
#     -> H2 Section 11: glmer adoption, unanimity, and veto models (+ ideal_p)
#     -> H1 Section 9:  glmer probit selection & glmer.nb count (+ ideal_p_diff)
#
#   Paper 8 (Main IV = dyadic |IP_o - IP_d|):
#     Lu et al. (2026, Research Square / geo-pta): "From Geopolitics to
#     Geoeconomics: Political Distance and the Institutional Design of Trade
#     Agreements"
#     -> Table 2: PTA formation (form_signed), breadth (d_breadth, deepen_breadth),
#        and depth (d_depth, deepen_depth) with origin-year & dest-year FE
#
# Usage:
#   Rscript unga_replication/06_replicate_open_papers.R [results_dir] [outdir]
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(MASS)
  library(haven)
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(countrycode)
  library(estimatr)
  library(lme4)
  library(sandwich)
  library(lmtest)
  library(ggplot2)
})
select <- dplyr::select
filter <- dplyr::filter

args <- commandArgs(trailingOnly = TRUE)
results_dir <- if (length(args) >= 1) args[1] else "unga_replication/results/pathfinder_pilot"
outdir      <- if (length(args) >= 2) args[2] else "unga_replication/plots/replications_open5"
data_rds    <- "data/unga/unga_merged_1946_2023.rds"
rep_base    <- "data/unga/replications"

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Load Voeten benchmarks + all idealstan summaries aligned to Voeten scale
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
voe_base <- bundle$voeten_scores %>%
  mutate(year = 1945L + session_num) %>%
  select(ccode, year, voeten_ip) %>%
  distinct(ccode, year, .keep_all = TRUE)

voe_mu <- mean(voe_base$voeten_ip, na.rm = TRUE)
voe_sd <- sd(voe_base$voeten_ip, na.rm = TRUE)

# Voeten 1946-2025 FP release (for papers spanning 2020-2023: Van Coppenolle, Lu)
voe_2025_raw <- read_csv(
  file.path(rep_base, "mehmetcik_2026/Idealpointestimates1946-2025.csv"),
  show_col_types = FALSE
) %>%
  transmute(
    ccode = as.integer(ccode),
    iso3  = as.character(iso3c),
    year  = as.integer(year),
    ip    = as.numeric(IdealPointFP)
  ) %>%
  filter(!is.na(ip)) %>%
  distinct(ccode, year, .keep_all = TRUE)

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

summary_files <- list.files(results_dir, pattern = "_summary[.]rds$",
                            full.names = TRUE, recursive = TRUE)
if (length(summary_files) == 0) stop("No *_summary.rds files found in ", results_dir)
fits <- map(summary_files, readRDS) %>%
  keep(~ !identical(.x$settings$spec, "all_abs"))

# Detect re-estimated BSV (2017) MCMC summary if present in results_dir
bsv_idx <- which(map_chr(fits, ~ .x$settings$time_proc) == "BSV2017_RW")
has_reest_bsv <- length(bsv_idx) >= 1L
bsv_key <- if (has_reest_bsv) fits[[bsv_idx[1]]]$run_tag else NULL
if (has_reest_bsv) {
  bsv_fit <- fits[[bsv_idx[1]]]
  ref_base <- bsv_fit$ideal_pts %>%
    mutate(year = 1945L + session_num) %>%
    select(ccode, year, ref_ip = ip_median) %>%
    distinct(ccode, year, .keep_all = TRUE)
  ref_mu <- mean(ref_base$ref_ip, na.rm = TRUE)
  ref_sd <- sd(ref_base$ref_ip, na.rm = TRUE)
  cat("Aligning all idealstan scores to RE-ESTIMATED Voeten BSV (2017) MCMC scale (1946-2023).\n")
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

score_series[["voeten_2020"]] <- list(
  key = "voeten_2020", label = "Voeten/Bailey (Apr 2020, 1946-2019)",
  category = "Benchmark", time_proc = "Voeten", spec = "voeten", discrim_corr = FALSE,
  panel_cc  = voe_base %>% rename(ip = voeten_ip),
  panel_iso = add_iso3(voe_base %>% rename(ip = voeten_ip))
)

score_series[["voeten_2025"]] <- list(
  key = "voeten_2025", label = "Voeten/Bailey (FP 2025, 1946-2025)",
  category = "Benchmark", time_proc = "Voeten", spec = "voeten", discrim_corr = FALSE,
  panel_cc  = voe_2025_raw %>% select(ccode, year, ip),
  panel_iso = voe_2025_raw %>% filter(!is.na(iso3)) %>% select(iso3, year, ip) %>% distinct(iso3, year, .keep_all = TRUE)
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
      category = "Benchmark", time_proc = s$time_proc,
      spec = "bsv2017", discrim_corr = FALSE,
      panel_cc  = ip_bsv,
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
    category = paste0(recode(s$time_proc, GP = "GP", random_walk = "RW"),
                      ifelse(s$spec == "mar", " (MAR)", " (Hurdle)")),
    time_proc = s$time_proc, spec = s$spec, discrim_corr = isTRUE(s$discrim_corr),
    panel_cc  = ip_std,
    panel_iso = add_iso3(ip_std)
  )
}

ordered_keys_all <- c(
  "original", "unga_full_bsv2017_mar_mcmc", "voeten_2020", "voeten_2025",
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
avail_keys <- c("original", names(score_series))
ordered_keys_all <- c(intersect(ordered_keys_all, avail_keys), setdiff(avail_keys, ordered_keys_all))
# For papers ending <= 2019, voeten_2020 is the primary recomputed benchmark;
# for papers spanning 2020-2023, voeten_2025 covers all years (skip voeten_2020 truncation).
keys_pre2020  <- setdiff(ordered_keys_all, "voeten_2025")
keys_post2020 <- setdiff(ordered_keys_all, "voeten_2020")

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

meta_for_key <- function(key) {
  if (key == "original") {
    list(label = "Original Published (Voeten/Bailey)", time_proc = "Original", spec = "original", discrim_corr = FALSE)
  } else {
    obj <- score_series[[key]]
    list(label = obj$label, time_proc = obj$time_proc, spec = obj$spec, discrim_corr = obj$discrim_corr)
  }
}

# Exact Swamy-Arora Random Effects GLS + Stata panel-clustered robust SEs
fit_xtreg_re_robust <- function(formula, data, id_var) {
  mf <- model.frame(formula, data = data, na.action = na.omit)
  y  <- model.response(mf)
  X  <- model.matrix(formula, mf)
  g  <- factor(data[[id_var]][as.numeric(rownames(mf))])
  N  <- length(y)
  K  <- ncol(X)
  n_g <- nlevels(g)
  Ti <- as.numeric(table(g))
  T_bar_h <- n_g / sum(1 / Ti)

  # Within (FE) estimator for sigma_e^2
  idx_list <- split(seq_len(N), g)
  y_w <- y; X_w <- X
  y_b <- numeric(n_g); X_b <- matrix(0, n_g, K)
  for (j in seq_len(n_g)) {
    ii <- idx_list[[j]]
    y_b[j]   <- mean(y[ii])
    X_b[j, ] <- colMeans(X[ii, , drop = FALSE])
    y_w[ii]  <- y[ii] - y_b[j]
    X_w[ii, ] <- sweep(X[ii, , drop = FALSE], 2, X_b[j, ], "-")
  }
  # Drop intercept for within regression
  Xw_no <- X_w[, -1, drop = FALSE]
  b_fe  <- qr.solve(Xw_no, y_w)
  e_w   <- y_w - as.numeric(Xw_no %*% b_fe)
  sig2_e <- sum(e_w^2) / (N - n_g - ncol(Xw_no))

  # Between regression for sigma_u^2 (Swamy-Arora)
  b_be   <- qr.solve(X_b, y_b)
  e_b    <- y_b - as.numeric(X_b %*% b_be)
  sig2_b <- sum(e_b^2) / max(1, n_g - K)
  sig2_u <- max(0, sig2_b - sig2_e / T_bar_h)

  # Quasi-demeaning (GLS)
  y_q <- numeric(N); X_q <- matrix(0, N, K)
  for (j in seq_len(n_g)) {
    ii <- idx_list[[j]]
    th <- 1 - sqrt(sig2_e / (sig2_e + Ti[j] * sig2_u))
    y_q[ii]   <- y[ii] - th * y_b[j]
    X_q[ii, ] <- sweep(X[ii, , drop = FALSE], 2, th * X_b[j, ], "-")
  }
  XtX_inv <- solve(crossprod(X_q))
  beta <- as.numeric(XtX_inv %*% crossprod(X_q, y_q))
  names(beta) <- colnames(X)
  u_q <- y_q - as.numeric(X_q %*% beta)

  # Panel-clustered robust variance (Stata xtreg ..., re robust)
  meat <- matrix(0, K, K)
  for (j in seq_len(n_g)) {
    ii <- idx_list[[j]]
    sj <- colSums(X_q[ii, , drop = FALSE] * u_q[ii])
    meat <- meat + tcrossprod(sj)
  }
  V_cl <- (n_g / (n_g - 1)) * (XtX_inv %*% meat %*% XtX_inv)
  se_cl <- sqrt(diag(V_cl))
  names(se_cl) <- colnames(X)
  z_val <- beta / se_cl
  p_val <- 2 * pnorm(-abs(z_val))

  # Conventional GLS SE
  sig2_gls <- sum(u_q^2) / (N - K)
  se_gls <- sqrt(diag(sig2_gls * XtX_inv))
  names(se_gls) <- colnames(X)

  list(beta = beta, se_cl = se_cl, z = z_val, p = p_val, se_gls = se_gls, n_obs = N, n_groups = n_g)
}

# ==============================================================================
# PAPER 4: Van Coppenolle (2025, Climate Policy) — Spatial NDC Peer Effects (IV)
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 4: Van Coppenolle (2025, Climate Policy) — Climate NDC Peer Pressure\n")
cat("==========================================================================\n")

vc_dir <- file.path(rep_base, "vancoppenolle_2025/Peer pressure and climate ambition/Peer pressure and climate ambition")
ndc_long <- readRDS(file.path(vc_dir, "Data/2024-06-17_NDC_long.rda"))
ndc_long$warming_real <- 5.1 - ndc_long$warming
ndc_wide <- pivot_wider(
  ndc_long,
  names_from = "NDC",
  values_from = c("year_lag", "date", "year", "Emissions_Change_2030", "warming", "warming_real",
                  "NaturalGasRents", "OilRents", "CoalRents", "GDPperCap", "GDPperCaplog",
                  "v2x_polyarchy", "Vulnerability")
)
vc_uc_orig <- readRDS(file.path(vc_dir, "Data/2024-06-11_UNGA_closeness.rda"))

build_vc_matrix <- function(panel_iso, ndc_w) {
  isos <- unique(ndc_w$iso_code)
  yl_map <- setNames(ndc_w$year_lag_updated.ndc, ndc_w$iso_code)
  n <- length(isos)
  W <- matrix(0, nrow = n, ncol = n, dimnames = list(isos, isos))
  for (i_iso in isos) {
    yl <- yl_map[[i_iso]]
    if (is.na(yl)) next
    sub <- panel_iso %>% filter(year == yl)
    ip_i <- sub$ip[sub$iso3 == i_iso]
    if (length(ip_i) != 1 || is.na(ip_i)) next
    ip_vec <- setNames(sub$ip, sub$iso3)
    d_ij <- abs(ip_i - ip_vec[isos])
    w_ij <- pmax(0, 1 - d_ij)
    w_ij[is.na(w_ij)] <- 0
    W[i_iso, ] <- w_ij
  }
  diag(W) <- 0
  # Keep only rows/cols with at least one valid score (matching original coverage)
  valid <- rowSums(W > 0) > 0
  W[valid, valid, drop = FALSE]
}

run_vancoppenolle <- function(key) {
  m <- meta_for_key(key)
  W_full <- if (key == "original") vc_uc_orig else build_vc_matrix(score_series[[key]]$panel_iso, ndc_wide)

  temp <- ndc_wide %>%
    select(iso_code, country, warming_initial.ndc, warming_updated.ndc,
           GDPperCaplog_updated.ndc, OilRents_updated.ndc, CoalRents_updated.ndc,
           NaturalGasRents_updated.ndc, v2x_polyarchy_updated.ndc, Vulnerability_updated.ndc) %>%
    na.omit() %>%
    filter(iso_code %in% rownames(W_full))

  W <- W_full[temp$iso_code, temp$iso_code, drop = FALSE]
  diag(W) <- 0
  n_nb <- rowSums(W > 0)
  temp$lag_initial_NDC <- ifelse(n_nb > 0, as.numeric(W %*% temp$warming_initial.ndc) / n_nb, 0)
  temp$lag_updated_NDC <- ifelse(n_nb > 0, as.numeric(W %*% temp$warming_updated.ndc) / n_nb, 0)

  # Main Table Col (3): With Initial NDC control
  fit_main <- lm(warming_updated.ndc ~ GDPperCaplog_updated.ndc + OilRents_updated.ndc +
                   CoalRents_updated.ndc + NaturalGasRents_updated.ndc + v2x_polyarchy_updated.ndc +
                   Vulnerability_updated.ndc + warming_initial.ndc + lag_initial_NDC, data = temp)
  # Sensitivity: Without Initial NDC control
  fit_noinit <- lm(warming_updated.ndc ~ GDPperCaplog_updated.ndc + OilRents_updated.ndc +
                     CoalRents_updated.ndc + NaturalGasRents_updated.ndc + v2x_polyarchy_updated.ndc +
                     Vulnerability_updated.ndc + lag_initial_NDC, data = temp)

  ext <- function(mod, mod_name) {
    ct <- summary(mod)$coefficients
    ct_hc <- coeftest(mod, vcov = vcovHC(mod, type = "HC1"))
    r <- "lag_initial_NDC"
    tibble(
      paper = "Van Coppenolle (2025, ClimPol)",
      model = mod_name,
      term  = "Geopolitical Peer Lag (NDC1)",
      score_key = key, score_label = m$label, time_proc = m$time_proc, spec = m$spec, discrim_corr = m$discrim_corr,
      n_obs = as.integer(nobs(mod)),
      estimate = ct[r, 1], se_orig = ct[r, 2], stat_orig = ct[r, 3], p_orig = ct[r, 4],
      se_alt = ct_hc[r, 2], stat_alt = ct_hc[r, 3], p_alt = ct_hc[r, 4]
    )
  }
  bind_rows(
    ext(fit_main,   "T2 C3: SLX Geopolitical Lag (+Init NDC)"),
    ext(fit_noinit, "Sens: SLX Geopolitical Lag (No Init NDC)")
  )
}

res_p4 <- map_dfr(keys_post2020, run_vancoppenolle)
write_csv(res_p4, file.path(outdir, "replication_paper4_vancoppenolle2025.csv"))
res_p4 %>% filter(model == "T2 C3: SLX Geopolitical Lag (+Init NDC)") %>%
  transmute(score_label, n_obs, est = round(estimate, 3), se = round(se_orig, 3), t = round(stat_orig, 3), p = signif(p_orig, 3), sig = sig_stars(p_orig)) %>%
  print(n = 20, width = 140)

# ==============================================================================
# PAPER 5: Dimant, Krieger, & Meierrieks (2024, EJ) — Military Aid & Terror
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 5: Dimant, Krieger, & Meierrieks (2024, Economic Journal) — 2SLS IV\n")
cat("==========================================================================\n")

dim_raw <- read_dta(file.path(rep_base, "dimant_2024/3-replication package/data/final dataset/master.dta")) %>%
  zap_labels() %>%
  mutate(
    aux0 = milaid_financing + milaid_education,
    aux1 = aux0 / 1e6,
    sp_pop_m = sp_pop_totl / 1e6
  ) %>%
  group_by(e_regionpol, year) %>%
  mutate(
    aux2 = sum(aux1, na.rm = TRUE),
    milaid_iv1 = aux2 - aux1
  ) %>%
  ungroup() %>%
  mutate(
    ihs_milaid      = asinh(aux1),
    ihs_milaid_iv1  = asinh(milaid_iv1),
    ihs_sp_pop_tot  = asinh(sp_pop_m),
    ihs_sh_dyn_mort = asinh(sh_dyn_mort)
  )

dim_base_vars <- c("USattacks_location_binary", "ihs_milaid", "ihs_milaid_iv1",
                   "conflict", "ihs_sh_dyn_mort", "v2x_regime", "ihs_sp_pop_tot",
                   "KOFGI", "id", "year")
dim_sample <- dim_raw %>% filter(if_all(all_of(dim_base_vars), ~ !is.na(.x)))

run_dimant <- function(key) {
  m <- meta_for_key(key)
  if (key == "original") {
    d <- dim_sample %>% mutate(ip_dist_use = idealpoint_distance)
  } else {
    p_iso <- score_series[[key]]$panel_iso
    us_ip <- score_series[[key]]$panel_cc %>% filter(ccode == 2) %>% select(year, us_ip = ip) %>% distinct(year, .keep_all = TRUE)
    d <- dim_sample %>%
      left_join(p_iso, by = c("ccode" = "iso3", "year" = "year")) %>%
      left_join(us_ip, by = "year") %>%
      mutate(ip_dist_use = ip - us_ip)
  }

  d <- d %>%
    group_by(e_regionpol, year) %>%
    mutate(
      sum_aff = sum(ip_dist_use, na.rm = TRUE),
      cnt_aff = sum(!is.na(ccode)),
      reg_aff_use = (sum_aff - ip_dist_use) / (cnt_aff - 1)
    ) %>%
    ungroup()

  m_d3 <- iv_robust(
    USattacks_location_binary ~ ihs_milaid + conflict + ihs_sh_dyn_mort + v2x_regime + ihs_sp_pop_tot + KOFGI + ip_dist_use |
      ihs_milaid_iv1 + conflict + ihs_sh_dyn_mort + v2x_regime + ihs_sp_pop_tot + KOFGI + ip_dist_use,
    fixed_effects = ~ id + year, clusters = id, se_type = "stata",
    data = d %>% filter(!is.na(ip_dist_use))
  )
  m_c3 <- iv_robust(
    USattacks_location_binary ~ ihs_milaid + conflict + ihs_sh_dyn_mort + v2x_regime + ihs_sp_pop_tot + KOFGI + reg_aff_use |
      ihs_milaid_iv1 + conflict + ihs_sh_dyn_mort + v2x_regime + ihs_sp_pop_tot + KOFGI + reg_aff_use,
    fixed_effects = ~ id + year, clusters = id, se_type = "stata",
    data = d %>% filter(!is.na(reg_aff_use))
  )

  ext <- function(mod, mod_name, var_name, term_lbl) {
    ct <- summary(mod)$coefficients
    tibble(
      paper = "Dimant et al. (2024, EJ)",
      model = mod_name, term = term_lbl,
      score_key = key, score_label = m$label, time_proc = m$time_proc, spec = m$spec, discrim_corr = m$discrim_corr,
      n_obs = as.integer(mod$nobs),
      estimate = ct[var_name, 1], se_orig = ct[var_name, 2], stat_orig = ct[var_name, 3], p_orig = ct[var_name, 4],
      se_alt = ct[var_name, 2], stat_alt = ct[var_name, 3], p_alt = ct[var_name, 4]
    )
  }

  bind_rows(
    ext(m_d3, "TD3: 2SLS (+UNGA Affinity)", "ihs_milaid",  "US Military Aid (2SLS)"),
    ext(m_d3, "TD3: 2SLS (+UNGA Affinity)", "ip_dist_use", "UNGA Affinity to US (Control)"),
    ext(m_c3, "TC3: 2SLS (+Regional Aff.)", "ihs_milaid",  "US Military Aid (2SLS)"),
    ext(m_c3, "TC3: 2SLS (+Regional Aff.)", "reg_aff_use", "Regional UNGA Affinity (Control)")
  )
}

res_p5 <- map_dfr(keys_pre2020, run_dimant)
write_csv(res_p5, file.path(outdir, "replication_paper5_dimant2024.csv"))
res_p5 %>% filter(model == "TD3: 2SLS (+UNGA Affinity)") %>%
  transmute(term, score_label, n_obs, est = round(estimate, 4), se = round(se_orig, 4), t = round(stat_orig, 3), p = signif(p_orig, 3), sig = sig_stars(p_orig)) %>%
  print(n = 30, width = 140)

# ==============================================================================
# PAPER 6: Smidt, Ruhe, & Otto (2024, JPR) — Peacekeeping HR Activities
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 6: Smidt, Ruhe, & Otto (2024, JPR) — Peacekeeping HR & P5 UNGA SD\n")
cat("==========================================================================\n")

sm_raw <- read_dta(file.path(rep_base, "smidt_2024/ReplicationData_SmidtRuheOtto_JPR/ReplicationData_SmidtRuheOtto_JPR/_AnalyzeData/data_final_month.dta")) %>%
  zap_labels() %>%
  filter(
    !(Year > 2016),
    !(NamePKO == "UNAVEM" & (Year > 1997 | (Year == 1997 & Month > 6))),
    !(NamePKO == "UNAMSIL" & (Year < 1999 | (Year == 1999 & Month < 10)))
  ) %>%
  mutate(monthdate_num = as.integer(Year) * 12L + as.integer(Month))

run_smidt <- function(key) {
  m <- meta_for_key(key)
  if (key == "original") {
    d <- sm_raw %>% mutate(p5_var_use = IdealPointsP5_Variability)
  } else {
    p5_sd <- score_series[[key]]$panel_cc %>%
      filter(ccode %in% c(2L, 200L, 220L, 365L, 710L)) %>%
      group_by(year) %>%
      summarise(p5_var_use = sd(ip, na.rm = TRUE), .groups = "drop")
    d <- sm_raw %>%
      left_join(p5_sd, by = c("Year" = "year"))
  }

  d <- d %>%
    arrange(n_NamePKO, monthdate_num) %>%
    group_by(n_NamePKO) %>%
    mutate(
      gap = monthdate_num - lag(monthdate_num),
      L1_p5_var   = ifelse(gap == 1, lag(p5_var_use), NA_real_),
      L1_brahimi  = ifelse(gap == 1, lag(brahimi), NA_real_),
      L1_theta    = ifelse(gap == 1, lag(theta_mean), NA_real_),
      L1_gdpcap   = ifelse(gap == 1, lag(ln_wdi_gdpcapcon2010), NA_real_)
    ) %>%
    ungroup()

  req <- c("hr_score", "HRsum_noEncourage", "ally_sec_p5", "ln_trade_p5", "conflict",
           "L1_p5_var", "L1_brahimi", "L1_theta", "L1_gdpcap", "n_NamePKO")
  ds <- d %>% filter(if_all(all_of(req), ~ !is.na(.x)))

  f1 <- fit_xtreg_re_robust(
    HRsum_noEncourage ~ ally_sec_p5 + ln_trade_p5 + conflict + L1_p5_var + L1_brahimi + L1_theta + L1_gdpcap,
    data = ds, id_var = "n_NamePKO"
  )
  f2 <- fit_xtreg_re_robust(
    hr_score ~ HRsum_noEncourage + conflict + ally_sec_p5 + ln_trade_p5 + L1_p5_var + L1_brahimi + L1_theta + L1_gdpcap,
    data = ds, id_var = "n_NamePKO"
  )

  ext <- function(fit, mod_name, var_name, term_lbl) {
    tibble(
      paper = "Smidt et al. (2024, JPR)",
      model = mod_name, term = term_lbl,
      score_key = key, score_label = m$label, time_proc = m$time_proc, spec = m$spec, discrim_corr = m$discrim_corr,
      n_obs = as.integer(fit$n_obs),
      estimate = fit$beta[var_name], se_orig = fit$se_cl[var_name], stat_orig = fit$z[var_name], p_orig = fit$p[var_name],
      se_alt = fit$se_gls[var_name], stat_alt = fit$beta[var_name] / fit$se_gls[var_name],
      p_alt = 2 * pnorm(-abs(fit$beta[var_name] / fit$se_gls[var_name]))
    )
  }

  bind_rows(
    ext(f1, "T1 M1c: HR Mandate (RE)", "L1_p5_var",   "P5 UNGA SD (t-1)"),
    ext(f1, "T1 M1c: HR Mandate (RE)", "ally_sec_p5", "P5 Alliance/DCA (Main IV)"),
    ext(f2, "T2 M2c: HR Ability (RE)", "L1_p5_var",   "P5 UNGA SD (t-1)"),
    ext(f2, "T2 M2c: HR Ability (RE)", "HRsum_noEncourage", "HR Mandate Scope (Main IV)")
  )
}

res_p6 <- map_dfr(keys_pre2020, run_smidt)
write_csv(res_p6, file.path(outdir, "replication_paper6_smidt2024.csv"))
res_p6 %>% filter(term == "P5 UNGA SD (t-1)") %>%
  transmute(model, score_label, n_obs, est = round(estimate, 3), se = round(se_orig, 3), z = round(stat_orig, 3), p = signif(p_orig, 3), sig = sig_stars(p_orig)) %>%
  print(n = 30, width = 140)

# ==============================================================================
# PAPER 7: Knapp (2025, RIO) — Twin Diplomacy at the UNSC (H2 + H1)
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 7: Knapp (2025, RIO) — UNSC Co-Authorship (H1) & Outcomes (H2)\n")
cat("==========================================================================\n")

# --- H2 (Section 11): Resolution adoption, unanimity, and veto ---
kn_h2_raw <- read_excel(file.path(rep_base, "knapp_2025/Data_H2.xlsx")) %>%
  na.omit() %>%
  mutate(
    log_GDP = log(GDP + 1),
    topic_group = recode(
      as.character(topic),
      "MKD" = "YUG", "BIH-HRV" = "YUG", "XKX" = "YUG",
      "BIH-HRV-YUG" = "YUG", "MNE-XKX" = "YUG",
      "BIH-YUG" = "YUG", "BIH-HRV-MKD" = "YUG",
      "IRQ-KWT" = "IRQ", "ERI-SDN" = "SDN",
      "SDN-SSD" = "SSD", "ERI-SOM" = "SOM",
      "ISR-LBN" = "ISR"
    )
  ) %>%
  mutate(across(c(topic_group, BRICS, P3_P2, force, atrocity, sham), as.factor))

kn_samp <- read_excel(file.path(rep_base, "knapp_2025/Sample.xlsx")) %>%
  select(doc_n, sponsor) %>%
  distinct(doc_n, .keep_all = TRUE)
kn_h2_raw <- kn_h2_raw %>% left_join(kn_samp, by = "doc_n")

# Compute sponsor SD for a given panel_iso and rescale to match Voeten_2020's ratio to Knapp's H2 ideal_p
compute_h2_sponsor_sd <- function(df, panel_iso) {
  out <- rep(NA_real_, nrow(df))
  for (i in seq_len(nrow(df))) {
    sp <- df$sponsor[i]
    yr <- df$year[i]
    if (is.na(sp) || is.na(yr)) next
    nms <- trimws(unlist(strsplit(sp, ";")))
    isos <- countrycode(nms, "country.name", "iso3c", warn = FALSE)
    sub <- panel_iso %>% filter(year == yr, iso3 %in% na.omit(isos))
    if (nrow(sub) >= 2) out[i] <- sd(sub$ip)
  }
  out
}
knapp_ref_key <- if (has_reest_bsv) bsv_key else "voeten_2020"
h2_voe_sd <- compute_h2_sponsor_sd(kn_h2_raw, score_series[[knapp_ref_key]]$panel_iso)
h2_scale_factor <- sd(kn_h2_raw$ideal_p, na.rm = TRUE) / sd(h2_voe_sd, na.rm = TRUE)

# --- H1 (Section 9): Dyadic UNSC co-authorship probit selection ---
kn_h1_raw <- read_excel(file.path(rep_base, "knapp_2025/Data_H1.xlsx")) %>%
  mutate(
    year = as.integer(year),
    P5 = relevel(as.factor(P5), ref = "None"),
    reg_cat = relevel(as.factor(reg_cat), ref = "Cross-region"),
    colony = relevel(as.factor(colony), ref = "No"),
    UNSC = relevel(as.factor(UNSC), ref = "None"),
    polity_diff = polity_diff / 2,
    polity_mean = (polity_mean + 10) / 2,
    log_GDPc_diff = log(GDPc_diff + 1),
    log_GDPc_mean = log(GDPc_mean + 1),
    log_trade = log(trade + 1),
    time = year - 1990
  ) %>%
  select(pair, coll_count, coll_bin, hhi_topic, topic_persist, polity_diff, log_GDPc_diff, reg_bin,
         group_bin, polity_mean, log_GDPc_mean, P5, UNSC, time, year, reg_cat, AOSIS, ASEAN, AU,
         CELAC, EU, G77, LAS, LDC, LLDC, NAM, OIC, log_trade, conting, language, colony, alliance, same_coun, ideal_p_diff) %>%
  na.omit() %>%
  separate(pair, into = c("iso1", "iso2"), sep = "_", remove = FALSE)

# Scale factor aligning benchmark dyadic abs_diff to Knapp's published H1 ideal_p_diff SD
h1_voe_tmp <- kn_h1_raw %>%
  left_join(score_series[[knapp_ref_key]]$panel_iso %>% rename(ip1 = ip), by = c("iso1" = "iso3", "year" = "year")) %>%
  left_join(score_series[[knapp_ref_key]]$panel_iso %>% rename(ip2 = ip), by = c("iso2" = "iso3", "year" = "year")) %>%
  mutate(d_voe = abs(ip1 - ip2))
h1_scale_factor <- sd(h1_voe_tmp$ideal_p_diff, na.rm = TRUE) / sd(h1_voe_tmp$d_voe, na.rm = TRUE)

run_knapp <- function(key) {
  m <- meta_for_key(key)
  # H2 models
  if (key == "original") {
    d2 <- kn_h2_raw %>% mutate(ideal_p_use = ideal_p)
  } else {
    d2 <- kn_h2_raw %>% mutate(ideal_p_use = compute_h2_sponsor_sd(kn_h2_raw, score_series[[key]]$panel_iso) * h2_scale_factor) %>%
      filter(!is.na(ideal_p_use))
  }

  ctrl2 <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
  m_adopt  <- suppressWarnings(glmer(adopt  ~ polity + log_GDP + reg_div + group_div + n_sponsor + BRICS + P3_P2 + force + atrocity + sham + ideal_p_use + (1 | topic_group) + (1 | year), data = d2, family = binomial, control = ctrl2))
  m_unanim <- suppressWarnings(glmer(unanim ~ polity + log_GDP + reg_div + group_div + n_sponsor + BRICS + P3_P2 + force + atrocity + sham + ideal_p_use + (1 | topic_group) + (1 | year), data = d2, family = binomial, control = ctrl2))
  m_veto   <- suppressWarnings(glmer(veto   ~ polity + log_GDP + reg_div + group_div + n_sponsor + BRICS + P3_P2 + force + atrocity + sham + ideal_p_use + (1 | topic_group) + (1 | year), data = d2, family = binomial, control = ctrl2))

  # H1 selection probit (fast nAGQ=0 or default Laplace; use nAGQ=0 for reliable fast convergence across 11 fits)
  if (key == "original") {
    d1 <- kn_h1_raw %>% mutate(ideal_diff_use = ideal_p_diff)
  } else {
    p_iso <- score_series[[key]]$panel_iso
    d1 <- kn_h1_raw %>%
      left_join(p_iso %>% rename(ip1 = ip), by = c("iso1" = "iso3", "year" = "year")) %>%
      left_join(p_iso %>% rename(ip2 = ip), by = c("iso2" = "iso3", "year" = "year")) %>%
      mutate(ideal_diff_use = abs(ip1 - ip2) * h1_scale_factor) %>%
      filter(!is.na(ideal_diff_use))
  }
  ctrl1 <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  m_sel1 <- suppressWarnings(glmer(
    coll_bin ~ polity_diff + log_GDPc_diff + reg_bin + group_bin +
      polity_mean + log_GDPc_mean + P5 + UNSC + log_trade + conting + language + colony +
      alliance + same_coun + ideal_diff_use + (1 | pair) + (1 | year),
    family = binomial(link = "probit"), data = d1, control = ctrl1, nAGQ = 0
  ))
  d1$pred_sel1 <- predict(m_sel1, type = "link", re.form = NULL)
  d1$IMR1 <- dnorm(d1$pred_sel1) / pmax(1e-12, pnorm(d1$pred_sel1))
  m_cnt1 <- suppressWarnings(glmer.nb(
    coll_count ~ polity_diff + log_GDPc_diff + reg_bin + group_bin +
      polity_mean + log_GDPc_mean + P5 + UNSC + log_trade + conting + language + colony +
      alliance + same_coun + ideal_diff_use + IMR1 + (1 | pair) + (1 | year),
    data = d1, control = ctrl1, nAGQ = 0
  ))

  ext <- function(mod, mod_name, var_name, term_lbl) {
    ct <- summary(mod)$coefficients
    tibble(
      paper = "Knapp (2025, RIO)",
      model = mod_name, term = term_lbl,
      score_key = key, score_label = m$label, time_proc = m$time_proc, spec = m$spec, discrim_corr = m$discrim_corr,
      n_obs = as.integer(nobs(mod)),
      estimate = ct[var_name, 1], se_orig = ct[var_name, 2], stat_orig = ct[var_name, 3], p_orig = ct[var_name, 4],
      se_alt = ct[var_name, 2], stat_alt = ct[var_name, 3], p_alt = ct[var_name, 4]
    )
  }

  bind_rows(
    ext(m_sel1,   "H1 M1 Selection (Probit)", "ideal_diff_use", "Dyadic IP Diff (Control)"),
    ext(m_cnt1,   "H1 M1 Count (NegBin)",     "ideal_diff_use", "Dyadic IP Diff (Control)"),
    ext(m_adopt,  "H2 Adoption (Logit)",      "ideal_p_use",    "Sponsor IP SD (Control)"),
    ext(m_unanim, "H2 Unanimity (Logit)",     "ideal_p_use",    "Sponsor IP SD (Control)"),
    ext(m_veto,   "H2 Veto (Logit)",          "ideal_p_use",    "Sponsor IP SD (Control)")
  )
}

res_p7 <- map_dfr(keys_pre2020, run_knapp)
write_csv(res_p7, file.path(outdir, "replication_paper7_knapp2025.csv"))
res_p7 %>% filter(model %in% c("H1 M1 Selection (Probit)", "H1 M1 Count (NegBin)", "H2 Unanimity (Logit)")) %>%
  transmute(model, score_label, n_obs, est = round(estimate, 3), se = round(se_orig, 3), z = round(stat_orig, 3), p = signif(p_orig, 3), sig = sig_stars(p_orig)) %>%
  print(n = 35, width = 140)

# ==============================================================================
# PAPER 8: Lu et al. (2026, Research Square / geo-pta) — PTA Formation & Depth
# ==============================================================================
cat("\n==========================================================================\n")
cat("PAPER 8: Lu et al. (2026, geo-pta) — Ideal Point Distance & PTAs (Main IV)\n")
cat("==========================================================================\n")

lu_raw <- read_dta(file.path(rep_base, "lu_2026/lu_2026/geo-pta-main/reg3.0.dta")) %>%
  zap_labels()

run_lu <- function(key) {
  m <- meta_for_key(key)
  if (key == "original") {
    d <- lu_raw %>% mutate(ipd_use = ipd)
  } else {
    p_iso <- score_series[[key]]$panel_iso
    d <- lu_raw %>%
      left_join(p_iso %>% rename(ip_o = ip), by = c("iso_o" = "iso3", "year" = "year")) %>%
      left_join(p_iso %>% rename(ip_d = ip), by = c("iso_d" = "iso3", "year" = "year")) %>%
      mutate(ipd_use = abs(ip_o - ip_d))
  }

  fit_t2 <- function(df_sub, y_var, g1, g2, mod_name) {
    fml <- as.formula(paste0(y_var, " ~ ipd_use + ", g1, " + ", g2, " + ln_DIST + comlang_off + contig + col_dep_ever"))
    req <- c(y_var, "ipd_use", g1, g2, "ln_DIST", "comlang_off", "contig", "col_dep_ever", "oyr", "dyr", "pairid")
    ds <- df_sub %>% filter(if_all(all_of(req), ~ !is.na(.x)))
    mod <- lm_robust(fml, fixed_effects = ~ oyr + dyr, clusters = pairid, se_type = "stata", data = ds)
    ct <- summary(mod)$coefficients
    tibble(
      paper = "Lu et al. (2026, geo-pta)",
      model = mod_name, term = "Dyadic IP Distance (Main IV)",
      score_key = key, score_label = m$label, time_proc = m$time_proc, spec = m$spec, discrim_corr = m$discrim_corr,
      n_obs = as.integer(mod$nobs),
      estimate = ct["ipd_use", 1], se_orig = ct["ipd_use", 2], stat_orig = ct["ipd_use", 3], p_orig = ct["ipd_use", 4],
      se_alt = ct["ipd_use", 2], stat_alt = ct["ipd_use", 3], p_alt = ct["ipd_use", 4]
    )
  }

  d_form <- d %>% filter(signed == 0)
  bind_rows(
    fit_t2(d_form, "form_signed",    "nr_gain_b_od", "nr_gain_b_do", "T2 C1: PTA Formation (Breadth)"),
    fit_t2(d_form, "form_signed",    "nr_gain_d_od", "nr_gain_d_do", "T2 C2: PTA Formation (Depth)"),
    fit_t2(d,      "d_breadth",      "nr_gain_b_od", "nr_gain_b_do", "T2 C3: Breadth Change (d_breadth)"),
    fit_t2(d,      "deepen_breadth", "nr_gain_b_od", "nr_gain_b_do", "T2 C4: Broaden Prob (deepen_breadth)"),
    fit_t2(d,      "d_depth",        "nr_gain_d_od", "nr_gain_d_do", "T2 C5: Depth Change (d_depth)"),
    fit_t2(d,      "deepen_depth",   "nr_gain_d_od", "nr_gain_d_do", "T2 C6: Deepen Prob (deepen_depth)")
  )
}

res_p8 <- map_dfr(keys_post2020, run_lu)
write_csv(res_p8, file.path(outdir, "replication_paper8_lu2026.csv"))
res_p8 %>% filter(model %in% c("T2 C1: PTA Formation (Breadth)", "T2 C3: Breadth Change (d_breadth)", "T2 C5: Depth Change (d_depth)")) %>%
  transmute(model, score_label, n_obs, est = round(estimate, 4), se = round(se_orig, 4), t = round(stat_orig, 3), p = signif(p_orig, 3), sig = sig_stars(p_orig)) %>%
  print(n = 35, width = 140)

# Combined master CSV across all 5 open papers (keeps all estimated models)
all_res <- bind_rows(res_p4, res_p5, res_p6, res_p7, res_p8)
write_csv(all_res, file.path(outdir, "replication_open5_all_models.csv"))

# ==============================================================================
# PLOTS: Per-paper Coefficient Comparisons + Cross-paper t/z-stat Heatmap
# ==============================================================================
# By default, show Original Published + Re-estimated Voeten BSV (2017) + GP models
# excluding all_abs and all_abs + corr (set PLOT_ALL_MODELS=1 to plot every model).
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
  "Voeten/Bailey (Apr 2020, 1946-2019)",
  "Voeten/Bailey (FP 2025, 1946-2025)",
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

# Plot 4: Van Coppenolle (2025)
g4 <- res_p4 %>% make_color_group() %>%
  ggplot(aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ model, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Paper 4: Van Coppenolle (2025, Climate Policy) — Geopolitical Peer Effects on NDC Ambition (IV)",
       subtitle = "Spatial SLX lag built from 1 - |IP_i - IP_j|; 95% conventional CIs",
       x = "Coefficient on Geopolitical-Affinity Peer Lag (Initial NDC)", y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_rep4_vancoppenolle2025.png"), g4, width = 11.8, height = 4.7, dpi = 200)

# Plot 5: Dimant et al. (2024)
g5 <- res_p5 %>% mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>% make_color_group() %>%
  ggplot(aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Paper 5: Dimant, Krieger, & Meierrieks (2024, Economic Journal) — US Military Aid & Terrorism (Control)",
       subtitle = "2SLS with Country & Year FE, country-clustered 95% CIs",
       x = "2SLS Coefficient", y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_rep5_dimant2024.png"), g5, width = 11.8, height = 6.2, dpi = 200)

# Plot 6: Smidt et al. (2024)
g6 <- res_p6 %>% mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>% make_color_group() %>%
  ggplot(aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Paper 6: Smidt, Ruhe, & Otto (2024, JPR) — Peacekeeping HR Mandates & Ability (Control)",
       subtitle = "Swamy-Arora RE-GLS with mission-clustered robust 95% CIs (N = 1,223 mission-months)",
       x = "RE-GLS Coefficient", y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_rep6_smidt2024.png"), g6, width = 11.8, height = 6.2, dpi = 200)

# Plot 7: Knapp (2025)
g7 <- res_p7 %>% mutate(panel_lbl = paste0(model, "\n[", term, "]")) %>% make_color_group() %>%
  ggplot(aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ panel_lbl, scales = "free_x", ncol = 3) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Paper 7: Knapp (2025, RIO) — Twin Diplomacy at the UNSC (H1 & H2 Control)",
       subtitle = "Mixed-effects probit/NegBin (H1) & logit (H2), 95% CIs (recomputed scores matched to Knapp scale)",
       x = "Coefficient on UNGA Ideal Point Control", y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_rep7_knapp2025.png"), g7, width = 13.2, height = 6.4, dpi = 200)

# Plot 8: Lu et al. (2026)
g8 <- res_p8 %>% filter(model %in% c("T2 C1: PTA Formation (Breadth)", "T2 C3: Breadth Change (d_breadth)",
                                     "T2 C5: Depth Change (d_depth)", "T2 C6: Deepen Prob (deepen_depth)")) %>%
  make_color_group() %>%
  ggplot(aes(x = estimate, y = score_label, colour = grp)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate - 1.96 * se_orig, xmax = estimate + 1.96 * se_orig), width = 0.22, linewidth = 0.9, orientation = "y") +
  geom_point(size = 2.4) +
  facet_wrap(~ model, scales = "free_x", ncol = 2) +
  scale_colour_manual(values = pal) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Paper 8: Lu et al. (2026, geo-pta) — Geopolitical Distance & PTA Design (Main IV)",
       subtitle = "Origin-year & destination-year FE, pair-clustered 95% CIs",
       x = "Coefficient on Dyadic UNGA Ideal Point Distance (|IP_o - IP_d|)", y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(outdir, "fig_rep8_lu2026.png"), g8, width = 11.8, height = 6.2, dpi = 200)

# Cross-paper t/z-statistic stability heatmap
key_tests <- bind_rows(
  res_p4 %>% filter(model == "T2 C3: SLX Geopolitical Lag (+Init NDC)") %>% mutate(test = "P4: Geo Peer Lag\n(ClimPol T2C3)"),
  res_p5 %>% filter(model == "TD3: 2SLS (+UNGA Affinity)", term == "US Military Aid (2SLS)") %>% mutate(test = "P5: MilAid -> Terror\n(EJ TD3, w/ UNGA)"),
  res_p5 %>% filter(model == "TD3: 2SLS (+UNGA Affinity)", term == "UNGA Affinity to US (Control)") %>% mutate(test = "P5: UNGA Aff -> Terror\n(EJ TD3 ctrl)"),
  res_p6 %>% filter(model == "T1 M1c: HR Mandate (RE)", term == "P5 UNGA SD (t-1)") %>% mutate(test = "P6: P5 SD -> Mandate\n(JPR T1M1c)"),
  res_p6 %>% filter(model == "T2 M2c: HR Ability (RE)", term == "P5 UNGA SD (t-1)") %>% mutate(test = "P6: P5 SD -> Ability\n(JPR T2M2c)"),
  res_p7 %>% filter(model == "H1 M1 Selection (Probit)") %>% mutate(test = "P7: IP Diff -> Co-auth\n(RIO H1 Sel)"),
  res_p7 %>% filter(model == "H1 M1 Count (NegBin)") %>% mutate(test = "P7: IP Diff -> Count\n(RIO H1 NB)"),
  res_p7 %>% filter(model == "H2 Unanimity (Logit)") %>% mutate(test = "P7: Sp. SD -> Unanim\n(RIO H2)"),
  res_p8 %>% filter(model == "T2 C1: PTA Formation (Breadth)") %>% mutate(test = "P8: IPD -> PTA Form\n(geo-pta C1)"),
  res_p8 %>% filter(model == "T2 C5: Depth Change (d_depth)") %>% mutate(test = "P8: IPD -> PTA Depth\n(geo-pta C5)")
) %>%
  filter_plot_df() %>%
  mutate(
    score_label_plot = ifelse(spec == "voeten", "Voeten/Bailey (recomputed benchmark)", score_label),
    abs_stat = abs(stat_orig),
    sig_cat = case_when(
      abs_stat >= 2.576 ~ "p < 0.01",
      abs_stat >= 1.960 ~ "p < 0.05",
      abs_stat >= 1.645 ~ "p < 0.10",
      TRUE              ~ "n.s. (p >= 0.10)"
    ),
    sig_cat = factor(sig_cat, levels = c("p < 0.01", "p < 0.05", "p < 0.10", "n.s. (p >= 0.10)"))
  )

plot_lvls <- rev(unique(c(
  intersect(c("Original Published (Voeten/Bailey)",
              "Voeten/Bailey (recomputed benchmark)",
              preferred_order),
            unique(key_tests$score_label_plot)),
  unique(key_tests$score_label_plot)
)))
key_tests$score_label_plot <- factor(key_tests$score_label_plot, levels = plot_lvls)

g_ov <- ggplot(key_tests, aes(x = test, y = score_label_plot, fill = sig_cat)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f", stat_orig)), size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c(
    "p < 0.01"         = "#2b6cb0",
    "p < 0.05"         = "#63b3ed",
    "p < 0.10"         = "#fbd38d",
    "n.s. (p >= 0.10)" = "#fed7d7"
  )) +
  labs(
    title = "Inference Stability Across Five Open-Archive Papers & idealstan Missingness Specifications",
    subtitle = "Cell labels show t/z-statistics (sign + magnitude); shading reflects two-sided significance threshold",
    x = NULL, y = NULL, fill = "Significance"
  ) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 22, hjust = 1), legend.position = "bottom")

ggsave(file.path(outdir, "fig_rep_open5_overview_tstats.png"), g_ov, width = 13.8, height = 5.3, dpi = 200)
cat(sprintf("\nAll 5 open-archive replication tables and plots written to %s/\n", outdir))
