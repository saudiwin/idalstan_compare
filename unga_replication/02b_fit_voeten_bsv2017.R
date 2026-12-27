#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 02b_fit_voeten_bsv2017.R
#
# Fits the exact Bailey, Strezhnev, & Voeten (2017, JCR) dynamic ordinal probit
# IRT model (Johnson & Albert 1999 Gibbs/MH sampler, Smooth = 0.5) on the EXACT
# same 783,545 MAR UNGA votes used by idealstan GP (MAR) and RW (MAR) in
# 02_fit_unga_model.R, saving full thinned multi-chain posterior draws of
# (Theta, Beta, Gamma1, Gamma2) so exact Bayesian PSIS-LOO (LOO-IC) and WAIC
# can be computed identically across all three MAR models.
#
# Configuration via env vars (or CLI KEY=VALUE):
#   DATA_RDS    ("data/unga/unga_merged_1946_2023.rds")
#   ERA         ("full" | "modern")
#   NCHAINS     (4)
#   BURN        (20000; 5x longer burn-in for tight multi-chain Rhat)
#   NSAMP       (80000; 4x longer sampling for high bulk/tail ESS)
#   THIN        (80 -> 1,000 draws/chain x 4 chains = 4,000 total draws)
#   SMOOTH      (0.5; BSV 2017 main specification)
#   SIGMA_MH    (0.30; tuned cutpoint MH proposal SD -> ~43% accept, exact same target posterior)
#   NCORES      (4)
#   SEED        (202617)
#   OUTDIR      ("results/voeten_bsv")
#   RUN_TAG     ("unga_full_bsv2017_mar_mcmc")
# ------------------------------------------------------------------------------

r_libs_user <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(r_libs_user) && dir.exists(r_libs_user)) {
  .libPaths(unique(c(r_libs_user, .libPaths())))
}

suppressPackageStartupMessages({
  library(Rcpp)
  library(parallel)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(posterior)
})

# Parse KEY=VALUE CLI overrides or env vars
cli_args <- commandArgs(trailingOnly = TRUE)
cli_map <- list()
for (a in cli_args) {
  if (grepl("=", a, fixed = TRUE)) {
    kv <- strsplit(a, "=", fixed = TRUE)[[1]]
    cli_map[[kv[1]]] <- paste(kv[-1], collapse = "=")
  }
}
env_str <- function(name, default) {
  if (!is.null(cli_map[[name]]) && nzchar(cli_map[[name]])) return(cli_map[[name]])
  v <- Sys.getenv(name, unset = "")
  if (nzchar(v)) v else default
}
env_num <- function(name, default) as.numeric(env_str(name, as.character(default)))
env_int <- function(name, default) as.integer(env_num(name, default))

data_rds   <- env_str("DATA_RDS", "data/unga/unga_merged_1946_2023.rds")
era        <- env_str("ERA", "full")
nchains    <- env_int("NCHAINS", 4L)
n_burn     <- env_int("BURN", 20000L)
n_samp     <- env_int("NSAMP", 80000L)
thin       <- env_int("THIN", 80L)
smooth_par <- env_num("SMOOTH", 0.5)
sigma_mh   <- env_num("SIGMA_MH", 0.30)
ncores     <- env_int("NCORES", min(nchains, max(1L, parallel::detectCores() - 1L)))
base_seed  <- env_int("SEED", 202617L)
outdir     <- env_str("OUTDIR", "results/voeten_bsv")
run_tag    <- env_str("RUN_TAG", sprintf("unga_%s_bsv2017_mar_mcmc", era))
cpp_file   <- env_str("CPP_FILE", "unga_replication/bsv2017_mcmc.cpp")
print_ev   <- env_int("PRINT_EVERY", 10000L)

stopifnot(era %in% c("full", "modern"))
stopifnot(n_samp %% thin == 0L)
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

cat("==============================================================================\n")
cat("Bailey, Strezhnev, & Voeten (2017) Probit Dynamic Ordinal IRT (MAR)\n")
cat(sprintf("  Run tag:  %s | Era: %s | Data: %s\n", run_tag, era, data_rds))
cat(sprintf("  MCMC:     %d chains x (burn=%d + samp=%d, thin=%d -> %d draws/chain = %d total)\n",
            nchains, n_burn, n_samp, thin, n_samp / thin, nchains * (n_samp / thin)))
cat(sprintf("  Priors:   Smooth = %g | sigmaMH = %.5f | S2BetaPrior = 1.0 | cores = %d\n",
            smooth_par, sigma_mh, ncores))
cat("==============================================================================\n")

# ------------------------------------------------------------------------------
# 1. Load exact same MAR votes used by 02_fit_unga_model.R
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
votes <- bundle$votes_long %>% filter(keep_mar)
if (era == "modern") {
  votes <- votes %>% filter(session_num >= 45L)
}

# Exact same non-unanimous item filter as 02_fit_unga_model.R
item_var <- votes %>%
  filter(!is.na(outcome_ord)) %>%
  group_by(bridged_item_id) %>%
  summarise(n_cats = n_distinct(outcome_ord), .groups = "drop") %>%
  filter(n_cats >= 2L)

votes <- votes %>%
  inner_join(item_var, by = "bridged_item_id") %>%
  mutate(
    # Voeten ordinal coding: 1 = Yes (outcome_ord==2), 2 = Abstain (1), 3 = No (0)
    y_voeten = 3L - as.integer(outcome_ord)
  ) %>%
  arrange(bridged_item_id, country_id, session_num)

cat(sprintf("Loaded %s MAR votes across %d countries, %d sessions, %d bridged items.\n",
            format(nrow(votes), big.mark = ","),
            n_distinct(votes$country_id),
            n_distinct(votes$session_num),
            n_distinct(votes$bridged_item_id)))

# Build contiguous item index (0-based for C++)
items_tbl <- votes %>%
  group_by(bridged_item_id) %>%
  summarise(
    n_votes = n(),
    n_yes   = sum(y_voeten == 1L),
    n_abst  = sum(y_voeten == 2L),
    n_no    = sum(y_voeten == 3L),
    .groups = "drop"
  ) %>%
  arrange(bridged_item_id) %>%
  mutate(item_idx0 = row_number() - 1L)

item_start0 <- c(0L, cumsum(items_tbl$n_votes)[-nrow(items_tbl)])
item_end0   <- cumsum(items_tbl$n_votes)
stopifnot(all(item_end0 - item_start0 == items_tbl$n_votes),
          tail(item_end0, 1) == nrow(votes))

# Build country-session table & exact BSV 2017 LagThetaPrior / SmoothVector
cs_tbl <- votes %>%
  group_by(country_id, ccode, country_name, session_num) %>%
  summarise(ind_n = n(), .groups = "drop") %>%
  arrange(country_id, session_num) %>%
  mutate(cs_idx0 = row_number() - 1L)

NN <- nrow(cs_tbl)
TT <- nrow(items_tbl)
cat(sprintf("Country-sessions NN = %d | Bridged items TT = %d\n", NN, TT))

# Exact BSV 2017 random-walk neighbor & smoothing weight:
#   - First session of a country -> links to its 2nd session (next)
#   - Any subsequent session (including after session 19 or gap years) -> links to most recent prior session
#   - Singleton country (only 1 session) -> prior mean 0, smooth_vec = 1.0
lag_idx0   <- rep(-1L, NN)
smooth_vec <- rep(1.0, NN)

cs_by_country <- split(seq_len(NN), cs_tbl$country_id)
for (rows in cs_by_country) {
  m <- length(rows)
  if (m >= 2L) {
    # First session links forward to second session
    i1 <- rows[1]; i2 <- rows[2]
    lag_idx0[i1]   <- cs_tbl$cs_idx0[i2]
    smooth_vec[i1] <- cs_tbl$ind_n[i1] / (cs_tbl$ind_n[i1] + cs_tbl$ind_n[i2])
    # All subsequent sessions link back to immediately preceding observed session
    for (k in 2:m) {
      ic <- rows[k]; ip <- rows[k - 1L]
      lag_idx0[ic]   <- cs_tbl$cs_idx0[ip]
      smooth_vec[ic] <- cs_tbl$ind_n[ic] / (cs_tbl$ind_n[ic] + cs_tbl$ind_n[ip])
    }
  }
}

# Attach 0-based indices to observation table (already sorted by item_idx0!)
votes <- votes %>%
  left_join(items_tbl %>% select(bridged_item_id, item_idx0), by = "bridged_item_id") %>%
  left_join(cs_tbl %>% select(country_id, session_num, cs_idx0), by = c("country_id", "session_num"))

# Build CSR observation indices grouped by country-session (0-based)
ord_cs <- order(votes$cs_idx0)
cs_obs_idx0 <- as.integer(ord_cs - 1L)
cs_counts   <- tabulate(votes$cs_idx0 + 1L, nbins = NN)
stopifnot(all(cs_counts == cs_tbl$ind_n))
cs_start0 <- c(0L, cumsum(cs_counts)[-NN])
cs_end0   <- cumsum(cs_counts)

# ------------------------------------------------------------------------------
# 2. Exact BSV 2017 starting values (with small per-chain jitter)
# ------------------------------------------------------------------------------
# Cutpoint starts: -1 + 2 * cumulative vote share (clamped safely inside (-6.5, 6.5));
# start boundary-unidentified g2 (items with 0 No votes) near the plateau center (+5.0)
p_yes  <- items_tbl$n_yes  / items_tbl$n_votes
p_abst <- items_tbl$n_abst / items_tbl$n_votes
g1_base <- pmin(pmax(-1 + 2 * p_yes, -6.0), 5.5)
g2_base <- pmin(pmax(-1 + 2 * (p_yes + p_abst), g1_base + 0.15), 6.0)
g2_base[items_tbl$n_no == 0L] <- pmax(g1_base[items_tbl$n_no == 0L] + 1.0, 5.0)

# Polarity starts from USA vs Russia vote on each bridged item (exact UN_Ideal_Rcpp.R)
us_votes <- votes %>% filter(ccode == 2L) %>%
  group_by(item_idx0) %>% summarise(us_v = mean(y_voeten), .groups = "drop")
ru_votes <- votes %>% filter(ccode == 365L) %>%
  group_by(item_idx0) %>% summarise(ru_v = mean(y_voeten), .groups = "drop")
pol_tbl <- items_tbl %>%
  select(item_idx0) %>%
  left_join(us_votes, by = "item_idx0") %>%
  left_join(ru_votes, by = "item_idx0") %>%
  mutate(
    beta0 = case_when(
      !is.na(us_v) & !is.na(ru_v) & us_v > ru_v ~  1.0,
      !is.na(us_v) & !is.na(ru_v) & us_v < ru_v ~ -1.0,
      TRUE ~ 0.0
    )
  )
beta_base <- pol_tbl$beta0

# ThetaMean starts: USA/CAN/GBR/ISR = +3, RUS/GDR = -2 (exact UN_Ideal_Rcpp.R)
theta_mean_base <- rep(0.0, NN)
theta_mean_base[cs_tbl$ccode %in% c(2L, 20L, 200L, 666L)] <-  3.0
theta_mean_base[cs_tbl$ccode %in% c(365L, 265L)]          <- -2.0

# ------------------------------------------------------------------------------
# 3. Compile Rcpp sampler ONCE before forking parallel chains
# ------------------------------------------------------------------------------
cat("Compiling Rcpp sampler:", cpp_file, "...\n")
t_comp <- Sys.time()
Rcpp::sourceCpp(cpp_file)
cat(sprintf("Compiled in %.1f sec.\n\n", as.numeric(difftime(Sys.time(), t_comp, units = "secs"))))

# ------------------------------------------------------------------------------
# 4. Run parallel MCMC chains
# ------------------------------------------------------------------------------
t0 <- Sys.time()
run_one_chain <- function(ch) {
  set.seed(base_seed + ch * 1009L)
  th_init <- theta_mean_base + rnorm(NN, 0, 0.15)
  b_init  <- beta_base + rnorm(TT, 0, 0.10)
  g1_init <- pmin(pmax(g1_base + rnorm(TT, 0, 0.05), -6.5), 5.5)
  g2_init <- pmin(pmax(g2_base + rnorm(TT, 0, 0.05), g1_init + 0.10), 6.5)

  res <- run_bsv2017_chain_cpp(
    y_obs           = as.integer(votes$y_voeten),
    obs_cs          = as.integer(votes$cs_idx0),
    obs_item        = as.integer(votes$item_idx0),
    item_start      = as.integer(item_start0),
    item_end        = as.integer(item_end0),
    cs_obs_idx      = as.integer(cs_obs_idx0),
    cs_start        = as.integer(cs_start0),
    cs_end          = as.integer(cs_end0),
    lag_idx         = as.integer(lag_idx0),
    smooth_vec      = as.numeric(smooth_vec),
    theta_mean_init = th_init,
    beta_init       = b_init,
    gamma1_init     = g1_init,
    gamma2_init     = g2_init,
    n_burn          = n_burn,
    n_samp          = n_samp,
    thin            = thin,
    smooth_param    = smooth_par,
    sigma_mh        = sigma_mh,
    s2_beta_prior   = 1.0,
    gamma_bound     = 7.0,
    theta_clip      = 5.0,
    print_every     = print_ev,
    chain_id        = ch
  )

  # Ensure consistent orientation across chains: USA > Russia
  usa_idx <- which(cs_tbl$ccode == 2L)
  rus_idx <- which(cs_tbl$ccode == 365L)
  if (length(usa_idx) > 0 && length(rus_idx) > 0) {
    if (mean(res$theta_draws[, usa_idx]) < mean(res$theta_draws[, rus_idx])) {
      message(sprintf("  [Chain %d] Reflected sign so USA > Russia.", ch))
      res$theta_draws <- -res$theta_draws
      res$beta_draws  <- -res$beta_draws
    }
  }
  res
}

if (ncores > 1L && nchains > 1L && .Platform$OS.type != "windows") {
  chains <- parallel::mclapply(seq_len(nchains), run_one_chain, mc.cores = min(ncores, nchains))
} else {
  chains <- lapply(seq_len(nchains), run_one_chain)
}

bad <- vapply(chains, function(x) is.null(x) || inherits(x, "try-error"), logical(1))
if (any(bad)) stop("One or more BSV2017 chains failed!")

elapsed_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
cat(sprintf("\nAll %d chains finished in %.1f min (%.1f sec). MH accept rates: %s\n",
            nchains, elapsed_sec / 60, elapsed_sec,
            paste(sprintf("%.1f%%", 100 * vapply(chains, `[[`, numeric(1), "mh_accept")), collapse = ", ")))

# ------------------------------------------------------------------------------
# 5. Stack into [n_keep, nchains, n_par] arrays & compute convergence diagnostics
# ------------------------------------------------------------------------------
n_keep <- nrow(chains[[1]]$theta_draws)

stack_3d <- function(slot_name, ncol_p) {
  arr <- array(NA_real_, dim = c(n_keep, nchains, ncol_p))
  for (ch in seq_len(nchains)) arr[, ch, ] <- chains[[ch]][[slot_name]]
  arr
}

theta_arr <- stack_3d("theta_draws", NN)
beta_arr  <- stack_3d("beta_draws",  TT)
g1_arr    <- stack_3d("g1_draws",    TT)
g2_arr    <- stack_3d("g2_draws",    TT)

# Fast per-parameter Rhat & bulk/tail ESS via posterior
calc_diag <- function(arr) {
  P <- dim(arr)[3]
  rhat_v <- numeric(P); essb_v <- numeric(P); esst_v <- numeric(P)
  med_v  <- numeric(P); mean_v <- numeric(P); lo_v <- numeric(P); hi_v <- numeric(P)
  for (p in seq_len(P)) {
    mat <- arr[, , p]
    rhat_v[p] <- posterior::rhat(mat)
    essb_v[p] <- posterior::ess_bulk(mat)
    esst_v[p] <- posterior::ess_tail(mat)
    v <- as.numeric(mat)
    mean_v[p] <- mean(v)
    qs <- quantile(v, probs = c(0.05, 0.5, 0.95), names = FALSE)
    lo_v[p] <- qs[1]; med_v[p] <- qs[2]; hi_v[p] <- qs[3]
  }
  tibble(mean = mean_v, median = med_v, lo05 = lo_v, hi95 = hi_v,
         rhat = rhat_v, ess_bulk = essb_v, ess_tail = esst_v)
}

cat("Computing Rhat / ESS diagnostics...\n")
th_diag <- calc_diag(theta_arr)
bt_diag <- calc_diag(beta_arr)
g1_diag <- calc_diag(g1_arr)
g2_diag <- calc_diag(g2_arr)

has_no   <- items_tbl$n_no > 0L
has_yes  <- items_tbl$n_yes > 0L
block_stats <- function(d, nm) {
  tibble(
    block         = nm,
    n_par         = nrow(d),
    max_rhat      = max(d$rhat, na.rm = TRUE),
    p99_rhat      = unname(quantile(d$rhat, 0.99, na.rm = TRUE)),
    pct_rhat_105  = 100 * mean(d$rhat > 1.05, na.rm = TRUE),
    pct_rhat_101  = 100 * mean(d$rhat > 1.01, na.rm = TRUE),
    med_ess_bulk  = median(d$ess_bulk, na.rm = TRUE),
    min_ess_bulk  = min(d$ess_bulk, na.rm = TRUE),
    med_ess_tail  = median(d$ess_tail, na.rm = TRUE)
  )
}
by_block_diag <- bind_rows(
  block_stats(th_diag, "theta (ideal points)"),
  block_stats(bt_diag, "beta (discriminations)"),
  block_stats(g1_diag[has_yes, , drop = FALSE], "gamma1 (identified)"),
  block_stats(g2_diag[has_no,  , drop = FALSE], "gamma2 (identified, n_no>0)"),
  if (any(!has_no)) block_stats(g2_diag[!has_no, , drop = FALSE], "gamma2 (plateau, n_no==0)")
)

ident_rhat <- c(th_diag$rhat, bt_diag$rhat, g1_diag$rhat[has_yes], g2_diag$rhat[has_no])
ident_essb <- c(th_diag$ess_bulk, bt_diag$ess_bulk, g1_diag$ess_bulk[has_yes], g2_diag$ess_bulk[has_no])
ident_esst <- c(th_diag$ess_tail, bt_diag$ess_tail, g1_diag$ess_tail[has_yes], g2_diag$ess_tail[has_no])

all_rhat <- c(th_diag$rhat, bt_diag$rhat, g1_diag$rhat, g2_diag$rhat)
all_essb <- c(th_diag$ess_bulk, bt_diag$ess_bulk, g1_diag$ess_bulk, g2_diag$ess_bulk)
all_esst <- c(th_diag$ess_tail, bt_diag$ess_tail, g1_diag$ess_tail, g2_diag$ess_tail)

diag_summary <- list(
  elapsed_sec          = elapsed_sec,
  use_method           = "mcmc_bsv2017_rcpp",
  n_chains             = nchains,
  n_draws_total        = n_keep * nchains,
  mh_accept            = vapply(chains, `[[`, numeric(1), "mh_accept"),
  max_rhat             = max(all_rhat, na.rm = TRUE),
  p99_rhat             = unname(quantile(all_rhat, 0.99, na.rm = TRUE)),
  prop_rhat_105        = mean(all_rhat > 1.05, na.rm = TRUE),
  prop_rhat_101        = mean(all_rhat > 1.01, na.rm = TRUE),
  min_ess_bulk         = min(all_essb, na.rm = TRUE),
  med_ess_bulk         = median(all_essb, na.rm = TRUE),
  min_ess_tail         = min(all_esst, na.rm = TRUE),
  med_ess_tail         = median(all_esst, na.rm = TRUE),
  ident_max_rhat       = max(ident_rhat, na.rm = TRUE),
  ident_p99_rhat       = unname(quantile(ident_rhat, 0.99, na.rm = TRUE)),
  ident_prop_rhat_105  = mean(ident_rhat > 1.05, na.rm = TRUE),
  ident_min_ess_bulk   = min(ident_essb, na.rm = TRUE),
  ident_med_ess_bulk   = median(ident_essb, na.rm = TRUE),
  theta_max_rhat       = max(th_diag$rhat, na.rm = TRUE),
  theta_p99_rhat       = unname(quantile(th_diag$rhat, 0.99, na.rm = TRUE)),
  theta_prop_rhat_105  = mean(th_diag$rhat > 1.05, na.rm = TRUE),
  theta_min_ess_bulk   = min(th_diag$ess_bulk, na.rm = TRUE),
  theta_med_ess_bulk   = median(th_diag$ess_bulk, na.rm = TRUE),
  by_block             = by_block_diag
)

cat(sprintf("Diagnostics (ALL):   max_rhat=%.3f | p99_rhat=%.4f | rhat>1.05=%.2f%% | med_ess_bulk=%.0f | min_ess_bulk=%.1f\n",
            diag_summary$max_rhat, diag_summary$p99_rhat,
            100 * diag_summary$prop_rhat_105,
            diag_summary$med_ess_bulk, diag_summary$min_ess_bulk))
cat(sprintf("Diagnostics (IDENT): max_rhat=%.3f | p99_rhat=%.4f | rhat>1.05=%.2f%% | med_ess_bulk=%.0f | min_ess_bulk=%.1f\n",
            diag_summary$ident_max_rhat, diag_summary$ident_p99_rhat,
            100 * diag_summary$ident_prop_rhat_105,
            diag_summary$ident_med_ess_bulk, diag_summary$ident_min_ess_bulk))
print(by_block_diag %>% mutate(across(c(max_rhat, p99_rhat), ~ round(.x, 4)),
                               across(c(pct_rhat_105, pct_rhat_101), ~ round(.x, 2)),
                               across(c(med_ess_bulk, min_ess_bulk, med_ess_tail), ~ round(.x, 1))),
      n = 10, width = 120)

# ------------------------------------------------------------------------------
# 6. Compare against published Bailey/Strezhnev/Voeten scores (1946-2019)
# ------------------------------------------------------------------------------
ideal_pts <- cs_tbl %>%
  mutate(
    ip_mean   = th_diag$mean,
    ip_median = th_diag$median,
    ip_lo05   = th_diag$lo05,
    ip_hi95   = th_diag$hi95,
    rhat      = th_diag$rhat,
    ess_bulk  = th_diag$ess_bulk
  )

voe_cmp <- ideal_pts %>%
  inner_join(bundle$voeten_scores %>% select(country_id, session_num, voeten_ip),
             by = c("country_id", "session_num"))

r_p <- cor(voe_cmp$ip_median, voe_cmp$voeten_ip)
r_s <- cor(voe_cmp$ip_median, voe_cmp$voeten_ip, method = "spearman")
by_sess <- voe_cmp %>%
  group_by(session_num) %>%
  summarise(
    n_countries  = n(),
    cor_pearson  = cor(ip_median, voeten_ip),
    cor_spearman = cor(ip_median, voeten_ip, method = "spearman"),
    .groups = "drop"
  )
z_est <- as.numeric(scale(voe_cmp$ip_median))
z_voe <- as.numeric(scale(voe_cmp$voeten_ip))
voeten_metrics <- list(
  n_matched         = nrow(voe_cmp),
  cor_pearson       = r_p,
  cor_spearman      = r_s,
  median_session_r  = median(by_sess$cor_pearson, na.rm = TRUE),
  min_session_r     = min(by_sess$cor_pearson, na.rm = TRUE),
  rmse_standardized = sqrt(mean((sign(r_p) * z_est - z_voe)^2)),
  by_session        = by_sess
)

cat(sprintf("Agreement with published Voeten/Bailey (n=%d): Pearson r = %.4f | Spearman = %.4f | Med session r = %.4f\n",
            voeten_metrics$n_matched, r_p, r_s, voeten_metrics$median_session_r))

# ------------------------------------------------------------------------------
# 7. Save compact full-draws fit RDS (for exact PSIS-LOO) + summary RDS
# ------------------------------------------------------------------------------
fit_obj <- list(
  run_tag      = run_tag,
  settings     = list(
    era = era, spec = "mar", time_proc = "BSV2017_RW",
    fit_method = "mcmc", discrim_corr = FALSE,
    nchains = nchains, n_burn = n_burn, n_samp = n_samp, thin = thin,
    smooth = smooth_par, sigma_mh = sigma_mh, seed = base_seed
  ),
  diagnostics  = diag_summary,
  cs_tbl       = cs_tbl,
  items_tbl    = items_tbl,
  theta_arr    = theta_arr,   # [n_keep, nchains, NN]
  beta_arr     = beta_arr,    # [n_keep, nchains, TT]
  g1_arr       = g1_arr,      # [n_keep, nchains, TT]
  g2_arr       = g2_arr       # [n_keep, nchains, TT]
)

summary_obj <- list(
  run_tag        = run_tag,
  settings       = fit_obj$settings,
  diagnostics    = diag_summary,
  ideal_pts      = ideal_pts,
  item_summary   = bind_cols(
    items_tbl,
    bt_diag %>% rename_with(~ paste0("beta_", .x)),
    g1_diag %>% rename_with(~ paste0("g1_", .x)),
    g2_diag %>% rename_with(~ paste0("g2_", .x))
  ),
  voeten_metrics = voeten_metrics
)

fit_path <- file.path(outdir, paste0(run_tag, "_fit.rds"))
sum_path <- file.path(outdir, paste0(run_tag, "_summary.rds"))
saveRDS(fit_obj,     fit_path, compress = "xz")
saveRDS(summary_obj, sum_path, compress = "xz")

cat(sprintf("Saved:\n  %s (%.1f MB)\n  %s (%.2f MB)\n",
            fit_path, file.info(fit_path)$size / 1e6,
            sum_path, file.info(sum_path)$size / 1e6))
