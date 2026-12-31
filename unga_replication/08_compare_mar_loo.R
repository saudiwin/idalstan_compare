#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 08_compare_mar_loo.R
#
# Computes exact Bayesian PSIS-LOO (elpd_loo, LOO-IC = -2 * elpd_loo, p_loo,
# Pareto-k diagnostics, paired elpd_diff +/- se_diff) and WAIC across the
# MAR UNGA models on the EXACT SAME 783,545 observed votes (aligned 1-to-1 by
# country_id x session_num x bridged_item_id):
#   1. idealstan GP (MAR)        [results/gp/unga_full_grmmix_mar_indep_gp_mcmc_fit.rds]
#   2. idealstan RW (MAR)        [results/rw/unga_full_grmmix_mar_indep_rw_mcmc_fit.rds]
#   3. Voeten BSV (2017) (MAR)   [results/voeten_bsv/unga_full_bsv2017_mar_mcmc_fit.rds]
#
# Streams pointwise log-likelihoods in memory-safe chunks (CHUNK_SIZE = 2,000
# votes x 4,000 posterior draws ~= 64 MB) using compiled C++ (loo_ll_chunk.cpp)
# and caches per-observation (elpd_loo_i, p_loo_i, pareto_k_i, lppd_i, p_waic_i)
# to results/loo_cache/ so adding a new model reuses cached exact results.
#
# Also reports breakdowns for:
#   - Full 1946-2023 MAR sample (N = 783,545)
#   - 3-category ordinal resolutions only (N = 588,745; strictly 3-cat GRM vs BSV)
#   - 1946-2019 Voeten benchmark span
#   - Cold War (1946-1989) vs. Modern (1990-2023)
#
# Env vars / CLI KEY=VALUE:
#   DATA_RDS     ("data/unga/unga_merged_1946_2023.rds")
#   GP_FIT       ("results/gp/unga_full_grmmix_mar_indep_gp_mcmc_fit.rds")
#   RW_FIT       ("results/rw/unga_full_grmmix_mar_indep_rw_mcmc_fit.rds")
#   BSV_FIT      ("results/voeten_bsv/unga_full_bsv2017_mar_mcmc_fit.rds")
#   CACHE_DIR    ("results/loo_cache")
#   OUTDIR       ("unga_replication/plots/grace")
#   CHUNK_SIZE   (2000)
#   NCORES       (4)
#   FORCE_RECALC (0)
# ------------------------------------------------------------------------------

r_libs_user <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(r_libs_user) && dir.exists(r_libs_user)) {
  .libPaths(unique(c(r_libs_user, .libPaths())))
}

suppressPackageStartupMessages({
  library(Rcpp)
  library(loo)
  library(posterior)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
})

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
env_int <- function(name, default) as.integer(env_str(name, as.character(default)))

data_rds          <- env_str("DATA_RDS", "data/unga/unga_merged_1946_2023.rds")
gp_fit_path       <- env_str("GP_FIT",  "unga_replication/results/grace/gp/unga_full_grmmix_mar_indep_gp_mcmc_fit.rds")
gp_mat52_fit_path <- env_str("GP_MATERN52_FIT", "unga_replication/results/grace/gp/unga_full_grmmix_mar_indep_gpmatern52_mcmc_fit.rds")
rw_fit_path       <- env_str("RW_FIT",  "unga_replication/results/grace/rw/unga_full_grmmix_mar_indep_rw_mcmc_fit.rds")
bsv_fit_path      <- env_str("BSV_FIT", "unga_replication/results/grace/voeten_bsv/unga_full_bsv2017_mar_mcmc_fit.rds")
cache_dir    <- env_str("CACHE_DIR", "unga_replication/results/grace/loo_cache")
outdir       <- env_str("OUTDIR", "unga_replication/plots/grace")
cpp_file     <- env_str("CPP_FILE", "unga_replication/loo_ll_chunk.cpp")
chunk_size   <- env_int("CHUNK_SIZE", 2000L)
ncores       <- env_int("NCORES", max(1L, min(8L, parallel::detectCores() - 1L)))
force_recalc <- env_int("FORCE_RECALC", 0L) == 1L

dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(outdir,    recursive = TRUE, showWarnings = FALSE)

# Only compile C++ streaming kernels if a requested model needs fresh LOO calculation
need_cpp <- force_recalc || any(c(
  file.exists(gp_fit_path)       && !file.exists(file.path(cache_dir, "gp_mar_loo_obs.rds")),
  file.exists(gp_mat52_fit_path) && !file.exists(file.path(cache_dir, "gp_matern52_mar_loo_obs.rds")),
  file.exists(rw_fit_path)       && !file.exists(file.path(cache_dir, "rw_mar_loo_obs.rds")),
  file.exists(bsv_fit_path)      && !file.exists(file.path(cache_dir, "bsv2017_mar_loo_obs.rds"))
))
if (need_cpp) {
  cat("Compiling C++ streaming log-likelihood kernels:", cpp_file, "\n")
  Rcpp::sourceCpp(cpp_file)
} else {
  cat("All PSIS-LOO caches present; skipping C++ compilation.\n")
}

# ------------------------------------------------------------------------------
# 1. Canonical MAR observation table (exact 783,545 MAR votes, canonical order)
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
votes <- bundle$votes_long %>% filter(keep_mar)
item_var <- votes %>%
  filter(!is.na(outcome_ord)) %>%
  group_by(bridged_item_id) %>%
  summarise(n_cats = n_distinct(outcome_ord), min_cat = min(outcome_ord), .groups = "drop") %>%
  filter(n_cats >= 2L)

votes <- votes %>%
  inner_join(item_var, by = "bridged_item_id") %>%
  mutate(
    obs_key  = paste(country_id, session_num, bridged_item_id, sep = "|"),
    y_voeten = 3L - as.integer(outcome_ord)
  ) %>%
  arrange(obs_key)

N_obs <- nrow(votes)
stopifnot(n_distinct(votes$obs_key) == N_obs)
cat(sprintf("Canonical MAR panel: N = %s votes (%s 3-cat, %s 2-cat | 1946-2019: %s)\n",
            format(N_obs, big.mark = ","),
            format(sum(votes$n_cats == 3L), big.mark = ","),
            format(sum(votes$n_cats == 2L), big.mark = ","),
            format(sum(votes$vote_year <= 2019L), big.mark = ",")))

# Helper: compute exact pointwise PSIS-LOO & WAIC over chunks of an S x M matrix
run_chunked_loo <- function(N, chunk_size, chain_id, ll_fn, label) {
  elpd_loo_i <- numeric(N)
  p_loo_i    <- numeric(N)
  pareto_k_i <- numeric(N)
  lppd_i     <- numeric(N)
  p_waic_i   <- numeric(N)

  n_chunks <- ceiling(N / chunk_size)
  t0 <- Sys.time()
  for (ci in seq_len(n_chunks)) {
    i0 <- (ci - 1L) * chunk_size + 1L
    i1 <- min(N, ci * chunk_size)
    idx <- i0:i1

    ll_mat <- ll_fn(idx) # [S x M]
    # Exact WAIC pointwise quantities
    m_max <- apply(ll_mat, 2, max)
    lppd_c <- m_max + log(colMeans(exp(sweep(ll_mat, 2, m_max, "-"))))
    pwaic_c <- apply(ll_mat, 2, var)

    # Exact PSIS-LOO pointwise quantities (with exact relative_eff across chains)
    r_eff <- loo::relative_eff(exp(ll_mat), chain_id = chain_id, cores = ncores)
    loo_c <- suppressWarnings(loo::loo(ll_mat, r_eff = r_eff, cores = ncores))

    elpd_loo_i[idx] <- loo_c$pointwise[, "elpd_loo"]
    p_loo_i[idx]    <- loo_c$pointwise[, "p_loo"]
    pareto_k_i[idx] <- loo_c$diagnostics$pareto_k
    lppd_i[idx]     <- lppd_c
    p_waic_i[idx]   <- pwaic_c

    if (ci %% 40 == 0 || ci == n_chunks) {
      elap <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      cat(sprintf("  [%s] chunk %d / %d (%d / %d votes) | %.1f s | elpd_loo=%.1f\n",
                  label, ci, n_chunks, i1, N, elap, sum(elpd_loo_i[1:i1])))
    }
  }

  list(
    model      = label,
    elpd_loo_i = elpd_loo_i,
    p_loo_i    = p_loo_i,
    pareto_k_i = pareto_k_i,
    lppd_i     = lppd_i,
    p_waic_i   = p_waic_i,
    elapsed_s  = as.numeric(difftime(Sys.time(), t0, units = "secs"))
  )
}

# ------------------------------------------------------------------------------
# 2. Compute / load exact PSIS-LOO for idealstan MAR models (GP & RW)
# ------------------------------------------------------------------------------
compute_idealstan_loo <- function(fit_path, model_key, model_label) {
  cache_file <- file.path(cache_dir, paste0(model_key, "_loo_obs.rds"))
  if (file.exists(cache_file) && !force_recalc) {
    cat(sprintf("Loading cached PSIS-LOO for %s from %s\n", model_label, cache_file))
    return(readRDS(cache_file))
  }
  cat(sprintf("\n=== Computing exact streaming PSIS-LOO for %s ===\n", model_label))
  fit <- readRDS(fit_path)
  td  <- fit@this_data
  sm  <- fit@score_data@score_matrix

  # Map fit's score_matrix rows -> canonical votes order via obs_key
  # Verify score_matrix and this_data share exact row alignment
  stopifnot(
    all(td$ll   == as.integer(sm$person_id)),
    all(td$bb   == as.integer(sm$item_id)),
    all(td$time == as.integer(sm$time_id))
  )
  era_sessions <- sort(unique(votes$session_num))
  sm_session   <- era_sessions[as.integer(sm$time_id)]
  sm_key       <- paste(as.character(sm$person_id), sm_session, as.character(sm$item_id), sep = "|")
  ord_to_canon <- match(votes$obs_key, sm_key)
  stopifnot(!any(is.na(ord_to_canon)), length(ord_to_canon) == N_obs)

  ll_canon   <- td$ll[ord_to_canon]
  bb_canon   <- td$bb[ord_to_canon]
  time_canon <- td$time[ord_to_canon]
  mm_canon   <- td$mm[ord_to_canon]
  y_canon    <- td$Y_int[ord_to_canon]

  # Extract posterior draws in chain-stacked [S x P] matrix form (chain 1, chain 2, ...)
  # Using as_draws_array preserves exact chain ordering!
  extract_mat <- function(var_name) {
    da <- posterior::as_draws_array(fit@stan_samples$draws(var_name))
    dims <- dim(da) # [iter, chain, var]
    # Stack chains sequentially: iter 1..I of ch1, then ch2, ...
    mat <- matrix(NA_real_, nrow = dims[1] * dims[2], ncol = dims[3])
    for (ch in seq_len(dims[2])) {
      mat[((ch - 1L) * dims[1] + 1L):(ch * dims[1]), ] <- da[, ch, ]
    }
    list(mat = mat, n_iter = dims[1], n_chains = dims[2], vars = dimnames(da)[[3]])
  }

  cat("  Extracting posterior draw matrices...\n")
  sig_obj <- extract_mat("sigma_reg_full")
  bi_obj  <- extract_mat("B_int_free")
  grm_obj <- extract_mat("steps_votes_grm3")
  ltv_obj <- extract_mat("L_tp1_var")

  S        <- nrow(sig_obj$mat)
  n_iter   <- sig_obj$n_iter
  n_chains <- sig_obj$n_chains
  chain_id <- rep(seq_len(n_chains), each = n_iter)
  T_n      <- td$`T`
  P_n      <- td$num_legis
  J_n      <- td$num_bills

  # Parse steps_votes_grm3[j, 1] and [j, 2] into [S x J_n] matrices
  grm_cn <- grm_obj$vars
  j_idx  <- as.integer(sub("^steps_votes_grm3\\[([0-9]+),.*$", "\\1", grm_cn))
  k_idx  <- as.integer(sub("^steps_votes_grm3\\[[0-9]+,([0-9]+)\\]$", "\\1", grm_cn))
  c1_mat <- matrix(0.0, nrow = S, ncol = J_n)
  c2_mat <- matrix(0.0, nrow = S, ncol = J_n)
  c1_mat[, j_idx[k_idx == 1L]] <- grm_obj$mat[, k_idx == 1L]
  c2_mat[, j_idx[k_idx == 2L]] <- grm_obj$mat[, k_idx == 2L]
  rm(grm_obj)

  # Reconstruct exact lt[t, p] into [S x (P_n * T_n)] with column = (p0 * T_n + t0)
  ltv_cn <- ltv_obj$vars
  t_idx  <- as.integer(sub("^L_tp1_var\\[([0-9]+),.*$", "\\1", ltv_cn))
  p_idx  <- as.integer(sub("^L_tp1_var\\[[0-9]+,([0-9]+)\\]$", "\\1", ltv_cn))
  lt_mat <- matrix(0.0, nrow = S, ncol = P_n * T_n)
  col_pos <- (p_idx - 1L) * T_n + t_idx
  lt_mat[, col_pos] <- ltv_obj$mat
  rm(ltv_obj)

  if (td$time_proc == 2L && T_n < td$center_cutoff) {
    cat("  Reconstructing non-centered RW trajectories lt[t, p]...\n")
    stopifnot(td$ignore == 0L)
    tv_obj <- extract_mat("time_var_free")
    tv_mat <- tv_obj$mat # [S x P_n]
    rm(tv_obj)
    for (p in seq_len(P_n)) {
      base_col <- (p - 1L) * T_n
      sd_p <- if (isTRUE(td$restrict_var == 1L)) {
        if (p == 1L) rep(td$time_sd, S) else tv_mat[, p - 1L]
      } else {
        tv_mat[, p]
      }
      for (t in 2:T_n) {
        lt_mat[, base_col + t] <- lt_mat[, base_col + t - 1L] + sd_p * lt_mat[, base_col + t]
      }
    }
    rm(tv_mat)
  }

  rm(fit); invisible(gc())

  # 0-based column index into lt_mat for each canonical observation
  cs_col0 <- as.integer((ll_canon - 1L) * T_n + (time_canon - 1L))
  item0   <- as.integer(bb_canon - 1L)
  mm_i    <- as.integer(mm_canon)
  y_i     <- as.integer(y_canon)

  res <- run_chunked_loo(
    N = N_obs, chunk_size = chunk_size, chain_id = chain_id, label = model_label,
    ll_fn = function(idx) {
      idealstan_mar_ll_chunk_cpp(
        lt_mat    = lt_mat,
        sigma_mat = sig_obj$mat,
        b_int_mat = bi_obj$mat,
        c1_mat    = c1_mat,
        c2_mat    = c2_mat,
        cs_col    = cs_col0[idx],
        item0     = item0[idx],
        mm_chunk  = mm_i[idx],
        y_chunk   = y_i[idx]
      )
    }
  )
  saveRDS(res, cache_file, compress = "xz")
  res
}

# ------------------------------------------------------------------------------
# 3. Compute / load exact PSIS-LOO for Voeten BSV (2017) Probit MAR model
# ------------------------------------------------------------------------------
compute_bsv_loo <- function(fit_path, model_key = "bsv2017_mar",
                            model_label = "Voeten BSV (2017) Probit RW (MAR)") {
  cache_file <- file.path(cache_dir, paste0(model_key, "_loo_obs.rds"))
  if (file.exists(cache_file) && !force_recalc) {
    cat(sprintf("Loading cached PSIS-LOO for %s from %s\n", model_label, cache_file))
    return(readRDS(cache_file))
  }
  cat(sprintf("\n=== Computing exact streaming PSIS-LOO for %s ===\n", model_label))
  bfit <- readRDS(fit_path)

  # Map canonical votes -> bfit's cs_idx0 and item_idx0
  cs_map   <- setNames(bfit$cs_tbl$cs_idx0,
                       paste(bfit$cs_tbl$country_id, bfit$cs_tbl$session_num, sep = "|"))
  item_map <- setNames(bfit$items_tbl$item_idx0, bfit$items_tbl$bridged_item_id)

  cs0_canon   <- unname(cs_map[paste(votes$country_id, votes$session_num, sep = "|")])
  item0_canon <- unname(item_map[votes$bridged_item_id])
  stopifnot(!any(is.na(cs0_canon)), !any(is.na(item0_canon)))

  # Flatten [n_keep, nchains, P] arrays into chain-stacked [S x P] matrices
  flatten_3d <- function(arr) {
    d <- dim(arr)
    mat <- matrix(NA_real_, nrow = d[1] * d[2], ncol = d[3])
    for (ch in seq_len(d[2])) {
      mat[((ch - 1L) * d[1] + 1L):(ch * d[1]), ] <- arr[, ch, ]
    }
    mat
  }

  d_th     <- dim(bfit$theta_arr)
  n_iter   <- d_th[1]
  n_chains <- d_th[2]
  chain_id <- rep(seq_len(n_chains), each = n_iter)

  theta_mat <- flatten_3d(bfit$theta_arr)
  beta_mat  <- flatten_3d(bfit$beta_arr)
  g1_mat    <- flatten_3d(bfit$g1_arr)
  g2_mat    <- flatten_3d(bfit$g2_arr)
  rm(bfit); invisible(gc())

  cs0_i   <- as.integer(cs0_canon)
  item0_i <- as.integer(item0_canon)
  yv_i    <- as.integer(votes$y_voeten)

  res <- run_chunked_loo(
    N = N_obs, chunk_size = chunk_size, chain_id = chain_id, label = model_label,
    ll_fn = function(idx) {
      bsv2017_mar_ll_chunk_cpp(
        theta_mat = theta_mat,
        beta_mat  = beta_mat,
        g1_mat    = g1_mat,
        g2_mat    = g2_mat,
        cs0       = cs0_i[idx],
        item0     = item0_i[idx],
        y_voeten  = yv_i[idx]
      )
    }
  )
  saveRDS(res, cache_file, compress = "xz")
  res
}

# ------------------------------------------------------------------------------
# 4. Run available models (from cache if present) and build exact LOO-IC / WAIC tables
# ------------------------------------------------------------------------------
loo_list <- list()
if (file.exists(gp_fit_path) || file.exists(file.path(cache_dir, "gp_mar_loo_obs.rds"))) {
  loo_list[["gp_mar"]]  <- compute_idealstan_loo(gp_fit_path, "gp_mar",  "idealstan GP (MAR)")
}
if (file.exists(gp_mat52_fit_path) || file.exists(file.path(cache_dir, "gp_matern52_mar_loo_obs.rds"))) {
  loo_list[["gp_matern52_mar"]] <- compute_idealstan_loo(gp_mat52_fit_path, "gp_matern52_mar", "idealstan GP Matern 5/2 (MAR)")
}
if (file.exists(rw_fit_path) || file.exists(file.path(cache_dir, "rw_mar_loo_obs.rds"))) {
  loo_list[["rw_mar"]]  <- compute_idealstan_loo(rw_fit_path, "rw_mar",  "idealstan RW (MAR)")
}
if (file.exists(bsv_fit_path) || file.exists(file.path(cache_dir, "bsv2017_mar_loo_obs.rds"))) {
  loo_list[["bsv_mar"]] <- compute_bsv_loo(bsv_fit_path, "bsv2017_mar", "Re-estimated Voeten BSV (2017) (MAR)")
}

stopifnot(length(loo_list) >= 1L)
if ("bsv_mar" %in% names(loo_list)) {
  loo_list[["bsv_mar"]]$model <- "Re-estimated Voeten BSV (2017) (MAR)"
}

subsets <- list(
  all_1946_2023    = rep(TRUE, N_obs),
  cat3_only        = votes$n_cats == 3L,
  cat2_only        = votes$n_cats == 2L,
  voeten_1946_2019 = votes$vote_year <= 2019L,
  cold_war_pre90   = votes$vote_year < 1990L,
  modern_1990_23   = votes$vote_year >= 1990L
)

summarize_subset <- function(sub_name, mask) {
  n_sub <- sum(mask)
  tbl <- bind_rows(lapply(names(loo_list), function(k) {
    x <- loo_list[[k]]
    elpd <- x$elpd_loo_i[mask]
    ploo <- x$p_loo_i[mask]
    pk   <- x$pareto_k_i[mask]
    lppd <- x$lppd_i[mask]
    pw   <- x$p_waic_i[mask]
    elpd_sum  <- sum(elpd)
    elpd_se   <- sqrt(n_sub * var(elpd))
    waic_elpd <- sum(lppd - pw)
    tibble(
      subset         = sub_name,
      n_votes        = n_sub,
      model_key      = k,
      model          = x$model,
      elpd_loo       = elpd_sum,
      se_elpd_loo    = elpd_se,
      looic          = -2 * elpd_sum,
      se_looic       = 2 * elpd_se,
      p_loo          = sum(ploo),
      mean_elpd_vote = mean(elpd),
      waic           = -2 * waic_elpd,
      p_waic         = sum(pw),
      pct_k_gt07     = 100 * mean(pk > 0.7),
      pct_k_gt10     = 100 * mean(pk > 1.0)
    )
  })) %>%
    arrange(desc(elpd_loo))

  # Paired elpd_diff +/- se_diff relative to best model in this subset
  best_key <- tbl$model_key[1]
  best_elpd <- loo_list[[best_key]]$elpd_loo_i[mask]
  diffs <- vapply(tbl$model_key, function(k) {
    if (k == best_key) return(0)
    sum(loo_list[[k]]$elpd_loo_i[mask] - best_elpd)
  }, numeric(1))
  se_diffs <- vapply(tbl$model_key, function(k) {
    if (k == best_key) return(0)
    d <- loo_list[[k]]$elpd_loo_i[mask] - best_elpd
    sqrt(n_sub * var(d))
  }, numeric(1))

  tbl %>%
    mutate(
      elpd_diff    = diffs,
      se_diff      = se_diffs,
      looic_diff   = -2 * diffs,
      z_diff       = ifelse(se_diff > 0, elpd_diff / se_diff, 0)
    )
}

loo_summary <- bind_rows(mapply(summarize_subset, names(subsets), subsets, SIMPLIFY = FALSE))
write_csv(loo_summary, file.path(outdir, "mar_psis_loo_comparison.csv"))

cat("\n==============================================================================\n")
cat("EXACT BAYESIAN PSIS-LOO / WAIC COMPARISON ON IDENTICAL MAR UNGA VOTES\n")
cat("==============================================================================\n")
print(
  loo_summary %>%
    select(subset, n_votes, model, looic, looic_diff, elpd_diff, se_diff, p_loo, waic, pct_k_gt07) %>%
    mutate(across(c(looic, looic_diff, elpd_diff, se_diff, p_loo, waic), ~ round(.x, 1)),
           pct_k_gt07 = round(pct_k_gt07, 2)),
  n = 50, width = 160
)

# ------------------------------------------------------------------------------
# 5. Publication-ready LOO comparison plots
# ------------------------------------------------------------------------------
model_pal <- c(
  "idealstan RW (MAR)"                   = "#1f7a5c",
  "idealstan GP (MAR)"                   = "#2b6cb0",
  "idealstan GP Matern 5/2 (MAR)"        = "#d95f02",
  "Re-estimated Voeten BSV (2017) (MAR)" = "#6b46c1",
  "Voeten BSV (2017) Probit RW (MAR)"    = "#6b46c1"
)

# Normalize cached model label for BSV so legends stay consistent
for (k in names(loo_list)) {
  if (k == "bsv_mar") loo_list[[k]]$model <- "Re-estimated Voeten BSV (2017) (MAR)"
}

# Plot A (fig9_mar_loo_comparison.png): Paired ELPD_LOO gain over Re-estimated Voeten BSV (2017)
# Top panel: Subset paired delta ELPD (+/- 95% CI) across all 6 vote subsets
# Bottom panel: Session-by-session delta ELPD per vote (1946-2023) with +/- 95% CI ribbon
if ("bsv_mar" %in% names(loo_list) && any(c("gp_mar", "rw_mar", "gp_matern52_mar") %in% names(loo_list))) {
  bsv_elpd <- loo_list[["bsv_mar"]]$elpd_loo_i
  cand_keys <- intersect(c("rw_mar", "gp_mar", "gp_matern52_mar"), names(loo_list))

  subset_labels <- c(
    all_1946_2023    = "All MAR Votes\n(1946-2023, N=783.5k)",
    cat3_only        = "3-Category Votes\n(Yes/Abst/No, N=588.7k)",
    cat2_only        = "2-Category Votes\n(Binary, N=194.8k)",
    voeten_1946_2019 = "Voeten Era\n(1946-2019, N=734.6k)",
    cold_war_pre90   = "Cold War Era\n(1946-1989, N=350.7k)",
    modern_1990_23   = "Modern Era\n(1990-2023, N=432.9k)"
  )

  sub_diff_df <- bind_rows(lapply(names(subsets), function(sn) {
    mk <- subsets[[sn]]
    n_s <- sum(mk)
    bind_rows(lapply(cand_keys, function(ck) {
      d <- loo_list[[ck]]$elpd_loo_i[mk] - bsv_elpd[mk]
      elpd_d <- sum(d)
      se_d   <- sqrt(n_s * var(d))
      tibble(
        subset_key = sn,
        subset_lbl = subset_labels[[sn]],
        model      = loo_list[[ck]]$model,
        elpd_diff  = elpd_d,
        se_diff    = se_d,
        z_stat     = elpd_d / se_d,
        lbl_txt    = sprintf("+%s (z = %.1f)", format(round(elpd_d), big.mark = ","), elpd_d / se_d)
      )
    }))
  })) %>%
    mutate(
      subset_lbl = factor(subset_lbl, levels = rev(unname(subset_labels))),
      model      = factor(model, levels = c("idealstan RW (MAR)", "idealstan GP (MAR)", "idealstan GP Matern 5/2 (MAR)"))
    )

  # Full-sample LOO-IC & p_loo headline subtitle (dynamic across available models)
  full_rows <- loo_summary %>% filter(subset == "all_1946_2023")
  fmt_num <- function(x) format(round(x), big.mark = ",", trim = TRUE)
  short_lbl <- c(
    rw_mar          = "idealstan RW",
    gp_mar          = "idealstan GP",
    gp_matern52_mar = "idealstan GP Matern 5/2",
    bsv_mar         = "Voeten BSV"
  )
  head_parts <- vapply(
    intersect(c("rw_mar", "gp_mar", "gp_matern52_mar", "bsv_mar"), full_rows$model_key),
    function(mk) {
      rr <- full_rows %>% filter(model_key == mk)
      sprintf("%s = %s (%s)", short_lbl[[mk]], fmt_num(rr$looic[1]), fmt_num(rr$p_loo[1]))
    },
    character(1)
  )
  sub_head <- paste0("Full-sample LOO-IC (p_loo): ", paste(head_parts, collapse = " | "))

  max_x <- max(sub_diff_df$elpd_diff + 1.96 * sub_diff_df$se_diff)
  p_top <- ggplot(sub_diff_df, aes(x = elpd_diff, y = subset_lbl, colour = model)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.5) +
    geom_errorbar(
      aes(xmin = elpd_diff - 1.96 * se_diff, xmax = elpd_diff + 1.96 * se_diff),
      width = 0.22, linewidth = 0.9, orientation = "y",
      position = position_dodge(width = 0.52)
    ) +
    geom_point(size = 2.6, position = position_dodge(width = 0.52)) +
    geom_text(
      aes(x = elpd_diff + 1.96 * se_diff + max_x * 0.02, label = lbl_txt),
      hjust = 0, size = 3.0, fontface = "bold", show.legend = FALSE,
      position = position_dodge(width = 0.52)
    ) +
    scale_colour_manual(values = model_pal) +
    scale_x_continuous(
      limits = c(0, max_x * 1.32),
      labels = function(x) format(x, big.mark = ",", scientific = FALSE)
    ) +
    labs(
      title = "A. Paired Out-of-Sample Predictive Gain Over Re-estimated Voeten BSV (2017)",
      subtitle = sub_head,
      x = expression(Delta * "ELPD"[LOO] ~ "(idealstan minus Voeten BSV 2017; higher = better, 95% CI)"),
      y = NULL, colour = NULL
    ) +
    theme_minimal(base_size = 10.5) +
    theme(
      plot.title = element_text(face = "bold", size = 11.5),
      plot.subtitle = element_text(size = 9.2, colour = "grey30"),
      legend.position = "top"
    )

  # Session-by-session paired delta ELPD per vote
  sess_diff_df <- bind_rows(lapply(cand_keys, function(ck) {
    tibble(
      model   = loo_list[[ck]]$model,
      session = votes$session_num,
      year    = 1945L + votes$session_num,
      d_i     = loo_list[[ck]]$elpd_loo_i - bsv_elpd
    ) %>%
      group_by(model, session, year) %>%
      summarise(
        mean_diff = mean(d_i),
        se_mean   = sd(d_i) / sqrt(n()),
        n_votes   = n(),
        .groups   = "drop"
      )
  })) %>%
    mutate(model = factor(model, levels = c("idealstan RW (MAR)", "idealstan GP (MAR)", "idealstan GP Matern 5/2 (MAR)")))

  n_sess_tot <- n_distinct(sess_diff_df$session)
  win_parts <- vapply(cand_keys, function(ck) {
    mlbl <- loo_list[[ck]]$model
    n_win <- sum(sess_diff_df$mean_diff[sess_diff_df$model == mlbl] > 0)
    sprintf("%s beats BSV in %d/%d sessions", gsub(" \\(MAR\\)$", "", mlbl), n_win, n_sess_tot)
  }, character(1))

  p_bot <- ggplot(sess_diff_df, aes(x = year, y = mean_diff, colour = model, fill = model)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.5) +
    geom_vline(xintercept = 1990, linetype = "dotted", colour = "grey55") +
    geom_ribbon(aes(ymin = mean_diff - 1.96 * se_mean, ymax = mean_diff + 1.96 * se_mean),
                alpha = 0.16, colour = NA) +
    geom_line(linewidth = 0.85, alpha = 0.92) +
    scale_colour_manual(values = model_pal) +
    scale_fill_manual(values = model_pal, guide = "none") +
    labs(
      title = "B. Session-by-Session Predictive Advantage per Vote (1946-2023)",
      subtitle = paste0("Mean delta ELPD_LOO per vote (+/- 95% CI); ", paste(win_parts, collapse = ", ")),
      x = "UNGA Session Year",
      y = expression("Mean " * Delta * "ELPD"[LOO] ~ "per Vote"),
      colour = NULL
    ) +
    theme_minimal(base_size = 10.5) +
    theme(
      plot.title = element_text(face = "bold", size = 11.5),
      plot.subtitle = element_text(size = 9.2, colour = "grey30"),
      legend.position = "none"
    )

  # Combine Top + Bottom cleanly using base grid viewports (zero extra pkg deps)
  png(file.path(outdir, "fig9_mar_loo_comparison.png"), width = 11.2, height = 8.8, units = "in", res = 220)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1, heights = grid::unit(c(1.12, 1.0), "null"))))
  print(p_top, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p_bot, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  dev.off()
}

# Plot B (fig9b_mar_loo_by_session.png): Raw per-session mean ELPD_LOO per vote across all 3 MAR models
sess_elpd <- bind_rows(lapply(names(loo_list), function(k) {
  tibble(
    model      = loo_list[[k]]$model,
    session    = votes$session_num,
    year       = 1945L + votes$session_num,
    elpd_loo_i = loo_list[[k]]$elpd_loo_i
  ) %>%
    group_by(model, session, year) %>%
    summarise(mean_elpd = mean(elpd_loo_i), n_votes = n(), .groups = "drop")
}))

p_loo <- ggplot(sess_elpd, aes(x = year, y = mean_elpd, colour = model)) +
  geom_line(linewidth = 0.85, alpha = 0.9) +
  geom_vline(xintercept = 1990, linetype = "dotted", colour = "grey55") +
  scale_colour_manual(values = model_pal) +
  labs(
    title = "Out-of-Sample Predictive Fit by UNGA Session (Exact PSIS-LOO)",
    subtitle = "Mean leave-one-out expected log predictive density per vote on identical MAR roll calls (higher = better)",
    x = "UNGA Session Year",
    y = "Mean ELPD_LOO per Vote",
    colour = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(file.path(outdir, "fig9b_mar_loo_by_session.png"), p_loo, width = 10.5, height = 5.4, dpi = 220)
cat(sprintf("\nSaved PSIS-LOO table and figures (fig9_mar_loo_comparison.png, fig9b_mar_loo_by_session.png) to %s/\n", outdir))
