#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 08b_compute_mar_pcc_loo.R
#
# Computes 100% exact out-of-sample PSIS-LOO modal classification accuracy
# (% Votes Correctly Classified, PCC_LOO) and expected out-of-sample probability
# on the exact same 783,545 MAR UNGA votes across:
#   1. idealstan RW (MAR)
#   2. idealstan GP (MAR)
#   3. Re-estimated Voeten BSV (2017) Probit RW (MAR)
#
# Key mathematical acceleration (zero approximation):
#   - For all 2-category votes: modal LOO class == y_i iff exp(elpd_loo_i) > 0.5.
#   - For 3-category votes with exp(elpd_loo_i) > 0.5: guaranteed correct (1).
#   - For 3-category votes with exp(elpd_loo_i) < 1/3: guaranteed incorrect (0).
#   - Only the ~3.1%-3.5% of votes with 1/3 <= exp(elpd_loo_i) <= 0.5 require
#     evaluating all 3 category probabilities weighted by exact PSIS-LOO
#     importance weights, resolving all 783,545 votes in ~1 minute locally.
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
  library(readr)
  library(tibble)
})

data_rds          <- "data/unga/unga_merged_1946_2023.rds"
gp_fit_path       <- "unga_replication/results/grace/gp/unga_full_grmmix_mar_indep_gp_mcmc_fit.rds"
gp_mat52_fit_path <- "unga_replication/results/grace/gp/unga_full_grmmix_mar_indep_gpmatern52_mcmc_fit.rds"
rw_fit_path       <- "unga_replication/results/grace/rw/unga_full_grmmix_mar_indep_rw_mcmc_fit.rds"
bsv_fit_path      <- "unga_replication/results/grace/voeten_bsv/unga_full_bsv2017_mar_mcmc_fit.rds"
cache_dir    <- "unga_replication/results/grace/loo_cache"
outdir       <- "unga_replication/plots/grace"
cpp_file     <- "unga_replication/loo_ll_chunk.cpp"
chunk_size   <- 2000L
ncores       <- max(1L, min(8L, parallel::detectCores() - 1L))

Rcpp::sourceCpp(cpp_file)

# 1. Canonical MAR observation table (identical ordering to 08_compare_mar_loo.R)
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
is3   <- votes$n_cats == 3L
cat(sprintf("Canonical MAR panel: N = %s votes (%s 3-cat, %s 2-cat)\n",
            format(N_obs, big.mark = ","),
            format(sum(is3), big.mark = ","),
            format(sum(!is3), big.mark = ",")))

# Compute baseline modal accuracy per item (for APRE reference)
item_modal_tbl <- votes %>%
  count(bridged_item_id, outcome_ord) %>%
  group_by(bridged_item_id) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(bridged_item_id, modal_outcome = outcome_ord)
votes <- left_join(votes, item_modal_tbl, by = "bridged_item_id")
votes$modal_correct <- as.integer(votes$outcome_ord == votes$modal_outcome)

# Helper: resolve ambiguous 3-cat votes using exact PSIS-LOO weights
resolve_ambig_psis <- function(amb_idx, chain_id, cat3_fn, y_vec_all, elpd_loo_all, label) {
  n_amb <- length(amb_idx)
  correct_amb <- logical(n_amb)
  max_err_elpd <- 0.0
  n_chunks <- ceiling(n_amb / chunk_size)
  t0 <- Sys.time()

  for (ci in seq_len(n_chunks)) {
    i0 <- (ci - 1L) * chunk_size + 1L
    i1 <- min(n_amb, ci * chunk_size)
    pos <- i0:i1
    idx <- amb_idx[pos]

    c3 <- cat3_fn(idx)
    ll <- c3$ll_obs
    r_eff <- loo::relative_eff(exp(ll), chain_id = chain_id, cores = ncores)
    ps <- suppressWarnings(loo::psis(-ll, r_eff = r_eff, cores = ncores))
    # Normalized PSIS-LOO importance weights [S x M], columns sum to 1
    w <- weights(ps, normalize = TRUE, log = FALSE)

    p1_loo <- colSums(w * c3$p1)
    p2_loo <- colSums(w * c3$p2)
    p3_loo <- colSums(w * c3$p3)
    pmat   <- cbind(p1_loo, p2_loo, p3_loo)

    y_sub  <- y_vec_all[idx]
    p_obs  <- pmat[cbind(seq_along(y_sub), y_sub)]
    # Self-check: log(p_obs) must match cached elpd_loo_i to ~1e-6!
    err_c  <- max(abs(log(p_obs) - elpd_loo_all[idx]))
    if (err_c > max_err_elpd) max_err_elpd <- err_c

    p_max  <- apply(pmat, 1, max)
    correct_amb[pos] <- (p_obs >= p_max - 1e-12)
  }

  elap <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("  [%s] resolved %d ambiguous 3-cat votes in %.1f s | max |log(p_obs) - elpd_loo| = %.2e\n",
              label, n_amb, elap, max_err_elpd))
  correct_amb
}

# Exact PCC_LOO for an idealstan MAR model
compute_idealstan_pcc <- function(fit_path, model_key, model_label) {
  pcc_cache <- file.path(cache_dir, paste0(model_key, "_pcc_loo.rds"))
  loo_res   <- readRDS(file.path(cache_dir, paste0(model_key, "_loo_obs.rds")))
  if (file.exists(pcc_cache)) {
    cat(sprintf("Loading cached PCC_LOO for %s\n", model_label))
    return(readRDS(pcc_cache))
  }

  cat(sprintf("\n=== Resolving exact PSIS-LOO PCC for %s ===\n", model_label))
  p_loo   <- exp(loo_res$elpd_loo_i)
  amb_idx <- which(is3 & p_loo >= 1/3 & p_loo <= 0.5)
  correct <- (!is3 & p_loo > 0.5) | (is3 & p_loo > 0.5)

  fit <- readRDS(fit_path)
  td  <- fit@this_data
  sm  <- fit@score_data@score_matrix
  era_sessions <- sort(unique(votes$session_num))
  sm_session   <- era_sessions[as.integer(sm$time_id)]
  sm_key       <- paste(as.character(sm$person_id), sm_session, as.character(sm$item_id), sep = "|")
  ord_to_canon <- match(votes$obs_key, sm_key)
  stopifnot(!any(is.na(ord_to_canon)))

  ll_canon   <- td$ll[ord_to_canon]
  bb_canon   <- td$bb[ord_to_canon]
  time_canon <- td$time[ord_to_canon]
  y_canon    <- td$Y_int[ord_to_canon]
  stopifnot(all(td$mm[ord_to_canon][amb_idx] == 5L))

  extract_mat <- function(var_name) {
    da <- posterior::as_draws_array(fit@stan_samples$draws(var_name))
    dims <- dim(da)
    mat <- matrix(NA_real_, nrow = dims[1] * dims[2], ncol = dims[3])
    for (ch in seq_len(dims[2])) {
      mat[((ch - 1L) * dims[1] + 1L):(ch * dims[1]), ] <- da[, ch, ]
    }
    list(mat = mat, n_iter = dims[1], n_chains = dims[2], vars = dimnames(da)[[3]])
  }

  sig_obj <- extract_mat("sigma_reg_full")
  bi_obj  <- extract_mat("B_int_free")
  grm_obj <- extract_mat("steps_votes_grm3")
  ltv_obj <- extract_mat("L_tp1_var")

  S        <- nrow(sig_obj$mat)
  chain_id <- rep(seq_len(sig_obj$n_chains), each = sig_obj$n_iter)
  T_n      <- td$`T`
  P_n      <- td$num_legis
  J_n      <- td$num_bills

  grm_cn <- grm_obj$vars
  j_idx  <- as.integer(sub("^steps_votes_grm3\\[([0-9]+),.*$", "\\1", grm_cn))
  k_idx  <- as.integer(sub("^steps_votes_grm3\\[[0-9]+,([0-9]+)\\]$", "\\1", grm_cn))
  c1_mat <- matrix(0.0, nrow = S, ncol = J_n)
  c2_mat <- matrix(0.0, nrow = S, ncol = J_n)
  c1_mat[, j_idx[k_idx == 1L]] <- grm_obj$mat[, k_idx == 1L]
  c2_mat[, j_idx[k_idx == 2L]] <- grm_obj$mat[, k_idx == 2L]
  rm(grm_obj)

  ltv_cn <- ltv_obj$vars
  t_idx  <- as.integer(sub("^L_tp1_var\\[([0-9]+),.*$", "\\1", ltv_cn))
  p_idx  <- as.integer(sub("^L_tp1_var\\[[0-9]+,([0-9]+)\\]$", "\\1", ltv_cn))
  lt_mat <- matrix(0.0, nrow = S, ncol = P_n * T_n)
  lt_mat[, (p_idx - 1L) * T_n + t_idx] <- ltv_obj$mat
  rm(ltv_obj)

  if (td$time_proc == 2L && T_n < td$center_cutoff) {
    tv_obj <- extract_mat("time_var_free")
    tv_mat <- tv_obj$mat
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

  cs_col0 <- as.integer((ll_canon - 1L) * T_n + (time_canon - 1L))
  item0   <- as.integer(bb_canon - 1L)
  y_i     <- as.integer(y_canon)

  correct[amb_idx] <- resolve_ambig_psis(
    amb_idx = amb_idx, chain_id = chain_id,
    cat3_fn = function(idx) {
      idealstan_mar_cat3_chunk_cpp(
        lt_mat = lt_mat, sigma_mat = sig_obj$mat, b_int_mat = bi_obj$mat,
        c1_mat = c1_mat, c2_mat = c2_mat,
        cs_col = cs_col0[idx], item0 = item0[idx], y_chunk = y_i[idx]
      )
    },
    y_vec_all = y_i, elpd_loo_all = loo_res$elpd_loo_i, label = model_label
  )

  out <- list(model = model_label, correct_loo_i = as.logical(correct))
  saveRDS(out, pcc_cache, compress = "xz")
  out
}

# Exact PCC_LOO for Re-estimated Voeten BSV (2017) Probit RW
compute_bsv_pcc <- function(fit_path, model_key = "bsv2017_mar",
                            model_label = "Re-estimated Voeten BSV (2017) (MAR)") {
  pcc_cache <- file.path(cache_dir, paste0(model_key, "_pcc_loo.rds"))
  loo_res   <- readRDS(file.path(cache_dir, paste0(model_key, "_loo_obs.rds")))
  if (file.exists(pcc_cache)) {
    cat(sprintf("Loading cached PCC_LOO for %s\n", model_label))
    return(readRDS(pcc_cache))
  }

  cat(sprintf("\n=== Resolving exact PSIS-LOO PCC for %s ===\n", model_label))
  p_loo   <- exp(loo_res$elpd_loo_i)
  amb_idx <- which(is3 & p_loo >= 1/3 & p_loo <= 0.5)
  correct <- (!is3 & p_loo > 0.5) | (is3 & p_loo > 0.5)

  bfit <- readRDS(fit_path)
  cs_map   <- setNames(bfit$cs_tbl$cs_idx0,
                       paste(bfit$cs_tbl$country_id, bfit$cs_tbl$session_num, sep = "|"))
  item_map <- setNames(bfit$items_tbl$item_idx0, bfit$items_tbl$bridged_item_id)
  cs0_i    <- as.integer(unname(cs_map[paste(votes$country_id, votes$session_num, sep = "|")]))
  item0_i  <- as.integer(unname(item_map[votes$bridged_item_id]))
  yv_i     <- as.integer(votes$y_voeten)

  flatten_3d <- function(arr) {
    d <- dim(arr)
    mat <- matrix(NA_real_, nrow = d[1] * d[2], ncol = d[3])
    for (ch in seq_len(d[2])) {
      mat[((ch - 1L) * d[1] + 1L):(ch * d[1]), ] <- arr[, ch, ]
    }
    mat
  }
  d_th      <- dim(bfit$theta_arr)
  chain_id  <- rep(seq_len(d_th[2]), each = d_th[1])
  theta_mat <- flatten_3d(bfit$theta_arr)
  beta_mat  <- flatten_3d(bfit$beta_arr)
  g1_mat    <- flatten_3d(bfit$g1_arr)
  g2_mat    <- flatten_3d(bfit$g2_arr)
  rm(bfit); invisible(gc())

  correct[amb_idx] <- resolve_ambig_psis(
    amb_idx = amb_idx, chain_id = chain_id,
    cat3_fn = function(idx) {
      bsv2017_mar_cat3_chunk_cpp(
        theta_mat = theta_mat, beta_mat = beta_mat, g1_mat = g1_mat, g2_mat = g2_mat,
        cs0 = cs0_i[idx], item0 = item0_i[idx], y_voeten = yv_i[idx]
      )
    },
    y_vec_all = yv_i, elpd_loo_all = loo_res$elpd_loo_i, label = model_label
  )

  out <- list(model = model_label, correct_loo_i = as.logical(correct))
  saveRDS(out, pcc_cache, compress = "xz")
  out
}

pcc_list <- list(
  rw_mar  = compute_idealstan_pcc(rw_fit_path,  "rw_mar",      "idealstan RW (MAR)"),
  gp_mar  = compute_idealstan_pcc(gp_fit_path,  "gp_mar",      "idealstan GP (MAR)"),
  bsv_mar = compute_bsv_pcc(bsv_fit_path,       "bsv2017_mar", "Re-estimated Voeten BSV (2017) (MAR)")
)
loo_list <- list(
  rw_mar  = readRDS(file.path(cache_dir, "rw_mar_loo_obs.rds")),
  gp_mar  = readRDS(file.path(cache_dir, "gp_mar_loo_obs.rds")),
  bsv_mar = readRDS(file.path(cache_dir, "bsv2017_mar_loo_obs.rds"))
)
if (file.exists(gp_mat52_fit_path) && file.exists(file.path(cache_dir, "gp_matern52_mar_loo_obs.rds"))) {
  pcc_list[["gp_matern52_mar"]] <- compute_idealstan_pcc(gp_mat52_fit_path, "gp_matern52_mar", "idealstan GP Matern 5/2 (MAR)")
  loo_list[["gp_matern52_mar"]] <- readRDS(file.path(cache_dir, "gp_matern52_mar_loo_obs.rds"))
}
loo_list$bsv_mar$model <- "Re-estimated Voeten BSV (2017) (MAR)"

subsets <- list(
  all_1946_2023    = rep(TRUE, N_obs),
  cat3_only        = votes$n_cats == 3L,
  cat2_only        = votes$n_cats == 2L,
  voeten_1946_2019 = votes$vote_year <= 2019L,
  cold_war_pre90   = votes$vote_year < 1990L,
  modern_1990_23   = votes$vote_year >= 1990L
)

summarize_combined <- function(sub_name, mask) {
  n_sub <- sum(mask)
  base_pcc <- mean(votes$modal_correct[mask])

  tbl <- bind_rows(lapply(names(loo_list), function(k) {
    elpd <- loo_list[[k]]$elpd_loo_i[mask]
    ploo <- loo_list[[k]]$p_loo_i[mask]
    pk   <- loo_list[[k]]$pareto_k_i[mask]
    corr <- pcc_list[[k]]$correct_loo_i[mask]
    elpd_sum <- sum(elpd)
    elpd_se  <- sqrt(n_sub * var(elpd))
    pcc_m    <- mean(corr)
    pcc_se   <- sqrt(pcc_m * (1 - pcc_m) / n_sub)
    apre     <- (pcc_m - base_pcc) / (1 - base_pcc)
    tibble(
      subset         = sub_name,
      n_votes        = n_sub,
      model_key      = k,
      model          = loo_list[[k]]$model,
      elpd_loo       = elpd_sum,
      se_elpd_loo    = elpd_se,
      looic          = -2 * elpd_sum,
      se_looic       = 2 * elpd_se,
      p_loo          = sum(ploo),
      neg_log_score  = -mean(elpd),
      se_log_score   = sd(elpd) / sqrt(n_sub),
      pcc_loo        = 100 * pcc_m,
      se_pcc_loo     = 100 * pcc_se,
      apre_loo       = 100 * apre,
      mean_prob_loo  = 100 * mean(exp(elpd)),
      pct_k_gt07     = 100 * mean(pk > 0.7)
    )
  })) %>%
    arrange(desc(elpd_loo))

  best_key  <- tbl$model_key[1]
  best_elpd <- loo_list[[best_key]]$elpd_loo_i[mask]
  bsv_corr  <- pcc_list[["bsv_mar"]]$correct_loo_i[mask]

  tbl %>%
    mutate(
      elpd_diff = vapply(model_key, function(k) {
        if (k == best_key) 0 else sum(loo_list[[k]]$elpd_loo_i[mask] - best_elpd)
      }, numeric(1)),
      se_diff = vapply(model_key, function(k) {
        if (k == best_key) 0 else {
          d <- loo_list[[k]]$elpd_loo_i[mask] - best_elpd
          sqrt(n_sub * var(d))
        }
      }, numeric(1)),
      rel_kl_vote    = -elpd_diff / n_sub,
      se_rel_kl_vote = se_diff / n_sub,
      looic_diff     = -2 * elpd_diff,
      z_diff         = ifelse(se_diff > 0, elpd_diff / se_diff, 0),
      pcc_diff_vs_bsv = vapply(model_key, function(k) {
        100 * mean(pcc_list[[k]]$correct_loo_i[mask] - bsv_corr)
      }, numeric(1)),
      se_pcc_diff_bsv = vapply(model_key, function(k) {
        d <- as.numeric(pcc_list[[k]]$correct_loo_i[mask]) - as.numeric(bsv_corr)
        100 * sd(d) / sqrt(n_sub)
      }, numeric(1)),
      extra_votes_correct_vs_bsv = vapply(model_key, function(k) {
        sum(pcc_list[[k]]$correct_loo_i[mask]) - sum(bsv_corr)
      }, numeric(1)),
      baseline_modal_pcc = 100 * base_pcc
    )
}

full_tbl <- bind_rows(mapply(summarize_combined, names(subsets), subsets, SIMPLIFY = FALSE))
write_csv(full_tbl, file.path(outdir, "mar_psis_loo_pcc_comparison.csv"))
saveRDS(full_tbl, file.path(cache_dir, "mar_psis_loo_pcc_summary.rds"))

cat("\n==============================================================================\n")
cat("EXACT UNGA MAR PSIS-LOO, RELATIVE KL DIVERGENCE, AND % CORRECTLY CLASSIFIED\n")
cat("==============================================================================\n")
print(
  full_tbl %>%
    select(subset, n_votes, model, looic, rel_kl_vote, elpd_diff, se_diff,
           pcc_loo, se_pcc_loo, extra_votes_correct_vs_bsv, apre_loo, mean_prob_loo) %>%
    mutate(
      looic = round(looic, 0),
      rel_kl_vote = round(rel_kl_vote, 5),
      elpd_diff = round(elpd_diff, 1),
      se_diff = round(se_diff, 1),
      pcc_loo = round(pcc_loo, 2),
      se_pcc_loo = round(se_pcc_loo, 3),
      apre_loo = round(apre_loo, 2),
      mean_prob_loo = round(mean_prob_loo, 2)
    ),
  n = 30, width = 180
)
