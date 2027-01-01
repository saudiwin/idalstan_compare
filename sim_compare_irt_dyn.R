#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# sim_compare_irt_dyn.R
#
# Dynamic IRT ideal point simulation comparing:
#   - idealstan >= 1.1 (HMC MCMC, Pathfinder, Laplace) with:
#       * discrim_corr = FALSE  (uncorrelated observed & missingness discrims)
#       * discrim_corr = TRUE   (Gaussian-copula correlated discriminations;
#                                only when missingness == TRUE & FIT_DISCRIM_CORR == 1)
#   - MCMCpack::MCMCdynamicIRT1d
#   - emIRT::dynIRT
#
# When missingness == TRUE and INCLUDE_MISS_ITEMS == 1, the non-idealstan models
# (MCMCpack, emIRT) are fit TWICE on every simulated dataset in a
# paired design:
#   1. Observed-only (naive MAR): absences coded as NA / 0 (missing).
#   2. Augmented with missingness indicator items ("*_miss"): for every item j
#      with non-constant missingness, append an additional binary item equal to
#      1 if the person is absent on item j and 0 if present (coded +1/-1 in
#      emIRT::dynIRT), assigned to item j's time period and sorted by session.
#
# Configuration via environment variables OR KEY=VALUE command-line arguments
# (defaults in parentheses):
#   NSIMS               (20)
#   TIMEPOINTS          (10)
#   NPERSON             (60)
#   NITEM               (100)
#   TIMESD              (0.25)
#   TRUECOEF            (0.025)
#   TIMEPROC            ("random"; one of "random", "GP", "splines", "AR")
#   MISSING             (1; 0 = complete data, 1 = non-ignorable missingness)
#   DISCRIM_CORR        (0; true copula correlation in id_sim_gen(), e.g. 0, 0.5, 0.8)
#   INCLUDE_MISS_ITEMS  (1; fit *_miss doubled-item variants of non-idealstan models)
#   FIT_DISCRIM_CORR    (1; fit *_corr discrim_corr=TRUE idealstan variants)
#   DISCRIM_CORR_ETA    (2; Beta(eta, eta) prior on (discrim_rho + 1)/2)
#   RUN_MODELS          ("all"; or comma-separated subset of
#                        "mcmcpack,idealstan,emirt")
#   ITER                (1; simulation grid row / job ID)
#   SEED                (20261222; base RNG seed, offset by ITER & task_id)
#   OUTDIR              ("data/sim_v2"; output directory for RDS files)
#   SAVE_PREFIX         ("sim_models_iter")
#   CORES_PER_TASK      (4; within-chain Stan threads / bootstrap cores)
#   NWORKERS            (auto: min(NSIMS, max(1, floor((detectCores()-1)/CORES_PER_TASK))))
#   NCHAINS             (1; idealstan chains)
#   NITERS              (1000; idealstan post-warmup draws)
#   WARMUP              (500; idealstan warmup draws)
#   MCMC_BURNIN         (20000; MCMCdynamicIRT1d burnin)
#   MCMC_ITER           (40000; MCMCdynamicIRT1d sampling iterations)
#   MCMC_THIN           (20; MCMCdynamicIRT1d thinning)
#   N_BOOT              (200; parametric bootstrap reps for emIRT)
#   COMPUTE_LOO         (1; compute exact PSIS-LOO & WAIC on shared obs & joint data)
#   LOO_CHUNK_SIZE      (4000; obs per chunk for memory-safe PSIS-LOO)
#   EMIRT_LOO_DRAWS     (1000; variational posterior draws for emIRT PSIS-LOO)
#   CMDSTAN_PATH        ("" -> default cmdstanr::cmdstan_path())
# ------------------------------------------------------------------------------

# Ensure user R library (e.g. R_LIBS_USER on FASTER or macOS) is searched first
r_libs_user <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(r_libs_user) && dir.exists(r_libs_user)) {
  .libPaths(unique(c(r_libs_user, .libPaths())))
}

suppressPackageStartupMessages({
  library(parallel)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(stringr)
  library(posterior)
  library(cmdstanr)
  library(idealstan)
})

options(cmdstanr_warn_inits = FALSE)

# ------------------------------------------------------------------------------
# 1. Read configuration (CLI KEY=VALUE overrides environment variables)
# ------------------------------------------------------------------------------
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
env_num <- function(name, default) {
  if (!is.null(cli_map[[name]]) && nzchar(cli_map[[name]])) return(as.numeric(cli_map[[name]]))
  v <- Sys.getenv(name, unset = "")
  if (nzchar(v)) as.numeric(v) else default
}
env_int <- function(name, default) as.integer(env_num(name, default))
env_lgl <- function(name, default) {
  v <- if (!is.null(cli_map[[name]]) && nzchar(cli_map[[name]])) cli_map[[name]] else Sys.getenv(name, unset = "")
  if (!nzchar(v)) return(default)
  tolower(v) %in% c("1", "true", "t", "yes", "y")
}

n_sims             <- env_int("NSIMS", 20L)
time_points        <- env_int("TIMEPOINTS", 10L)
n_persons          <- env_int("NPERSON", 60L)
n_items            <- env_int("NITEM", 100L)
time_sd_input      <- env_num("TIMESD", 0.25)
true_coef          <- env_num("TRUECOEF", 0.025)
time_process       <- env_str("TIMEPROC", "random")
missingness        <- env_lgl("MISSING", TRUE)
true_discrim_corr  <- env_num("DISCRIM_CORR", 0)
include_miss_items <- env_lgl("INCLUDE_MISS_ITEMS", TRUE)
fit_discrim_corr   <- env_lgl("FIT_DISCRIM_CORR", TRUE)
discrim_corr_eta   <- env_num("DISCRIM_CORR_ETA", 2)
run_models_str     <- tolower(env_str("RUN_MODELS", "all"))
sim_iter           <- env_int("ITER", 1L)
base_seed          <- env_int("SEED", 20261222L)
outdir             <- env_str("OUTDIR", "data/sim_v2")
save_prefix        <- env_str("SAVE_PREFIX", "sim_models_iter")
cores_per_task     <- env_int("CORES_PER_TASK", 4L)
n_chains           <- env_int("NCHAINS", 1L)
n_iters            <- env_int("NITERS", 1000L)
n_warmup           <- env_int("WARMUP", 500L)
mcmc_burnin        <- env_int("MCMC_BURNIN", 20000L)
mcmc_iter          <- env_int("MCMC_ITER", 40000L)
mcmc_thin          <- env_int("MCMC_THIN", 20L)
n_boot             <- env_int("N_BOOT", 200L)
compute_loo        <- env_lgl("COMPUTE_LOO", TRUE)
loo_chunk_size     <- env_int("LOO_CHUNK_SIZE", 4000L)
emirt_loo_draws    <- env_int("EMIRT_LOO_DRAWS", 1000L)
gp_kernel          <- env_str("GP_KERNEL", "exp_quad")
cmdstan_path_user  <- env_str("CMDSTAN_PATH", "")

stopifnot(time_process %in% c("random", "GP", "splines", "AR"))
stopifnot(gp_kernel %in% c("exp_quad", "matern52"))
stopifnot(abs(true_discrim_corr) < 1)

if (!missingness) {
  true_discrim_corr  <- 0
  include_miss_items <- FALSE
  fit_discrim_corr   <- FALSE
}

if (nzchar(cmdstan_path_user)) {
  cmdstanr::set_cmdstan_path(cmdstan_path_user)
}

# Verify idealstan >= 1.1 when discrim_corr is simulated or estimated
pkg_ver <- packageVersion("idealstan")
if ((fit_discrim_corr || true_discrim_corr != 0) && pkg_ver < "1.1") {
  stop("discrim_corr requires idealstan >= 1.1 (found ", pkg_ver, ").")
}

# Parse active model groups
all_groups <- c("mcmcpack", "idealstan", "emirt")
if (run_models_str == "all") {
  active_groups <- all_groups
} else {
  active_groups <- trimws(strsplit(run_models_str, ",", fixed = TRUE)[[1]])
  bad_groups <- setdiff(active_groups, all_groups)
  if (length(bad_groups) > 0) {
    stop("Unknown RUN_MODELS entries: ", paste(bad_groups, collapse = ", "))
  }
}

# Load optional model packages and warn/skip cleanly if unavailable
load_optional_pkg <- function(pkg, group_name) {
  if (!(group_name %in% active_groups)) return(FALSE)
  if (!requireNamespace(pkg, quietly = TRUE)) {
    warning(sprintf("Package '%s' is not installed; skipping '%s' models.", pkg, group_name))
    return(FALSE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  TRUE
}

has_mcmcpack  <- load_optional_pkg("MCMCpack", "mcmcpack")
has_emirt     <- load_optional_pkg("emIRT", "emirt")
has_idealstan <- ("idealstan" %in% active_groups)
has_loo       <- compute_loo && requireNamespace("loo", quietly = TRUE)
if (compute_loo && !has_loo) {
  warning("Package 'loo' is not installed; skipping PSIS-LOO / WAIC computation.")
}

# Re-attach dplyr on top of the search path so MASS (pulled in by MCMCpack)
# cannot mask dplyr::select() or dplyr::filter().
if ("package:dplyr" %in% search()) {
  detach("package:dplyr", unload = FALSE, character.only = TRUE)
}
suppressPackageStartupMessages(library(dplyr))

# Parallelism
slurm_cpus <- suppressWarnings(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", unset = NA)))
total_cores <- if (!is.na(slurm_cpus) && slurm_cpus > 0L) slurm_cpus else max(1L, detectCores() - 1L)
default_workers <- max(1L, min(n_sims, as.integer(floor(total_cores / cores_per_task))))
num_workers <- env_int("NWORKERS", default_workers)
num_workers <- max(1L, min(n_sims, num_workers))

cat("==============================================================================\n")
cat("Dynamic IRT Simulation Comparison (sim_compare_irt_dyn.R)\n")
cat(sprintf("  ITER = %d | NSIMS = %d | NPERSON = %d | NITEM = %d | T = %d\n",
            sim_iter, n_sims, n_persons, n_items, time_points))
cat(sprintf("  TIMEPROC = %s%s | TIMESD = %g | TRUECOEF = %g\n",
            time_process, if (time_process == "GP") sprintf(" (gp_kernel=%s)", gp_kernel) else "",
            time_sd_input, true_coef))
cat(sprintf("  MISSING = %s | DISCRIM_CORR = %g | INCLUDE_MISS_ITEMS = %s | FIT_DISCRIM_CORR = %s\n",
            missingness, true_discrim_corr, include_miss_items, fit_discrim_corr))
cat(sprintf("  Active groups: idealstan=%s, emIRT=%s, MCMCpack=%s | PSIS-LOO=%s\n",
            has_idealstan, has_emirt, has_mcmcpack, has_loo))
cat(sprintf("  idealstan = %s | CmdStan = %s | cores = %d (workers=%d x cores_per_task=%d)\n",
            as.character(pkg_ver), as.character(cmdstanr::cmdstan_version()),
            total_cores, num_workers, cores_per_task))
cat(sprintf("  OUTDIR = %s | SEED = %d\n", outdir, base_seed))
cat("==============================================================================\n")

# ------------------------------------------------------------------------------
# 2. Verify non-centered Gaussian copula support in idealstan
# ------------------------------------------------------------------------------
# saudiwin/idealstan#49 replaces the centered Gaussian copula with a non-centered
# parameterization (sigma_abs_uncorr + z_abs_raw) and native interior inits in
# .init_stan(), eliminating L-BFGS funnel crashes in Laplace/Pathfinder.
if (has_idealstan && pkg_ver >= "1.1") {
  stan_map_file <- system.file("stan_files", "irt_standard_map.stan", package = "idealstan")
  stan_spl_file <- system.file("stan_files", "chunks", "l_splines_map.stan", package = "idealstan")
  has_ncp_copula <- nzchar(stan_map_file) && file.exists(stan_map_file) &&
    any(grepl("z_abs_raw", readLines(stan_map_file, warn = FALSE), fixed = TRUE))
  has_spline_lfull <- nzchar(stan_spl_file) && file.exists(stan_spl_file) &&
    any(grepl("mean(sp)", readLines(stan_spl_file, warn = FALSE), fixed = TRUE))
  if (has_spline_lfull) {
    cat("  idealstan person pinning: splines L_full anchor & AR(1) prior detected (PR #52)\n")
  } else if (time_process %in% c("splines", "AR")) {
    stop(
      "Installed idealstan does not include saudiwin/idealstan#52 (splines L_full person pinning ",
      "and AR(1) initial-state prior). Merge PRs #49 and #52 into master and reinstall idealstan ",
      "(e.g. REINSTALL_IDEALSTAN=1 IDEALSTAN_REF=master Rscript sim_faster/00_setup_faster_sim_env.R).",
      call. = FALSE
    )
  }
  if (has_ncp_copula) {
    cat("  idealstan copula: non-centered (z_abs_raw detected)\n")
  } else if (fit_discrim_corr) {
    warning(
      "Installed idealstan uses the legacy centered Gaussian copula; laplace_corr and ",
      "pathfinder_corr may fail or collapse. Reinstall idealstan from ",
      "saudiwin/idealstan (PR #49: fix/non-centered-discrim-corr) and recompile ",
      "irt_standard_map.stan.",
      call. = FALSE
    )
    orig_init_stan <- get(".init_stan", envir = asNamespace("idealstan"))
    patched_init_stan <- function(chain_id = NULL, this_data = NULL) {
      out <- orig_init_stan(chain_id = chain_id, this_data = this_data)
      if (isTRUE(this_data$pos_discrim == 0) && isTRUE(this_data$num_corr > 0)) {
        J <- this_data$num_bills
        u_reg <- pmin(pmax(stats::rbeta(J, this_data$discrim_reg_scale, this_data$discrim_reg_shape), 0.05), 0.95)
        u_abs <- pmin(pmax(stats::rbeta(J, this_data$discrim_abs_scale, this_data$discrim_abs_shape), 0.05), 0.95)
        out$sigma_reg_free <- this_data$discrim_reg_lb + u_reg * this_data$discrim_reg_upb
        out$sigma_abs_free <- this_data$discrim_miss_lb + u_abs * this_data$discrim_miss_upb
        out$discrim_rho <- array(0.0, dim = 1L)
        if (isTRUE(this_data$const_type == 2)) {
          orig_out <- orig_init_stan(chain_id = chain_id, this_data = this_data)
          pin_idx <- c(this_data$restrict_high, this_data$restrict_low)
          out$sigma_reg_free[pin_idx] <- orig_out$sigma_reg_free[pin_idx]
        }
      }
      out
    }
    utils::assignInNamespace(".init_stan", patched_init_stan, ns = "idealstan")
  }
}

# ------------------------------------------------------------------------------
# 3. Helper functions
# ------------------------------------------------------------------------------
get_gbeta_shapes <- function(y, a = -1, b = +1, phi = 750, return = "alpha") {
  x <- (y - a) / (b - a)
  x <- pmin(pmax(x, 1e-4), 1 - 1e-4)
  if (return == "alpha") phi * x else phi * (1 - x)
}

elapsed_secs <- function(t0) {
  as.numeric(difftime(Sys.time(), t0, units = "secs"))
}

# Memory-safe chunked exact PSIS-LOO + WAIC helper (cores = 1L so it never
# nested-forks inside parallel::mclapply workers).
empty_loo_summary <- function() {
  list(
    n            = NA_integer_,
    elpd_loo     = NA_real_,
    se_elpd_loo  = NA_real_,
    looic        = NA_real_,
    p_loo        = NA_real_,
    waic         = NA_real_,
    p_waic       = NA_real_,
    pareto_k_bad = NA_real_,
    mean_elpd    = NA_real_,
    elpd_i       = NULL
  )
}

compute_loo_chunked <- function(N_cells, chain_id = NULL, chunk_size = loo_chunk_size, ll_fn) {
  if (!has_loo || is.null(N_cells) || N_cells < 2L) return(empty_loo_summary())
  tryCatch({
    elpd_i <- numeric(N_cells)
    ploo_i <- numeric(N_cells)
    pk_i   <- numeric(N_cells)
    lppd_i <- numeric(N_cells)
    pw_i   <- numeric(N_cells)

    n_chunks <- ceiling(N_cells / chunk_size)
    for (ci in seq_len(n_chunks)) {
      i0  <- (ci - 1L) * chunk_size + 1L
      i1  <- min(N_cells, ci * chunk_size)
      idx <- i0:i1

      ll <- ll_fn(idx)
      ll[!is.finite(ll)] <- -700
      ll <- pmax(ll, -700)

      m_max       <- apply(ll, 2L, max)
      lppd_i[idx] <- m_max + log(colMeans(exp(sweep(ll, 2L, m_max, "-"))))
      pw_i[idx]   <- apply(ll, 2L, var)

      r_eff <- if (!is.null(chain_id)) {
        loo::relative_eff(exp(ll), chain_id = chain_id, cores = 1L)
      } else {
        NA
      }
      lc <- suppressWarnings(loo::loo(ll, r_eff = r_eff, cores = 1L))
      elpd_i[idx] <- lc$pointwise[, "elpd_loo"]
      ploo_i[idx] <- lc$pointwise[, "p_loo"]
      pk_i[idx]   <- lc$diagnostics$pareto_k
    }

    elpd_sum <- sum(elpd_i)
    list(
      n            = as.integer(N_cells),
      elpd_loo     = elpd_sum,
      se_elpd_loo  = sqrt(N_cells * var(elpd_i)),
      looic        = -2 * elpd_sum,
      p_loo        = sum(ploo_i),
      waic         = -2 * sum(lppd_i - pw_i),
      p_waic       = sum(pw_i),
      pareto_k_bad = mean(pk_i > 0.7),
      mean_elpd    = elpd_sum / N_cells,
      elpd_i       = elpd_i
    )
  }, error = function(e) {
    message(sprintf("    LOO computation failed: %s", conditionMessage(e)))
    empty_loo_summary()
  })
}

# Paired pointwise ELPD difference and exact SE (matching loo::loo_compare)
paired_elpd_diff <- function(elpd_m, elpd_ref) {
  if (is.null(elpd_m) || is.null(elpd_ref) || length(elpd_m) != length(elpd_ref) || length(elpd_m) < 2L) {
    return(c(diff = NA_real_, se = NA_real_))
  }
  d <- elpd_m - elpd_ref
  if (!all(is.finite(d))) return(c(diff = NA_real_, se = NA_real_))
  if (all(d == 0)) return(c(diff = 0, se = 0))
  c(diff = sum(d), se = sqrt(length(d) * var(d)))
}

# Exact out-of-sample expected ROC-AUC in O(N log N) time (with tie handling).
# Reduces identically to Mann-Whitney U when w1 is binary 0/1, and equals the
# exact analytical out-of-sample ROC-AUC when w1 = true DGP probabilities.
compute_weighted_auc <- function(w1, score) {
  ok <- is.finite(w1) & is.finite(score)
  w1 <- w1[ok]
  score <- score[ok]
  if (length(w1) < 2L) return(NA_real_)
  w0 <- 1 - w1
  W1 <- sum(w1)
  W0 <- sum(w0)
  if (W1 <= 0 || W0 <= 0) return(NA_real_)
  ord <- order(score)
  s   <- score[ord]
  w1s <- w1[ord]
  w0s <- w0[ord]
  rle_s <- rle(s)
  if (length(rle_s$lengths) < length(s)) {
    grp <- rep(seq_along(rle_s$lengths), rle_s$lengths)
    w1g <- as.numeric(rowsum(w1s, grp, reorder = FALSE))
    w0g <- as.numeric(rowsum(w0s, grp, reorder = FALSE))
  } else {
    w1g <- w1s
    w0g <- w0s
  }
  cum_w0 <- cumsum(w0g)
  below  <- c(0, cum_w0[-length(cum_w0)])
  sum(w1g * (below + 0.5 * w0g)) / (W1 * W0)
}

# Exact oracle out-of-sample ELPD, KL divergence, PCC, and ROC-AUC from true
# DGP probabilities (free of variational PSIS-LOO p_loo under-dispersion bias)
empty_oracle_summary <- function() {
  list(
    oracle_elpd_obs   = NA_real_,
    kl_div_obs        = NA_real_,
    pcc_obs           = NA_real_,
    auc_obs           = NA_real_,
    oracle_elpd_joint = NA_real_,
    kl_div_joint      = NA_real_,
    pcc_joint         = NA_real_,
    auc_abs           = NA_real_
  )
}

compute_oracle_obs <- function(p_true, prob_fn, chunk_size = loo_chunk_size) {
  N_c <- length(p_true)
  if (!has_loo || N_c < 2L || any(!is.finite(p_true))) {
    return(c(elpd = NA_real_, kl = NA_real_, pcc = NA_real_, auc = NA_real_))
  }
  tryCatch({
    p_hat <- numeric(N_c)
    n_ch <- ceiling(N_c / chunk_size)
    for (ci in seq_len(n_ch)) {
      idx <- ((ci - 1L) * chunk_size + 1L):min(N_c, ci * chunk_size)
      p_hat[idx] <- prob_fn(idx)
    }
    eps <- 1e-12
    p_h <- pmin(pmax(p_hat, eps), 1 - eps)
    p_t <- pmin(pmax(p_true, eps), 1 - eps)
    elpd_o <- sum(p_t * log(p_h) + (1 - p_t) * log(1 - p_h))
    ceil_o <- sum(p_t * log(p_t) + (1 - p_t) * log(1 - p_t))
    pcc_o  <- mean(ifelse(p_hat >= 0.5, p_true, 1 - p_true))
    auc_o  <- compute_weighted_auc(p_true, p_hat)
    c(elpd = elpd_o, kl = (ceil_o - elpd_o) / N_c, pcc = pcc_o, auc = auc_o)
  }, error = function(e) c(elpd = NA_real_, kl = NA_real_, pcc = NA_real_, auc = NA_real_))
}

compute_oracle_joint <- function(q_true, p_true, prob_q_fn, prob_p_fn, chunk_size = loo_chunk_size) {
  N_c <- length(q_true)
  if (!has_loo || N_c < 2L || any(!is.finite(q_true)) || any(!is.finite(p_true))) {
    return(c(elpd = NA_real_, kl = NA_real_, pcc = NA_real_, auc_abs = NA_real_))
  }
  tryCatch({
    q_hat <- numeric(N_c)
    p_hat <- numeric(N_c)
    n_ch <- ceiling(N_c / chunk_size)
    for (ci in seq_len(n_ch)) {
      idx <- ((ci - 1L) * chunk_size + 1L):min(N_c, ci * chunk_size)
      q_hat[idx] <- prob_q_fn(idx)
      p_hat[idx] <- prob_p_fn(idx)
    }
    eps <- 1e-12
    q_h <- pmin(pmax(q_hat, eps), 1 - eps)
    p_h <- pmin(pmax(p_hat, eps), 1 - eps)
    q_t <- pmin(pmax(q_true, eps), 1 - eps)
    p_t <- pmin(pmax(p_true, eps), 1 - eps)
    elpd_j <- sum(
      q_t * log(q_h) + (1 - q_t) * log(1 - q_h) +
        (1 - q_t) * (p_t * log(p_h) + (1 - p_t) * log(1 - p_h))
    )
    ceil_j <- sum(
      q_t * log(q_t) + (1 - q_t) * log(1 - q_t) +
        (1 - q_t) * (p_t * log(p_t) + (1 - p_t) * log(1 - p_t))
    )
    hat_0  <- q_hat
    hat_1  <- (1 - q_hat) * (1 - p_hat)
    hat_2  <- (1 - q_hat) * p_hat
    true_0 <- q_true
    true_1 <- (1 - q_true) * (1 - p_true)
    true_2 <- (1 - q_true) * p_true
    pcc_j  <- mean(ifelse(
      hat_0 >= hat_1 & hat_0 >= hat_2, true_0,
      ifelse(hat_2 >= hat_1, true_2, true_1)
    ))
    auc_a  <- compute_weighted_auc(q_true, q_hat)
    c(elpd = elpd_j, kl = (ceil_j - elpd_j) / N_c, pcc = pcc_j, auc_abs = auc_a)
  }, error = function(e) c(elpd = NA_real_, kl = NA_real_, pcc = NA_real_, auc_abs = NA_real_))
}

empty_ess_summary <- function() {
  list(
    ess_bulk_median = NA_real_,
    ess_bulk_q10    = NA_real_,
    ess_bulk_min    = NA_real_,
    ess_tail_median = NA_real_,
    ess_per_sec     = NA_real_,
    ess_min_per_sec = NA_real_
  )
}

# Compute rank-normalized split bulk/tail ESS across all standardized
# person-time ideal points (for MCMC samplers: idealstan HMC and MCMCpack).
compute_ess_summary <- function(draws_mat, n_chains = 1L, elap_sec = NA_real_) {
  if (!requireNamespace("posterior", quietly = TRUE) ||
      is.null(draws_mat) || !is.matrix(draws_mat) ||
      nrow(draws_mat) < 8L || ncol(draws_mat) < 1L) {
    return(empty_ess_summary())
  }
  # Standardize each draw (row) to mean 0, SD 1 to match standardized ideal points
  rm <- rowMeans(draws_mat, na.rm = TRUE)
  rs <- apply(draws_mat, 1L, sd, na.rm = TRUE)
  rs[!is.finite(rs) | rs == 0] <- 1
  z_mat <- (draws_mat - rm) / rs

  S <- nrow(z_mat)
  P <- ncol(z_mat)
  nc <- max(1L, as.integer(n_chains))
  if (nc > 1L && (S %% nc == 0L)) {
    it_per_ch <- as.integer(S / nc)
    arr <- array(NA_real_, dim = c(it_per_ch, nc, P))
    for (ch in seq_len(nc)) {
      idx <- ((ch - 1L) * it_per_ch + 1L):(ch * it_per_ch)
      arr[, ch, ] <- z_mat[idx, , drop = FALSE]
    }
  } else {
    arr <- array(z_mat, dim = c(S, 1L, P))
  }

  eb <- apply(arr, 3L, function(x) {
    tryCatch(suppressWarnings(posterior::ess_bulk(x)), error = function(e) NA_real_)
  })
  et <- apply(arr, 3L, function(x) {
    tryCatch(suppressWarnings(posterior::ess_tail(x)), error = function(e) NA_real_)
  })
  eb_ok <- eb[is.finite(eb)]
  et_ok <- et[is.finite(et)]
  med_b <- if (length(eb_ok) > 0L) median(eb_ok) else NA_real_
  q10_b <- if (length(eb_ok) > 0L) unname(quantile(eb_ok, 0.10)) else NA_real_
  min_b <- if (length(eb_ok) > 0L) min(eb_ok) else NA_real_
  med_t <- if (length(et_ok) > 0L) median(et_ok) else NA_real_
  eps   <- if (is.finite(med_b) && is.finite(elap_sec) && elap_sec > 0) med_b / elap_sec else NA_real_
  meps  <- if (is.finite(min_b) && is.finite(elap_sec) && elap_sec > 0) min_b / elap_sec else NA_real_
  list(
    ess_bulk_median = med_b,
    ess_bulk_q10    = q10_b,
    ess_bulk_min    = min_b,
    ess_tail_median = med_t,
    ess_per_sec     = eps,
    ess_min_per_sec = meps
  )
}

make_placeholder_df <- function(person_time_grid, model_name, time_elapsed_sec,
                                uses_miss_items = FALSE, fits_discrim_corr = FALSE,
                                n_miss_items_added = NA_integer_) {
  out <- person_time_grid %>%
    mutate(
      model               = model_name,
      ideal_point         = NA_real_,
      ideal_point_high    = NA_real_,
      ideal_point_low     = NA_real_,
      time_elapsed        = as.difftime(time_elapsed_sec, units = "secs"),
      ess_bulk_median     = NA_real_,
      ess_bulk_q10        = NA_real_,
      ess_bulk_min        = NA_real_,
      ess_tail_median     = NA_real_,
      ess_per_sec         = NA_real_,
      ess_min_per_sec     = NA_real_,
      uses_miss_items     = uses_miss_items,
      fits_discrim_corr   = fits_discrim_corr,
      n_miss_items_added  = as.integer(n_miss_items_added),
      fit_failed          = TRUE,
      est_discrim_rho     = NA_real_,
      est_discrim_rho_low = NA_real_,
      est_discrim_rho_high = NA_real_,
      rho_in_interval     = NA_real_,
      cor_reg_discrim     = NA_real_,
      rmse_reg_discrim    = NA_real_,
      cor_abs_discrim     = NA_real_,
      rmse_abs_discrim    = NA_real_,
      n_obs_loo           = NA_integer_,
      elpd_loo_obs        = NA_real_,
      se_elpd_loo_obs     = NA_real_,
      looic_obs           = NA_real_,
      p_loo_obs           = NA_real_,
      waic_obs            = NA_real_,
      pareto_k_bad_obs    = NA_real_,
      mean_elpd_obs       = NA_real_,
      n_joint_loo         = NA_integer_,
      elpd_loo_joint      = NA_real_,
      se_elpd_loo_joint   = NA_real_,
      looic_joint         = NA_real_,
      p_loo_joint         = NA_real_,
      waic_joint          = NA_real_,
      pareto_k_bad_joint  = NA_real_,
      mean_elpd_joint     = NA_real_,
      elpd_loo_abs        = NA_real_,
      looic_abs           = NA_real_,
      mean_elpd_abs       = NA_real_,
      oracle_elpd_obs     = NA_real_,
      kl_div_obs          = NA_real_,
      pcc_obs             = NA_real_,
      auc_obs             = NA_real_,
      oracle_elpd_joint   = NA_real_,
      kl_div_joint        = NA_real_,
      pcc_joint           = NA_real_,
      auc_abs             = NA_real_,
      loo_bias_obs        = NA_real_,
      loo_bias_joint      = NA_real_
    )
  attr(out, "loo_pointwise") <- list(obs = NULL, joint = NULL, abs = NULL)
  out
}

# Compute sign-aligned item discrimination recovery metrics.
# `ideal_sign` (+1 or -1) aligns the estimated discriminations with the true
# latent orientation (flipping x -> -x flips both gamma and nu by -1).
compute_discrim_metrics <- function(est_reg = NULL, true_reg = NULL,
                                    est_abs = NULL, true_abs = NULL,
                                    ideal_sign = 1) {
  safe_cor <- function(a, b) {
    if (is.null(a) || is.null(b)) return(NA_real_)
    ok <- is.finite(a) & is.finite(b)
    if (sum(ok) < 3 || sd(a[ok]) == 0 || sd(b[ok]) == 0) return(NA_real_)
    cor(ideal_sign * a[ok], b[ok])
  }
  safe_rmse <- function(a, b) {
    if (is.null(a) || is.null(b)) return(NA_real_)
    ok <- is.finite(a) & is.finite(b)
    if (sum(ok) < 1) return(NA_real_)
    sqrt(mean((ideal_sign * a[ok] - b[ok])^2))
  }
  list(
    cor_reg_discrim  = safe_cor(est_reg, true_reg),
    rmse_reg_discrim = safe_rmse(est_reg, true_reg),
    cor_abs_discrim  = safe_cor(est_abs, true_abs),
    rmse_abs_discrim = safe_rmse(est_abs, true_abs)
  )
}

# Attach per-model scalar metadata (discrim recovery, discrim_rho, ESS, LOO, flags)
attach_model_meta <- function(df, true_ideal, uses_miss_items, fits_discrim_corr,
                              n_miss_items_added = NA_integer_,
                              est_reg = NULL, true_reg = NULL,
                              est_abs = NULL, true_abs = NULL,
                              rho_est = NA_real_, rho_lo = NA_real_, rho_hi = NA_real_,
                              true_rho = NA_real_,
                              loo_obs = NULL, loo_joint = NULL, loo_abs = NULL,
                              oracle_res = NULL, ess_res = NULL) {
  if (is.null(loo_obs))    loo_obs    <- empty_loo_summary()
  if (is.null(loo_joint))  loo_joint  <- empty_loo_summary()
  if (is.null(loo_abs))    loo_abs    <- empty_loo_summary()
  if (is.null(oracle_res)) oracle_res <- empty_oracle_summary()
  if (is.null(ess_res))    ess_res    <- empty_ess_summary()
  merged <- left_join(df, true_ideal %>% dplyr::select(person_id, time_id, true_ideal_point),
                      by = c("person_id", "time_id"))
  ideal_sign <- 1
  if (!all(is.na(merged$ideal_point))) {
    r_ip <- suppressWarnings(cor(merged$ideal_point, merged$true_ideal_point, use = "complete.obs"))
    if (is.finite(r_ip) && r_ip < 0) ideal_sign <- -1
  }
  dm <- compute_discrim_metrics(est_reg, true_reg, est_abs, true_abs, ideal_sign = ideal_sign)
  rho_cov <- if (is.finite(rho_lo) && is.finite(rho_hi) && is.finite(true_rho)) {
    as.numeric(true_rho >= rho_lo && true_rho <= rho_hi)
  } else {
    NA_real_
  }
  out <- df %>%
    mutate(
      uses_miss_items      = uses_miss_items,
      fits_discrim_corr    = fits_discrim_corr,
      n_miss_items_added   = as.integer(n_miss_items_added),
      fit_failed           = FALSE,
      ess_bulk_median      = ess_res$ess_bulk_median,
      ess_bulk_q10         = ess_res$ess_bulk_q10,
      ess_bulk_min         = ess_res$ess_bulk_min,
      ess_tail_median      = ess_res$ess_tail_median,
      ess_per_sec          = ess_res$ess_per_sec,
      ess_min_per_sec      = ess_res$ess_min_per_sec,
      est_discrim_rho      = rho_est,
      est_discrim_rho_low  = rho_lo,
      est_discrim_rho_high = rho_hi,
      rho_in_interval      = rho_cov,
      cor_reg_discrim      = dm$cor_reg_discrim,
      rmse_reg_discrim     = dm$rmse_reg_discrim,
      cor_abs_discrim      = dm$cor_abs_discrim,
      rmse_abs_discrim     = dm$rmse_abs_discrim,
      n_obs_loo            = loo_obs$n,
      elpd_loo_obs         = loo_obs$elpd_loo,
      se_elpd_loo_obs      = loo_obs$se_elpd_loo,
      looic_obs            = loo_obs$looic,
      p_loo_obs            = loo_obs$p_loo,
      waic_obs             = loo_obs$waic,
      pareto_k_bad_obs     = loo_obs$pareto_k_bad,
      mean_elpd_obs        = loo_obs$mean_elpd,
      n_joint_loo          = loo_joint$n,
      elpd_loo_joint       = loo_joint$elpd_loo,
      se_elpd_loo_joint    = loo_joint$se_elpd_loo,
      looic_joint          = loo_joint$looic,
      p_loo_joint          = loo_joint$p_loo,
      waic_joint           = loo_joint$waic,
      pareto_k_bad_joint   = loo_joint$pareto_k_bad,
      mean_elpd_joint      = loo_joint$mean_elpd,
      elpd_loo_abs         = loo_abs$elpd_loo,
      looic_abs            = loo_abs$looic,
      mean_elpd_abs        = loo_abs$mean_elpd,
      oracle_elpd_obs      = oracle_res$oracle_elpd_obs,
      kl_div_obs           = oracle_res$kl_div_obs,
      pcc_obs              = oracle_res$pcc_obs,
      auc_obs              = oracle_res$auc_obs,
      oracle_elpd_joint    = oracle_res$oracle_elpd_joint,
      kl_div_joint         = oracle_res$kl_div_joint,
      pcc_joint            = oracle_res$pcc_joint,
      auc_abs              = oracle_res$auc_abs,
      loo_bias_obs         = loo_obs$elpd_loo - oracle_res$oracle_elpd_obs,
      loo_bias_joint       = loo_joint$elpd_loo - oracle_res$oracle_elpd_joint
    )
  attr(out, "loo_pointwise") <- list(
    obs   = loo_obs$elpd_i,
    joint = loo_joint$elpd_i,
    abs   = loo_abs$elpd_i
  )
  out
}

# --- Estimator 1: MCMCpack::MCMCdynamicIRT1d ---------------------------------
fit_mcmcpack_model <- function(mat, item_time_map_in, model_name,
                               uses_miss_items, n_miss_added,
                               theta_start, const_list, time_sd_eff,
                               has_na, task_seed,
                               true_ideal, true_reg, true_abs,
                               person_time_grid,
                               loo_obs_df = NULL, loo_joint_df = NULL) {
  message(sprintf("  Running %s (%d x %d)", model_name, nrow(mat), ncol(mat)))
  t0 <- Sys.time()
  beta_start <- if (has_na) 0 else NA

  # Standard Martin-Quinn fixed shared evolution variance (defaults c0 = -1,
  # d0 = -1 hold tau^2 fixed at tau2.start = time_sd_eff^2, matching emIRT's
  # fixed omega2 = time_sd_eff^2).
  tau2_var <- time_sd_eff^2

  fit <- tryCatch(
    MCMCdynamicIRT1d(
      datamatrix        = mat,
      item.time.map     = item_time_map_in,
      burnin            = mcmc_burnin,
      mcmc              = mcmc_iter,
      thin              = mcmc_thin,
      theta.constraints = const_list,
      theta.start       = theta_start,
      tau2.start        = tau2_var,
      beta.start        = beta_start,
      store.item        = TRUE,
      seed              = task_seed,
      A0                = 1,
      B0                = 1
    ),
    error = function(e) {
      message(sprintf("  %s FAILED: %s", model_name, conditionMessage(e)))
      NULL
    }
  )
  elap <- elapsed_secs(t0)

  if (is.null(fit)) {
    return(make_placeholder_df(person_time_grid, model_name, elap,
                               uses_miss_items = uses_miss_items,
                               fits_discrim_corr = FALSE,
                               n_miss_items_added = n_miss_added))
  }

  fit_mat <- as.matrix(fit)
  theta_cols <- grep("^theta\\.person_", colnames(fit_mat))
  if (length(theta_cols) == 0) {
    theta_cols <- grep("^theta\\.", colnames(fit_mat))
  }

  ip_df <- as_tibble(fit_mat[, theta_cols, drop = FALSE]) %>%
    mutate(iter_id = row_number()) %>%
    pivot_longer(-iter_id, names_to = "param", values_to = "ideal_point") %>%
    mutate(
      person_id = str_extract(param, "(?<=person_)\\d+"),
      time_id   = as.numeric(str_extract(param, "(?<=t)\\d+$"))
    ) %>%
    group_by(iter_id) %>%
    mutate(ideal_point_z = as.numeric(scale(ideal_point))) %>%
    group_by(person_id, time_id) %>%
    summarise(
      ideal_point      = median(ideal_point_z, na.rm = TRUE),
      ideal_point_high = quantile(ideal_point_z, 0.975, na.rm = TRUE),
      ideal_point_low  = quantile(ideal_point_z, 0.025, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      model        = model_name,
      time_elapsed = as.difftime(elap, units = "secs")
    )

  # Extract item discriminations (beta.<colname>) if present
  est_reg <- NULL
  est_abs <- NULL
  true_reg_use <- true_reg
  true_abs_use <- NULL
  beta_cols <- grep("^beta\\.", colnames(fit_mat), value = TRUE)
  if (length(beta_cols) > 0) {
    beta_med <- apply(fit_mat[, beta_cols, drop = FALSE], 2, median, na.rm = TRUE)
    obs_b <- grep("^beta\\.item_", names(beta_med), value = TRUE)
    if (length(obs_b) > 0) {
      obs_ids <- as.integer(str_extract(obs_b, "\\d+$"))
      est_reg <- unname(beta_med[obs_b])
      true_reg_use <- true_reg[obs_ids]
    }
    if (uses_miss_items) {
      miss_b <- grep("^beta\\.miss_", names(beta_med), value = TRUE)
      if (length(miss_b) > 0) {
        miss_ids <- as.integer(str_extract(miss_b, "\\d+$"))
        est_abs <- unname(beta_med[miss_b])
        true_abs_use <- true_abs[miss_ids]
      }
    }
  }

  # Exact PSIS-LOO & WAIC (cMCMCdynamicIRT1d.cc: z* = -alpha + beta * theta + eps)
  loo_obs    <- empty_loo_summary()
  loo_joint  <- empty_loo_summary()
  loo_abs    <- empty_loo_summary()
  oracle_res <- empty_oracle_summary()
  if (has_loo && !is.null(loo_obs_df) && nrow(loo_obs_df) > 1L) {
    S_mc   <- nrow(fit_mat)
    ch_mc  <- rep(1L, S_mc)
    cn_mc  <- colnames(fit_mat)

    th_obs_col <- match(paste0("theta.person_", loo_obs_df$person_idx, ".t", loo_obs_df$time_idx), cn_mc)
    al_obs_col <- match(paste0("alpha.item_", loo_obs_df$item_idx), cn_mc)
    bt_obs_col <- match(paste0("beta.item_", loo_obs_df$item_idx), cn_mc)
    if (!any(is.na(th_obs_col)) && !any(is.na(al_obs_col)) && !any(is.na(bt_obs_col))) {
      y_obs_v <- loo_obs_df$vote_01
      loo_obs <- compute_loo_chunked(
        N_cells = nrow(loo_obs_df), chain_id = ch_mc,
        ll_fn = function(k) {
          eta <- fit_mat[, bt_obs_col[k], drop = FALSE] * fit_mat[, th_obs_col[k], drop = FALSE] -
            fit_mat[, al_obs_col[k], drop = FALSE]
          sgn <- matrix(2 * y_obs_v[k] - 1, nrow = S_mc, ncol = length(k), byrow = TRUE)
          pnorm(sgn * eta, log.p = TRUE)
        }
      )
      o_obs <- compute_oracle_obs(
        p_true = loo_obs_df$p_true,
        prob_fn = function(k) {
          eta <- fit_mat[, bt_obs_col[k], drop = FALSE] * fit_mat[, th_obs_col[k], drop = FALSE] -
            fit_mat[, al_obs_col[k], drop = FALSE]
          colMeans(pnorm(eta))
        }
      )
      oracle_res$oracle_elpd_obs <- unname(o_obs["elpd"])
      oracle_res$kl_div_obs      <- unname(o_obs["kl"])
      oracle_res$pcc_obs         <- unname(o_obs["pcc"])
      oracle_res$auc_obs         <- unname(o_obs["auc"])
    }

    if (uses_miss_items && !is.null(loo_joint_df) && nrow(loo_joint_df) > 1L) {
      th_j_col <- match(paste0("theta.person_", loo_joint_df$person_idx, ".t", loo_joint_df$time_idx), cn_mc)
      al_o_col <- match(paste0("alpha.item_", loo_joint_df$item_idx), cn_mc)
      bt_o_col <- match(paste0("beta.item_", loo_joint_df$item_idx), cn_mc)
      al_a_col <- match(paste0("alpha.miss_", loo_joint_df$item_idx), cn_mc)
      bt_a_col <- match(paste0("beta.miss_", loo_joint_df$item_idx), cn_mc)
      if (!any(is.na(th_j_col)) && !any(is.na(al_o_col)) && !any(is.na(bt_o_col)) &&
          !any(is.na(al_a_col)) && !any(is.na(bt_a_col))) {
        m_j_v <- loo_joint_df$is_absent
        y_j_v <- loo_joint_df$vote_01
        loo_abs <- compute_loo_chunked(
          N_cells = nrow(loo_joint_df), chain_id = ch_mc,
          ll_fn = function(k) {
            eta_a <- fit_mat[, bt_a_col[k], drop = FALSE] * fit_mat[, th_j_col[k], drop = FALSE] -
              fit_mat[, al_a_col[k], drop = FALSE]
            sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_mc, ncol = length(k), byrow = TRUE)
            pnorm(sgn_a * eta_a, log.p = TRUE)
          }
        )
        loo_joint <- compute_loo_chunked(
          N_cells = nrow(loo_joint_df), chain_id = ch_mc,
          ll_fn = function(k) {
            eta_a <- fit_mat[, bt_a_col[k], drop = FALSE] * fit_mat[, th_j_col[k], drop = FALSE] -
              fit_mat[, al_a_col[k], drop = FALSE]
            sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_mc, ncol = length(k), byrow = TRUE)
            ll <- pnorm(sgn_a * eta_a, log.p = TRUE)
            obs_loc <- which(m_j_v[k] == 0L)
            if (length(obs_loc) > 0L) {
              kk <- k[obs_loc]
              eta_o <- fit_mat[, bt_o_col[kk], drop = FALSE] * fit_mat[, th_j_col[kk], drop = FALSE] -
                fit_mat[, al_o_col[kk], drop = FALSE]
              sgn_o <- matrix(2 * y_j_v[kk] - 1, nrow = S_mc, ncol = length(obs_loc), byrow = TRUE)
              ll[, obs_loc] <- ll[, obs_loc] + pnorm(sgn_o * eta_o, log.p = TRUE)
            }
            ll
          }
        )
        o_jnt <- compute_oracle_joint(
          q_true = loo_joint_df$q_true,
          p_true = loo_joint_df$p_true,
          prob_q_fn = function(k) {
            eta_a <- fit_mat[, bt_a_col[k], drop = FALSE] * fit_mat[, th_j_col[k], drop = FALSE] -
              fit_mat[, al_a_col[k], drop = FALSE]
            colMeans(pnorm(eta_a))
          },
          prob_p_fn = function(k) {
            eta_o <- fit_mat[, bt_o_col[k], drop = FALSE] * fit_mat[, th_j_col[k], drop = FALSE] -
              fit_mat[, al_o_col[k], drop = FALSE]
            colMeans(pnorm(eta_o))
          }
        )
        oracle_res$oracle_elpd_joint <- unname(o_jnt["elpd"])
        oracle_res$kl_div_joint      <- unname(o_jnt["kl"])
        oracle_res$pcc_joint         <- unname(o_jnt["pcc"])
        oracle_res$auc_abs           <- unname(o_jnt["auc_abs"])
      }
    }
  }

  ess_res <- compute_ess_summary(
    draws_mat = fit_mat[, theta_cols, drop = FALSE],
    n_chains  = 1L,
    elap_sec  = elap
  )

  attach_model_meta(
    ip_df, true_ideal = true_ideal,
    uses_miss_items = uses_miss_items, fits_discrim_corr = FALSE,
    n_miss_items_added = n_miss_added,
    est_reg = est_reg, true_reg = true_reg_use,
    est_abs = est_abs, true_abs = true_abs_use,
    loo_obs = loo_obs, loo_joint = loo_joint, loo_abs = loo_abs,
    oracle_res = oracle_res, ess_res = ess_res
  )
}

# --- Estimator 2: idealstan (HMC / Pathfinder / Laplace; indep / corr) -------
fit_idealstan_model <- function(sim_data, model_type, use_method, discrim_corr_flag,
                                model_name, time_process_ideal, time_sd_eff,
                                spline_degree, person_sd_use, spline_sd_use,
                                gp_rho_use, gp_alpha_use,
                                pin_spec, task_seed,
                                true_ideal, true_reg, true_abs,
                                person_time_grid,
                                loo_obs_df = NULL, loo_joint_df = NULL) {
  message(sprintf("  Running %s (method=%s, discrim_corr=%s, const_type=%s)",
                  model_name, use_method, discrim_corr_flag, pin_spec$const_type))
  t0 <- Sys.time()

  # Use idealstan's default Pathfinder initialization for HMC so splines and
  # GP chains start near the global mode (preventing local split-polarity
  # traps from zero-initialized spline weights), while keeping it FALSE for
  # Pathfinder/Laplace themselves so L-BFGS is not run twice.
  init_pf_flag <- identical(use_method, "mcmc")

  est_args <- list(
    idealdata         = sim_data,
    model_type        = model_type,
    time_var          = 1 / time_sd_eff,
    vary_ideal_pts    = time_process_ideal,
    use_method        = use_method,
    discrim_corr      = discrim_corr_flag,
    discrim_corr_eta  = discrim_corr_eta,
    init_pathfinder   = init_pf_flag,
    nchains           = n_chains,
    niters            = n_iters,
    warmup            = n_warmup,
    ncores            = cores_per_task,
    person_sd         = person_sd_use,
    ar1_down          = -1,
    spline_degree     = spline_degree,
    gp_rho            = gp_rho_use,
    gp_alpha          = gp_alpha_use,
    restrict_ind_high = pin_spec$restrict_ind_high,
    restrict_ind_low  = pin_spec$restrict_ind_low,
    fixtype           = "prefix",
    const_type        = pin_spec$const_type,
    seed              = task_seed
  )
  if ("gp_kernel" %in% names(formals(idealstan::id_estimate))) {
    est_args$gp_kernel <- gp_kernel
  }
  if ("spline_sd" %in% names(formals(idealstan::id_estimate))) {
    est_args$spline_sd <- spline_sd_use
  }
  if (identical(pin_spec$const_type, "items")) {
    est_args$restrict_N_high  <- pin_spec$restrict_N_high
    est_args$restrict_sd_high <- pin_spec$restrict_sd_high
    est_args$restrict_sd_low  <- pin_spec$restrict_sd_low
    est_args$restrict_N_low   <- pin_spec$restrict_N_low
  } else {
    est_args$fix_high <- pin_spec$fix_high
    est_args$fix_low  <- pin_spec$fix_low
  }

  fit <- tryCatch(
    do.call(id_estimate, est_args),
    error = function(e) {
      message(sprintf("  %s FAILED: %s", model_name, conditionMessage(e)))
      NULL
    }
  )
  elap <- elapsed_secs(t0)

  if (is.null(fit)) {
    return(make_placeholder_df(person_time_grid, model_name, elap,
                               uses_miss_items = FALSE,
                               fits_discrim_corr = discrim_corr_flag))
  }

  ip_df <- tryCatch({
    summary(fit, aggregated = FALSE) %>%
      group_by(Iteration) %>%
      mutate(Ideal_Points = as.numeric(scale(Ideal_Points))) %>%
      group_by(Person, Time_Point) %>%
      summarise(
        ideal_point      = quantile(Ideal_Points, 0.5, na.rm = TRUE),
        ideal_point_high = quantile(Ideal_Points, 0.975, na.rm = TRUE),
        ideal_point_low  = quantile(Ideal_Points, 0.025, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      transmute(
        person_id        = as.character(Person),
        time_id          = as.numeric(as.character(Time_Point)),
        ideal_point      = ideal_point,
        ideal_point_high = ideal_point_high,
        ideal_point_low  = ideal_point_low,
        model            = model_name,
        time_elapsed     = as.difftime(elap, units = "secs")
      )
  }, error = function(e) {
    message(sprintf("  %s summary FAILED: %s", model_name, conditionMessage(e)))
    NULL
  })

  if (is.null(ip_df) || all(is.na(ip_df$ideal_point))) {
    return(make_placeholder_df(person_time_grid, model_name, elap,
                               uses_miss_items = FALSE,
                               fits_discrim_corr = discrim_corr_flag))
  }

  # Extract discrim_rho (only when discrim_corr = TRUE)
  rho_est <- NA_real_
  rho_lo  <- NA_real_
  rho_hi  <- NA_real_
  if (discrim_corr_flag) {
    rho_sum <- tryCatch(
      summary(fit, pars = "discrim_corr", high_limit = 0.975, low_limit = 0.025),
      error = function(e) NULL
    )
    if (!is.null(rho_sum) && nrow(rho_sum) >= 1) {
      rho_est <- as.numeric(rho_sum$`Posterior Median`[1])
      rho_lo  <- as.numeric(rho_sum$`Low Posterior Interval`[1])
      rho_hi  <- as.numeric(rho_sum$`High Posterior Interval`[1])
    }
  }

  # Vectorized extraction of item discriminations & intercepts
  sm_is       <- fit@score_data@score_matrix
  item_levels <- as.integer(as.character(levels(sm_is$item_id)))
  sg_mat <- tryCatch(
    as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("sigma_reg_full"))),
    error = function(e) tryCatch(
      as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("sigma_reg_free"))),
      error = function(e2) NULL
    )
  )
  bi_mat <- tryCatch(
    as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("B_int_free"))),
    error = function(e) NULL
  )
  sa_mat <- if (missingness) {
    tryCatch(
      as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("sigma_abs_free"))),
      error = function(e) NULL
    )
  } else NULL
  ai_mat <- if (missingness) {
    tryCatch(
      as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("A_int_free"))),
      error = function(e) NULL
    )
  } else NULL

  est_reg <- if (!is.null(sg_mat)) apply(sg_mat, 2, median, na.rm = TRUE)[order(item_levels)] else NULL
  est_abs <- if (!is.null(sa_mat)) apply(sa_mat, 2, median, na.rm = TRUE)[order(item_levels)] else NULL

  # Exact PSIS-LOO & WAIC aligned to canonical loo_obs_df and loo_joint_df
  loo_obs    <- empty_loo_summary()
  loo_joint  <- empty_loo_summary()
  loo_abs    <- empty_loo_summary()
  oracle_res <- empty_oracle_summary()
  if (has_loo && !is.null(sg_mat) && !is.null(bi_mat) && !is.null(loo_obs_df) && nrow(loo_obs_df) > 1L) {
    tv_mat <- tryCatch(as.matrix(fit@time_varying), error = function(e) NULL)
    if (!is.null(tv_mat) && nrow(tv_mat) == nrow(sg_mat)) {
      S_is   <- nrow(tv_mat)
      td_is  <- fit@this_data
      T_is   <- td_is$`T`
      P_is   <- td_is$num_legis
      t_tv   <- as.integer(sub("^L_tp1\\[([0-9]+),.*$", "\\1", colnames(tv_mat)))
      p_tv   <- as.integer(sub("^L_tp1\\[[0-9]+,([0-9]+)\\]$", "\\1", colnames(tv_mat)))

      if (!any(is.na(t_tv)) && !any(is.na(p_tv))) {
        lt_mat <- matrix(NA_real_, nrow = S_is, ncol = P_is * T_is)
        lt_mat[, (p_tv - 1L) * T_is + t_tv] <- tv_mat

        ch_is <- if (use_method == "mcmc") {
          n_ch_eff <- max(1L, as.integer(n_chains))
          if (S_is %% n_ch_eff == 0L) rep(seq_len(n_ch_eff), each = as.integer(S_is / n_ch_eff)) else rep(1L, S_is)
        } else {
          NULL
        }
        p_lvls <- levels(sm_is$person_id)
        i_lvls <- levels(sm_is$item_id)
        t_lvls <- levels(factor(sm_is$time_id))

        p_obs <- match(as.character(loo_obs_df$person_idx), p_lvls)
        j_obs <- match(as.character(loo_obs_df$item_idx), i_lvls)
        t_obs <- match(as.character(loo_obs_df$time_idx), t_lvls)
        if (!any(is.na(p_obs)) && !any(is.na(j_obs)) && !any(is.na(t_obs))) {
          cs_obs  <- (p_obs - 1L) * T_is + t_obs
          y_obs_v <- loo_obs_df$vote_01
          loo_obs <- compute_loo_chunked(
            N_cells = nrow(loo_obs_df), chain_id = ch_is,
            ll_fn = function(k) {
              eta <- lt_mat[, cs_obs[k], drop = FALSE] * sg_mat[, j_obs[k], drop = FALSE] -
                bi_mat[, j_obs[k], drop = FALSE]
              sgn <- matrix(2 * y_obs_v[k] - 1, nrow = S_is, ncol = length(k), byrow = TRUE)
              plogis(sgn * eta, log.p = TRUE)
            }
          )
          o_obs <- compute_oracle_obs(
            p_true = loo_obs_df$p_true,
            prob_fn = function(k) {
              eta <- lt_mat[, cs_obs[k], drop = FALSE] * sg_mat[, j_obs[k], drop = FALSE] -
                bi_mat[, j_obs[k], drop = FALSE]
              colMeans(plogis(eta))
            }
          )
          oracle_res$oracle_elpd_obs <- unname(o_obs["elpd"])
          oracle_res$kl_div_obs      <- unname(o_obs["kl"])
          oracle_res$pcc_obs         <- unname(o_obs["pcc"])
          oracle_res$auc_obs         <- unname(o_obs["auc"])
        }

        if (missingness && !is.null(sa_mat) && !is.null(ai_mat) &&
            !is.null(loo_joint_df) && nrow(loo_joint_df) > 1L) {
          p_j <- match(as.character(loo_joint_df$person_idx), p_lvls)
          j_j <- match(as.character(loo_joint_df$item_idx), i_lvls)
          t_j <- match(as.character(loo_joint_df$time_idx), t_lvls)
          if (!any(is.na(p_j)) && !any(is.na(j_j)) && !any(is.na(t_j))) {
            cs_j  <- (p_j - 1L) * T_is + t_j
            m_j_v <- loo_joint_df$is_absent
            y_j_v <- loo_joint_df$vote_01
            loo_abs <- compute_loo_chunked(
              N_cells = nrow(loo_joint_df), chain_id = ch_is,
              ll_fn = function(k) {
                eta_a <- lt_mat[, cs_j[k], drop = FALSE] * sa_mat[, j_j[k], drop = FALSE] -
                  ai_mat[, j_j[k], drop = FALSE]
                sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_is, ncol = length(k), byrow = TRUE)
                plogis(sgn_a * eta_a, log.p = TRUE)
              }
            )
            loo_joint <- compute_loo_chunked(
              N_cells = nrow(loo_joint_df), chain_id = ch_is,
              ll_fn = function(k) {
                eta_a <- lt_mat[, cs_j[k], drop = FALSE] * sa_mat[, j_j[k], drop = FALSE] -
                  ai_mat[, j_j[k], drop = FALSE]
                sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_is, ncol = length(k), byrow = TRUE)
                ll <- plogis(sgn_a * eta_a, log.p = TRUE)
                obs_loc <- which(m_j_v[k] == 0L)
                if (length(obs_loc) > 0L) {
                  kk <- k[obs_loc]
                  eta_o <- lt_mat[, cs_j[kk], drop = FALSE] * sg_mat[, j_j[kk], drop = FALSE] -
                    bi_mat[, j_j[kk], drop = FALSE]
                  sgn_o <- matrix(2 * y_j_v[kk] - 1, nrow = S_is, ncol = length(obs_loc), byrow = TRUE)
                  ll[, obs_loc] <- ll[, obs_loc] + plogis(sgn_o * eta_o, log.p = TRUE)
                }
                ll
              }
            )
            o_jnt <- compute_oracle_joint(
              q_true = loo_joint_df$q_true,
              p_true = loo_joint_df$p_true,
              prob_q_fn = function(k) {
                eta_a <- lt_mat[, cs_j[k], drop = FALSE] * sa_mat[, j_j[k], drop = FALSE] -
                  ai_mat[, j_j[k], drop = FALSE]
                colMeans(plogis(eta_a))
              },
              prob_p_fn = function(k) {
                eta_o <- lt_mat[, cs_j[k], drop = FALSE] * sg_mat[, j_j[k], drop = FALSE] -
                  bi_mat[, j_j[k], drop = FALSE]
                colMeans(plogis(eta_o))
              }
            )
            oracle_res$oracle_elpd_joint <- unname(o_jnt["elpd"])
            oracle_res$kl_div_joint      <- unname(o_jnt["kl"])
            oracle_res$pcc_joint         <- unname(o_jnt["pcc"])
            oracle_res$auc_abs           <- unname(o_jnt["auc_abs"])
          }
        }
      }
    }
  }

  # MCMC Effective Sample Size (rank-normalized split bulk/tail ESS) for HMC fits
  ess_res <- empty_ess_summary()
  if (identical(use_method, "mcmc")) {
    tv_ess <- tryCatch(as.matrix(fit@time_varying), error = function(e) NULL)
    if (is.null(tv_ess) || ncol(tv_ess) == 0L) {
      tv_ess <- tryCatch(
        as.matrix(posterior::as_draws_matrix(fit@stan_samples$draws("L_full"))),
        error = function(e) NULL
      )
    }
    ess_res <- compute_ess_summary(draws_mat = tv_ess, n_chains = n_chains, elap_sec = elap)
  }

  attach_model_meta(
    ip_df, true_ideal = true_ideal,
    uses_miss_items = FALSE, fits_discrim_corr = discrim_corr_flag,
    n_miss_items_added = NA_integer_,
    est_reg = est_reg, true_reg = true_reg,
    est_abs = est_abs, true_abs = if (missingness) true_abs else NULL,
    rho_est = rho_est, rho_lo = rho_lo, rho_hi = rho_hi,
    true_rho = if (discrim_corr_flag) true_discrim_corr else NA_real_,
    loo_obs = loo_obs, loo_joint = loo_joint, loo_abs = loo_abs,
    oracle_res = oracle_res, ess_res = ess_res
  )
}

# --- Estimator 3: emIRT::dynIRT ----------------------------------------------
fit_emirt_model <- function(rc_matrix, bill_session, startlegis, endlegis,
                            Tpts, constraint_ids, constraint_vals, time_sd_eff,
                            model_name, uses_miss_items, n_miss_added,
                            obs_col_idx, obs_item_ids,
                            miss_col_idx = integer(0), miss_item_ids = integer(0),
                            true_ideal, true_reg, true_abs,
                            person_time_grid,
                            loo_obs_df = NULL, loo_joint_df = NULL) {
  N <- nrow(rc_matrix)
  J <- ncol(rc_matrix)
  message(sprintf("  Running %s (%d x %d, B=%d bootstrap)", model_name, N, J, n_boot))

  # Starting values & priors
  alpha_start <- matrix(rnorm(J), ncol = 1)
  beta_start  <- matrix(rnorm(J), ncol = 1)
  x_start     <- matrix(0, nrow = N, ncol = Tpts)
  x_start[constraint_ids, ] <- constraint_vals

  x_mu0 <- matrix(0, nrow = N, ncol = 1)
  x_mu0[constraint_ids, ] <- constraint_vals
  x_sigma0 <- matrix(1, nrow = N, ncol = 1)
  x_sigma0[constraint_ids, ] <- 0.1
  beta_mu <- matrix(0, nrow = 2, ncol = 1)
  beta_sigma <- diag(x = c(3, 1), 2)
  omega2 <- matrix(time_sd_eff^2, nrow = N, ncol = 1)

  t0 <- Sys.time()
  em_fit <- tryCatch({
    fit_out <- NULL
    invisible(capture.output(
      fit_out <- suppressMessages(
        dynIRT(
          .data = list(
            rc           = rc_matrix,
            startlegis   = startlegis,
            endlegis     = endlegis,
            bill.session = bill_session,
            `T`          = Tpts
          ),
          .starts = list(alpha = alpha_start, beta = beta_start, x = x_start),
          .priors = list(
            x.mu0      = x_mu0,
            x.sigma0   = x_sigma0,
            beta.mu    = beta_mu,
            beta.sigma = beta_sigma,
            omega2     = omega2
          ),
          .control = list(
            threads = 1L,
            verbose = FALSE,
            thresh  = 1e-6,
            maxit   = 500
          )
        )
      )
    ))
    fit_out
  }, error = function(e) {
    message(sprintf("  %s FAILED: %s", model_name, conditionMessage(e)))
    NULL
  })

  if (is.null(em_fit) || is.null(em_fit$means$x)) {
    return(make_placeholder_df(person_time_grid, model_name, elapsed_secs(t0),
                               uses_miss_items = uses_miss_items,
                               fits_discrim_corr = FALSE,
                               n_miss_items_added = n_miss_added))
  }

  beta_hat  <- as.numeric(em_fit$means$beta)
  alpha_hat <- as.numeric(em_fit$means$alpha)
  x_hat     <- em_fit$means$x
  obs_missing_mask <- (rc_matrix == 0)

  # Map each observed item to its paired missingness indicator column (if doubled)
  miss_pair_col <- rep(NA_integer_, length(obs_col_idx))
  if (uses_miss_items && length(miss_col_idx) > 0) {
    m_pos <- match(obs_item_ids, miss_item_ids)
    miss_pair_col <- ifelse(is.na(m_pos), NA_integer_, miss_col_idx[m_pos])
  }

  # Parametric bootstrap for 95% CIs
  bootstrap_results <- array(NA_real_, dim = c(N, Tpts, n_boot))
  bs_idx <- as.integer(bill_session[, 1]) + 1L

  for (b in seq_len(n_boot)) {
    simulated_votes <- matrix(0, nrow = N, ncol = J)
    for (j in seq_len(J)) {
      prob_yes <- pnorm(beta_hat[j] * x_hat[, bs_idx[j]] + alpha_hat[j])
      draw_j <- rbinom(N, 1, prob_yes)
      draw_j[draw_j == 0] <- -1
      simulated_votes[, j] <- draw_j
    }

    # Respect missingness structure in parametric bootstrap draws
    if (uses_miss_items && length(miss_col_idx) > 0) {
      # Mask observed vote column whenever the paired missingness draw is absent (+1)
      for (k in seq_along(obs_col_idx)) {
        mc <- miss_pair_col[k]
        oc <- obs_col_idx[k]
        if (!is.na(mc)) {
          simulated_votes[simulated_votes[, mc] == 1, oc] <- 0
        } else {
          simulated_votes[obs_missing_mask[, oc], oc] <- 0
        }
      }
    } else if (any(obs_missing_mask)) {
      simulated_votes[obs_missing_mask] <- 0
    }

    fit_boot <- tryCatch({
      fb <- NULL
      invisible(capture.output(
        fb <- suppressMessages(
          dynIRT(
            .data = list(
              rc           = simulated_votes,
              startlegis   = startlegis,
              endlegis     = endlegis,
              bill.session = bill_session,
              `T`          = Tpts
            ),
            .starts = list(
              alpha = matrix(alpha_hat, ncol = 1),
              beta  = matrix(beta_hat, ncol = 1),
              x     = x_hat
            ),
            .priors = list(
              x.mu0      = x_mu0,
              x.sigma0   = x_sigma0,
              beta.mu    = beta_mu,
              beta.sigma = beta_sigma,
              omega2     = omega2
            ),
            .control = list(
              threads = 1L,
              verbose = FALSE,
              thresh  = 1e-6,
              maxit   = 500
            )
          )
        )
      ))
      fb
    }, error = function(e) NULL)

    if (!is.null(fit_boot) && !is.null(fit_boot$means$x)) {
      fb_x <- fit_boot$means$x
      # Align each bootstrap draw's global polarity to the main EM fit x_hat
      r_fb <- suppressWarnings(cor(as.numeric(fb_x), as.numeric(x_hat), use = "complete.obs"))
      if (is.finite(r_fb) && r_fb < 0) fb_x <- -fb_x
      bootstrap_results[, , b] <- fb_x
    }
  }

  elap <- elapsed_secs(t0)

  # Standardized main EM point estimate + sign-aligned bootstrap 95% CIs
  x_std <- matrix(as.numeric(scale(as.numeric(x_hat))), nrow = N, ncol = Tpts)
  pt_df <- expand_grid(person_id = as.character(seq_len(N)), time_id = seq_len(Tpts)) %>%
    mutate(ideal_point = x_std[cbind(as.integer(person_id), time_id)])

  valid_boots <- which(apply(bootstrap_results, 3, function(m) !all(is.na(m))))
  if (length(valid_boots) >= 20) {
    ci_df <- as.data.frame.table(
      bootstrap_results[, , valid_boots, drop = FALSE],
      responseName = "Ideal_Point"
    ) %>%
      rename(Legislator = Var1, Time = Var2, Bootstrap = Var3) %>%
      mutate(
        person_id = as.character(as.integer(Legislator)),
        time_id   = as.integer(Time),
        Bootstrap = as.integer(Bootstrap)
      ) %>%
      group_by(Bootstrap) %>%
      mutate(Ideal_Point = as.numeric(scale(Ideal_Point))) %>%
      group_by(person_id, time_id) %>%
      summarise(
        ideal_point_low  = quantile(Ideal_Point, 0.025, na.rm = TRUE),
        ideal_point_high = quantile(Ideal_Point, 0.975, na.rm = TRUE),
        .groups = "drop"
      )
    bootstrap_long <- left_join(pt_df, ci_df, by = c("person_id", "time_id")) %>%
      mutate(
        model        = model_name,
        time_elapsed = as.difftime(elap, units = "secs")
      )
  } else {
    bootstrap_long <- pt_df %>%
      mutate(
        ideal_point_low  = NA_real_,
        ideal_point_high = NA_real_,
        model            = model_name,
        time_elapsed     = as.difftime(elap, units = "secs")
      )
  }

  est_reg <- beta_hat[obs_col_idx]
  true_reg_use <- true_reg[obs_item_ids]
  est_abs <- if (uses_miss_items && length(miss_col_idx) > 0) beta_hat[miss_col_idx] else NULL
  true_abs_use <- if (uses_miss_items && length(miss_col_idx) > 0) true_abs[miss_item_ids] else NULL

  # Variational PSIS-LOO & WAIC from emIRT Gaussian variational posterior
  # (dynIRT likelihood: Phi(beta_j * x_{i,t(j)} + alpha_j))
  loo_obs    <- empty_loo_summary()
  loo_joint  <- empty_loo_summary()
  loo_abs    <- empty_loo_summary()
  oracle_res <- empty_oracle_summary()
  if (has_loo && !is.null(em_fit$vars$x) && !is.null(em_fit$vars$alpha) &&
      !is.null(em_fit$vars$beta) && !is.null(loo_obs_df) && nrow(loo_obs_df) > 1L) {
    S_em   <- emirt_loo_draws
    x_m    <- as.numeric(x_hat)
    x_sd   <- sqrt(pmax(as.numeric(em_fit$vars$x), 1e-10))
    a_m    <- as.numeric(alpha_hat)
    a_sd   <- sqrt(pmax(as.numeric(em_fit$vars$alpha), 1e-10))
    b_m    <- as.numeric(beta_hat)
    b_sd   <- sqrt(pmax(as.numeric(em_fit$vars$beta), 1e-10))
    x_dr   <- matrix(rnorm(S_em * length(x_m), mean = rep(x_m, each = S_em), sd = rep(x_sd, each = S_em)), nrow = S_em)
    a_dr   <- matrix(rnorm(S_em * J, mean = rep(a_m, each = S_em), sd = rep(a_sd, each = S_em)), nrow = S_em)
    b_dr   <- matrix(rnorm(S_em * J, mean = rep(b_m, each = S_em), sd = rep(b_sd, each = S_em)), nrow = S_em)

    obs_j_pos <- obs_col_idx[match(loo_obs_df$item_idx, obs_item_ids)]
    xt_obs    <- (loo_obs_df$time_idx - 1L) * N + loo_obs_df$person_idx
    if (!any(is.na(obs_j_pos))) {
      y_obs_v <- loo_obs_df$vote_01
      loo_obs <- compute_loo_chunked(
        N_cells = nrow(loo_obs_df), chain_id = NULL,
        ll_fn = function(k) {
          eta <- b_dr[, obs_j_pos[k], drop = FALSE] * x_dr[, xt_obs[k], drop = FALSE] +
            a_dr[, obs_j_pos[k], drop = FALSE]
          sgn <- matrix(2 * y_obs_v[k] - 1, nrow = S_em, ncol = length(k), byrow = TRUE)
          pnorm(sgn * eta, log.p = TRUE)
        }
      )
      o_obs <- compute_oracle_obs(
        p_true = loo_obs_df$p_true,
        prob_fn = function(k) {
          eta <- b_dr[, obs_j_pos[k], drop = FALSE] * x_dr[, xt_obs[k], drop = FALSE] +
            a_dr[, obs_j_pos[k], drop = FALSE]
          colMeans(pnorm(eta))
        }
      )
      oracle_res$oracle_elpd_obs <- unname(o_obs["elpd"])
      oracle_res$kl_div_obs      <- unname(o_obs["kl"])
      oracle_res$pcc_obs         <- unname(o_obs["pcc"])
      oracle_res$auc_obs         <- unname(o_obs["auc"])
    }

    if (uses_miss_items && length(miss_col_idx) > 0L &&
        !is.null(loo_joint_df) && nrow(loo_joint_df) > 1L) {
      j_o_pos <- obs_col_idx[match(loo_joint_df$item_idx, obs_item_ids)]
      j_a_pos <- miss_col_idx[match(loo_joint_df$item_idx, miss_item_ids)]
      xt_j    <- (loo_joint_df$time_idx - 1L) * N + loo_joint_df$person_idx
      if (!any(is.na(j_o_pos)) && !any(is.na(j_a_pos))) {
        m_j_v <- loo_joint_df$is_absent
        y_j_v <- loo_joint_df$vote_01
        loo_abs <- compute_loo_chunked(
          N_cells = nrow(loo_joint_df), chain_id = NULL,
          ll_fn = function(k) {
            eta_a <- b_dr[, j_a_pos[k], drop = FALSE] * x_dr[, xt_j[k], drop = FALSE] +
              a_dr[, j_a_pos[k], drop = FALSE]
            sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_em, ncol = length(k), byrow = TRUE)
            pnorm(sgn_a * eta_a, log.p = TRUE)
          }
        )
        loo_joint <- compute_loo_chunked(
          N_cells = nrow(loo_joint_df), chain_id = NULL,
          ll_fn = function(k) {
            eta_a <- b_dr[, j_a_pos[k], drop = FALSE] * x_dr[, xt_j[k], drop = FALSE] +
              a_dr[, j_a_pos[k], drop = FALSE]
            sgn_a <- matrix(2 * m_j_v[k] - 1, nrow = S_em, ncol = length(k), byrow = TRUE)
            ll <- pnorm(sgn_a * eta_a, log.p = TRUE)
            obs_loc <- which(m_j_v[k] == 0L)
            if (length(obs_loc) > 0L) {
              kk <- k[obs_loc]
              eta_o <- b_dr[, j_o_pos[kk], drop = FALSE] * x_dr[, xt_j[kk], drop = FALSE] +
                a_dr[, j_o_pos[kk], drop = FALSE]
              sgn_o <- matrix(2 * y_j_v[kk] - 1, nrow = S_em, ncol = length(obs_loc), byrow = TRUE)
              ll[, obs_loc] <- ll[, obs_loc] + pnorm(sgn_o * eta_o, log.p = TRUE)
            }
            ll
          }
        )
        o_jnt <- compute_oracle_joint(
          q_true = loo_joint_df$q_true,
          p_true = loo_joint_df$p_true,
          prob_q_fn = function(k) {
            eta_a <- b_dr[, j_a_pos[k], drop = FALSE] * x_dr[, xt_j[k], drop = FALSE] +
              a_dr[, j_a_pos[k], drop = FALSE]
            colMeans(pnorm(eta_a))
          },
          prob_p_fn = function(k) {
            eta_o <- b_dr[, j_o_pos[k], drop = FALSE] * x_dr[, xt_j[k], drop = FALSE] +
              a_dr[, j_o_pos[k], drop = FALSE]
            colMeans(pnorm(eta_o))
          }
        )
        oracle_res$oracle_elpd_joint <- unname(o_jnt["elpd"])
        oracle_res$kl_div_joint      <- unname(o_jnt["kl"])
        oracle_res$pcc_joint         <- unname(o_jnt["pcc"])
        oracle_res$auc_abs           <- unname(o_jnt["auc_abs"])
      }
    }
  }

  attach_model_meta(
    bootstrap_long, true_ideal = true_ideal,
    uses_miss_items = uses_miss_items, fits_discrim_corr = FALSE,
    n_miss_items_added = n_miss_added,
    est_reg = est_reg, true_reg = true_reg_use,
    est_abs = est_abs, true_abs = true_abs_use,
    loo_obs = loo_obs, loo_joint = loo_joint, loo_abs = loo_abs,
    oracle_res = oracle_res
  )
}

# ------------------------------------------------------------------------------
# 4. Single simulation replication
# ------------------------------------------------------------------------------
simulate_task <- function(task_id) {
  task_seed <- base_seed + sim_iter * 10000L + as.integer(task_id)
  set.seed(task_seed)

  message(sprintf("\n>>> Starting task %d / %d (iter=%d, seed=%d)",
                  task_id, n_sims, sim_iter, task_seed))
  task_t0 <- Sys.time()

  spline_degree       <- if (time_process == "splines" && time_sd_input >= 1) 3L else 2L
  time_sd_eff         <- if (time_process == "splines") 0.4 else time_sd_input
  # Matched DGP & estimation hyperparameters across time processes:
  #   - GP: realistic length-scale (gp_rho=0.20 -> mean rho=5 periods) and
  #     marginal SD (gp_alpha=0.75/1.50 -> mean SD=1.33/0.67, total_sd ~ 1.8-2.2)
  #   - Splines: persistent person baseline (ideal_pts_sd=1.5) plus centered
  #     B-spline deviations (spline_basis_sd=1.0 for deg 2, 1.5 for deg 3),
  #     matching l_splines_map.stan (L_full[s] + (sp - mean(sp))) 1-to-1 via
  #     person_sd=1.5 and spline_sd=spline_basis_sd_use.
  gp_rho_use          <- 0.20
  gp_alpha_use        <- if (time_process == "GP" && time_sd_eff >= 1) 0.75 else if (time_process == "GP") 1.50 else 0.50
  ideal_pts_sd_use    <- if (time_process %in% c("GP", "splines")) 1.5 else 1.0
  spline_basis_sd_use <- if (time_process == "splines" && time_sd_input >= 1) 1.5 else 1.0
  person_sd_use       <- ideal_pts_sd_use
  spline_sd_use       <- spline_basis_sd_use
  num_ids             <- 1L

  # --- Simulate dataset with idealstan >= 1.1 ---
  sim_gen_args <- list(
    num_person      = n_persons,
    num_items       = n_items,
    time_sd         = time_sd_eff,
    ideal_pts_sd    = ideal_pts_sd_use,
    inflate         = missingness,
    discrim_corr    = true_discrim_corr,
    time_process    = time_process,
    spline_basis_sd = spline_basis_sd_use,
    gp_rho          = gp_rho_use,
    gp_alpha        = gp_alpha_use,
    time_points     = time_points,
    spline_degree   = spline_degree
  )
  if ("gp_kernel" %in% names(formals(idealstan::id_sim_gen))) {
    sim_gen_args$gp_kernel <- gp_kernel
  }
  sim_data <- do.call(id_sim_gen, sim_gen_args)

  true_reg_discrim <- as.numeric(sim_data@simul_data$true_reg_discrim)
  true_abs_discrim <- as.numeric(sim_data@simul_data$true_abs_discrim)
  emp_discrim_corr <- if (missingness) cor(true_reg_discrim, true_abs_discrim) else NA_real_

  # Tidy score table with explicit numeric indices
  score_df <- sim_data@score_matrix %>%
    mutate(
      person_idx = as.integer(as.character(person_id)),
      item_idx   = as.integer(as.character(item_id)),
      time_idx   = as.integer(time_id),
      out_chr    = as.character(outcome_disc),
      is_absent  = as.integer(out_chr == "Missing"),
      vote_01    = case_when(
        out_chr == "2" ~ 1,
        out_chr == "1" ~ 0,
        TRUE           ~ NA_real_
      ),
      vote_emirt = case_when(
        out_chr == "2" ~ 1,
        out_chr == "1" ~ -1,
        TRUE           ~ 0
      ),
      miss_emirt = ifelse(is_absent == 1L, 1, -1)
    )

  miss_rate <- mean(score_df$is_absent == 1L)
  N <- max(score_df$person_idx)
  J <- max(score_df$item_idx)
  Tpts <- max(score_df$time_idx)

  # Item-to-time mapping in strict item_idx = 1..J order
  item_time_map <- score_df %>%
    distinct(item_idx, time_idx) %>%
    arrange(item_idx) %>%
    pull(time_idx)

  # True ideal points + downstream covariate & outcome regression
  true_ideal <- as_tibble(sim_data@simul_data$true_person, .name_repair = "minimal")
  names(true_ideal) <- paste0("V", seq_len(ncol(true_ideal)))
  true_ideal <- true_ideal %>%
    mutate(person_id = as.character(row_number())) %>%
    pivot_longer(-person_id, names_to = "time_col", values_to = "true_ideal_point_raw") %>%
    mutate(
      time_id          = as.numeric(str_extract(time_col, "[0-9]+")),
      true_ideal_point = as.numeric(scale(true_ideal_point_raw))
    ) %>%
    dplyr::select(person_id, time_id, true_ideal_point, true_ideal_point_raw)

  person_time_grid <- true_ideal %>% dplyr::select(person_id, time_id)

  covar   <- rnorm(n = nrow(true_ideal), mean = 1 + 0.5 * true_ideal$true_ideal_point)
  outcome <- rnorm(n = nrow(true_ideal),
                   mean = -2 - 1 * true_ideal$true_ideal_point +
                     true_coef * true_ideal$true_ideal_point * covar + 3 * covar)

  true_ideal$true_coef <- true_coef
  true_ideal$outcome   <- outcome
  true_ideal$covar     <- covar

  c1 <- lm(outcome ~ true_ideal_point * covar, data = true_ideal)
  true_ideal$true_est_coef <- unname(coef(c1)[4])

  # Shared identification anchors (highest/lowest mean ideal point for
  # MCMCpack / emIRT; highest/lowest vote discrim for idealstan)
  person_means <- rowMeans(sim_data@simul_data$true_person)
  constraint_ids <- c(
    order(person_means, decreasing = TRUE)[seq_len(num_ids)],
    order(person_means, decreasing = FALSE)[seq_len(num_ids)]
  )
  constraint_vals <- person_means[constraint_ids]

  # Build observed-only and missingness-indicator matrices (N x J)
  obs_mat_01 <- matrix(NA_real_, nrow = N, ncol = J)
  obs_mat_01[cbind(score_df$person_idx, score_df$item_idx)] <- score_df$vote_01
  rownames(obs_mat_01) <- paste0("person_", seq_len(N))
  colnames(obs_mat_01) <- paste0("item_", seq_len(J))

  miss_mat_01 <- matrix(0, nrow = N, ncol = J)
  miss_mat_01[cbind(score_df$person_idx, score_df$item_idx)] <- score_df$is_absent
  rownames(miss_mat_01) <- paste0("person_", seq_len(N))
  colnames(miss_mat_01) <- paste0("miss_", seq_len(J))

  # Identify non-constant missingness indicator items (drop all-0 or all-1 items)
  keep_miss_cols <- if (missingness && include_miss_items) {
    which(apply(miss_mat_01, 2, function(col) length(unique(col)) > 1L))
  } else {
    integer(0)
  }
  n_miss_added <- length(keep_miss_cols)

  # Canonical observation tables for exact 1-to-1 aligned PSIS-LOO & Oracle ELPD:
  #   - loo_obs_df:   all observed votes (shared across ALL estimators)
  #   - loo_joint_df: all cells on shared non-constant-missingness items
  #                   (shared across idealstan*, pathfinder*, laplace*, *_miss)
  true_person_mat <- sim_data@simul_data$true_person
  true_reg_diff   <- as.numeric(sim_data@simul_data$reg_diff)
  true_abs_diff   <- if (missingness) as.numeric(sim_data@simul_data$absence_diff) else rep(NA_real_, J)

  loo_obs_df <- score_df %>%
    dplyr::filter(!is.na(vote_01)) %>%
    arrange(item_idx, person_idx) %>%
    mutate(
      p_true = plogis(true_reg_discrim[item_idx] * true_person_mat[cbind(person_idx, time_idx)] -
                        true_reg_diff[item_idx])
    ) %>%
    dplyr::select(person_idx, item_idx, time_idx, vote_01, p_true)

  loo_joint_df <- if (missingness) {
    joint_items <- if (include_miss_items && length(keep_miss_cols) > 0L) keep_miss_cols else seq_len(J)
    score_df %>%
      dplyr::filter(item_idx %in% joint_items) %>%
      arrange(item_idx, person_idx) %>%
      mutate(
        p_true = plogis(true_reg_discrim[item_idx] * true_person_mat[cbind(person_idx, time_idx)] -
                          true_reg_diff[item_idx]),
        q_true = plogis(true_abs_discrim[item_idx] * true_person_mat[cbind(person_idx, time_idx)] -
                          true_abs_diff[item_idx])
      ) %>%
      dplyr::select(person_idx, item_idx, time_idx, is_absent, vote_01, p_true, q_true)
  } else {
    NULL
  }

  model_results <- list()

  # ----------------------------------------------------------------------------
  # A. MCMCpack (observed-only AND doubled with missingness indicators)
  # ----------------------------------------------------------------------------
  if (has_mcmcpack) {
    theta_start <- rep(0, N)
    theta_start[constraint_ids] <- constraint_vals
    # Sign constraints matching rownames(datamatrix) so dynamic paths remain free
    const_signs <- c(rep("+", num_ids), rep("-", num_ids))
    const_list  <- as.list(const_signs)
    names(const_list) <- paste0("person_", constraint_ids)

    # 1. Observed-only MCMCpack
    ord_obs <- order(item_time_map)
    model_results[["MCMCpack"]] <- fit_mcmcpack_model(
      mat              = obs_mat_01[, ord_obs, drop = FALSE],
      item_time_map_in = item_time_map[ord_obs],
      model_name       = "MCMCpack",
      uses_miss_items  = FALSE,
      n_miss_added     = NA_integer_,
      theta_start      = theta_start,
      const_list       = const_list,
      time_sd_eff      = time_sd_eff,
      has_na           = any(is.na(obs_mat_01)),
      task_seed        = task_seed,
      true_ideal       = true_ideal,
      true_reg         = true_reg_discrim,
      true_abs         = true_abs_discrim,
      person_time_grid = person_time_grid,
      loo_obs_df       = loo_obs_df,
      loo_joint_df     = NULL
    )

    # 2. Doubled MCMCpack (+ missingness indicator items: 1 = absent, 0 = present)
    if (missingness && include_miss_items && n_miss_added > 0L) {
      mat_dbl_raw <- cbind(obs_mat_01, miss_mat_01[, keep_miss_cols, drop = FALSE])
      tm_dbl_raw  <- c(item_time_map, item_time_map[keep_miss_cols])
      ord_dbl     <- order(tm_dbl_raw)

      model_results[["MCMCpack_miss"]] <- fit_mcmcpack_model(
        mat              = mat_dbl_raw[, ord_dbl, drop = FALSE],
        item_time_map_in = tm_dbl_raw[ord_dbl],
        model_name       = "MCMCpack_miss",
        uses_miss_items  = TRUE,
        n_miss_added     = n_miss_added,
        theta_start      = theta_start,
        const_list       = const_list,
        time_sd_eff      = time_sd_eff,
        has_na           = any(is.na(mat_dbl_raw)),
        task_seed        = task_seed,
        true_ideal       = true_ideal,
        true_reg         = true_reg_discrim,
        true_abs         = true_abs_discrim,
        person_time_grid = person_time_grid,
        loo_obs_df       = loo_obs_df,
        loo_joint_df     = loo_joint_df
      )
    }
  }

  # ----------------------------------------------------------------------------
  # B. idealstan (HMC, Pathfinder, Laplace; discrim_corr = FALSE AND TRUE)
  # ----------------------------------------------------------------------------
  if (has_idealstan) {
    # Identification strategy:
    #   - All time processes (AR(1), Random Walk, GP, Splines): Fisher-information-
    #     weighted early/late item pinning (const_type = "items", 2 high + 2 low =
    #     4 items across early/late halves), weighting candidates by
    #     |discrim| * n_yes * n_no / (n_yes + n_no) so unanimous or heavily
    #     missing items are never selected as polarity anchors. Anchoring items
    #     in both halves locks polarity across time and prevents mid-series
    #     polarity inversions (especially in flexible spline and GP trajectories).
    n_pin_blocks <- 2L
    item_time_ids <- score_df %>%
      group_by(item_id, item_idx, time_id) %>%
      summarise(
        n_yes = sum(vote_01 == 1, na.rm = TRUE),
        n_no  = sum(vote_01 == 0, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        discrim     = true_reg_discrim[item_idx],
        time_id     = as.numeric(time_id),
        time_period = as.integer(cut(time_id, breaks = n_pin_blocks, labels = FALSE)),
        vote_var    = (n_yes * n_no) / pmax(n_yes + n_no, 1),
        pos_info    = pmax(discrim, 0) * vote_var,
        neg_info    = pmax(-discrim, 0) * vote_var,
        shape       = get_gbeta_shapes(discrim, a = -1, b = +1, phi = 750, return = "alpha"),
        scale       = get_gbeta_shapes(discrim, a = -1, b = +1, phi = 750, return = "beta")
      )

    high_ids <- item_time_ids %>%
      group_by(time_period) %>%
      arrange(desc(pos_info), desc(discrim)) %>%
      slice_head(n = 1L) %>%
      ungroup() %>%
      arrange(time_period)

    low_ids <- item_time_ids %>%
      dplyr::filter(!(item_id %in% high_ids$item_id)) %>%
      group_by(time_period) %>%
      arrange(desc(neg_info), discrim) %>%
      slice_head(n = 1L) %>%
      ungroup() %>%
      arrange(time_period)

    pin_spec <- list(
      const_type        = "items",
      restrict_ind_high = as.character(high_ids$item_id),
      restrict_ind_low  = as.character(low_ids$item_id),
      restrict_N_high   = high_ids$shape,
      restrict_sd_high  = high_ids$scale,
      restrict_sd_low   = low_ids$shape,
      restrict_N_low    = low_ids$scale
    )

    model_type_is <- if (missingness) 2L else 1L
    time_process_ideal <- switch(
      time_process,
      random = "random_walk",
      AR     = "AR1",
      time_process
    )

    is_specs <- tribble(
      ~model_name,        ~use_method,  ~dc,
      "idealstan",        "mcmc",       FALSE,
      "pathfinder",       "pathfinder", FALSE,
      "laplace",          "laplace",    FALSE
    )
    if (missingness && fit_discrim_corr) {
      is_specs <- bind_rows(
        is_specs,
        tribble(
          ~model_name,       ~use_method,  ~dc,
          "idealstan_corr",  "mcmc",       TRUE,
          "pathfinder_corr", "pathfinder", TRUE,
          "laplace_corr",    "laplace",    TRUE
        )
      )
    }

    for (r in seq_len(nrow(is_specs))) {
      mn <- is_specs$model_name[r]
      model_results[[mn]] <- fit_idealstan_model(
        sim_data           = sim_data,
        model_type         = model_type_is,
        use_method         = is_specs$use_method[r],
        discrim_corr_flag  = is_specs$dc[r],
        model_name         = mn,
        time_process_ideal = time_process_ideal,
        time_sd_eff        = time_sd_eff,
        spline_degree      = spline_degree,
        person_sd_use      = person_sd_use,
        spline_sd_use      = spline_sd_use,
        gp_rho_use         = gp_rho_use,
        gp_alpha_use       = gp_alpha_use,
        pin_spec           = pin_spec,
        task_seed          = task_seed,
        true_ideal         = true_ideal,
        true_reg           = true_reg_discrim,
        true_abs           = true_abs_discrim,
        person_time_grid   = person_time_grid,
        loo_obs_df         = loo_obs_df,
        loo_joint_df       = loo_joint_df
      )
    }
  }

  # ----------------------------------------------------------------------------
  # C. emIRT::dynIRT (observed-only AND doubled with missingness indicators)
  # ----------------------------------------------------------------------------
  if (has_emirt) {
    rc_obs <- matrix(0, nrow = N, ncol = J)
    rc_obs[cbind(score_df$person_idx, score_df$item_idx)] <- score_df$vote_emirt
    colnames(rc_obs) <- paste0("obs_", seq_len(J))

    rc_miss <- matrix(-1, nrow = N, ncol = J)
    rc_miss[cbind(score_df$person_idx, score_df$item_idx)] <- score_df$miss_emirt
    colnames(rc_miss) <- paste0("miss_", seq_len(J))

    startlegis <- matrix(0L, nrow = N, ncol = 1)
    endlegis   <- matrix(Tpts - 1L, nrow = N, ncol = 1)
    bs_obs_vec <- item_time_map - 1L

    # 1. Observed-only emIRT (strictly sorted by session)
    ord_em_obs <- order(bs_obs_vec)
    model_results[["emIRT"]] <- fit_emirt_model(
      rc_matrix        = rc_obs[, ord_em_obs, drop = FALSE],
      bill_session     = matrix(bs_obs_vec[ord_em_obs], ncol = 1),
      startlegis       = startlegis,
      endlegis         = endlegis,
      Tpts             = Tpts,
      constraint_ids   = constraint_ids,
      constraint_vals  = constraint_vals,
      time_sd_eff      = time_sd_eff,
      model_name       = "emIRT",
      uses_miss_items  = FALSE,
      n_miss_added     = NA_integer_,
      obs_col_idx      = seq_len(J),
      obs_item_ids     = ord_em_obs,
      true_ideal       = true_ideal,
      true_reg         = true_reg_discrim,
      true_abs         = true_abs_discrim,
      person_time_grid = person_time_grid,
      loo_obs_df       = loo_obs_df,
      loo_joint_df     = NULL
    )

    # 2. Doubled emIRT (+ missingness indicator items: +1 = absent, -1 = present)
    if (missingness && include_miss_items && n_miss_added > 0L) {
      rc_dbl_raw <- cbind(rc_obs, rc_miss[, keep_miss_cols, drop = FALSE])
      bs_dbl_raw <- c(bs_obs_vec, bs_obs_vec[keep_miss_cols])
      # CRITICAL: emIRT::dynIRT requires bill.session to be sorted by session
      ord_em_dbl <- order(bs_dbl_raw)
      rc_dbl_ord <- rc_dbl_raw[, ord_em_dbl, drop = FALSE]
      bs_dbl_ord <- matrix(bs_dbl_raw[ord_em_dbl], ncol = 1)

      col_nms       <- colnames(rc_dbl_ord)
      obs_col_idx   <- grep("^obs_", col_nms)
      obs_item_ids  <- as.integer(sub("^obs_", "", col_nms[obs_col_idx]))
      miss_col_idx  <- grep("^miss_", col_nms)
      miss_item_ids <- as.integer(sub("^miss_", "", col_nms[miss_col_idx]))

      model_results[["emIRT_miss"]] <- fit_emirt_model(
        rc_matrix        = rc_dbl_ord,
        bill_session     = bs_dbl_ord,
        startlegis       = startlegis,
        endlegis         = endlegis,
        Tpts             = Tpts,
        constraint_ids   = constraint_ids,
        constraint_vals  = constraint_vals,
        time_sd_eff      = time_sd_eff,
        model_name       = "emIRT_miss",
        uses_miss_items  = TRUE,
        n_miss_added     = n_miss_added,
        obs_col_idx      = obs_col_idx,
        obs_item_ids     = obs_item_ids,
        miss_col_idx     = miss_col_idx,
        miss_item_ids    = miss_item_ids,
        true_ideal       = true_ideal,
        true_reg         = true_reg_discrim,
        true_abs         = true_abs_discrim,
        person_time_grid = person_time_grid,
        loo_obs_df       = loo_obs_df,
        loo_joint_df     = loo_joint_df
      )
    }
  }

  # ----------------------------------------------------------------------------
  # D. Compute exact paired within-replication PSIS-LOO comparisons
  # ----------------------------------------------------------------------------
  pw_map <- lapply(model_results, function(df) attr(df, "loo_pointwise"))
  # Strip temporary pointwise attributes before binding so saved RDS stays compact
  for (mn in names(model_results)) {
    attr(model_results[[mn]], "loo_pointwise") <- NULL
  }

  ref_is_obs   <- if ("idealstan" %in% names(pw_map)) pw_map[["idealstan"]]$obs else NULL
  ref_is_joint <- if ("idealstan" %in% names(pw_map)) pw_map[["idealstan"]]$joint else NULL
  ref_is_abs   <- if ("idealstan" %in% names(pw_map)) pw_map[["idealstan"]]$abs else NULL

  elpd_obs_vec <- vapply(names(model_results), function(mn) {
    v <- model_results[[mn]]$elpd_loo_obs[1]
    if (length(v) == 1L && is.finite(v)) v else NA_real_
  }, numeric(1))
  elpd_joint_vec <- vapply(names(model_results), function(mn) {
    v <- model_results[[mn]]$elpd_loo_joint[1]
    if (length(v) == 1L && is.finite(v)) v else NA_real_
  }, numeric(1))

  rank_obs_vec   <- rep(NA_real_, length(elpd_obs_vec))
  names(rank_obs_vec) <- names(elpd_obs_vec)
  if (any(is.finite(elpd_obs_vec))) {
    ok_r <- is.finite(elpd_obs_vec)
    rank_obs_vec[ok_r] <- rank(-elpd_obs_vec[ok_r], ties.method = "average")
  }
  rank_joint_vec <- rep(NA_real_, length(elpd_joint_vec))
  names(rank_joint_vec) <- names(elpd_joint_vec)
  if (any(is.finite(elpd_joint_vec))) {
    ok_rj <- is.finite(elpd_joint_vec)
    rank_joint_vec[ok_rj] <- rank(-elpd_joint_vec[ok_rj], ties.method = "average")
  }

  paired_loo_tbl <- bind_rows(lapply(names(model_results), function(mn) {
    pw <- pw_map[[mn]]
    d_obs_is   <- paired_elpd_diff(pw$obs,   ref_is_obs)
    d_joint_is <- paired_elpd_diff(pw$joint, ref_is_joint)
    d_abs_is   <- paired_elpd_diff(pw$abs,   ref_is_abs)

    # Matched corr vs indep pair (e.g. idealstan_corr - idealstan)
    base_corr <- sub("_corr$", "", mn)
    d_corr_obs   <- c(diff = NA_real_, se = NA_real_)
    d_corr_joint <- c(diff = NA_real_, se = NA_real_)
    if (grepl("_corr$", mn) && base_corr %in% names(pw_map)) {
      d_corr_obs   <- paired_elpd_diff(pw$obs,   pw_map[[base_corr]]$obs)
      d_corr_joint <- paired_elpd_diff(pw$joint, pw_map[[base_corr]]$joint)
    }

    # Matched +miss vs MAR pair (e.g. MCMCpack_miss - MCMCpack, emIRT_miss - emIRT)
    base_miss <- sub("_miss$", "", mn)
    d_miss_obs <- c(diff = NA_real_, se = NA_real_)
    if (grepl("_miss$", mn) && base_miss %in% names(pw_map)) {
      d_miss_obs <- paired_elpd_diff(pw$obs, pw_map[[base_miss]]$obs)
    }

    tibble(
      model                         = mn,
      elpd_diff_obs_vs_is           = unname(d_obs_is["diff"]),
      se_diff_obs_vs_is             = unname(d_obs_is["se"]),
      looic_diff_obs_vs_is          = -2 * unname(d_obs_is["diff"]),
      elpd_diff_joint_vs_is         = unname(d_joint_is["diff"]),
      se_diff_joint_vs_is           = unname(d_joint_is["se"]),
      looic_diff_joint_vs_is        = -2 * unname(d_joint_is["diff"]),
      elpd_diff_abs_vs_is           = unname(d_abs_is["diff"]),
      se_diff_abs_vs_is             = unname(d_abs_is["se"]),
      looic_rank_obs                = unname(rank_obs_vec[mn]),
      looic_rank_joint              = unname(rank_joint_vec[mn]),
      elpd_diff_corr_vs_indep_obs   = unname(d_corr_obs["diff"]),
      se_diff_corr_vs_indep_obs     = unname(d_corr_obs["se"]),
      elpd_diff_corr_vs_indep_joint = unname(d_corr_joint["diff"]),
      se_diff_corr_vs_indep_joint   = unname(d_corr_joint["se"]),
      elpd_diff_miss_vs_mar_obs     = unname(d_miss_obs["diff"]),
      se_diff_miss_vs_mar_obs       = unname(d_miss_obs["se"])
    )
  }))

  # ----------------------------------------------------------------------------
  # E. Combine estimates, merge truth, and run downstream regression
  # ----------------------------------------------------------------------------
  gp_kernel_meta <- if (identical(time_process, "GP")) gp_kernel else NA_character_

  combined_ideal_points <- bind_rows(model_results) %>%
    left_join(paired_loo_tbl, by = "model") %>%
    left_join(true_ideal, by = c("person_id", "time_id")) %>%
    mutate(
      in_interval = as.numeric((true_ideal_point > ideal_point_low) &
                                 (true_ideal_point < ideal_point_high)),
      rmse        = sqrt((true_ideal_point - ideal_point)^2),
      rmse2       = sqrt((true_ideal_point_raw - ideal_point)^2),
      sim         = as.integer(task_id),
      iter        = as.integer(sim_iter),
      n_persons   = as.integer(n_persons),
      n_items     = as.integer(n_items),
      time_points = as.integer(time_points),
      time_sd     = time_sd_input,
      time_process = time_process,
      gp_kernel    = gp_kernel_meta,
      missingness  = missingness,
      true_discrim_corr = true_discrim_corr,
      emp_discrim_corr  = emp_discrim_corr,
      missing_rate      = miss_rate
    )

  # Independent null downstream outcome (true_coef = 0) on the exact same
  # (true_ideal_point, covar) grid for downstream hypothesis-testing ROC-AUC
  null_grid <- tibble(
    person_id    = true_ideal$person_id,
    time_id      = true_ideal$time_id,
    outcome_null = rnorm(
      n    = nrow(true_ideal),
      mean = -2 - 1 * true_ideal$true_ideal_point + 3 * true_ideal$covar
    )
  )
  combined_ideal_points <- left_join(
    combined_ideal_points, null_grid, by = c("person_id", "time_id")
  )

  # Downstream latent regression per model (standardize predictor to SD = 1
  # to match true_ideal_point and prevent shrinkage-driven slope inflation)
  over_regs <- split(combined_ideal_points, combined_ideal_points$model) %>%
    lapply(function(this_data) {
      m_name <- this_data$model[1]
      ok_rows <- is.finite(this_data$ideal_point) &
        is.finite(this_data$outcome) &
        is.finite(this_data$outcome_null) &
        is.finite(this_data$covar)
      if (sum(ok_rows) >= 10 && sd(this_data$ideal_point[ok_rows]) > 0) {
        reg_df <- this_data[ok_rows, , drop = FALSE]
        reg_df$ip_std <- as.numeric(scale(reg_df$ideal_point))
        c2      <- lm(outcome ~ ip_std * covar, data = reg_df)
        c3      <- summary(c2)$coefficients
        c2_null <- lm(outcome_null ~ ip_std * covar, data = reg_df)
        c3_null <- summary(c2_null)$coefficients
        if (nrow(c3) >= 4 && nrow(c3_null) >= 4) {
          return(tibble(
            est_coef           = unname(c3[4, 1]),
            est_coef_pval      = unname(c3[4, 4]),
            est_coef_null      = unname(c3_null[4, 1]),
            est_coef_pval_null = unname(c3_null[4, 4]),
            model              = m_name
          ))
        }
      }
      tibble(
        est_coef           = NA_real_,
        est_coef_pval      = NA_real_,
        est_coef_null      = NA_real_,
        est_coef_pval_null = NA_real_,
        model              = m_name
      )
    }) %>%
    bind_rows()

  combined_ideal_points <- left_join(combined_ideal_points, over_regs, by = "model")
  combined_ideal_points$task_time <- as.difftime(elapsed_secs(task_t0), units = "secs")

  message(sprintf("<<< Finished task %d / %d in %.1f sec",
                  task_id, n_sims, as.numeric(combined_ideal_points$task_time[1])))

  combined_ideal_points
}

# ------------------------------------------------------------------------------
# 5. Execute replications (with per-rep checkpointing) and save
# ------------------------------------------------------------------------------
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
ckpt_dir <- file.path(outdir, "checkpoints", sprintf("iter%d", sim_iter))
dir.create(ckpt_dir, recursive = TRUE, showWarnings = FALSE)
force_rerun <- env_lgl("FORCE", FALSE)

# Pre-check sim_gp binary ONCE before forking workers (matching id_sim_gen flags)
if (has_idealstan && time_process == "GP") {
  sf_gp <- system.file("stan_files", "sim_gp.stan", package = "idealstan")
  if (nzchar(sf_gp) && file.exists(sf_gp)) {
    invisible(cmdstanr::cmdstan_model(sf_gp, include_paths = dirname(sf_gp), cpp_options = list()))
  }
}

run_task_logged <- function(task_id) {
  ckpt_file <- file.path(ckpt_dir, sprintf("rep%03d.rds", task_id))
  if (file.exists(ckpt_file) && !force_rerun) {
    cached <- tryCatch(readRDS(ckpt_file), error = function(e) NULL)
    if (is.data.frame(cached) && nrow(cached) > 0L) {
      cat(sprintf("[%s] Resumed cached task %d / %d (iter=%d) from %s\n",
                  format(Sys.time(), "%H:%M:%S"), task_id, n_sims, sim_iter, basename(ckpt_file)))
      flush.console()
      return(cached)
    }
  }
  tryCatch({
    res <- simulate_task(task_id)
    saveRDS(res, ckpt_file)
    cat(sprintf("[%s] Checkpointed task %d / %d (iter=%d) in %.1f sec\n",
                format(Sys.time(), "%H:%M:%S"), task_id, n_sims, sim_iter,
                as.numeric(res$task_time[1])))
    flush.console()
    res
  }, error = function(e) {
    call_txt <- paste(deparse(conditionCall(e)), collapse = " ")
    message(sprintf("!!! TASK %d ERROR in %s: %s", task_id, call_txt, conditionMessage(e)))
    stop(e)
  })
}

if (num_workers > 1L) {
  results_list <- mclapply(seq_len(n_sims), run_task_logged,
                           mc.cores = num_workers, mc.preschedule = FALSE)
} else {
  results_list <- lapply(seq_len(n_sims), run_task_logged)
}

is_err <- vapply(results_list, function(x) is.null(x) || inherits(x, "try-error"), logical(1))
if (any(is_err)) {
  err_idx <- which(is_err)
  for (i in err_idx) {
    msg <- if (inherits(results_list[[i]], "try-error")) as.character(results_list[[i]]) else "NULL result (worker crashed or OOM)"
    message(sprintf("Worker error on task %d: %s", i, trimws(msg)))
  }
  if (all(is_err)) {
    stop(sprintf("All %d simulation tasks failed; refusing to write corrupt RDS file.", n_sims))
  }
}

out_file <- file.path(outdir, paste0(save_prefix, sim_iter, ".rds"))
saveRDS(results_list, out_file)
cat(sprintf("\nSaved %d / %d succeeded simulation replications to %s\n",
            sum(!is_err), length(results_list), out_file))
