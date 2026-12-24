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
#   - dwnominate::dwnominate
#
# When missingness == TRUE and INCLUDE_MISS_ITEMS == 1, the non-idealstan models
# (MCMCpack, emIRT, DW-NOMINATE) are fit TWICE on every simulated dataset in a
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
#                        "mcmcpack,idealstan,emirt,dwnominate")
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
#   N_BOOT              (200; parametric bootstrap reps for emIRT & DW-NOMINATE)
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
cmdstan_path_user  <- env_str("CMDSTAN_PATH", "")

stopifnot(time_process %in% c("random", "GP", "splines", "AR"))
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
all_groups <- c("mcmcpack", "idealstan", "emirt", "dwnominate")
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

has_mcmcpack   <- load_optional_pkg("MCMCpack", "mcmcpack")
has_emirt      <- load_optional_pkg("emIRT", "emirt")
has_dwnominate <- load_optional_pkg("dwnominate", "dwnominate") &&
  requireNamespace("pscl", quietly = TRUE) &&
  requireNamespace("wnominate", quietly = TRUE) &&
  requireNamespace("mice", quietly = TRUE)
# Keep pscl/wnominate/mice off the search path (they are called with explicit
# namespaces) so mice::filter/cbind/rbind cannot mask dplyr or base verbs.
if (!has_dwnominate && ("dwnominate" %in% active_groups)) {
  warning("dwnominate/pscl/wnominate/mice not all installed; skipping 'dwnominate' models.")
}
has_idealstan <- ("idealstan" %in% active_groups)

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
cat(sprintf("  TIMEPROC = %s | TIMESD = %g | TRUECOEF = %g\n",
            time_process, time_sd_input, true_coef))
cat(sprintf("  MISSING = %s | DISCRIM_CORR = %g | INCLUDE_MISS_ITEMS = %s | FIT_DISCRIM_CORR = %s\n",
            missingness, true_discrim_corr, include_miss_items, fit_discrim_corr))
cat(sprintf("  Active groups: idealstan=%s, emIRT=%s, MCMCpack=%s, DW-NOMINATE=%s\n",
            has_idealstan, has_emirt, has_mcmcpack, has_dwnominate))
cat(sprintf("  idealstan = %s | CmdStan = %s | cores = %d (workers=%d x cores_per_task=%d)\n",
            as.character(pkg_ver), as.character(cmdstanr::cmdstan_version()),
            total_cores, num_workers, cores_per_task))
cat(sprintf("  OUTDIR = %s | SEED = %d\n", outdir, base_seed))
cat("==============================================================================\n")

# ------------------------------------------------------------------------------
# 2. Patch idealstan:::.init_stan for discrim_corr = TRUE
# ------------------------------------------------------------------------------
# Default .init_stan initializes sigma_reg_free and sigma_abs_free at the exact
# midpoint (0 -> normal score z = 0), where gaussian_copula_lpdf can exhibit a
# flat/singular gradient for L-BFGS in Pathfinder/Laplace. Initializing unpinned
# discriminations from their marginal GenBeta prior (clamped to [0.05, 0.95]
# quantiles) while keeping pinned items at their exact prior means avoids this
# singularity while preserving identical priors.
if (has_idealstan && pkg_ver >= "1.1") {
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

make_placeholder_df <- function(person_time_grid, model_name, time_elapsed_sec,
                                uses_miss_items = FALSE, fits_discrim_corr = FALSE,
                                n_miss_items_added = NA_integer_) {
  person_time_grid %>%
    mutate(
      model               = model_name,
      ideal_point         = NA_real_,
      ideal_point_high    = NA_real_,
      ideal_point_low     = NA_real_,
      time_elapsed        = as.difftime(time_elapsed_sec, units = "secs"),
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
      rmse_abs_discrim    = NA_real_
    )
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

# Attach per-model scalar metadata (discrim recovery, discrim_rho, flags)
attach_model_meta <- function(df, true_ideal, uses_miss_items, fits_discrim_corr,
                              n_miss_items_added = NA_integer_,
                              est_reg = NULL, true_reg = NULL,
                              est_abs = NULL, true_abs = NULL,
                              rho_est = NA_real_, rho_lo = NA_real_, rho_hi = NA_real_,
                              true_rho = NA_real_) {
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
  df %>%
    mutate(
      uses_miss_items      = uses_miss_items,
      fits_discrim_corr    = fits_discrim_corr,
      n_miss_items_added   = as.integer(n_miss_items_added),
      fit_failed           = FALSE,
      est_discrim_rho      = rho_est,
      est_discrim_rho_low  = rho_lo,
      est_discrim_rho_high = rho_hi,
      rho_in_interval      = rho_cov,
      cor_reg_discrim      = dm$cor_reg_discrim,
      rmse_reg_discrim     = dm$rmse_reg_discrim,
      cor_abs_discrim      = dm$cor_abs_discrim,
      rmse_abs_discrim     = dm$rmse_abs_discrim
    )
}

# --- Estimator 1: MCMCpack::MCMCdynamicIRT1d ---------------------------------
fit_mcmcpack_model <- function(mat, item_time_map_in, model_name,
                               uses_miss_items, n_miss_added,
                               theta_start, const_list, time_sd_eff,
                               has_na, task_seed,
                               true_ideal, true_reg, true_abs,
                               person_time_grid) {
  message(sprintf("  Running %s (%d x %d)", model_name, nrow(mat), ncol(mat)))
  t0 <- Sys.time()
  beta_start <- if (has_na) 0 else NA

  fit <- tryCatch(
    MCMCdynamicIRT1d(
      datamatrix        = mat,
      item.time.map     = item_time_map_in,
      burnin            = mcmc_burnin,
      mcmc              = mcmc_iter,
      thin              = mcmc_thin,
      theta.constraints = const_list,
      theta.start       = theta_start,
      tau2.start        = time_sd_eff,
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

  attach_model_meta(
    ip_df, true_ideal = true_ideal,
    uses_miss_items = uses_miss_items, fits_discrim_corr = FALSE,
    n_miss_items_added = n_miss_added,
    est_reg = est_reg, true_reg = true_reg_use,
    est_abs = est_abs, true_abs = true_abs_use
  )
}

# --- Estimator 2: idealstan (HMC / Pathfinder / Laplace; indep / corr) -------
fit_idealstan_model <- function(sim_data, model_type, use_method, discrim_corr_flag,
                                model_name, time_process_ideal, time_sd_eff,
                                spline_degree, gp_alpha_use,
                                high_ids, low_ids, task_seed,
                                true_ideal, true_reg, true_abs,
                                person_time_grid) {
  message(sprintf("  Running %s (method=%s, discrim_corr=%s)",
                  model_name, use_method, discrim_corr_flag))
  t0 <- Sys.time()

  # Disable nested Pathfinder init so Pathfinder/Laplace do not run L-BFGS twice
  # and HMC starts cleanly from our marginal GenBeta initialization when
  # discrim_corr = TRUE.
  init_pf_flag <- FALSE

  fit <- tryCatch(
    id_estimate(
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
      person_sd         = 1,
      ar1_down          = -1,
      spline_degree     = spline_degree,
      gp_alpha          = gp_alpha_use,
      restrict_ind_high = high_ids$item_id,
      restrict_ind_low  = low_ids$item_id,
      restrict_N_high   = high_ids$shape,
      restrict_sd_high  = high_ids$scale,
      restrict_sd_low   = low_ids$shape,
      restrict_N_low    = low_ids$scale,
      fixtype           = "prefix",
      const_type        = "items",
      seed              = task_seed
    ),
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

  # Vectorized extraction of item discriminations (fast, matches item order 1..J)
  item_levels <- as.integer(as.character(levels(fit@score_data@score_matrix$item_id)))
  est_reg <- tryCatch({
    dm <- posterior::as_draws_matrix(fit@stan_samples$draws("sigma_reg_free"))
    meds <- apply(dm, 2, median, na.rm = TRUE)
    meds[order(item_levels)]
  }, error = function(e) NULL)

  est_abs <- if (missingness) {
    tryCatch({
      dm <- posterior::as_draws_matrix(fit@stan_samples$draws("sigma_abs_free"))
      meds <- apply(dm, 2, median, na.rm = TRUE)
      meds[order(item_levels)]
    }, error = function(e) NULL)
  } else NULL

  attach_model_meta(
    ip_df, true_ideal = true_ideal,
    uses_miss_items = FALSE, fits_discrim_corr = discrim_corr_flag,
    n_miss_items_added = NA_integer_,
    est_reg = est_reg, true_reg = true_reg,
    est_abs = est_abs, true_abs = if (missingness) true_abs else NULL,
    rho_est = rho_est, rho_lo = rho_lo, rho_hi = rho_hi,
    true_rho = if (discrim_corr_flag) true_discrim_corr else NA_real_
  )
}

# --- Estimator 3: emIRT::dynIRT ----------------------------------------------
fit_emirt_model <- function(rc_matrix, bill_session, startlegis, endlegis,
                            Tpts, constraint_ids, constraint_vals, time_sd_eff,
                            model_name, uses_miss_items, n_miss_added,
                            obs_col_idx, obs_item_ids,
                            miss_col_idx = integer(0), miss_item_ids = integer(0),
                            true_ideal, true_reg, true_abs,
                            person_time_grid) {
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
            threads = cores_per_task,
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
            .starts = list(alpha = alpha_start, beta = beta_start, x = x_start),
            .priors = list(
              x.mu0      = x_mu0,
              x.sigma0   = x_sigma0,
              beta.mu    = beta_mu,
              beta.sigma = beta_sigma,
              omega2     = omega2
            ),
            .control = list(
              threads = cores_per_task,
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
      bootstrap_results[, , b] <- fit_boot$means$x
    }
  }

  elap <- elapsed_secs(t0)

  # Summarize bootstrap draws (or fall back to standardized point estimates if < 20 valid)
  valid_boots <- which(apply(bootstrap_results, 3, function(m) !all(is.na(m))))
  if (length(valid_boots) >= 20) {
    bootstrap_long <- as.data.frame.table(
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
        ideal_point      = mean(Ideal_Point, na.rm = TRUE),
        ideal_point_low  = quantile(Ideal_Point, 0.025, na.rm = TRUE),
        ideal_point_high = quantile(Ideal_Point, 0.975, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        model        = model_name,
        time_elapsed = as.difftime(elap, units = "secs")
      )
  } else {
    x_std <- matrix(as.numeric(scale(as.numeric(x_hat))), nrow = N, ncol = Tpts)
    bootstrap_long <- expand_grid(person_id = as.character(seq_len(N)), time_id = seq_len(Tpts)) %>%
      mutate(
        ideal_point      = x_std[cbind(as.integer(person_id), time_id)],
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

  attach_model_meta(
    bootstrap_long, true_ideal = true_ideal,
    uses_miss_items = uses_miss_items, fits_discrim_corr = FALSE,
    n_miss_items_added = n_miss_added,
    est_reg = est_reg, true_reg = true_reg_use,
    est_abs = est_abs, true_abs = true_abs_use
  )
}

# --- Estimator 4: dwnominate::dwnominate -------------------------------------
fit_dwnominate_model <- function(rc_list, polarity_idx, spline_degree,
                                 model_name, uses_miss_items, n_miss_added,
                                 true_ideal, person_time_grid) {
  message(sprintf("  Running %s (%d sessions, B=%d bootstrap)",
                  model_name, length(rc_list), n_boot))
  t0 <- Sys.time()

  # Run dwnominate in an isolated temp working directory so parallel workers
  # never collide on Fortran scratch files if dwnominate writes to getwd().
  run_dwnom_isolated <- function(...) {
    dw_wd <- tempfile(pattern = paste0("dwnom_", Sys.getpid(), "_"))
    dir.create(dw_wd, recursive = TRUE, showWarnings = FALSE)
    old_wd <- setwd(dw_wd)
    on.exit({
      setwd(old_wd)
      unlink(dw_wd, recursive = TRUE)
    }, add = TRUE)
    out <- NULL
    invisible(capture.output(
      out <- suppressMessages(dwnominate::dwnominate(...))
    ))
    out
  }

  dw_fit <- tryCatch(
    run_dwnom_isolated(
      rc_list,
      dims     = 1,
      minvotes = 10,
      id       = "legis_id",
      polarity = polarity_idx,
      model    = spline_degree
    ),
    error = function(e) {
      message(sprintf("  %s FAILED: %s", model_name, conditionMessage(e)))
      NULL
    }
  )

  if (is.null(dw_fit) || is.null(dw_fit$legislators)) {
    return(make_placeholder_df(person_time_grid, model_name, elapsed_secs(t0),
                               uses_miss_items = uses_miss_items,
                               fits_discrim_corr = FALSE,
                               n_miss_items_added = n_miss_added))
  }

  # Pre-compute imputed rollcall yea/nay parameters per session once
  rc_all <- dw_fit$rollcalls
  leg_all <- dw_fit$legislators

  yeas_all <- rc_all$midpoint1D - rc_all$spread1D
  nays_all <- rc_all$midpoint1D + rc_all$spread1D
  if (any(is.na(yeas_all) | is.na(nays_all))) {
    imp_df <- tryCatch({
      comp <- NULL
      invisible(capture.output(
        comp <- mice::complete(mice::mice(data = tibble(yeas = yeas_all, nays = nays_all),
                                          method = "pmm", m = 1, maxit = 5, printFlag = FALSE))
      ))
      comp
    }, error = function(e) {
      tibble(
        yeas = ifelse(is.na(yeas_all), median(yeas_all, na.rm = TRUE), yeas_all),
        nays = ifelse(is.na(nays_all), median(nays_all, na.rm = TRUE), nays_all)
      )
    })
    yeas_all <- imp_df$yeas
    nays_all <- imp_df$nays
  }
  rc_all$yea_imp <- yeas_all
  rc_all$nay_imp <- nays_all

  # Compute session-specific vote probability matrices once
  session_ids <- seq_along(rc_list)
  session_probs <- lapply(session_ids, function(s) {
    rc <- rc_list[[s]]
    n_leg <- nrow(rc$votes)
    n_vot <- ncol(rc$votes)
    leg_s <- leg_all %>% dplyr::filter(session == s)
    rc_s  <- rc_all  %>% dplyr::filter(session == s)

    # Align ideals to rc$votes rows
    leg_coord <- rep(0, n_leg)
    m_leg <- match(rownames(rc$votes), leg_s$ID)
    ok_l <- !is.na(m_leg) & is.finite(leg_s$coord1D[m_leg])
    leg_coord[ok_l] <- leg_s$coord1D[m_leg[ok_l]]

    # Align rollcall yea/nay to rc$votes cols (by vote order or name)
    if (nrow(rc_s) == n_vot) {
      y_vec <- rc_s$yea_imp
      n_vec <- rc_s$nay_imp
    } else {
      y_vec <- rep(median(yeas_all, na.rm = TRUE), n_vot)
      n_vec <- rep(median(nays_all, na.rm = TRUE), n_vot)
      k_use <- min(nrow(rc_s), n_vot)
      if (k_use > 0) {
        y_vec[seq_len(k_use)] <- rc_s$yea_imp[seq_len(k_use)]
        n_vec[seq_len(k_use)] <- rc_s$nay_imp[seq_len(k_use)]
      }
    }

    vp <- tryCatch({
      p_mat <- NULL
      invisible(capture.output(
        p_mat <- wnominate::nomprob(
          yea       = matrix(y_vec, ncol = 1),
          nay       = matrix(n_vec, ncol = 1),
          ideal     = matrix(leg_coord, ncol = 1),
          Beta      = dw_fit$beta,
          dimweight = dw_fit$weights
        )
      ))
      p_mat
    }, error = function(e) matrix(0.5, nrow = n_leg, ncol = n_vot))

    vp[is.na(vp)] <- 0.5
    pmin(pmax(vp, 0), 1)
  })

  # Parametric bootstrap (sequential inside worker to avoid nested forks)
  over_boot <- lapply(seq_len(n_boot), function(b) {
    boot_rc_list <- lapply(session_ids, function(s) {
      rc <- rc_list[[s]]
      vp <- session_probs[[s]]
      new_votes <- matrix(
        as.numeric(rbinom(length(rc$votes), size = 1, prob = as.numeric(vp))),
        nrow = nrow(rc$votes), ncol = ncol(rc$votes)
      )
      # Preserve original missingness pattern (or ensure at least 1 NA)
      orig_na <- is.na(rc$votes)
      if (any(orig_na)) {
        new_votes[orig_na] <- NA_real_
      } else {
        new_votes[sample(length(new_votes), 1)] <- NA_real_
      }
      attributes(new_votes) <- attributes(rc$votes)
      rc$votes <- new_votes
      rc
    })

    boot_fit <- tryCatch(
      run_dwnom_isolated(
        boot_rc_list,
        dims     = 1,
        minvotes = 10,
        lop      = 0,
        id       = "legis_id",
        polarity = polarity_idx,
        start    = dw_fit$start,
        model    = spline_degree
      ),
      error = function(e) NULL
    )

    if (is.null(boot_fit) || is.null(boot_fit$legislators)) return(NULL)
    boot_fit$legislators %>%
      dplyr::select(coord1D, ID, session) %>%
      mutate(
        bootstrap = b,
        coord1D   = as.numeric(scale(coord1D))
      )
  }) %>% bind_rows()

  elap <- elapsed_secs(t0)

  if (nrow(over_boot) > 0 && length(unique(over_boot$bootstrap)) >= 20) {
    dw_unc <- over_boot %>%
      group_by(ID, session) %>%
      summarise(
        ideal_point      = mean(coord1D, na.rm = TRUE),
        ideal_point_low  = quantile(coord1D, 0.025, na.rm = TRUE),
        ideal_point_high = quantile(coord1D, 0.975, na.rm = TRUE),
        .groups = "drop"
      )
  } else {
    dw_unc <- dw_fit$legislators %>%
      dplyr::select(coord1D, ID, session) %>%
      mutate(
        ideal_point      = as.numeric(scale(coord1D)),
        ideal_point_low  = NA_real_,
        ideal_point_high = NA_real_
      )
  }

  dw_df <- dw_unc %>%
    transmute(
      person_id        = str_extract(as.character(ID), "[0-9]+"),
      time_id          = as.numeric(session),
      ideal_point      = ideal_point,
      ideal_point_low  = ideal_point_low,
      ideal_point_high = ideal_point_high,
      model            = model_name,
      time_elapsed     = as.difftime(elap, units = "secs")
    )

  # Ensure full person x time grid (DW-NOMINATE can drop legislators with < minvotes)
  dw_df <- person_time_grid %>%
    left_join(dw_df, by = c("person_id", "time_id")) %>%
    mutate(
      model        = model_name,
      time_elapsed = as.difftime(elap, units = "secs")
    )

  attach_model_meta(
    dw_df, true_ideal = true_ideal,
    uses_miss_items = uses_miss_items, fits_discrim_corr = FALSE,
    n_miss_items_added = n_miss_added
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

  spline_degree <- if (time_process == "splines" && time_sd_input >= 1) 3L else 2L
  time_sd_eff   <- if (time_process == "splines") 0.4 else time_sd_input
  gp_alpha_use  <- if (time_process == "GP" && time_sd_eff == 1) 0.2 else 0.5
  num_ids       <- 1L

  # --- Simulate dataset with idealstan >= 1.1 ---
  sim_data <- id_sim_gen(
    num_person      = n_persons,
    num_items       = n_items,
    time_sd         = time_sd_eff,
    ideal_pts_sd    = 1,
    inflate         = missingness,
    discrim_corr    = true_discrim_corr,
    time_process    = time_process,
    spline_basis_sd = 1,
    gp_rho          = 0.5,
    gp_alpha        = gp_alpha_use,
    time_points     = time_points,
    spline_degree   = spline_degree
  )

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
  # MCMCpack / emIRT / DW-NOMINATE; highest/lowest vote discrim for idealstan)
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
      person_time_grid = person_time_grid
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
        person_time_grid = person_time_grid
      )
    }
  }

  # ----------------------------------------------------------------------------
  # B. idealstan (HMC, Pathfinder, Laplace; discrim_corr = FALSE AND TRUE)
  # ----------------------------------------------------------------------------
  if (has_idealstan) {
    # Identify items to pin (highest and lowest true vote discrimination)
    item_time_ids <- distinct(sim_data@score_matrix, item_id, time_id) %>%
      left_join(
        tibble(discrim = true_reg_discrim, item_id = factor(seq_len(J))),
        by = "item_id"
      ) %>%
      mutate(
        time_id     = as.numeric(time_id),
        time_period = as.numeric(cut(time_id, 2, labels = c(1, 2)))
      ) %>%
      group_by(time_period) %>%
      dplyr::filter(discrim %in% c(max(discrim), min(discrim))) %>%
      ungroup() %>%
      mutate(
        shape = get_gbeta_shapes(discrim, a = -1, b = +1, phi = 750, return = "alpha"),
        scale = get_gbeta_shapes(discrim, a = -1, b = +1, phi = 750, return = "beta")
      )

    high_ids <- arrange(item_time_ids, desc(discrim)) %>% dplyr::slice(seq_len(num_ids))
    low_ids  <- arrange(item_time_ids, discrim)       %>% dplyr::slice(seq_len(num_ids))

    model_type_is <- if (missingness) 2L else 1L
    time_process_ideal <- case_match(
      time_process,
      "random" ~ "random_walk",
      "AR"     ~ "AR1",
      .default = time_process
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
        gp_alpha_use       = gp_alpha_use,
        high_ids           = high_ids,
        low_ids            = low_ids,
        task_seed          = task_seed,
        true_ideal         = true_ideal,
        true_reg           = true_reg_discrim,
        true_abs           = true_abs_discrim,
        person_time_grid   = person_time_grid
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
      rc_matrix       = rc_obs[, ord_em_obs, drop = FALSE],
      bill_session    = matrix(bs_obs_vec[ord_em_obs], ncol = 1),
      startlegis      = startlegis,
      endlegis        = endlegis,
      Tpts            = Tpts,
      constraint_ids  = constraint_ids,
      constraint_vals = constraint_vals,
      time_sd_eff     = time_sd_eff,
      model_name      = "emIRT",
      uses_miss_items = FALSE,
      n_miss_added    = NA_integer_,
      obs_col_idx     = seq_len(J),
      obs_item_ids    = ord_em_obs,
      true_ideal      = true_ideal,
      true_reg        = true_reg_discrim,
      true_abs        = true_abs_discrim,
      person_time_grid = person_time_grid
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
        rc_matrix       = rc_dbl_ord,
        bill_session    = bs_dbl_ord,
        startlegis      = startlegis,
        endlegis        = endlegis,
        Tpts            = Tpts,
        constraint_ids  = constraint_ids,
        constraint_vals = constraint_vals,
        time_sd_eff     = time_sd_eff,
        model_name      = "emIRT_miss",
        uses_miss_items = TRUE,
        n_miss_added    = n_miss_added,
        obs_col_idx     = obs_col_idx,
        obs_item_ids    = obs_item_ids,
        miss_col_idx    = miss_col_idx,
        miss_item_ids   = miss_item_ids,
        true_ideal      = true_ideal,
        true_reg        = true_reg_discrim,
        true_abs        = true_abs_discrim,
        person_time_grid = person_time_grid
      )
    }
  }

  # ----------------------------------------------------------------------------
  # D. DW-NOMINATE (observed-only AND doubled with missingness indicators)
  # ----------------------------------------------------------------------------
  if (has_dwnominate) {
    polarity_idx <- order(person_means, decreasing = TRUE)[1]

    build_rc_list <- function(add_miss = FALSE) {
      lapply(seq_len(Tpts), function(t_idx) {
        j_t <- which(item_time_map == t_idx)
        rc_mat <- obs_mat_01[, j_t, drop = FALSE]
        colnames(rc_mat) <- paste0("vote_", j_t)

        if (add_miss) {
          j_m <- intersect(j_t, keep_miss_cols)
          if (length(j_m) > 0) {
            m_mat <- miss_mat_01[, j_m, drop = FALSE]
            colnames(m_mat) <- paste0("miss_", j_m)
            rc_mat <- cbind(rc_mat, m_mat)
          }
        }

        # Ensure at least 1 NA in matrix (avoids dwnominate edge case on complete data)
        if (!any(is.na(rc_mat))) {
          rc_mat[sample(length(rc_mat), 1)] <- NA_real_
        }
        rownames(rc_mat) <- paste0("legis_", seq_len(N))

        rc_obj <- pscl::rollcall(
          data        = rc_mat,
          yea         = 1,
          nay         = 0,
          missing     = NA,
          legis.names = rownames(rc_mat),
          vote.names  = colnames(rc_mat),
          legis.data  = data.frame(
            legis_id = rownames(rc_mat),
            party    = as.character(as.integer(runif(N) > 0.5))
          )
        )
        names(attr(rc_obj$votes, "dimnames")) <- c("legis_id", "vote.names")
        rc_obj
      })
    }

    # 1. Observed-only DW-NOMINATE
    model_results[["DW-NOMINATE"]] <- fit_dwnominate_model(
      rc_list          = build_rc_list(add_miss = FALSE),
      polarity_idx     = polarity_idx,
      spline_degree    = spline_degree,
      model_name       = "DW-NOMINATE",
      uses_miss_items  = FALSE,
      n_miss_added     = NA_integer_,
      true_ideal       = true_ideal,
      person_time_grid = person_time_grid
    )

    # 2. Doubled DW-NOMINATE (+ missingness indicator items: 1 = absent, 0 = present)
    if (missingness && include_miss_items && n_miss_added > 0L) {
      model_results[["DW-NOMINATE_miss"]] <- fit_dwnominate_model(
        rc_list          = build_rc_list(add_miss = TRUE),
        polarity_idx     = polarity_idx,
        spline_degree    = spline_degree,
        model_name       = "DW-NOMINATE_miss",
        uses_miss_items  = TRUE,
        n_miss_added     = n_miss_added,
        true_ideal       = true_ideal,
        person_time_grid = person_time_grid
      )
    }
  }

  # ----------------------------------------------------------------------------
  # E. Combine estimates, merge truth, and run downstream regression
  # ----------------------------------------------------------------------------
  combined_ideal_points <- bind_rows(model_results) %>%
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
      missingness  = missingness,
      true_discrim_corr = true_discrim_corr,
      emp_discrim_corr  = emp_discrim_corr,
      missing_rate      = miss_rate
    )

  # Downstream latent regression per model
  over_regs <- split(combined_ideal_points, combined_ideal_points$model) %>%
    lapply(function(this_data) {
      m_name <- this_data$model[1]
      ok_rows <- is.finite(this_data$ideal_point) &
        is.finite(this_data$outcome) &
        is.finite(this_data$covar)
      if (sum(ok_rows) >= 10 && sd(this_data$ideal_point[ok_rows]) > 0) {
        c2 <- lm(outcome ~ ideal_point * covar, data = this_data[ok_rows, , drop = FALSE])
        c3 <- summary(c2)$coefficients
        if (nrow(c3) >= 4) {
          return(tibble(
            est_coef      = unname(c3[4, 1]),
            est_coef_pval = unname(c3[4, 4]),
            model         = m_name
          ))
        }
      }
      tibble(est_coef = NA_real_, est_coef_pval = NA_real_, model = m_name)
    }) %>%
    bind_rows()

  combined_ideal_points <- left_join(combined_ideal_points, over_regs, by = "model")
  combined_ideal_points$task_time <- as.difftime(elapsed_secs(task_t0), units = "secs")

  message(sprintf("<<< Finished task %d / %d in %.1f sec",
                  task_id, n_sims, as.numeric(combined_ideal_points$task_time[1])))

  combined_ideal_points
}

# ------------------------------------------------------------------------------
# 5. Execute replications and save
# ------------------------------------------------------------------------------
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

run_task_logged <- function(task_id) {
  tryCatch(
    simulate_task(task_id),
    error = function(e) {
      call_txt <- paste(deparse(conditionCall(e)), collapse = " ")
      message(sprintf("!!! TASK %d ERROR in %s: %s", task_id, call_txt, conditionMessage(e)))
      stop(e)
    }
  )
}

if (num_workers > 1L) {
  results_list <- mclapply(seq_len(n_sims), run_task_logged, mc.cores = num_workers)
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
