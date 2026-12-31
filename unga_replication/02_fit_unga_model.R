#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 02_fit_unga_model.R
#
# Universal UNGA ideal point estimation script using idealstan >= 1.1
# (with Gaussian-copula correlated item discriminations: discrim_corr = TRUE).
# Works identically for local Pathfinder exploration and Texas A&M GRACE
# full MCMC (Random Walk & Gaussian Process) cluster runs.
#
# Configuration via environment variables (defaults in parentheses):
#   DATA_RDS          ("data/unga/unga_merged_1946_2023.rds")
#   SPEC              ("mar" | "all_abs" | "strategic_abs" | "strict_strategic_abs")
#   DISCRIM_CORR      (0 | 1; forced to 0 for SPEC="mar")
#   DISCRIM_CORR_ETA  (2; Beta(eta, eta) prior on (rho+1)/2)
#   TIME_PROC         ("random_walk" | "GP" | "AR1" | "splines" | "none")
#   MODEL_FAMILY      ("grm_mixed" [5/6 for 3-cat, 1/2 for 2-cat] |
#                      "grm" [5/6 for all] | "ratingscale" [3/4 for all])
#   ERA               ("full" [1946-2023] | "modern" [1990-2023])
#   METHOD            ("pathfinder" | "mcmc" | "laplace")
#   DISCRIM_BOUND     (5; symmetric [-b, b] GenBeta(2,2) bounds for discriminations)
#   CONST_TYPE        ("items" | "persons"; default "items" pins 5 high + 5 low
#                      Voeten-anchored resolutions spread evenly across decades)
#   PIN_CONCENTRATION (5000; Beta concentration M = alpha + beta for item pins;
#                      gives prior SD ~ 0.05 on [-5, +5] so pins resist reflection)
#   ANCHOR_HIGH       (comma-separated item IDs or person IDs; defaults by era/const_type)
#   ANCHOR_LOW        (comma-separated item IDs or person IDs; defaults by era/const_type)
#   FIX_HIGH          (target discriminations for items or ideal points for persons)
#   FIX_LOW           (target discriminations for items or ideal points for persons)
#   PERSON_SD         (1 for const_type="items", 2 for const_type="persons")
#   TIME_VAR          (5; exponential rate on RW innovation SD -> prior mean 0.20)
#   GP_RHO            (0.2; exponential rate on GP length-scale -> prior mean 5 sessions)
#   GP_ALPHA          (1.0; exponential rate on GP marginal SD -> prior mean 1.0)
#   GP_NUGGET         (0.05; residual jitter/nugget variance in GP)
#   TIME_CENTER_CUTOFF(50; centered RW/AR1 when T >= cutoff)
#   NCHAINS           (4 for mcmc, 4 paths for pathfinder)
#   NITERS            (1000)
#   WARMUP            (1000)
#   NCORES            (parallel::detectCores() - 1)
#   SEED              (20261222)
#   INIT_PATHFINDER   (auto: 0 for pathfinder, 1 for mcmc)
#   SAVE_FULL_FIT     (0 for pathfinder, 1 for mcmc)
#   OUTDIR            ("unga_replication/results")
#   SAVE_CSV_DIR      ("" -> tempdir; set to scratch dir on GRACE for CmdStan CSVs)
#   CMDSTAN_PATH      ("" -> default cmdstanr::cmdstan_path())
#   RUN_TAG           ("" -> auto-generated from spec/corr/time_proc/era/method)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(posterior)
  library(cmdstanr)
  library(idealstan)
})

options(cmdstanr_warn_inits = FALSE)

# ------------------------------------------------------------------------------
# 1. Read configuration (CLI args KEY=VALUE override environment variables)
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

data_rds           <- env_str("DATA_RDS", "data/unga/unga_merged_1946_2023.rds")
spec               <- env_str("SPEC", "mar")
discrim_corr       <- env_lgl("DISCRIM_CORR", FALSE)
discrim_corr_eta   <- env_num("DISCRIM_CORR_ETA", 2)
time_proc          <- env_str("TIME_PROC", "random_walk")
model_family       <- env_str("MODEL_FAMILY", "grm_mixed")
era                <- env_str("ERA", "full")
fit_method         <- env_str("METHOD", "pathfinder")
discrim_bound      <- env_num("DISCRIM_BOUND", 5)
const_type         <- env_str("CONST_TYPE", "items")
pin_concentration  <- env_num("PIN_CONCENTRATION", 5000)
fix_high_str       <- env_str("FIX_HIGH", "")
fix_low_str        <- env_str("FIX_LOW", "")
person_sd          <- env_num("PERSON_SD", if (const_type == "items") 1 else 2)
time_var           <- env_num("TIME_VAR", 10)
gp_rho             <- env_num("GP_RHO", 0.1)
gp_alpha           <- env_num("GP_ALPHA", 1.5)
gp_nugget          <- env_num("GP_NUGGET", 0.05)
gp_kernel          <- env_str("GP_KERNEL", "exp_quad")
time_center_cutoff <- env_int("TIME_CENTER_CUTOFF", 100)
nchains            <- env_int("NCHAINS", if (fit_method == "pathfinder") 1L else 4L)
niters             <- env_int("NITERS", if (fit_method == "pathfinder") 400L else 1000L)
warmup             <- env_int("WARMUP", 1000L)
ncores             <- env_int("NCORES", max(1L, parallel::detectCores() - 1L))
pf_history_size    <- env_int("PF_HISTORY_SIZE", 25L)
pf_num_elbo_draws  <- env_int("PF_ELBO_DRAWS", 10L)
pf_max_lbfgs_iters <- env_int("PF_MAX_ITERS", 300L)
this_seed          <- env_int("SEED", 20261222L)
init_pf            <- env_lgl("INIT_PATHFINDER", fit_method == "mcmc")
save_full_fit      <- env_lgl("SAVE_FULL_FIT", fit_method == "mcmc")
outdir             <- env_str("OUTDIR", "unga_replication/results")
save_csv_dir       <- env_str("SAVE_CSV_DIR", "")
cmdstan_path_user  <- env_str("CMDSTAN_PATH", "")
run_tag            <- env_str("RUN_TAG", "")

# Validate options
stopifnot(spec %in% c("mar", "all_abs", "strategic_abs", "strict_strategic_abs"))
stopifnot(time_proc %in% c("random_walk", "GP", "AR1", "splines", "none"))
stopifnot(model_family %in% c("grm_mixed", "grm", "ratingscale"))
stopifnot(era %in% c("full", "modern"))
stopifnot(fit_method %in% c("pathfinder", "mcmc", "laplace"))
stopifnot(const_type %in% c("items", "persons"))
stopifnot(gp_kernel %in% c("exp_quad", "matern52"))

has_gp_kernel_arg <- "gp_kernel" %in% names(formals(idealstan::id_estimate))
if (gp_kernel != "exp_quad" && !has_gp_kernel_arg) {
  stop("gp_kernel='", gp_kernel, "' requires idealstan >= 1.1 with PR #53 merged.")
}

if (spec == "mar") {
  discrim_corr <- FALSE
}

# Verify idealstan >= 1.1 when discrim_corr is requested
pkg_ver <- packageVersion("idealstan")
if (discrim_corr && pkg_ver < "1.1") {
  stop("discrim_corr = TRUE requires idealstan >= 1.1 (found ", pkg_ver, ").")
}

# Initialization improvements for idealstan 1.1 on large dynamic panels (T=76, J=4349):
#   1. Smoothly initialize dynamic ideal point trajectories:
#        - For GP (time_proc == 4): initialize L_tp1_var[t, i] = L_full[i] (the GP
#          prior mean), rather than all zeros, so initial state is on the GP prior.
#        - For non-centered RW (time_proc == 2, T < center_cutoff): initialize
#          L_tp1_var[1, ] near 0 (or person anchors if const_type == 1), innovations
#          t = 2..T at 0, and moderate time_var_free in [0.15, 0.30].
#   2. When discrim_corr = TRUE, draw unpinned sigma_reg_free and sigma_abs_free
#      from their marginal GenBeta prior instead of exact 0 (midpoint), so normal
#      scores start at z1, z2 ~ N(0, 1) and gaussian_copula_lpdf is strictly
#      concave at rho = 0 (avoiding the z1=z2=0 boundary singularity in Pathfinder).
#      For const_type == 2 ("items"), pinned discriminations are always kept at
#      their exact GenBeta prior mean.
{
  orig_init_stan <- get(".init_stan", envir = asNamespace("idealstan"))
  patched_init_stan <- function(chain_id = NULL, this_data = NULL) {
    out <- orig_init_stan(chain_id = chain_id, this_data = this_data)
    if (isTRUE(this_data$T > 1)) {
      p_init <- getOption("unga_init_person_scores", default = NULL)
      if (!is.null(p_init) && length(p_init) == this_data$num_legis) {
        base_L <- p_init + stats::rnorm(this_data$num_legis, 0, 0.15)
      } else {
        base_L <- stats::rnorm(this_data$num_legis, 0, 0.25)
      }
      if (isTRUE(this_data$time_proc == 4)) {
        out$L_full <- base_L
        if (isTRUE(this_data$const_type == 1)) {
          out$L_full[this_data$restrict_high] <- this_data$fix_high
          out$L_full[this_data$restrict_low]  <- this_data$fix_low
        }
        out$L_tp1_var <- matrix(rep(out$L_full, each = this_data$T),
                                nrow = this_data$T, ncol = this_data$num_legis)
      } else if (isTRUE(this_data$time_proc == 2) &&
                 isTRUE(this_data$T < this_data$center_cutoff)) {
        out$L_tp1_var[1, ] <- base_L
        if (isTRUE(this_data$const_type == 1)) {
          out$L_tp1_var[1, this_data$restrict_high] <- this_data$fix_high
          out$L_tp1_var[1, this_data$restrict_low]  <- this_data$fix_low
        }
        out$time_var_free <- stats::runif(this_data$num_legis, 0.15, 0.30)
      }
    }
    if (isTRUE(this_data$pos_discrim == 0)) {
      J <- this_data$num_bills
      pol <- getOption("unga_init_item_pol", default = NULL)
      if (isTRUE(this_data$num_corr > 0)) {
        u_reg <- stats::rbeta(J, this_data$discrim_reg_scale, this_data$discrim_reg_shape)
        u_reg <- pmin(pmax(u_reg, 0.05), 0.95)
        u_abs <- stats::rbeta(J, this_data$discrim_abs_scale, this_data$discrim_abs_shape)
        u_abs <- pmin(pmax(u_abs, 0.05), 0.95)
        s_reg <- this_data$discrim_reg_lb + u_reg * this_data$discrim_reg_upb
        if (!is.null(pol) && length(pol) == J) {
          s_reg <- ifelse(pol != 0, pol * abs(s_reg), s_reg)
        }
        out$sigma_reg_free <- s_reg
        out$sigma_abs_free <- this_data$discrim_miss_lb + u_abs * this_data$discrim_miss_upb
        out$discrim_rho <- array(0.0, dim = 1L)
      } else if (!is.null(pol) && length(pol) == J) {
        # Orient non-correlated initial discriminations consistently with the
        # pinned items/persons so Pathfinder/MCMC starts in one global mode
        out$sigma_reg_free <- pol * stats::runif(J, 0.4, 1.0)
      }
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

if (nzchar(cmdstan_path_user)) {
  cmdstanr::set_cmdstan_path(cmdstan_path_user)
}

# Determine model_type:
#   grm_mixed:   3-cat items use GRM (5 MAR / 6 hurdle), 2-cat items use Binary 2PL (1 MAR / 2 hurdle)
#   grm:         5 = non-inflated (MAR), 6 = inflated (hurdle)
#   ratingscale: 3 = non-inflated (MAR), 4 = inflated (hurdle)
is_inflated <- (spec != "mar")
model_type <- if (model_family %in% c("grm_mixed", "grm")) {
  if (is_inflated) 6L else 5L
} else {
  if (is_inflated) 4L else 3L
}

if (!nzchar(run_tag)) {
  corr_str <- if (discrim_corr) "corr" else "indep"
  tp_str   <- if (time_proc == "GP" && gp_kernel != "exp_quad") paste0("GP_", gp_kernel) else time_proc
  run_tag <- sprintf("unga_%s_%s_%s_%s_%s_%s_b%g",
                     era, model_family, spec, corr_str, tp_str, fit_method, discrim_bound)
}

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
if (nzchar(save_csv_dir)) {
  dir.create(save_csv_dir, recursive = TRUE, showWarnings = FALSE)
} else {
  save_csv_dir <- NULL
}

cat("==============================================================================\n")
cat("UNGA idealstan Replication Fit\n")
cat(sprintf("  Run tag:       %s\n", run_tag))
cat(sprintf("  idealstan:     %s | CmdStan: %s\n", as.character(pkg_ver), cmdstanr::cmdstan_version()))
cat(sprintf("  Era:           %s | Model: %s (type=%d) | Spec: %s\n", era, model_family, model_type, spec))
cat(sprintf("  discrim_corr:  %s (eta=%g) | discrim_bound: +/-%g | const_type: %s\n",
            discrim_corr, discrim_corr_eta, discrim_bound, const_type))
cat(sprintf("  Time process:  %s (center_cutoff=%d, time_var=%g, gp_rho=%g, gp_alpha=%g, gp_nugget=%g, gp_kernel=%s)\n",
            time_proc, time_center_cutoff, time_var, gp_rho, gp_alpha, gp_nugget, gp_kernel))
cat(sprintf("  Method:        %s | chains/paths=%d | niters=%d | warmup=%d | cores=%d\n",
            fit_method, nchains, niters, warmup, ncores))
cat("==============================================================================\n")

# ------------------------------------------------------------------------------
# 2. Load merged dataset and subset to requested era & missingness specification
# ------------------------------------------------------------------------------
bundle <- readRDS(data_rds)
votes <- bundle$votes_long

if (era == "modern") {
  votes <- votes %>% filter(session_num >= 45L)
}

votes <- switch(
  spec,
  mar                  = votes %>% filter(keep_mar),
  all_abs              = votes %>% filter(keep_all_abs),
  strategic_abs        = votes %>% filter(keep_strategic_abs),
  strict_strategic_abs = votes %>% filter(keep_strict_strategic)
)

# Re-check non-unanimous items after era/spec subsetting and record observed category count
item_var <- votes %>%
  filter(!is.na(outcome_ord)) %>%
  group_by(bridged_item_id) %>%
  summarise(
    n_cats  = n_distinct(outcome_ord),
    min_cat = min(outcome_ord),
    max_cat = max(outcome_ord),
    .groups = "drop"
  ) %>%
  filter(n_cats >= 2L)

votes <- votes %>%
  inner_join(item_var, by = "bridged_item_id")

# Re-index consecutive integer time_id within the selected era
era_sessions <- sort(unique(votes$session_num))
era_time_map <- tibble(
  session_num = era_sessions,
  era_time_idx = seq_along(era_sessions)
)

votes <- votes %>%
  left_join(era_time_map, by = "session_num")

# For grm_mixed: items with all 3 categories (No < Abstain < Yes) use GRM (5/6, ordered_id=3);
# items with only 2 observed categories (e.g. Abstain/Yes or No/Yes) use Binary 2PL (1/2,
# outcome recoded to 0/1, ordered_id=0) to avoid empty-category cutpoint collapse.
if (model_family == "grm_mixed") {
  votes <- votes %>%
    mutate(
      outcome_use = case_when(
        is.na(outcome_ord) ~ NA_integer_,
        n_cats == 3L       ~ outcome_ord,
        outcome_ord == min_cat ~ 0L,
        TRUE               ~ 1L
      ),
      model_id_use = case_when(
        n_cats == 3L & is_inflated  ~ 6L,
        n_cats == 3L & !is_inflated ~ 5L,
        n_cats == 2L & is_inflated  ~ 2L,
        TRUE                        ~ 1L
      ),
      ordered_id_use = ifelse(n_cats == 3L, 3L, 0L)
    )
  cat(sprintf("  grm_mixed breakdown: %d three-category GRM items | %d two-category Binary 2PL items\n",
              sum(item_var$n_cats == 3L), sum(item_var$n_cats == 2L)))
} else {
  votes <- votes %>%
    mutate(outcome_use = outcome_ord)
}

# Identification anchors (default: const_type = "items", pinning 5 HIGH and
# 5 LOW resolutions derived from the original Voeten/Bailey scores and spread
# evenly across every decade from the 1940s through the 2010s, preferring
# multi-session bridged resolutions where available so 26 sessions are directly
# anchored across the full 1946-2019 Voeten span):
#   HIGH (pro-US/Western = Yes, non-Western/Soviet = No):
#     1. B_470  (1956-59, S11-14) R/11/84B     China Representation             Voeten beta = +2.24
#     2. B_1077 (1969-70, S24-25) R/24/2516    Korea                            Voeten beta = +4.53
#     3. B_2170 (1980,    S35)    R/35/190     Chile, Trust Fund                Voeten beta = +3.91
#     4. B_4011 (1996,    S51)    A/RES/51/113 Human Rights, Cuba               Voeten beta = +3.57
#     5. B_6155 (2018-19, S73-74) A/RES/73/263 Human Rights in Crimea           Voeten beta = +3.10
#   LOW (pro-US/Western = No, non-Western/Soviet = Yes):
#     1. B_49   (1947,    S2)     R/2/463      Greece Troop Withdrawal          Voeten beta = -2.91
#     2. B_1086 (1969-70, S24-25) R/24/2559    Oman, Self-Determination         Voeten beta = -3.37
#     3. B_3368 (1988-91, S43-46) R/43/175A    Palestine, Rights Committee      Voeten beta = -4.05
#     4. B_4679 (2006-09, S61-64) A/RES/61/78  Nuclear Disarmament              Voeten beta = -4.47
#     5. B_5316 (2014-19, S69-74) A/RES/69/21  Division for Palestinian Rights  Voeten beta = -3.98
#
# For const_type = "items", idealstan pins sigma_reg_free[k] via Generalized Beta
# on [-discrim_bound, +discrim_bound]:
#   high: GenBeta(alpha = restrict_N_high[k], beta = restrict_sd_high[k], -b, 2b)
#   low:  GenBeta(alpha = restrict_sd_low[k], beta = restrict_N_low[k],  -b, 2b)
# Setting alpha = M * p_k, beta = M * (1 - p_k) with p_k = (beta_k + b) / (2b)
# centers each pinned item at its exact Voeten logistic discrimination beta_k
# with prior SD ~ 0.04-0.06 (at M = 5000, b = 5) while keeping all country ideal
# points completely unconstrained.
parse_chr_vec <- function(s) trimws(strsplit(s, ",", fixed = TRUE)[[1]])
parse_num_vec <- function(s) as.numeric(parse_chr_vec(s))

anchor_high_str <- env_str("ANCHOR_HIGH", "")
anchor_low_str  <- env_str("ANCHOR_LOW", "")

if (const_type == "items") {
  if (nzchar(anchor_high_str)) {
    anchor_high <- parse_chr_vec(anchor_high_str)
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else rep(3.5, length(anchor_high))
  } else if (era == "full") {
    anchor_high <- c("B_470", "B_1077", "B_2170", "B_4011", "B_6155")
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else c(2.24, 4.53, 3.91, 3.57, 3.10)
  } else {
    # Modern era (1990-2023): 5 high items spread across 1995-2019
    anchor_high <- c("B_3960", "B_4011", "B_4456", "B_5459", "B_6155")
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else c(3.89, 3.57, 3.02, 3.76, 3.10)
  }

  if (nzchar(anchor_low_str)) {
    anchor_low <- parse_chr_vec(anchor_low_str)
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else rep(-3.5, length(anchor_low))
  } else if (era == "full") {
    anchor_low <- c("B_49", "B_1086", "B_3368", "B_4679", "B_5316")
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else c(-2.91, -3.37, -4.05, -4.47, -3.98)
  } else {
    # Modern era (1990-2023): 5 low items spread across 1995-2019
    anchor_low <- c("B_3953", "B_4276", "B_4679", "B_5266", "B_5316")
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else c(-3.04, -4.21, -4.47, -3.48, -3.98)
  }

  if (length(fix_high) == 1L && length(anchor_high) > 1L) fix_high <- rep(fix_high, length(anchor_high))
  if (length(fix_low)  == 1L && length(anchor_low)  > 1L) fix_low  <- rep(fix_low,  length(anchor_low))

  stopifnot(all(anchor_high %in% votes$bridged_item_id),
            all(anchor_low  %in% votes$bridged_item_id))

  # Map target Voeten discriminations inside (-discrim_bound, +discrim_bound) to
  # GenBeta(alpha, beta) parameters with total concentration pin_concentration.
  clamp_val <- function(x, b) pmin(pmax(x, -0.95 * b), 0.95 * b)
  target_high <- clamp_val(fix_high, discrim_bound)
  target_low  <- clamp_val(fix_low,  discrim_bound)

  p_high <- (target_high + discrim_bound) / (2 * discrim_bound)
  p_low  <- (target_low  + discrim_bound) / (2 * discrim_bound)

  restrict_N_high_vec  <- pin_concentration * p_high
  restrict_sd_high_vec <- pin_concentration * (1 - p_high)
  restrict_sd_low_vec  <- pin_concentration * p_low
  restrict_N_low_vec   <- pin_concentration * (1 - p_low)
  fix_high <- target_high
  fix_low  <- target_low
} else {
  if (nzchar(anchor_high_str)) {
    anchor_high <- parse_chr_vec(anchor_high_str)
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else rep(2.0, length(anchor_high))
  } else if (era == "full" && time_proc == "GP") {
    anchor_high <- c("2_USA", "200_GBR", "260_DEU", "255_DEU")
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else c(2.4, 2.0, 1.9, 1.3)
  } else if (era == "full") {
    anchor_high <- c("2_USA", "200_GBR")
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else c(2.0, 2.0)
  } else {
    anchor_high <- c("2_USA", "200_GBR")
    fix_high    <- if (nzchar(fix_high_str)) parse_num_vec(fix_high_str) else c(2.5, 2.0)
  }

  if (nzchar(anchor_low_str)) {
    anchor_low <- parse_chr_vec(anchor_low_str)
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else rep(-2.0, length(anchor_low))
  } else if (era == "full" && time_proc == "GP") {
    anchor_low <- c("370_BLR", "315_CSK", "265_DDR", "652_SYR")
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else c(-1.3, -1.9, -1.6, -1.3)
  } else if (era == "full") {
    anchor_low <- c("370_BLR", "365_RUS")
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else c(-2.0, -2.0)
  } else {
    anchor_low <- c("40_CUB", "652_SYR")
    fix_low    <- if (nzchar(fix_low_str)) parse_num_vec(fix_low_str) else c(-1.6, -1.6)
  }

  if (length(fix_high) == 1L && length(anchor_high) > 1L) fix_high <- rep(fix_high, length(anchor_high))
  if (length(fix_low)  == 1L && length(anchor_low)  > 1L) fix_low  <- rep(fix_low,  length(anchor_low))

  # Scale pin SD by sqrt(K) because idealstan's map_func.stan broadcasts restrict_sd
  restrict_sd_high_vec <- rep(0.1 * sqrt(length(anchor_high)), length(anchor_high))
  restrict_sd_low_vec  <- rep(0.1 * sqrt(length(anchor_low)),  length(anchor_low))
  restrict_N_high_vec  <- rep(1000, length(anchor_high))
  restrict_N_low_vec   <- rep(1000, length(anchor_low))

  stopifnot(all(anchor_high %in% votes$country_id), all(anchor_low %in% votes$country_id))
}

cat(sprintf("Prepared estimation frame: N = %s rows | Countries = %d | Items = %d | T = %d | Missing = %.2f%%\n",
            format(nrow(votes), big.mark = ","),
            n_distinct(votes$country_id),
            n_distinct(votes$bridged_item_id),
            nrow(era_time_map),
            100 * mean(is.na(votes$outcome_ord))))
cat(sprintf("Identification anchors (const_type='%s'):\n  high = %s\n  low  = %s\n",
            const_type,
            paste(sprintf("%s (%+.2f)", anchor_high, fix_high), collapse = ", "),
            paste(sprintf("%s (%+.2f)", anchor_low,  fix_low),  collapse = ", ")))

# Compute self-contained starting orientations purely from the specified anchors
# (no external ideal point data used):
#   - const_type == "items": score each country by its mean agreement with the
#     10 pinned items (sign(fix_k) * centered_vote), then orient unpinned items
#     by their raw correlation with that pinned-item country score. This starts
#     all 76 sessions in one coherent global reflection mode across decades.
#   - const_type == "persons": orient items by high-anchor minus low-anchor mean.
item_polarity_map   <- NULL
person_init_map     <- NULL
if (const_type == "items") {
  pin_signs <- c(setNames(sign(fix_high), anchor_high),
                 setNames(sign(fix_low),  anchor_low))
  person_init_df <- votes %>%
    filter(!is.na(outcome_use), bridged_item_id %in% names(pin_signs)) %>%
    mutate(
      v_centered = ifelse(n_cats == 3L, outcome_use - 1.0, 2.0 * outcome_use - 1.0),
      agree = pin_signs[bridged_item_id] * v_centered
    ) %>%
    group_by(country_id) %>%
    summarise(raw_s = mean(agree), .groups = "drop") %>%
    mutate(init_s = 0.6 * as.numeric(scale(raw_s)))
  person_init_map <- setNames(person_init_df$init_s, person_init_df$country_id)

  item_polarity_df <- votes %>%
    filter(!is.na(outcome_use)) %>%
    inner_join(person_init_df %>% select(country_id, init_s), by = "country_id") %>%
    group_by(bridged_item_id) %>%
    summarise(
      r = suppressWarnings(cor(outcome_use, init_s)),
      .groups = "drop"
    ) %>%
    mutate(pol = case_when(is.finite(r) & r > 0 ~ 1, is.finite(r) & r < 0 ~ -1, TRUE ~ 0))
  item_polarity_map <- setNames(item_polarity_df$pol, item_polarity_df$bridged_item_id)
} else {
  item_polarity_df <- votes %>%
    filter(!is.na(outcome_use), country_id %in% c(anchor_high, anchor_low)) %>%
    mutate(side = ifelse(country_id %in% anchor_high, "hi", "lo")) %>%
    group_by(bridged_item_id, side) %>%
    summarise(m = mean(outcome_use), .groups = "drop") %>%
    pivot_wider(names_from = side, values_from = m) %>%
    mutate(pol = case_when(
      !is.na(hi) & !is.na(lo) & hi > lo ~  1,
      !is.na(hi) & !is.na(lo) & hi < lo ~ -1,
      TRUE ~ 0
    ))
  item_polarity_map <- setNames(item_polarity_df$pol, item_polarity_df$bridged_item_id)
}

# Build idealdata object
# Note: outcome_use is 0 < 1 < 2 for 3-cat GRM, 0/1 for 2-cat Binary (grm_mixed), NA = modeled absence
if (model_family == "grm_mixed") {
  idd <- id_make(
    score_data   = votes,
    outcome_disc = "outcome_use",
    model_id     = "model_id_use",
    ordered_id   = "ordered_id_use",
    person_id    = "country_id",
    item_id      = "bridged_item_id",
    time_id      = "era_time_idx"
  )
} else {
  idd <- id_make(
    score_data   = votes,
    outcome_disc = "outcome_use",
    person_id    = "country_id",
    item_id      = "bridged_item_id",
    time_id      = "era_time_idx"
  )
}

# Align optional polarity & person init vectors with idd's factor level orderings
if (!is.null(item_polarity_map)) {
  idd_item_levels <- levels(idd@score_matrix$item_id)
  init_item_pol <- unname(item_polarity_map[idd_item_levels])
  init_item_pol[is.na(init_item_pol)] <- 0
  options(unga_init_item_pol = init_item_pol)
} else {
  options(unga_init_item_pol = NULL)
}
if (!is.null(person_init_map)) {
  idd_person_levels <- levels(idd@score_matrix$person_id)
  init_person_vec <- unname(person_init_map[idd_person_levels])
  init_person_vec[is.na(init_person_vec)] <- 0
  options(unga_init_person_scores = init_person_vec)
} else {
  options(unga_init_person_scores = NULL)
}

# ------------------------------------------------------------------------------
# 3. Fit model with idealstan 1.1
# ------------------------------------------------------------------------------
# Important: always use map_over_id = "persons" (required for GP and optimal
# when num_legis ~ 200 divides cleanly across threads).
t0 <- proc.time()

est_args <- list(
  idealdata          = idd,
  model_type         = model_type,
  vary_ideal_pts     = time_proc,
  use_method         = fit_method,
  discrim_corr       = discrim_corr,
  discrim_corr_eta   = discrim_corr_eta,
  fixtype            = "prefix",
  const_type         = const_type,
  restrict_ind_high  = anchor_high,
  restrict_ind_low   = anchor_low,
  fix_high           = fix_high,
  fix_low            = fix_low,
  restrict_sd_high   = restrict_sd_high_vec,
  restrict_sd_low    = restrict_sd_low_vec,
  restrict_N_high    = restrict_N_high_vec,
  restrict_N_low     = restrict_N_low_vec,
  discrim_reg_lb     = -discrim_bound,
  discrim_reg_upb    = discrim_bound,
  discrim_miss_lb    = -discrim_bound,
  discrim_miss_upb   = discrim_bound,
  person_sd          = person_sd,
  diff_reg_sd        = 3,
  diff_miss_sd       = 3,
  time_var           = time_var,
  time_center_cutoff = time_center_cutoff,
  gp_rho             = gp_rho,
  gp_alpha           = gp_alpha,
  gp_nugget          = gp_nugget,
  map_over_id        = "persons",
  nchains            = nchains,
  niters             = niters,
  warmup             = warmup,
  ncores             = ncores,
  init_pathfinder    = init_pf,
  save_files         = save_csv_dir,
  seed               = this_seed,
  id_refresh         = if (fit_method == "mcmc") 100 else 50
)

if (has_gp_kernel_arg) {
  est_args$gp_kernel <- gp_kernel
}

if (fit_method == "pathfinder") {
  est_args$history_size      <- pf_history_size
  est_args$num_elbo_draws    <- pf_num_elbo_draws
  est_args$max_lbfgs_iters   <- pf_max_lbfgs_iters
  est_args$single_path_draws <- niters
  if (nchains == 1L) est_args$psis_resample <- FALSE
}

fit <- do.call(id_estimate, est_args)

elapsed_sec <- (proc.time() - t0)[["elapsed"]]
cat(sprintf("\nEstimation finished in %.1f seconds (%.2f minutes).\n",
            elapsed_sec, elapsed_sec / 60))

# ------------------------------------------------------------------------------
# 4. Extract ideal points, discrim_rho, item discriminations, and Voeten comparison
# ------------------------------------------------------------------------------
cat("=== Extracting posterior summaries ===\n")

# Ideal points summary (handles both static and time-varying models)
ip_raw <- summary(fit, pars = "ideal_pts")

# Standardize column names cleanly
if ("Time_Point" %in% names(ip_raw)) {
  ip_tbl <- ip_raw %>%
    transmute(
      country_id   = as.character(Person),
      era_time_idx = as.integer(as.character(Time_Point)),
      ip_low       = `Low Posterior Interval`,
      ip_median    = `Posterior Median`,
      ip_high      = `High Posterior Interval`
    ) %>%
    left_join(era_time_map, by = "era_time_idx")
} else {
  ip_tbl <- ip_raw %>%
    transmute(
      country_id   = as.character(Person),
      era_time_idx = 1L,
      session_num  = NA_integer_,
      ip_low       = `Low Posterior Interval`,
      ip_median    = `Posterior Median`,
      ip_high      = `High Posterior Interval`
    )
}

# Filter to active UN member-sessions (dropping pre-entry / post-exit RW/GP drift)
if (time_proc != "none") {
  ip_active <- ip_tbl %>%
    inner_join(
      bundle$active_panel %>%
        select(country_id, ccode, iso3c, country_name, session_num,
               n_res_total, n_votes_obs, n_abs_total, n_abs_strat, n_abs_art19, n_abs_instab),
      by = c("country_id", "session_num")
    )
} else {
  ip_active <- ip_tbl %>%
    left_join(bundle$countries %>% select(country_id, ccode, iso3c, country_name),
              by = "country_id")
}

# Correlated discrimination parameter (discrim_rho)
rho_summary <- NULL
rho_draws   <- NULL
if (discrim_corr) {
  rho_summary <- summary(fit, pars = "discrim_corr")
  rho_draws   <- as.numeric(summary(fit, pars = "discrim_corr", aggregated = FALSE))
  cat("\n=== discrim_rho (observed vs. missingness discrimination correlation) ===\n")
  print(rho_summary)
}

# Fast vectorized extraction of item discriminations & difficulties (avoids slow item loop)
item_levels <- levels(fit@score_data@score_matrix$item_id)
extract_vec_summary <- function(var_name, item_names) {
  dmat <- try(posterior::as_draws_matrix(fit@stan_samples$draws(var_name)), silent = TRUE)
  if (inherits(dmat, "try-error")) return(NULL)
  tibble(
    bridged_item_id = item_names,
    median = apply(dmat, 2, median),
    low05  = apply(dmat, 2, quantile, probs = 0.05),
    high95 = apply(dmat, 2, quantile, probs = 0.95)
  )
}

reg_disc <- extract_vec_summary("sigma_reg_free", item_levels)
reg_diff <- extract_vec_summary("B_int_free", item_levels)
abs_disc <- if (is_inflated) extract_vec_summary("sigma_abs_free", item_levels) else NULL
abs_diff <- if (is_inflated) extract_vec_summary("A_int_free", item_levels) else NULL

item_summary <- tibble(bridged_item_id = item_levels) %>%
  left_join(reg_disc %>% rename(obs_discrim_med = median, obs_discrim_lo = low05, obs_discrim_hi = high95),
            by = "bridged_item_id") %>%
  left_join(reg_diff %>% rename(obs_diff_med = median, obs_diff_lo = low05, obs_diff_hi = high95),
            by = "bridged_item_id")

if (is_inflated && !is.null(abs_disc)) {
  item_summary <- item_summary %>%
    left_join(abs_disc %>% rename(abs_discrim_med = median, abs_discrim_lo = low05, abs_discrim_hi = high95),
              by = "bridged_item_id") %>%
    left_join(abs_diff %>% rename(abs_diff_med = median, abs_diff_lo = low05, abs_diff_hi = high95),
              by = "bridged_item_id")
}

item_summary <- item_summary %>%
  left_join(bundle$items, by = "bridged_item_id")

# Diagnostics (MCMC Rhat/ESS & divergences, or Pathfinder summary)
diag_info <- list(
  elapsed_sec = elapsed_sec,
  use_method  = fit_method
)
if (fit_method == "mcmc") {
  summ_all <- fit@summary
  diag_info$max_rhat      <- max(summ_all$rhat, na.rm = TRUE)
  diag_info$prop_rhat_105 <- mean(summ_all$rhat > 1.05, na.rm = TRUE)
  diag_info$min_ess_bulk  <- min(summ_all$ess_bulk, na.rm = TRUE)
  diag_info$med_ess_bulk  <- median(summ_all$ess_bulk, na.rm = TRUE)
  diag_info$n_divergent   <- tryCatch(
    sum(fit@stan_samples$diagnostic_summary()$num_divergent),
    error = function(e) NA_integer_
  )
  cat(sprintf("\nMCMC Diagnostics: max Rhat = %.3f (%.2f%% > 1.05) | median ESS_bulk = %.0f | divergences = %s\n",
              diag_info$max_rhat, 100 * diag_info$prop_rhat_105,
              diag_info$med_ess_bulk, as.character(diag_info$n_divergent)))
}

# ------------------------------------------------------------------------------
# 5. Benchmark comparison against published Voeten/Bailey scores (1946-2019)
# ------------------------------------------------------------------------------
voeten_comp <- NULL
voeten_metrics <- NULL

if (time_proc != "none") {
  voeten_comp <- ip_active %>%
    inner_join(
      bundle$voeten_scores %>% select(country_id, session_num, voeten_ip, voeten_nvotes),
      by = c("country_id", "session_num")
    ) %>%
    mutate(
      decade = paste0(floor((1945L + session_num) / 10L) * 10L, "s")
    )

  if (nrow(voeten_comp) > 10) {
    # Affine-aligned RMSE (after standardizing both series to mean 0, sd 1)
    z_est <- as.numeric(scale(voeten_comp$ip_median))
    z_voe <- as.numeric(scale(voeten_comp$voeten_ip))
    cor_p <- cor(voeten_comp$ip_median, voeten_comp$voeten_ip, method = "pearson")
    cor_s <- cor(voeten_comp$ip_median, voeten_comp$voeten_ip, method = "spearman")
    rmse_z <- sqrt(mean((z_est - sign(cor_p) * z_voe)^2))

    by_session <- voeten_comp %>%
      group_by(session_num) %>%
      summarise(
        n_countries = n(),
        cor_pearson = cor(ip_median, voeten_ip),
        cor_spearman = cor(ip_median, voeten_ip, method = "spearman"),
        .groups = "drop"
      )

    by_decade <- voeten_comp %>%
      group_by(decade) %>%
      summarise(
        n_obs = n(),
        cor_pearson = cor(ip_median, voeten_ip),
        cor_spearman = cor(ip_median, voeten_ip, method = "spearman"),
        .groups = "drop"
      )

    voeten_metrics <- list(
      n_matched        = nrow(voeten_comp),
      cor_pearson      = cor_p,
      cor_spearman     = cor_s,
      rmse_standardized = rmse_z,
      median_session_r = median(by_session$cor_pearson, na.rm = TRUE),
      min_session_r    = min(by_session$cor_pearson, na.rm = TRUE),
      by_session       = by_session,
      by_decade        = by_decade
    )

    cat("\n=== Benchmark vs. Published Voeten/Bailey Ideal Points (1946-2019) ===\n")
    cat(sprintf("  Matched country-sessions: %d\n", voeten_metrics$n_matched))
    cat(sprintf("  Overall Pearson r:        %.4f | Spearman rho: %.4f | Std RMSE: %.4f\n",
                cor_p, cor_s, rmse_z))
    cat(sprintf("  Within-session Pearson r: median = %.4f, min = %.4f\n",
                voeten_metrics$median_session_r, voeten_metrics$min_session_r))
    print(by_decade)
  }
}

# ------------------------------------------------------------------------------
# 6. Save results
# ------------------------------------------------------------------------------
result_summary <- list(
  run_tag = run_tag,
  settings = list(
    data_rds = data_rds, spec = spec, discrim_corr = discrim_corr,
    discrim_corr_eta = discrim_corr_eta, time_proc = time_proc,
    model_family = model_family, model_type = model_type, era = era,
    fit_method = fit_method, discrim_bound = discrim_bound,
    const_type = const_type, pin_concentration = pin_concentration,
    anchor_high = anchor_high, anchor_low = anchor_low,
    fix_high = fix_high, fix_low = fix_low, person_sd = person_sd,
    time_var = time_var, gp_rho = gp_rho, gp_alpha = gp_alpha,
    gp_nugget = gp_nugget, gp_kernel = gp_kernel,
    time_center_cutoff = time_center_cutoff,
    nchains = nchains, niters = niters, warmup = warmup, ncores = ncores,
    seed = this_seed, idealstan_version = as.character(pkg_ver),
    cmdstan_version = as.character(cmdstanr::cmdstan_version())
  ),
  diagnostics    = diag_info,
  ideal_pts      = ip_active,
  discrim_rho    = rho_summary,
  rho_draws      = rho_draws,
  item_summary   = item_summary,
  voeten_metrics = voeten_metrics
)

summary_file <- file.path(outdir, paste0(run_tag, "_summary.rds"))
saveRDS(result_summary, summary_file)
cat(sprintf("\nSaved compact summary to %s (%.2f MB)\n",
            summary_file, file.size(summary_file) / 1e6))

if (save_full_fit) {
  fit_file <- file.path(outdir, paste0(run_tag, "_fit.rds"))
  saveRDS(fit, fit_file)
  cat(sprintf("Saved full idealstan fit object to %s (%.1f MB)\n",
              fit_file, file.size(fit_file) / 1e6))
}
