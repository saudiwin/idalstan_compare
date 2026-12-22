#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 03_run_pathfinder_pilot.R
#
# Runs the local Pathfinder pilot suite across 9 full 1946-2023 UNGA models
# using grm_mixed (3-cat GRM for 3-category votes + Binary 2PL for 2-category
# votes, all sharing idealstan 1.1's Gaussian copula when discrim_corr = TRUE),
# identified by pinning 5 high + 5 low Voeten-anchored item discriminations
# spread evenly across every decade (1947-2019) with const_type = "items":
#
#   Gaussian Process (item-pinned, gp_rho=0.1, gp_alpha=1.5):
#     1. mar (observed only, model_type 5/1)
#     2. all_abs + discrim_corr=TRUE
#     3. strategic_abs (drop Art.19 & instability) + discrim_corr=TRUE
#     4. strict_strategic_abs (same-day strategic only) + discrim_corr=FALSE
#     5. strict_strategic_abs (same-day strategic only) + discrim_corr=TRUE
#
#   Random Walk (item-pinned, non-centered TIME_CENTER_CUTOFF=100, time_var=10):
#     6. mar (observed only, model_type 5/1)
#     7. all_abs + discrim_corr=TRUE
#     8. strategic_abs (drop Art.19 & instability) + discrim_corr=TRUE
#     9. strict_strategic_abs (same-day strategic only) + discrim_corr=TRUE
#
# Skips any specification whose *_summary.rds already exists unless FORCE=1.
# After all fits complete, runs 04_compare_voeten.R to generate tables and plots.
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tibble)
  library(purrr)
})

force_rerun <- tolower(Sys.getenv("FORCE", "0")) %in% c("1", "true", "yes")
outdir      <- Sys.getenv("OUTDIR", "unga_replication/results/pathfinder_pilot")
plots_dir   <- Sys.getenv("PLOTS_DIR", "unga_replication/plots/pathfinder_pilot")
ncores      <- Sys.getenv("NCORES", as.character(max(1L, parallel::detectCores() - 1L)))
discrim_b   <- Sys.getenv("DISCRIM_BOUND", "5")
const_type  <- Sys.getenv("CONST_TYPE", "items")
person_sd   <- Sys.getenv("PERSON_SD", if (const_type == "items") "1" else "2")
pin_conc    <- Sys.getenv("PIN_CONCENTRATION", "5000")
pf_max_iter <- Sys.getenv("PF_MAX_ITERS", "300")

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

pilot_grid <- tribble(
  ~run_tag,                                          ~spec,                  ~discrim_corr, ~time_proc,    ~seed,
  "unga_full_grmmix_mar_indep_gp_pf",                "mar",                  0L,            "GP",          202621L,
  "unga_full_grmmix_all_abs_corr_gp_pf",             "all_abs",              1L,            "GP",          202622L,
  "unga_full_grmmix_strategic_abs_corr_gp_pf",       "strategic_abs",        1L,            "GP",          202623L,
  "unga_full_grmmix_strict_strategic_indep_gp_pf",   "strict_strategic_abs", 0L,            "GP",          202624L,
  "unga_full_grmmix_strict_strategic_corr_gp_pf",    "strict_strategic_abs", 1L,            "GP",          202625L,
  "unga_full_grmmix_mar_indep_rw_pf",                "mar",                  0L,            "random_walk", 202611L,
  "unga_full_grmmix_all_abs_corr_rw_pf",             "all_abs",              1L,            "random_walk", 202612L,
  "unga_full_grmmix_strategic_abs_corr_rw_pf",       "strategic_abs",        1L,            "random_walk", 202613L,
  "unga_full_grmmix_strict_strategic_corr_rw_pf",    "strict_strategic_abs", 1L,            "random_walk", 202614L
)

pwalk(pilot_grid, function(run_tag, spec, discrim_corr, time_proc, seed) {
  out_file <- file.path(outdir, paste0(run_tag, "_summary.rds"))
  if (file.exists(out_file) && !force_rerun) {
    cat(sprintf("\n>>> Skipping %s (already exists: %s)\n", run_tag, out_file))
    return(invisible(NULL))
  }

  cat(sprintf("\n>>> Launching Pathfinder pilot: %s (spec=%s, corr=%d, time=%s)\n",
              run_tag, spec, discrim_corr, time_proc))

  args <- c(
    "unga_replication/02_fit_unga_model.R",
    paste0("RUN_TAG=", run_tag),
    paste0("SPEC=", spec),
    paste0("DISCRIM_CORR=", discrim_corr),
    paste0("TIME_PROC=", time_proc),
    "MODEL_FAMILY=grm_mixed",
    "ERA=full",
    "METHOD=pathfinder",
    paste0("CONST_TYPE=", const_type),
    paste0("PERSON_SD=", person_sd),
    paste0("PIN_CONCENTRATION=", pin_conc),
    paste0("DISCRIM_BOUND=", discrim_b),
    "TIME_CENTER_CUTOFF=100",
    "TIME_VAR=10",
    "GP_RHO=0.1",
    "GP_ALPHA=1.5",
    "GP_NUGGET=0.05",
    paste0("NCORES=", ncores),
    "NCHAINS=1",
    "NITERS=400",
    paste0("PF_MAX_ITERS=", pf_max_iter),
    "INIT_PATHFINDER=0",
    "SAVE_FULL_FIT=0",
    paste0("OUTDIR=", outdir),
    paste0("SEED=", seed)
  )

  status <- system2("Rscript", args = args)
  if (status != 0) {
    stop(sprintf("Pilot run %s failed with exit code %d", run_tag, status))
  }
})

cat("\n>>> Generating Voeten/Bailey comparison tables and plots...\n")
status <- system2("Rscript", args = c("unga_replication/04_compare_voeten.R", outdir, plots_dir))
if (status != 0) stop("04_compare_voeten.R failed with exit code ", status)
cat("\n=== Pathfinder pilot suite complete! ===\n")
