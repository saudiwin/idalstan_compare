#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# run_slurm_sims.R
#
# Generic Slurm launcher matching the updated sim_compare_irt_dyn.R grid
# (including true discrim_corr in {0, 0.5, 0.8} when missingness == 1, plus
# paired missingness-indicator models and idealstan discrim_corr = TRUE fits).
#
# Note: For Texas A&M HPRC FASTER, prefer the SLURM job array workflow in
# sim_faster/submit_sim_array.slurm (which reads sim_faster/sim_grid.csv directly).
# ------------------------------------------------------------------------------

library(tibble)
library(dplyr)
library(tidyr)
library(purrr)

miss_corr_grid <- bind_rows(
  tibble(missingness = 0L, discrim_corr = 0.0, include_miss_items = 0L, fit_discrim_corr = 0L),
  tibble(missingness = 1L, discrim_corr = c(0.0, 0.5, 0.8), include_miss_items = 1L, fit_discrim_corr = 1L)
)

simulations <- expand_grid(
  nsims        = 20L,
  ntimes       = 1L,
  true_coef    = 0.025,
  n_persons    = 60L,
  n_items      = c(100L, 200L, 300L, 400L),
  time_points  = c(10L, 20L),
  time_sd      = c(0.25, 1.0),
  time_process = c("random", "GP", "splines", "AR")
) %>%
  crossing(miss_corr_grid) %>%
  mutate(iter = row_number())

# Filter out completed iterations if miss_sims.rds exists
if (file.exists("data/sim_v2_summary/miss_sims.rds")) {
  miss_sims <- readRDS("data/sim_v2_summary/miss_sims.rds")
  simulations <- filter(simulations, iter %in% miss_sims$iter)
}

print(simulations)

submit_slurm_job <- function(sim_row) {
  cmd <- sprintf(
    paste0(
      "sbatch -n 4 -t 168:00:00 -N 1 -p extended ",
      "--job-name=%s --output=%s.out --error=%s.err ",
      "--export=NSIMS=%s,NPERSON=%s,NITEM=%s,TIMEPOINTS=%s,TIMESD=%s,TRUECOEF=%s,",
      "TIMEPROC=%s,MISSING=%s,DISCRIM_CORR=%s,INCLUDE_MISS_ITEMS=%s,FIT_DISCRIM_CORR=%s,ITER=%s ",
      "compare_mods_slurm.sh"
    ),
    paste0("is_", sim_row$iter),
    paste0("is_", sim_row$iter, "_output"),
    paste0("is_", sim_row$iter, "_error"),
    sim_row$nsims,
    sim_row$n_persons,
    sim_row$n_items,
    sim_row$time_points,
    sim_row$time_sd,
    sim_row$true_coef,
    sim_row$time_process,
    as.integer(sim_row$missingness),
    sim_row$discrim_corr,
    as.integer(sim_row$include_miss_items),
    as.integer(sim_row$fit_discrim_corr),
    sim_row$iter
  )

  cat("Submitting job with command:\n", cmd, "\n\n")
  system(cmd)
}

pwalk(simulations, function(...) {
  sim_row <- as.list(list(...))
  submit_slurm_job(sim_row)
})
