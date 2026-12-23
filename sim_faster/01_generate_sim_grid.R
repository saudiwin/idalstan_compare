#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 01_generate_sim_grid.R
#
# Generates sim_faster/sim_grid.csv for the dynamic IRT comparison simulation.
#
# Design:
#   - n_persons    = 60
#   - n_items      = 100, 200, 300, 400
#   - time_points  = 10, 20
#   - time_sd      = 0.25, 1
#   - time_process = random, GP, splines, AR
#   - missingness  = 0 (discrim_corr = 0)             ->  64 conditions
#   - missingness  = 1 (discrim_corr = 0, 0.5, 0.8)   -> 192 conditions
#   Total = 256 unique conditions x NBATCHES (default 1 x 20 sims = 5,120 draws).
#
# Env vars (optional):
#   NSIMS     (20)
#   NBATCHES  (1; set to 3 for 60 draws/condition = 768 array tasks)
#   OUT_CSV   ("sim_faster/sim_grid.csv")
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyr)
  library(dplyr)
  library(readr)
})

n_sims    <- as.integer(Sys.getenv("NSIMS", "20"))
n_batches <- as.integer(Sys.getenv("NBATCHES", "1"))
out_csv   <- Sys.getenv("OUT_CSV", "sim_faster/sim_grid.csv")

miss_corr_grid <- bind_rows(
  tibble(missingness = 0L, discrim_corr = 0.0, include_miss_items = 0L, fit_discrim_corr = 0L),
  tibble(missingness = 1L, discrim_corr = c(0.0, 0.5, 0.8), include_miss_items = 1L, fit_discrim_corr = 1L)
)

sim_grid <- expand_grid(
  batch        = seq_len(n_batches),
  nsims        = n_sims,
  true_coef    = 0.025,
  n_persons    = 60L,
  n_items      = c(100L, 200L, 300L, 400L),
  time_points  = c(10L, 20L),
  time_sd      = c(0.25, 1.0),
  time_process = c("random", "GP", "splines", "AR")
) %>%
  crossing(miss_corr_grid) %>%
  arrange(batch, desc(missingness), discrim_corr, time_process, n_items, time_points, time_sd) %>%
  mutate(
    iter = row_number(),
    seed = 20261222L
  ) %>%
  select(
    iter, batch, nsims, n_persons, n_items, time_points, time_sd, true_coef,
    time_process, missingness, discrim_corr, include_miss_items, fit_discrim_corr, seed
  )

dir.create(dirname(out_csv), recursive = TRUE, showWarnings = FALSE)
write_csv(sim_grid, out_csv)

cat(sprintf("Wrote %d simulation tasks (%d total replications) to %s\n",
            nrow(sim_grid), sum(sim_grid$nsims), out_csv))
print(sim_grid %>% count(missingness, discrim_corr))
