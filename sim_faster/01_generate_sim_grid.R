#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 01_generate_sim_grid.R
#
# Generates sim_faster/sim_grid.csv for the dynamic IRT comparison simulation.
#
# Grid modes (controlled via GRID_MODE env var):
#   - "compact" (default, 48 conditions x NBATCHES=3 = 144 tasks x 20 sims = 2,880 reps):
#       All 4 time processes (AR, GP, random, splines) x
#       All 4 missingness/rho regimes (no missing; missing with rho = 0, 0.5, 0.8) x
#       3 balanced size/dynamics profiles:
#         1. (n_items = 100, time_points = 10, time_sd = 0.25)  [small / short / smooth]
#         2. (n_items = 300, time_points = 10, time_sd = 0.25)  [large / short / smooth]
#         3. (n_items = 200, time_points = 20, time_sd = 1.00)  [medium / long / volatile]
#   - "minimal" (32 conditions x NBATCHES tasks x 20 sims):
#       Same 16 core (time_process x missingness/rho) cells x 2 contrasting profiles:
#         (100, 10, 0.25) and (300, 20, 1.00).
#   - "full" (256 conditions x NBATCHES tasks x 20 sims):
#       Full factorial over n_items in {100, 200, 300, 400}, time_points in {10, 20},
#       time_sd in {0.25, 1.0}, time_process (4), and missingness/rho (4).
#
# Env vars (optional):
#   GRID_MODE ("compact" | "minimal" | "full")
#   NSIMS     (20)
#   NBATCHES  (3)
#   OUT_CSV   ("sim_faster/sim_grid.csv")
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyr)
  library(dplyr)
  library(readr)
})

grid_mode <- tolower(Sys.getenv("GRID_MODE", "compact"))
n_sims    <- as.integer(Sys.getenv("NSIMS", "20"))
n_batches <- as.integer(Sys.getenv("NBATCHES", "3"))
out_csv   <- Sys.getenv("OUT_CSV", "sim_faster/sim_grid.csv")

miss_corr_grid <- bind_rows(
  tibble(missingness = 0L, discrim_corr = 0.0, include_miss_items = 0L, fit_discrim_corr = 0L),
  tibble(missingness = 1L, discrim_corr = c(0.0, 0.5, 0.8), include_miss_items = 1L, fit_discrim_corr = 1L)
)

size_dyn_grid <- switch(
  grid_mode,
  compact = tibble(
    n_items     = c(100L, 300L, 200L),
    time_points = c(10L,  10L,  20L),
    time_sd     = c(0.25, 0.25, 1.0)
  ),
  minimal = tibble(
    n_items     = c(100L, 300L),
    time_points = c(10L,  20L),
    time_sd     = c(0.25, 1.0)
  ),
  full = expand_grid(
    n_items     = c(100L, 200L, 300L, 400L),
    time_points = c(10L, 20L),
    time_sd     = c(0.25, 1.0)
  ),
  stop("Unknown GRID_MODE: ", grid_mode, " (expected compact, minimal, or full)")
)

sim_grid <- expand_grid(
  batch        = seq_len(n_batches),
  nsims        = n_sims,
  true_coef    = 0.025,
  n_persons    = 60L,
  time_process = c("random", "GP", "splines", "AR")
) %>%
  crossing(size_dyn_grid) %>%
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

cat(sprintf("Wrote %d simulation tasks [%s mode] (%d total replications) to %s\n",
            nrow(sim_grid), grid_mode, sum(sim_grid$nsims), out_csv))
print(sim_grid %>% count(missingness, discrim_corr))
print(sim_grid %>% count(time_process, n_items, time_points, time_sd))
