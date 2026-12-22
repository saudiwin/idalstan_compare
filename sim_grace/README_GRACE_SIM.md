# Running the Redone Dynamic IRT Simulation on Texas A&M HPRC Grace

This directory contains setup, grid-generation, and SLURM job-array scripts for running the updated dynamic IRT simulation (`sim_compare_irt_dyn.R`) on the Texas A&M University HPRC **Grace** cluster.

## What Is New in This Simulation

1. **Missingness-indicator ("doubled") naive models (`INCLUDE_MISS_ITEMS=1`):** When `MISSING=1`, `MCMCpack`, `emIRT`, and `DW-NOMINATE` are fit **twice** on every simulated dataset in a paired comparison:
   - Observed-only (naive MAR): `MCMCpack`, `emIRT`, `DW-NOMINATE`
   - Augmented with missingness indicator items (`1` if absent, `0` if present; `+1/-1` in `emIRT::dynIRT`, sorted by time session): `MCMCpack_miss`, `emIRT_miss`, `DW-NOMINATE_miss`
2. **Correlated observed & missingness discriminations (`DISCRIM_CORR` & `FIT_DISCRIM_CORR=1`):**
   - `id_sim_gen()` varies true Gaussian-copula discrimination correlation across `0`, `0.5`, and `0.8` when `MISSING=1`.
   - All three `idealstan >= 1.1` estimation methods (`idealstan` HMC, `pathfinder`, `laplace`) are fit with **both** `discrim_corr = FALSE` and `discrim_corr = TRUE` (`idealstan_corr`, `pathfinder_corr`, `laplace_corr`).
   - Records posterior `discrim_rho` recovery (median, 95% CI, coverage), sign-aligned observed and missingness item discrimination recovery, fit failure rates, and all original ideal-point and downstream regression metrics (RMSE, Kendall's tau, 95% CI coverage, sign rotations, S-errors, M-errors, power, runtime).

## Step 1: Sync Scripts to Grace Scratch

```bash
export TAMU_NETID="your_netid"
ssh ${TAMU_NETID}@grace.hprc.tamu.edu "mkdir -p /scratch/user/${TAMU_NETID}/idalstan_compare/sim_grace"

rsync -avP sim_compare_irt_dyn.R analyze_sims.R \
  ${TAMU_NETID}@grace.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/idalstan_compare/
rsync -avP sim_grace/ \
  ${TAMU_NETID}@grace.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/idalstan_compare/sim_grace/
```

## Step 2: One-Time Environment Setup & Stan Pre-Compilation

If you already ran `unga_replication/grace/00_setup_grace_env.R`, `/scratch/user/$USER/R_libs` and `.cmdstan` already have `idealstan >= 1.1` and `cmdstanr`. This script adds the competitor IRT packages (`MCMCpack`, `emIRT`, `dwnominate`, `wnominate`, `pscl`, `mice`, `pcaPP`, `Hmisc`, `ggthemes`) and pre-compiles both `irt_standard_map.stan` and `sim_gp.stan` so concurrent array tasks never collide on C++ compilation.

```bash
ssh ${TAMU_NETID}@grace.hprc.tamu.edu
cd /scratch/user/${USER}/idalstan_compare

module purge
module load GCC/13.2.0 R_tamu/4.4
export SCRATCH_ROOT="/scratch/user/${USER}"
export R_LIBS_USER="${SCRATCH_ROOT}/R_libs"
export CMDSTAN_DIR="${SCRATCH_ROOT}/.cmdstan"

# Download packages on login node (or submit 00_setup_grace_sim_env.slurm for compile):
SLURM_CPUS_PER_TASK=4 Rscript sim_grace/00_setup_grace_sim_env.R
```

## Step 3: Verify Grid & Submit Array

`sim_grace/sim_grid.csv` contains **256 tasks** (64 no-missingness + 192 missingness across `discrim_corr` in `{0, 0.5, 0.8}`), 20 replications per task (5,120 replications total). To regenerate with multiple batches (e.g., 60 replications/condition = 768 tasks):

```bash
NBATCHES=3 NSIMS=20 Rscript sim_grace/01_generate_sim_grid.R
```

Test a single missingness task first, then submit the full array:

```bash
# 1. Single-task smoke test on Grace (iter=1: missingness=1, discrim_corr=0.0):
sbatch --array=1 sim_grace/submit_sim_array.slurm

# 2. Submit full 256-task array (capped at 64 concurrent jobs):
sbatch --array=1-256%64 sim_grace/submit_sim_array.slurm
```

`submit_sim_array.slurm` automatically skips any `data/sim_v2/sim_models_iter<ITER>.rds` that already exists, so you can safely re-submit failed/timed-out task IDs after inspecting `data/sim_v2_summary/miss_sims.rds`.

## Step 4: Analyze Results

Once tasks complete (either on Grace or after `rsync`ing `data/sim_v2/` locally):

```bash
Rscript analyze_sims.R data/sim_v2 plots/sim_v2 data/sim_v2_summary sim_grace/sim_grid.csv
```

Outputs:
- `data/sim_v2_summary/summary_by_condition.csv` — full metrics table by model, time process, missingness, and true `discrim_corr`
- `data/sim_v2_summary/summary_discrim_rho.csv` — `discrim_rho` estimation bias, RMSE, 95% CI coverage, and failure rates
- `plots/sim_v2/` — all comparison plots (`.png` + `.rds` objects in `data/sim_v2_summary/`), including:
  - `missing_rmse_by_rho.png` & `missing_kendall_by_rho.png` (naive observed-only vs. naive + missingness indicator vs. `idealstan` independent vs. `idealstan` correlated, faceted by true `rho = 0, 0.5, 0.8`)
  - `discrim_recovery_by_rho.png` (observed and missingness item discrimination recovery)
  - `discrim_rho_recovery.png` (posterior recovery of `discrim_rho`)
  - `fit_failure_rate.png` (convergence/failure rates by estimator)
  - Updated `kendall_tau_by_corr.png`, `rmse_by_corr.png`, `coverage_corrected.png`, `sign_rotate.png`, `coef_corrected.png`, `m_errors.png`, `s_errors.png`, `power.png`, `time_elapsed.png`
