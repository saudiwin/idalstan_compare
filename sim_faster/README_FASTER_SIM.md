# Running the Redone Dynamic IRT Simulation on Texas A&M HPRC FASTER

This directory contains setup, grid-generation, and SLURM job-array scripts for running the updated dynamic IRT simulation (`sim_compare_irt_dyn.R`) on the Texas A&M University HPRC **FASTER** cluster (`faster.hprc.tamu.edu`, 64-core Intel Ice Lake nodes / 256 GB RAM).

## What Is New in This Simulation

1. **Missingness-indicator ("doubled") naive models (`INCLUDE_MISS_ITEMS=1`):** When `MISSING=1`, `MCMCpack` and `emIRT` are fit **twice** on every simulated dataset in a paired comparison:
   - Observed-only (naive MAR): `MCMCpack`, `emIRT`
   - Augmented with missingness indicator items (`1` if absent, `0` if present; `+1/-1` in `emIRT::dynIRT`, sorted by time session): `MCMCpack_miss`, `emIRT_miss`
2. **Correlated observed & missingness discriminations (`DISCRIM_CORR` & `FIT_DISCRIM_CORR=1`):**
   - `id_sim_gen()` varies true Gaussian-copula discrimination correlation across `0`, `0.5`, and `0.8` when `MISSING=1`.
   - All three `idealstan >= 1.1` estimation methods (`idealstan` HMC, `pathfinder`, `laplace`) are fit with **both** `discrim_corr = FALSE` and `discrim_corr = TRUE` (`idealstan_corr`, `pathfinder_corr`, `laplace_corr`).
   - Records posterior `discrim_rho` recovery (median, 95% CI, coverage), sign-aligned observed and missingness item discrimination recovery, fit failure rates, and all original ideal-point and downstream regression metrics (RMSE, Kendall's tau, 95% CI coverage, sign rotations, S-errors, M-errors, power, runtime).

## Step 1: Clone or Sync Repo to `$SCRATCH` on FASTER

Never store CmdStan, R libraries, or simulation outputs in `$HOME` (10 GB quota on FASTER). Work under `$SCRATCH` (`/scratch/user/$USER`):

```bash
ssh ${TAMU_NETID}@faster.hprc.tamu.edu
cd $SCRATCH

# Option A: clone directly from git (use --depth 1 to skip large legacy RDS history)
git clone --depth 1 <your-repo-url> idalstan_compare
cd idalstan_compare

# (Or if already cloned, just run: cd $SCRATCH/idalstan_compare && git pull)
```

Alternatively, `rsync` only the simulation scripts from your local machine:
```bash
export TAMU_NETID="your_netid"
ssh ${TAMU_NETID}@faster.hprc.tamu.edu "mkdir -p /scratch/user/${TAMU_NETID}/idalstan_compare/sim_faster"

rsync -avP sim_compare_irt_dyn.R analyze_sims.R \
  ${TAMU_NETID}@faster.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/idalstan_compare/
rsync -avP sim_faster/ \
  ${TAMU_NETID}@faster.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/idalstan_compare/sim_faster/
```

## Step 2: Verify Modules & Run One-Time Environment Setup

Check the exact `R_tamu` module version available on FASTER (`module spider R_tamu`) and update the `module load` lines in `00_setup_faster_sim_env.slurm` and `submit_sim_array.slurm` if a newer version is preferred (currently `GCC/13.2.0` + `R_tamu/4.4.1`). Also check queue limits with `sinfo` and `maxconfig`.

Then install packages, CmdStan, `idealstan >= 1.1`, and pre-compile both `irt_standard_map.stan` and `sim_gp.stan` **once** (note: FASTER login nodes cap interactive processes at 8 cores / 1 hour, so running with 4 cores on login for downloads and/or submitting `00_setup_faster_sim_env.slurm` for C++ compilation avoids timeouts):

```bash
cd $SCRATCH/idalstan_compare
module purge
module load GCC/14.3.0 R/4.5.2
export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/.cmdstan"

# Install/update idealstan (PR #49 non-centered copula fix) & recompile Stan models
# (set IDEALSTAN_REF=master once PR #49 is merged):
REINSTALL_IDEALSTAN=1 SLURM_CPUS_PER_TASK=4 Rscript sim_faster/00_setup_faster_sim_env.R
# Alternative batch compile job:
# sbatch sim_faster/00_setup_faster_sim_env.slurm
```

## Step 3: Verify Grid & Submit Array

`sim_faster/sim_grid.csv` contains **144 tasks** in default `compact` mode with `NBATCHES=3` (3 independent batches × 48 cells: 12 no-missingness + 36 missingness across `discrim_corr` in `{0, 0.5, 0.8}`, all 4 time processes `AR`/`GP`/`random`/`splines`, and 3 balanced `(n_items, time_points, time_sd)` profiles: `(100, 10, 0.25)`, `(300, 10, 0.25)`, and `(200, 20, 1.0)`), with 20 replications per task (**2,880 replications total**, 60 per condition; unique RNG seed `base_seed + iter * 10000 + sim` for every replication). Each task requests **16 cores / 56 GB RAM** (`NWORKERS=4` × `CORES_PER_TASK=4`), so 4 tasks pack cleanly onto a single 64-core / 256 GB FASTER node (~0.3–7.4 hrs/task).

To regenerate with a different grid size (`minimal` = 32 cells, `compact` = 48 cells, `full` = 256 cells) or batch count:
```bash
GRID_MODE=compact NBATCHES=3 NSIMS=20 Rscript sim_faster/01_generate_sim_grid.R  # 144 tasks (2,880 reps; default)
GRID_MODE=compact NBATCHES=1 NSIMS=20 Rscript sim_faster/01_generate_sim_grid.R  # 48 tasks (960 reps)
GRID_MODE=full    NBATCHES=1 NSIMS=20 Rscript sim_faster/01_generate_sim_grid.R  # 256 tasks (5,120 reps)
```

Before overwriting `data/sim_v2` in place (especially after switching all time processes to early/late item pinning), clear existing RDS files and checkpoints so old person-pinned tasks aren't skipped or mixed with the new run while keeping per-rep checkpointing active:
```bash
# 1. Clean old data/sim_v2 outputs & checkpoints before fresh 144-task run:
rm -rf data/sim_v2/sim_models_iter*.rds data/sim_v2/checkpoints

# 2. Optional single-task smoke test on FASTER (iter=10: Splines, J=100, T=10, missing=1, rho=0):
sbatch --array=10 sim_faster/submit_sim_array.slurm

# 3. Submit full 144-task array (up to 48 concurrent tasks = 12 nodes; increase %48 if desired):
sbatch --array=1-144%48 sim_faster/submit_sim_array.slurm

# Alternative: force-overwrite without deleting files first (disables checkpoint resume):
# sbatch --export=ALL,FORCE=1 --array=1-144%48 sim_faster/submit_sim_array.slurm

# Monitor & inspect efficiency:
squeue -u $USER
seff <job_id>
```

`submit_sim_array.slurm` skips any `data/sim_v2/sim_models_iter<ITER>.rds` that already exists (unless `FORCE=1`), so after the clean start you can safely re-submit any failed/timed-out task IDs after inspecting `data/sim_v2_summary/miss_sims.rds`.

## Step 4: Analyze Results

Once tasks complete (either on FASTER or after `rsync`ing `data/sim_v2/` locally):

```bash
Rscript analyze_sims.R data/sim_v2 plots/sim_v2 data/sim_v2_summary sim_faster/sim_grid.csv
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
