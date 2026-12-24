# Running UNGA `idealstan` Models on Texas A&M HPRC Grace

This directory contains ready-to-submit Slurm scripts for running full HMC MCMC
estimation of the 1946–2023 UNGA ideal point models (**Random Walk** and
**Gaussian Process**) with `idealstan >= 1.1` (including `discrim_corr = TRUE`
Gaussian-copula correlated observed/missingness item discriminations) on the
Texas A&M University HPRC **Grace** cluster.

## Directory & Scratch Layout

Never store CmdStan, large R libraries, Stan CSV draws, or full `.rds` fit
objects in `/home/$USER` (10 GB quota on Grace). Run everything under
`/scratch/user/$USER`:

```bash
# On your local machine (from the idalstan_compare repo root):
export TAMU_NETID="your_netid"
ssh ${TAMU_NETID}@grace.hprc.tamu.edu "mkdir -p /scratch/user/${TAMU_NETID}/unga_idealstan/data/unga"

rsync -avP data/unga/unga_merged_1946_2023.rds \
  ${TAMU_NETID}@grace.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/unga_idealstan/data/unga/

rsync -avP unga_replication/ \
  ${TAMU_NETID}@grace.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/unga_idealstan/unga_replication/
```

Notice `unga_merged_1946_2023.rds` is only **~3.4 MB**, so syncing is nearly
instantaneous.

## Step 1: Verify Available Modules on Grace

SSH into Grace and check the latest matching `GCC` and `R_tamu` modules:

```bash
ssh ${TAMU_NETID}@grace.hprc.tamu.edu
cd /scratch/user/${USER}/unga_idealstan

module spider R_tamu
maxconfig -p long
maxconfig -p xlong
```

If Grace has a newer module pair than `GCC/13.2.0` + `R_tamu/4.4`, update the
two `module load` lines in:
- `unga_replication/grace/00_setup_grace_env.slurm`
- `unga_replication/grace/submit_unga_rw.slurm`
- `unga_replication/grace/submit_unga_gp.slurm`

Also optionally uncomment `#SBATCH --account=YOUR_ACCOUNT_ID` and
`#SBATCH --mail-user=YOUR_NETID@tamu.edu` in those three `.slurm` files.

## Step 2: One-Time Environment Setup & Stan Pre-Compilation

> **Important (Outbound Network + Array Race Condition):**
> 1. Compute nodes on Grace may not have outbound internet access. Run the
>    package + CmdStan download step on a login node (or via `00_setup_grace_env.R`
>    if compute nodes have proxy/internet), and compile `irt_standard_map.stan`
>    **once** before submitting job arrays so concurrent array tasks do not
>    race to compile the same Stan binary.

Option A (recommended if compute nodes lack internet):
```bash
module purge
module load GCC/14.3.0 R/4.5.2
export SCRATCH_ROOT="/scratch/user/${USER}"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"

# Download R packages, CmdStan, idealstan 1.1 (GitHub), and compile on login/short job:
# (For heavy C++ compilation, you can submit 00_setup_grace_env.slurm after packages download.)
SLURM_CPUS_PER_TASK=4 Rscript unga_replication/grace/00_setup_grace_env.R
```

Option B (run setup/compilation on a short compute node):
```bash
sbatch unga_replication/grace/00_setup_grace_env.slurm
```

## Step 3: Submit Random Walk and Gaussian Process Arrays

All model specifications live in `unga_replication/grace/model_grid.csv` and use the
settings validated in our local Pathfinder pilot:
- **Item-discrimination pinning (`const_type = "items"`, `discrim_bound = 5`, `person_sd = 1`, `pin_concentration = 5000`)**: pins 5 high-discriminating (`B_470` [1956–59], `B_1077` [1969–70], `B_2170` [1980], `B_4011` [1996], `B_6155` [2018–19]) and 5 low-discriminating (`B_49` [1947], `B_1086` [1969–70], `B_3368` [1988–91], `B_4679` [2006–09], `B_5316` [2014–19]) bridged resolutions derived from the original Voeten/Bailey scores, spread evenly across every decade (1940s–2010s) and covering 26 UNGA sessions directly while leaving all 199 country trajectories completely unconstrained.
- `grm_mixed`: 3-category ordinal GRM (`5`/`6`) for resolutions with all three vote categories and Binary 2PL (`1`/`2`) for two-category resolutions, avoiding empty-category cutpoint collapse while keeping all 4,339 unpinned items in the same `discrim_corr = TRUE` Gaussian copula (the 10 pinned items are automatically excluded from the copula by `idealstan` 1.1).
- Non-centered Random Walk (`time_center_cutoff = 100`, `time_var = 10`) for RW jobs; Gaussian Process (`gp_rho = 0.1`, `gp_alpha = 1.5`, `gp_nugget = 0.05`) for GP jobs; plus pinned-item-derived initialization and marginal `GenBeta` discrimination starts in `02_fit_unga_model.R`.

| `task_id` | Array | Model | Missingness Spec | `discrim_corr` | Time Process | Partition / Time |
|---:|---|---|---|---|---|---|
| 1 | RW | `grm_mixed` (`5`/`1`) | `mar` (observed only) | `FALSE` | Random Walk | `long` (7d) |
| 2 | RW | `grm_mixed` (`6`/`2`) | `all_abs` | `FALSE` | Random Walk | `long` (7d) |
| 3 | RW | `grm_mixed` (`6`/`2`) | `all_abs` | `TRUE` | Random Walk | `long` (7d) |
| 4 | RW | `grm_mixed` (`6`/`2`) | `strategic_abs` (drop Art.19 & instability) | `TRUE` | Random Walk | `long` (7d) |
| 5 | RW | `grm_mixed` (`6`/`2`) | `strict_strategic_abs` (same-day only) | `FALSE` | Random Walk | `long` (7d) |
| 6 | RW | `grm_mixed` (`6`/`2`) | `strict_strategic_abs` (same-day only) | `TRUE` | Random Walk | `long` (7d) |
| 7 | GP | `grm_mixed` (`5`/`1`) | `mar` (observed only) | `FALSE` | Gaussian Process | `xlong` (14d) |
| 8 | GP | `grm_mixed` (`6`/`2`) | `all_abs` | `FALSE` | Gaussian Process | `xlong` (14d) |
| 9 | GP | `grm_mixed` (`6`/`2`) | `all_abs` | `TRUE` | Gaussian Process | `xlong` (14d) |
| 10 | GP | `grm_mixed` (`6`/`2`) | `strategic_abs` (drop Art.19 & instability) | `TRUE` | Gaussian Process | `xlong` (14d) |
| 11 | GP | `grm_mixed` (`6`/`2`) | `strict_strategic_abs` (same-day only) | `FALSE` | Gaussian Process | `xlong` (14d) |
| 12 | GP | `grm_mixed` (`6`/`2`) | `strict_strategic_abs` (same-day only) | `TRUE` | Gaussian Process | `xlong` (14d) |

Submit from `/scratch/user/$USER/unga_idealstan`:

```bash
# Submit Random Walk array (tasks 1-6, 48 cores / 360G each, 4 chains x 12 threads)
sbatch unga_replication/grace/submit_unga_rw.slurm

# Submit Gaussian Process array (tasks 7-12, xlong partition, 48 cores / 360G each)
sbatch unga_replication/grace/submit_unga_gp.slurm

# Or test a single specification first (e.g., task 6 = strict_strategic_abs + discrim_corr RW):
sbatch --array=6 unga_replication/grace/submit_unga_rw.slurm
```

## Step 4: Monitor & Retrieve Compact Summaries

```bash
squeue -u ${USER}
tail -f logs/unga_rw_*.out

# After a job finishes, check CPU & memory utilization:
seff <job_id>
```

Each task saves:
- `results/{rw,gp}/<run_tag>_summary.rds` — compact summary (~2–5 MB: ideal points, `discrim_rho`, item discriminations, MCMC diagnostics, Voeten benchmark correlations)
- `results/{rw,gp}/<run_tag>_fit.rds` — full `idealstan` object
- `stan_csv/...` — raw CmdStan chain CSVs (can be recovered if a job hits walltime)

To pull back the compact summaries locally and regenerate all comparison plots:
```bash
rsync -avP ${TAMU_NETID}@grace.hprc.tamu.edu:/scratch/user/${TAMU_NETID}/unga_idealstan/results/ \
  unga_replication/results/grace/
Rscript unga_replication/04_compare_voeten.R unga_replication/results/grace unga_replication/plots/grace
```
