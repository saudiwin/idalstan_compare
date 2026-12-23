#!/bin/bash
## -----------------------------------------------------------------------------
## 00_setup_faster_sim_env.slurm
## One-time setup & Stan pre-compilation job on Texas A&M HPRC FASTER.
## Submit from $SCRATCH/idalstan_compare:
##   sbatch sim_faster/00_setup_faster_sim_env.slurm
##
## Note: If FASTER compute nodes lack outbound internet access, run package &
## CmdStan downloads on a login node first (`SLURM_CPUS_PER_TASK=4 Rscript
## sim_faster/00_setup_faster_sim_env.R`), then submit this job for the C++
## Stan compilation. (FASTER login nodes cap interactive CPU time at 1 hr and
## 8 cores.)
## -----------------------------------------------------------------------------

#SBATCH --job-name=sim_setup
#SBATCH --time=02:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=24G
#SBATCH --output=logs/sim_setup_%j.out
#SBATCH --error=logs/sim_setup_%j.err
## FASTER auto-routes standard CPU jobs; uncomment if your account requires an explicit partition:
## #SBATCH --partition=cpu
## Optional: uncomment and set your TAMU HPRC allocation & email
## #SBATCH --account=YOUR_ACCOUNT_ID
## #SBATCH --mail-type=END,FAIL
## #SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# Verify available modules on FASTER with `module spider R_tamu`
module purge
module load GCC/14.3.0 R/4.5.2

export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"

echo "Host: $(hostname) | Started: $(date)"
Rscript --no-save sim_faster/00_setup_faster_sim_env.R
echo "Finished: $(date)"
