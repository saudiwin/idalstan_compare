#!/bin/bash
## -----------------------------------------------------------------------------
## 00_setup_grace_sim_env.slurm
## One-time setup & Stan pre-compilation job on Texas A&M HPRC Grace.
## Submit from /scratch/user/$USER/idalstan_compare:
##   sbatch sim_grace/00_setup_grace_sim_env.slurm
##
## Note: If Grace compute nodes lack outbound internet access, run package &
## CmdStan downloads on a login node first (`SLURM_CPUS_PER_TASK=4 Rscript
## sim_grace/00_setup_grace_sim_env.R`), or submit this job for C++ compilation.
## -----------------------------------------------------------------------------

#SBATCH --job-name=sim_setup
#SBATCH --partition=short
#SBATCH --time=02:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=32G
#SBATCH --output=logs/sim_setup_%j.out
#SBATCH --error=logs/sim_setup_%j.err
## Optional: uncomment and set your TAMU HPRC allocation & email
##SBATCH --account=YOUR_ACCOUNT_ID
##SBATCH --mail-type=END,FAIL
##SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

module purge
module load GCC/13.2.0
module load R_tamu/4.4

export SCRATCH_ROOT="/scratch/user/${USER}"
export R_LIBS_USER="${SCRATCH_ROOT}/R_libs"
export CMDSTAN_DIR="${SCRATCH_ROOT}/.cmdstan"

echo "Host: $(hostname) | Started: $(date)"
Rscript --no-save sim_grace/00_setup_grace_sim_env.R
echo "Finished: $(date)"
