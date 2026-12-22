#!/bin/bash
## -----------------------------------------------------------------------------
## 00_setup_grace_env.slurm
## One-time setup & Stan compilation job on Texas A&M HPRC Grace cluster.
## Submit from the project root on /scratch/user/$USER/unga_idealstan:
##   sbatch unga_replication/grace/00_setup_grace_env.slurm
##
## Note: Grace compute nodes may not have outbound internet access for GitHub/CRAN
## downloads. If so, run package & CmdStan downloads on a Grace login node first
## (using `Rscript unga_replication/grace/00_setup_grace_env.R` or downloading
## CmdStan on the login node), then submit this job for the multi-core C++ compile.
## -----------------------------------------------------------------------------

#SBATCH --job-name=unga_setup
#SBATCH --partition=short
#SBATCH --time=01:30:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=32G
#SBATCH --output=logs/setup_%j.out
#SBATCH --error=logs/setup_%j.err
## Optional: uncomment and fill in if you have a specific allocation / email
##SBATCH --account=YOUR_ACCOUNT_ID
##SBATCH --mail-type=END,FAIL
##SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# Clear & load compiler + R modules (run `module spider R_tamu` on Grace to verify latest)
module purge
module load GCC/13.2.0
module load R_tamu/4.4

export SCRATCH_ROOT="/scratch/user/${USER}"
export R_LIBS_USER="${SCRATCH_ROOT}/R_libs"
export CMDSTAN_DIR="${SCRATCH_ROOT}/.cmdstan"

echo "Host: $(hostname) | Started: $(date)"
Rscript --no-save unga_replication/grace/00_setup_grace_env.R
echo "Finished: $(date)"
