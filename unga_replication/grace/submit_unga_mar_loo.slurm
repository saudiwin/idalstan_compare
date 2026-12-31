#!/bin/bash
## -----------------------------------------------------------------------------
## submit_unga_mar_loo.slurm
## Texas A&M HPRC Slurm job for exact streaming Bayesian PSIS-LOO & WAIC
## comparison across GP (MAR), RW (MAR), and Voeten BSV (2017) (MAR) on all
## 783,545 MAR UNGA votes.
##
## Uses the exact same modules and scratch paths as submit_unga_rw.slurm,
## submit_unga_gp.slurm, and submit_unga_voeten_bsv.slurm.
##
## Submit from your project root after submit_unga_voeten_bsv.slurm finishes:
##   sbatch unga_replication/grace/submit_unga_mar_loo.slurm
## -----------------------------------------------------------------------------

#SBATCH --job-name=unga_mar_loo
#SBATCH --time=06:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=8
#SBATCH --mem=48G
#SBATCH --output=logs/unga_mar_loo_%j.out
#SBATCH --error=logs/unga_mar_loo_%j.err
## Optional: uncomment and set your TAMU HPRC allocation & email
## #SBATCH --account=YOUR_ACCOUNT_ID
## #SBATCH --mail-type=END,FAIL
## #SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# 1. Load TAMU HPRC modules (exact match to submit_unga_rw.slurm & submit_unga_gp.slurm)
module purge
module load GCC/14.3.0 R/4.5.2

# 2. Scratch paths
export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"
export PROJECT_DIR="${SLURM_SUBMIT_DIR}"
export TMPDIR="${SCRATCH_ROOT}/tmp_loo_${SLURM_JOB_ID}"

mkdir -p "${TMPDIR}"

export DATA_RDS="${PROJECT_DIR}/data/unga/unga_merged_1946_2023.rds"
export GP_FIT="${PROJECT_DIR}/results/gp/unga_full_grmmix_mar_indep_gp_mcmc_fit.rds"
export GP_MATERN52_FIT="${PROJECT_DIR}/results/gp/unga_full_grmmix_mar_indep_gpmatern52_mcmc_fit.rds"
export RW_FIT="${PROJECT_DIR}/results/rw/unga_full_grmmix_mar_indep_rw_mcmc_fit.rds"
export BSV_FIT="${PROJECT_DIR}/results/voeten_bsv/unga_full_bsv2017_mar_mcmc_fit.rds"
export CACHE_DIR="${PROJECT_DIR}/results/loo_cache"
export OUTDIR="${PROJECT_DIR}/unga_replication/plots/grace"
export CPP_FILE="${PROJECT_DIR}/unga_replication/loo_ll_chunk.cpp"
export CHUNK_SIZE=2000
export NCORES="${SLURM_CPUS_PER_TASK}"

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

echo "=========================================================================="
echo "TAMU HPRC Exact PSIS-LOO Comparison Job ${SLURM_JOB_ID} on $(hostname)"
echo "Started:  $(date)"
echo "Cores:    ${NCORES} | Chunk size: ${CHUNK_SIZE}"
echo "=========================================================================="

Rscript --no-save "${PROJECT_DIR}/unga_replication/08_compare_mar_loo.R"

echo "Finished: $(date)"
rm -rf "${TMPDIR}"
