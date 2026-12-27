#!/bin/bash
## -----------------------------------------------------------------------------
## submit_unga_voeten_bsv.slurm
## Texas A&M HPRC Slurm job for Bailey, Strezhnev, & Voeten (2017) dynamic
## ordinal probit MCMC on the exact same 783,545 MAR UNGA votes as GP/RW MAR.
##
## Runs 4 parallel Rcpp Gibbs/MH chains (20,000 burn-in + 80,000 sampling,
## thin = 80 -> 1,000 draws/chain = 4,000 draws total, tuned sigmaMH = 0.30
## for ~43% MH acceptance) and saves full posterior draws of
## (Theta, Beta, Gamma1, Gamma2) for exact Bayesian PSIS-LOO / WAIC.
##
## Uses the exact same modules and scratch paths as submit_unga_rw.slurm and
## submit_unga_gp.slurm (works on both Grace and FASTER).
##
## Submit from your project root (e.g. /scratch/user/$USER/unga_idealstan):
##   sbatch unga_replication/grace/submit_unga_voeten_bsv.slurm
## -----------------------------------------------------------------------------

#SBATCH --job-name=unga_bsv2017
#SBATCH --time=24:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=4
#SBATCH --mem=32G
#SBATCH --output=logs/unga_bsv2017_%j.out
#SBATCH --error=logs/unga_bsv2017_%j.err
## Optional: uncomment and set your TAMU HPRC allocation & email
## #SBATCH --account=YOUR_ACCOUNT_ID
## #SBATCH --mail-type=END,FAIL
## #SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# 1. Load TAMU HPRC modules (exact match to submit_unga_rw.slurm & submit_unga_gp.slurm)
module purge
module load GCC/14.3.0 R/4.5.2

# 2. Scratch paths (never write large RDS/temp files to /home)
export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"
export PROJECT_DIR="${SLURM_SUBMIT_DIR}"
export OUTDIR="${PROJECT_DIR}/results/voeten_bsv"
export TMPDIR="${SCRATCH_ROOT}/tmp_bsv_${SLURM_JOB_ID}"

mkdir -p "${OUTDIR}" "${TMPDIR}"

# 3. BSV (2017) MAR MCMC configuration
export DATA_RDS="${PROJECT_DIR}/data/unga/unga_merged_1946_2023.rds"
export CPP_FILE="${PROJECT_DIR}/unga_replication/bsv2017_mcmc.cpp"
export ERA="full"
export NCHAINS=4
export BURN=20000
export NSAMP=80000
export THIN=80
export SMOOTH=0.5
export SIGMA_MH=0.30
export NCORES="${SLURM_CPUS_PER_TASK}"
export SEED=202617
export RUN_TAG="unga_full_bsv2017_mar_mcmc"
export PRINT_EVERY=10000

# Prevent OpenBLAS/OMP thread oversubscription across forked R chains
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

echo "=========================================================================="
echo "TAMU HPRC BSV (2017) Probit MAR Job ${SLURM_JOB_ID} on $(hostname)"
echo "Started:  $(date)"
echo "Run tag:  ${RUN_TAG}"
echo "MCMC:     chains=${NCHAINS} burn=${BURN} samp=${NSAMP} thin=${THIN} smooth=${SMOOTH} sigmaMH=${SIGMA_MH} cores=${NCORES}"
echo "Outdir:   ${OUTDIR}"
echo "=========================================================================="

Rscript --no-save "${PROJECT_DIR}/unga_replication/02b_fit_voeten_bsv2017.R"

echo "Finished: $(date)"
rm -rf "${TMPDIR}"
