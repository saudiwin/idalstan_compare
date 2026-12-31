#!/bin/bash
## -----------------------------------------------------------------------------
## submit_unga_gp.slurm
## Texas A&M HPRC Grace SLURM job array for UNGA Gaussian Process (GP) MCMC models.
##
## Reads tasks 7-12 (group == "gp", exp_quad) or 13-15 (group == "gp_matern52")
## from unga_replication/grace/model_grid.csv:
##    7: MAR (Observed-only mixed GRM+Binary, model_type 5/1, GP exp_quad)
##    8: All absences, uncorrelated (GP exp_quad)
##    9: All absences, correlated   (discrim_corr=1, GP exp_quad)
##   10: Strategic absences (drop Art.19 & instability), correlated (GP exp_quad)
##   11: Strict same-day strategic absences only, uncorrelated (GP exp_quad)
##   12: Strict same-day strategic absences only, correlated (GP exp_quad)
##   13: MAR (Observed-only mixed GRM+Binary, GP Matern 5/2, nugget=0.05)
##   14: Strict same-day strategic absences only, uncorrelated (GP Matern 5/2, nugget=0.05)
##   15: Strict same-day strategic absences only, correlated (GP Matern 5/2, nugget=0.05)
##
## Hardware layout: 1 full Grace standard node = 48 cores, 360G RAM (of 384G).
## Partition: `xlong` (up to 21 days on Grace; 76x76 Cholesky GP across 199
## countries x 860k obs is substantially more compute-intensive than RW).
## Run `maxconfig -p xlong` on a Grace login node to confirm current xlong limits.
##
## Submit from /scratch/user/$USER/unga_idealstan:
##   sbatch unga_replication/grace/submit_unga_gp.slurm              # exp_quad (7-12)
##   sbatch --array=13-15 unga_replication/grace/submit_unga_gp.slurm # Matern 5/2 (13-15)
## -----------------------------------------------------------------------------

#SBATCH --job-name=unga_gp
#SBATCH --time=48:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=48
#SBATCH --mem=56G
#SBATCH --array=7-12
#SBATCH --output=logs/unga_gp_%A_%a.out
#SBATCH --error=logs/unga_gp_%A_%a.err

set -euo pipefail
mkdir -p logs

# 1. Load TAMU Grace modules (verify latest with `module spider R_tamu`)
module purge
module load GCC/14.3.0 R/4.5.2

# 2. Scratch paths
export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"
export PROJECT_DIR="${SLURM_SUBMIT_DIR}"
export OUTDIR="${PROJECT_DIR}/results/gp"
export SAVE_CSV_DIR="${PROJECT_DIR}/stan_csv/gp_task_${SLURM_ARRAY_TASK_ID}_${SLURM_ARRAY_JOB_ID}"
export TMPDIR="${SCRATCH_ROOT}/tmp_${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID}"

mkdir -p "${OUTDIR}" "${SAVE_CSV_DIR}" "${TMPDIR}"

CMDSTAN_PATH=$(ls -dt "${SCRATCH_ROOT}/.cmdstan"/cmdstan-* 2>/dev/null | head -n 1 || true)
if [[ -z "${CMDSTAN_PATH}" ]]; then
  echo "ERROR: No CmdStan installation found in ${SCRATCH_ROOT}/.cmdstan. Run 00_setup_grace_env first." >&2
  exit 1
fi
export CMDSTAN_PATH

# 3. Parse this array task's row from model_grid.csv
GRID_FILE="${PROJECT_DIR}/unga_replication/grace/model_grid.csv"
ROW=$(awk -F',' -v id="${SLURM_ARRAY_TASK_ID}" 'NR > 1 && $1 == id { print; exit }' "${GRID_FILE}")
if [[ -z "${ROW}" ]]; then
  echo "ERROR: Task ID ${SLURM_ARRAY_TASK_ID} not found in ${GRID_FILE}" >&2
  exit 1
fi

IFS=',' read -r TASK_ID GROUP RUN_TAG ERA MODEL_FAMILY SPEC DISCRIM_CORR TIME_PROC CONST_TYPE PERSON_SD PIN_CONCENTRATION DISCRIM_BOUND NCHAINS NITERS WARMUP TIME_VAR TIME_CENTER_CUTOFF GP_RHO GP_ALPHA GP_NUGGET SEED GP_KERNEL <<< "${ROW}"
GP_KERNEL="${GP_KERNEL:-exp_quad}"

export DATA_RDS="${PROJECT_DIR}/data/unga/unga_merged_1946_2023.rds"
export RUN_TAG ERA MODEL_FAMILY SPEC DISCRIM_CORR TIME_PROC CONST_TYPE PERSON_SD PIN_CONCENTRATION DISCRIM_BOUND
export NCHAINS NITERS WARMUP TIME_VAR TIME_CENTER_CUTOFF GP_RHO GP_ALPHA GP_NUGGET SEED GP_KERNEL
export METHOD="mcmc"
export NCORES="${SLURM_CPUS_PER_TASK}"
export INIT_PATHFINDER="1"
export SAVE_FULL_FIT="1"

# Prevent OpenBLAS/OMP thread oversubscription inside Stan TBB reduce_sum
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

echo "=========================================================================="
echo "TAMU Grace GP Job ${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID} on $(hostname)"
echo "Started:  $(date)"
echo "Run tag:  ${RUN_TAG}"
echo "Config:   era=${ERA} family=${MODEL_FAMILY} spec=${SPEC} corr=${DISCRIM_CORR} time=${TIME_PROC} pin=${CONST_TYPE} (bound=+/-${DISCRIM_BOUND}, person_sd=${PERSON_SD})"
echo "GP prior: gp_kernel=${GP_KERNEL} gp_rho=${GP_RHO} gp_alpha=${GP_ALPHA} gp_nugget=${GP_NUGGET}"
echo "Sampler:  chains=${NCHAINS} iter=${NITERS} warmup=${WARMUP} cores=${NCORES}"
echo "CmdStan:  ${CMDSTAN_PATH}"
echo "=========================================================================="

Rscript --no-save "${PROJECT_DIR}/unga_replication/02_fit_unga_model.R"

echo "Finished: $(date)"
rm -rf "${TMPDIR}"
