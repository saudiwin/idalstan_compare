#!/bin/bash
## -----------------------------------------------------------------------------
## submit_sim_array.slurm
## Texas A&M HPRC Grace SLURM job array for sim_compare_irt_dyn.R.
##
## Reads task row ${SLURM_ARRAY_TASK_ID} from sim_grace/sim_grid.csv (256 rows
## by default: 64 no-missingness + 192 non-ignorable missingness across
## discrim_corr in {0, 0.5, 0.8}, 20 replications per task).
##
## Hardware layout per task: 16 cores, 64G RAM (4 parallel sim workers x 4 Stan
## reduce_sum threads per worker). Using 16-core sub-node allocations schedules
## much faster across 256 tasks than reserving full 48-core nodes.
##
## Idempotent: skips any task whose output RDS already exists (set FORCE=1 to
## overwrite).
##
## Submit from /scratch/user/$USER/idalstan_compare:
##   # Smoke test 1 missingness+corr task first:
##   sbatch --array=1 sim_grace/submit_sim_array.slurm
##
##   # Submit full array (max 64 concurrent tasks to be cluster-friendly):
##   sbatch --array=1-256%64 sim_grace/submit_sim_array.slurm
## -----------------------------------------------------------------------------

#SBATCH --job-name=irt_sim
#SBATCH --partition=long
#SBATCH --time=4-00:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16
#SBATCH --mem=64G
#SBATCH --array=1-256%64
#SBATCH --output=logs/irt_sim_%A_%a.out
#SBATCH --error=logs/irt_sim_%A_%a.err
## Optional: uncomment and set your TAMU HPRC allocation & email
##SBATCH --account=YOUR_ACCOUNT_ID
##SBATCH --mail-type=END,FAIL
##SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# 1. Load TAMU Grace modules (verify latest with `module spider R_tamu`)
module purge
module load GCC/13.2.0
module load R_tamu/4.4

# 2. Scratch paths (never write large RDS/temp files to /home)
export SCRATCH_ROOT="/scratch/user/${USER}"
export R_LIBS_USER="${SCRATCH_ROOT}/R_libs"
export PROJECT_DIR="${SLURM_SUBMIT_DIR}"
export OUTDIR="${PROJECT_DIR}/data/sim_v2"
export TMPDIR="${SCRATCH_ROOT}/tmp_sim_${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID}"

mkdir -p "${OUTDIR}" "${TMPDIR}"

# Locate installed CmdStan in scratch
CMDSTAN_PATH=$(ls -dt "${SCRATCH_ROOT}/.cmdstan"/cmdstan-* 2>/dev/null | head -n 1 || true)
if [[ -z "${CMDSTAN_PATH}" ]]; then
  echo "ERROR: No CmdStan found in ${SCRATCH_ROOT}/.cmdstan. Run sim_grace/00_setup_grace_sim_env first." >&2
  exit 1
fi
export CMDSTAN_PATH

# 3. Parse this array task's row from sim_grace/sim_grid.csv
GRID_FILE="${PROJECT_DIR}/sim_grace/sim_grid.csv"
ROW=$(awk -F',' -v id="${SLURM_ARRAY_TASK_ID}" 'NR > 1 && $1 == id { print; exit }' "${GRID_FILE}")
if [[ -z "${ROW}" ]]; then
  echo "ERROR: Task ID ${SLURM_ARRAY_TASK_ID} not found in ${GRID_FILE}" >&2
  exit 1
fi

IFS=',' read -r ITER BATCH NSIMS NPERSON NITEM TIMEPOINTS TIMESD TRUECOEF TIMEPROC MISSING DISCRIM_CORR INCLUDE_MISS_ITEMS FIT_DISCRIM_CORR SEED <<< "${ROW}"

OUT_FILE="${OUTDIR}/sim_models_iter${ITER}.rds"
if [[ -f "${OUT_FILE}" && "${FORCE:-0}" != "1" ]]; then
  echo "Output already exists (${OUT_FILE}) and FORCE != 1; skipping task ${ITER}."
  rm -rf "${TMPDIR}"
  exit 0
fi

export ITER NSIMS NPERSON NITEM TIMEPOINTS TIMESD TRUECOEF TIMEPROC
export MISSING DISCRIM_CORR INCLUDE_MISS_ITEMS FIT_DISCRIM_CORR SEED
export CORES_PER_TASK=4
export NWORKERS=4
export RUN_MODELS="${RUN_MODELS:-all}"

# Prevent OpenBLAS/OMP thread oversubscription inside Stan TBB reduce_sum / mclapply
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

echo "=========================================================================="
echo "TAMU Grace Simulation Job ${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID} on $(hostname)"
echo "Started:  $(date)"
echo "Grid:     ITER=${ITER} (batch=${BATCH}) NSIMS=${NSIMS} N=${NPERSON} J=${NITEM} T=${TIMEPOINTS}"
echo "DGP:      TIMEPROC=${TIMEPROC} TIMESD=${TIMESD} MISSING=${MISSING} DISCRIM_CORR=${DISCRIM_CORR}"
echo "Options:  INCLUDE_MISS_ITEMS=${INCLUDE_MISS_ITEMS} FIT_DISCRIM_CORR=${FIT_DISCRIM_CORR} RUN_MODELS=${RUN_MODELS}"
echo "Compute:  CPUs=${SLURM_CPUS_PER_TASK} (NWORKERS=${NWORKERS} x CORES_PER_TASK=${CORES_PER_TASK})"
echo "CmdStan:  ${CMDSTAN_PATH}"
echo "=========================================================================="

Rscript --no-save "${PROJECT_DIR}/sim_compare_irt_dyn.R"

echo "Finished: $(date)"
rm -rf "${TMPDIR}"
