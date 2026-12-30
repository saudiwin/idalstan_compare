#!/bin/bash
## -----------------------------------------------------------------------------
## submit_sim_array.slurm
## Texas A&M HPRC FASTER SLURM job array for sim_compare_irt_dyn.R.
##
## Reads task row ${SLURM_ARRAY_TASK_ID} from sim_faster/sim_grid.csv (144 rows
## by default in compact mode with NBATCHES=3: 3 independent batches x 48 cells
## [12 no-missingness + 36 non-ignorable missingness across discrim_corr in
## {0, 0.5, 0.8}, all 4 time processes, and 3 balanced (n_items, time_points,
## time_sd) profiles]; 20 replications per task = 2,880 total replications,
## 60 per condition).
##
## Hardware layout on FASTER (64-core Intel Ice Lake nodes, 256G RAM):
##   - 16 cores & 56G RAM per array task (4 parallel sim workers x 4 Stan
##     reduce_sum threads per worker), so 4 tasks pack cleanly onto a single
##     64-core / 256G node (64 cores, 224G < ~240G usable RAM).
##   - Max ~7.4 hrs/task (300 items + missingness); 4-day walltime gives wide
##     headroom while staying within FASTER's 7-day CPU walltime limit.
##   - Partition is omitted so FASTER Slurm auto-routes standard CPU jobs
##     (verify queues with `sinfo` or `maxconfig`).
##
## Idempotent: skips any task whose output RDS already exists (set FORCE=1 to
## overwrite, or clear data/sim_v2/sim_models_iter*.rds and data/sim_v2/checkpoints
## before submitting a fresh run so per-rep checkpoint resume still works).
##
## Submit from $SCRATCH/idalstan_compare:
##   # Smoke test 1 missingness+corr task first:
##   sbatch --array=1 sim_faster/submit_sim_array.slurm
##
##   # Clean overwrite of data/sim_v2 and submit full 144-task array:
##   rm -rf data/sim_v2/sim_models_iter*.rds data/sim_v2/checkpoints
##   sbatch --array=1-144%48 sim_faster/submit_sim_array.slurm
## -----------------------------------------------------------------------------

#SBATCH --job-name=irt_sim
#SBATCH --time=4-00:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16
#SBATCH --mem=56G
#SBATCH --array=1-144%48
#SBATCH --output=logs/irt_sim_%A_%a.out
#SBATCH --error=logs/irt_sim_%A_%a.err
## FASTER auto-routes standard CPU jobs; uncomment if needed:
## #SBATCH --partition=cpu
## Optional: uncomment and set your TAMU HPRC allocation & email
## #SBATCH --account=YOUR_ACCOUNT_ID
## #SBATCH --mail-type=END,FAIL
## #SBATCH --mail-user=YOUR_NETID@tamu.edu

set -euo pipefail
mkdir -p logs

# 1. Load TAMU FASTER modules (verify latest with `module spider R_tamu`)
module purge
module load GCC/14.3.0 R/4.5.2
export SCRATCH_ROOT="$SCRATCH"
export R_LIBS_USER="${SCRATCH_ROOT}/R/library"
export CMDSTAN_DIR="${SCRATCH_ROOT}/cmdstan-2.40.0"

# 2. Scratch paths (never write large RDS/temp files to $HOME)
export PROJECT_DIR="${SLURM_SUBMIT_DIR}"
export OUTDIR="${PROJECT_DIR}/data/sim_v2"
export TMPDIR="${SCRATCH_ROOT}/tmp_sim_${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID}"

mkdir -p "${OUTDIR}" "${TMPDIR}"

# Locate installed CmdStan in scratch
CMDSTAN_PATH=$(ls -dt "${SCRATCH_ROOT}/.cmdstan"/cmdstan-* 2>/dev/null | head -n 1 || true)
if [[ -z "${CMDSTAN_PATH}" ]]; then
  echo "ERROR: No CmdStan found in ${SCRATCH_ROOT}/.cmdstan. Run sim_faster/00_setup_faster_sim_env first." >&2
  exit 1
fi
export CMDSTAN_PATH

# 3. Parse this array task's row from sim_faster/sim_grid.csv
GRID_FILE="${PROJECT_DIR}/sim_faster/sim_grid.csv"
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
export FORCE="${FORCE:-0}"
export CORES_PER_TASK=4
export NWORKERS=4
export RUN_MODELS="${RUN_MODELS:-all}"
export COMPUTE_LOO="${COMPUTE_LOO:-1}"

# Prevent OpenBLAS/OMP thread oversubscription inside Stan TBB reduce_sum / mclapply
export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1
export MKL_NUM_THREADS=1

echo "=========================================================================="
echo "TAMU FASTER Simulation Job ${SLURM_ARRAY_JOB_ID}_${SLURM_ARRAY_TASK_ID} on $(hostname)"
echo "Started:  $(date)"
echo "Grid:     ITER=${ITER} (batch=${BATCH}) NSIMS=${NSIMS} N=${NPERSON} J=${NITEM} T=${TIMEPOINTS}"
echo "DGP:      TIMEPROC=${TIMEPROC} TIMESD=${TIMESD} MISSING=${MISSING} DISCRIM_CORR=${DISCRIM_CORR}"
echo "Options:  INCLUDE_MISS_ITEMS=${INCLUDE_MISS_ITEMS} FIT_DISCRIM_CORR=${FIT_DISCRIM_CORR} RUN_MODELS=${RUN_MODELS} COMPUTE_LOO=${COMPUTE_LOO}"
echo "Compute:  CPUs=${SLURM_CPUS_PER_TASK} (NWORKERS=${NWORKERS} x CORES_PER_TASK=${CORES_PER_TASK})"
echo "CmdStan:  ${CMDSTAN_PATH}"
echo "=========================================================================="

Rscript --no-save "${PROJECT_DIR}/sim_compare_irt_dyn.R"

echo "Finished: $(date)"
rm -rf "${TMPDIR}"
