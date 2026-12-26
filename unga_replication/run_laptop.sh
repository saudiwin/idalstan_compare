Rscript unga_replication/02_fit_unga_model.R \
  ERA=modern SPEC=strict_strategic_abs DISCRIM_CORR=0 TIME_PROC=GP \
  METHOD=mcmc NCHAINS=2 WARMUP=500 NITERS=500 NCORES=14 \
  INIT_PATHFINDER=1 SAVE_FULL_FIT=0 \
  OUTDIR=unga_replication/results/laptop_mcmc \
  SAVE_CSV_DIR=unga_replication/results/laptop_mcmc/csv_indep \
  RUN_TAG=unga_modern_strict_indep_gp_mcmc

# 1b. Exact same data, CORRELATED discriminations (discrim_corr = TRUE, GP MCMC)
Rscript unga_replication/02_fit_unga_model.R \
  ERA=modern SPEC=strict_strategic_abs DISCRIM_CORR=1 TIME_PROC=GP \
  METHOD=mcmc NCHAINS=2 WARMUP=500 NITERS=500 NCORES=14 \
  INIT_PATHFINDER=1 SAVE_FULL_FIT=0 \
  OUTDIR=unga_replication/results/laptop_mcmc \
  SAVE_CSV_DIR=unga_replication/results/laptop_mcmc/csv_corr \
  RUN_TAG=unga_modern_strict_corr_gp_mcmc

# Optional: also add MAR baseline on the same modern era for a 3-way comparison
Rscript unga_replication/02_fit_unga_model.R \
  ERA=modern SPEC=mar DISCRIM_CORR=0 TIME_PROC=GP \
  METHOD=mcmc NCHAINS=2 WARMUP=500 NITERS=500 NCORES=14 \
  INIT_PATHFINDER=1 SAVE_FULL_FIT=0 \
  OUTDIR=unga_replication/results/laptop_mcmc \
  SAVE_CSV_DIR=unga_replication/results/laptop_mcmc/csv_mar \
  RUN_TAG=unga_modern_mar_gp_mcmc