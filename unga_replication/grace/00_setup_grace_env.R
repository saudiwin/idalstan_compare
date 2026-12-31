#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 00_setup_grace_env.R
#
# One-time setup script for Texas A&M HPRC Grace cluster.
# Installs cmdstanr, CmdStan (in /scratch/user/$USER/.cmdstan), and
# idealstan >= 1.1 (from GitHub saudiwin/idealstan) into /scratch/user/$USER/R_libs,
# then pre-compiles idealstan's Stan executable (irt_standard_map) ONCE so SLURM
# array jobs do not collide on compilation.
# ------------------------------------------------------------------------------

user <- Sys.getenv("USER")
scratch_root <- Sys.getenv("SCRATCH_ROOT", unset = file.path("/scratch/user", user))
r_lib_dir    <- Sys.getenv("R_LIBS_USER", unset = file.path(scratch_root, "R_libs"))
cmdstan_dir  <- Sys.getenv("CMDSTAN_DIR", unset = file.path(scratch_root, ".cmdstan"))
n_cores      <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", unset = "8"))

dir.create(r_lib_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cmdstan_dir, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(r_lib_dir, .libPaths()))

cat("=== Grace R / CmdStan / idealstan 1.1 Setup ===\n")
cat("R version:   ", R.version.string, "\n")
cat("R_LIBS_USER: ", r_lib_dir, "\n")
cat("CMDSTAN_DIR: ", cmdstan_dir, "\n")
cat("Build cores: ", n_cores, "\n\n")

options(repos = c(
  stan = "https://stan-dev.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))

# 1. Core packages
needed <- c("remotes", "dplyr", "tidyr", "readr", "stringr", "lubridate",
            "ggplot2", "posterior", "future", "future.apply", "cmdstanr",
            "Rcpp", "loo")
missing_pkgs <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  cat("Installing missing R packages:", paste(missing_pkgs, collapse = ", "), "\n")
  install.packages(missing_pkgs, lib = r_lib_dir, Ncpus = n_cores)
}

# 2. Install CmdStan inside /scratch/user/$USER/.cmdstan (never /home due to 10GB quota)
library(cmdstanr)
existing_cs <- list.dirs(cmdstan_dir, recursive = FALSE, full.names = TRUE)
existing_cs <- existing_cs[grepl("cmdstan-", basename(existing_cs))]

if (length(existing_cs) == 0) {
  cat("Installing CmdStan into", cmdstan_dir, "...\n")
  check_cmdstan_toolchain(fix = FALSE)
  install_cmdstan(dir = cmdstan_dir, cores = n_cores)
  existing_cs <- list.dirs(cmdstan_dir, recursive = FALSE, full.names = TRUE)
  existing_cs <- existing_cs[grepl("cmdstan-", basename(existing_cs))]
}

cs_path <- sort(existing_cs, decreasing = TRUE)[1]
set_cmdstan_path(cs_path)
cat("Active CmdStan path:", cmdstan_path(), "| version:", cmdstan_version(), "\n\n")

# 3. Install idealstan >= 1.1 with gp_kernel = "matern52" & discrim_corr = TRUE
force_reinstall <- Sys.getenv("FORCE_REINSTALL_IDEALSTAN", unset = "0") == "1"
has_gp_kernel <- requireNamespace("idealstan", quietly = TRUE) &&
  ("gp_kernel" %in% names(formals(idealstan::id_estimate)))
need_idealstan <- force_reinstall ||
  !requireNamespace("idealstan", quietly = TRUE) ||
  packageVersion("idealstan") < "1.1" ||
  !has_gp_kernel

if (need_idealstan) {
  cat("Installing latest idealstan from GitHub (saudiwin/idealstan)...\n")
  remotes::install_github("saudiwin/idealstan", lib = r_lib_dir,
                          dependencies = TRUE, upgrade = "never", force = TRUE)
}

library(idealstan)
cat("Installed idealstan version:", as.character(packageVersion("idealstan")),
    "| has gp_kernel:", "gp_kernel" %in% names(formals(idealstan::id_estimate)), "\n")
stopifnot(packageVersion("idealstan") >= "1.1",
          "gp_kernel" %in% names(formals(idealstan::id_estimate)))

# 4. Pre-compile irt_standard_map.stan ONCE with STAN_THREADS=true and O3
#    so parallel SLURM array tasks reuse the compiled binary cleanly.
stan_file <- system.file("stan_files", "irt_standard_map.stan", package = "idealstan")
cat("Pre-compiling Stan model:", stan_file, "\n")
mod <- cmdstan_model(
  stan_file,
  cpp_options = list(stan_threads = TRUE),
  stanc_options = list("O1"),
  force_recompile = TRUE
)
cat("Compiled executable:", mod$exe_file(), "\n")
cat("\n=== Setup complete! ===\n")
