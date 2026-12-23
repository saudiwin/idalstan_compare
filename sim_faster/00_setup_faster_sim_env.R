#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 00_setup_faster_sim_env.R
#
# One-time setup script for the dynamic IRT comparison simulation on Texas A&M
# HPRC FASTER. Installs CmdStan, idealstan >= 1.1 (GitHub saudiwin/idealstan),
# competitor IRT packages (MCMCpack, emIRT, dwnominate, wnominate, pscl, mice),
# and analysis packages into $SCRATCH/R_libs, then pre-compiles BOTH
# irt_standard_map.stan and sim_gp.stan ONCE so SLURM array jobs never collide
# on Stan C++ compilation.
# ------------------------------------------------------------------------------

user         <- Sys.getenv("USER")
default_scr  <- Sys.getenv("SCRATCH", unset = file.path("/scratch/user", user))
scratch_root <- Sys.getenv("SCRATCH_ROOT", unset = default_scr)
r_lib_dir    <- Sys.getenv("R_LIBS_USER", unset = file.path(scratch_root, "R_libs"))
cmdstan_dir  <- Sys.getenv("CMDSTAN_DIR", unset = file.path(scratch_root, ".cmdstan"))
n_cores      <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", unset = "8"))

dir.create(r_lib_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cmdstan_dir, recursive = TRUE, showWarnings = FALSE)
.libPaths(unique(c(r_lib_dir, .libPaths())))

cat("=== FASTER Dynamic IRT Simulation Environment Setup ===\n")
cat("R version:   ", R.version.string, "\n")
cat("R_LIBS_USER: ", r_lib_dir, "\n")
cat("CMDSTAN_DIR: ", cmdstan_dir, "\n")
cat("Build cores: ", n_cores, "\n\n")

options(repos = c(
  stan = "https://stan-dev.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))

# 1. CRAN / r-universe packages
cran_pkgs <- c(
  "remotes", "tidyverse", "posterior", "cmdstanr",
  "future", "future.apply", "MCMCpack", "emIRT",
  "pscl", "wnominate", "mice", "pcaPP", "Hmisc", "ggthemes"
)
missing_pkgs <- cran_pkgs[!vapply(cran_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  cat("Installing missing CRAN/r-universe packages:", paste(missing_pkgs, collapse = ", "), "\n")
  install.packages(missing_pkgs, lib = r_lib_dir, Ncpus = n_cores)
}

# 2. GitHub package: dwnominate (wmay/dwnominate)
if (!requireNamespace("dwnominate", quietly = TRUE)) {
  cat("Installing dwnominate from GitHub (wmay/dwnominate)...\n")
  remotes::install_github("wmay/dwnominate", lib = r_lib_dir,
                          dependencies = TRUE, upgrade = "never")
}

# 3. CmdStan under $SCRATCH/.cmdstan (never $HOME due to 10GB quota)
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

# 4. Install idealstan >= 1.1 (includes discrim_corr = TRUE Gaussian copula)
need_idealstan <- !requireNamespace("idealstan", quietly = TRUE) ||
  packageVersion("idealstan") < "1.1"
if (need_idealstan) {
  cat("Installing idealstan >= 1.1 from GitHub (saudiwin/idealstan)...\n")
  remotes::install_github("saudiwin/idealstan", lib = r_lib_dir,
                          dependencies = TRUE, upgrade = "never")
}

library(idealstan)
cat("Installed idealstan version:", as.character(packageVersion("idealstan")), "\n")
stopifnot(packageVersion("idealstan") >= "1.1")

# 5. Pre-compile BOTH irt_standard_map.stan (estimation) AND sim_gp.stan (GP DGP)
#    so concurrent SLURM array tasks never race on C++ compilation.
for (stan_name in c("irt_standard_map.stan", "sim_gp.stan")) {
  sf <- system.file("stan_files", stan_name, package = "idealstan")
  if (nzchar(sf) && file.exists(sf)) {
    cat("Pre-compiling Stan model:", sf, "\n")
    mod <- cmdstan_model(
      sf,
      cpp_options = list(stan_threads = TRUE),
      stanc_options = list("O1"),
      force_recompile = TRUE
    )
    cat("  Compiled executable:", mod$exe_file(), "\n")
  }
}

cat("\n=== Package verification ===\n")
check_pkgs <- c("idealstan", "MCMCpack", "emIRT", "dwnominate", "wnominate",
                "pscl", "mice", "cmdstanr", "posterior", "pcaPP", "tidyverse")
vers <- vapply(check_pkgs, function(p) as.character(packageVersion(p)), character(1))
print(vers)
cat("\n=== FASTER simulation environment setup complete! ===\n")
