# Reviewer equivalence simulation -----------------------------------------
#
# Reviewer claim: the idealstan missing-data ("inflated"/hurdle) model is the
# same DGP as
#   (1) Goplerud's (2019, Political Analysis) stick-breaking multinomial IRT
#       ("mIRT") with abstention as a category, and
#   (2) a standard binary IRT fit to "doubled" data: an N x J matrix of
#       voted (1) / did-not-vote (0) indicators appended to the N x J matrix of
#       observed yea/nay votes.
#
# Parameterizations (static, one dimension, logit link):
#
#   idealstan    Pr(abstain)       = logit^-1(x_i * nu_j    - omega_j)
#                Pr(yea | present) = logit^-1(x_i * gamma_j - beta_j)
#
#   Goplerud SB  categories ordered (1 = abstain, 2 = yea, 3 = nay)
#                sigma_1ij = logit^-1(kappa_1j + b_1j x_i) = Pr(abstain)
#                sigma_2ij = logit^-1(kappa_2j + b_2j x_i) = Pr(yea | not abstain)
#                => b_1j = nu_j, kappa_1j = -omega_j, b_2j = gamma_j, kappa_2j = -beta_j
#
#   Doubled      turnout_j: Pr(voted) = logit^-1(a_j x_i - d_j), a_j = -nu_j, d_j = -omega_j
#                vote_j:    Pr(yea)   = logit^-1(gamma_j x_i - beta_j), rows with voted = 1
#
# The script tests the claim three ways:
#   Part A  Exact log-likelihood comparison at fixed parameters (the true values
#           and Goplerud's own EM estimates, checked against his reported log.lik).
#   Part B  Monte Carlo check that the three generative processes give the same
#           distribution over (nay, yea, abstain) for the same parameters.
#   Part C  Cross-fit simulation: data from each DGP is fit with each estimator
#           and ideal-point recovery / between-estimator agreement are compared.
#           Estimators:
#             idealstan_hurdle        idealstan model_type = 2
#             idealstan_doubled       idealstan model_type = 1 on doubled data
#                                     (priors matched to the hurdle model, so the
#                                     posterior is the same distribution)
#             emirt_doubled           emIRT::binIRT (probit EM) on doubled data
#             mirt_sb_abstain_first   Goplerud mIRT, order (abstain, yea, nay)
#             mirt_sb_abstain_middle  Goplerud mIRT, order (yea, abstain, nay);
#                                     NOT likelihood-equivalent (contrast)
#             idealstan_observed      idealstan model_type = 1, observed votes only (MAR)
#             emirt_observed          emIRT::binIRT, observed votes only (MAR)
#           Identification: the idealstan fits pin the vote discriminations of
#           the items with the highest and lowest true gamma at their true
#           values (const_type = "items"), so their orientation and scale come
#           from the pins and they are scored without sign alignment. The EM
#           fits are identified by their priors up to sign and are aligned on
#           the persons with the highest and lowest true ideal points.
#           A fit with a negative correlation with the truth (a reflected local
#           mode) is re-run with a new seed, up to max_tries; attempts are
#           reported.
#
# Goplerud's code is not on CRAN. It is downloaded from his replication archive
# (Harvard Dataverse, doi:10.7910/DVN/LD0ITE, file aux_mIRT_functions.R) into
# goplerud_mIRT/ on first run.
#
# Settings are read from environment variables (defaults in parentheses):
#   NSIMS (10), NPERSON (100), NITEM (100), METHOD ("mcmc"; or "pathfinder" /
#   "laplace"), NWORKERS (1), NMCDRAWS (250), SEED (20261102),
#   OUTFILE ("data/reviewer_equivalence_sims.rds")

# packages ----------------------------------------------------------------

# matrixStats, plyr and reshape2 are require()d by Goplerud's code. Attaching
# them before the tidyverse keeps dplyr verbs (and dplyr::count) unmasked.
suppressPackageStartupMessages({
  library(matrixStats)
  library(plyr)
  library(reshape2)
  library(tidyverse)
  library(idealstan)
  library(emIRT)
  library(future)
  library(future.apply)
})

# settings ----------------------------------------------------------------

env_or <- function(name, default) {
  val <- Sys.getenv(name)
  if (val == "") return(default)
  if (is.numeric(default)) as.numeric(val) else val
}

n_sims     <- env_or("NSIMS", 10)
n_persons  <- env_or("NPERSON", 100)
n_items    <- env_or("NITEM", 100)
fit_method <- env_or("METHOD", "mcmc")
n_workers  <- env_or("NWORKERS", 1)
n_mc_draws <- env_or("NMCDRAWS", 250)
this_seed  <- env_or("SEED", 20261102)
out_file   <- env_or("OUTFILE", "data/reviewer_equivalence_sims.rds")

# DGP settings shared by all three DGPs. The idealstan priors below use the
# same discrimination bounds. idealstan declares both discrimination vectors
# on (-0.999, 0.999) whatever discrim_*_upb/lb are set to (those only set the
# support of the GenBeta prior), so the true discriminations must lie inside
# (-1, 1) for the idealstan fits to be correctly specified and for the item
# pins to sit at the true values. These are the id_sim_gen/id_estimate
# defaults.
dgp_settings <- list(
  ideal_pts_sd      = 1,
  diff_sd           = 1,
  absence_diff_mean = 1,  # roughly 30% abstention
  discrim_bound     = 1   # GenBeta(2, 2) on (-1, 1), vote and abstention stages
)

# Identification pins the vote discriminations of the items with the highest
# and lowest true gamma at their true values with tight GenBeta priors, as in
# sim_compare_irt_dyn.R. pin_phi is the GenBeta concentration: 750 gives a
# prior SD of about 0.02 around the pinned value.
idealstan_settings <- list(
  nchains     = 2,
  niters      = 500,
  warmup      = 500,
  ncores      = 2,
  person_sd   = 1,
  diff_sd     = 3,  # used for both diff_reg_sd and diff_miss_sd
  pin_phi     = 750
)

max_tries <- 3  # refits allowed when a fit lands in a reflected local mode

outcome_labels <- c("nay", "yea", "abstain")  # common integer coding 1, 2, 3

# Goplerud's mIRT code ----------------------------------------------------

goplerud_dir  <- "goplerud_mIRT"
goplerud_file <- file.path(goplerud_dir, "aux_mIRT_functions.R")

if (!file.exists(goplerud_file)) {
  dir.create(goplerud_dir, showWarnings = FALSE)
  download.file("https://dataverse.harvard.edu/api/access/datafile/3137664",
                goplerud_file, mode = "wb")
}

# The 2018 code uses dplyr verbs that are now defunct (group_by_(), funs()).
# They are replaced with current equivalents when the code is loaded; the
# downloaded file itself is left unchanged.
load_goplerud <- function() {
  code <- paste(readLines(goplerud_file, warn = FALSE), collapse = "\n")
  patches <- c(
    "summarise_all(funs(sum(. * prelim)))" =
      "summarise(across(all_of(paired.var), ~ sum(.x * prelim)))",
    "summarise_all(funs(sum(.)))" = "summarise(across(everything(), sum))",
    "group_by_(core.stem)" = "group_by(across(all_of(core.stem)))"
  )
  for (p in names(patches)) code <- gsub(p, patches[[p]], code, fixed = TRUE)
  stopifnot(!any(str_detect(code, fixed(c("group_by_(", "funs(")))))
  env <- new.env(parent = globalenv())
  eval(parse(text = code), envir = env)
  env
}

# true parameters ---------------------------------------------------------

draw_truth <- function(n_persons, n_items, s = dgp_settings) {
  sim <- id_sim_gen(num_person = n_persons, num_items = n_items,
                    model_type = "binary", inflate = TRUE,
                    ideal_pts_sd = s$ideal_pts_sd, diff_sd = s$diff_sd,
                    absence_diff_mean = s$absence_diff_mean,
                    discrim_reg_upb = s$discrim_bound,
                    discrim_reg_lb = -s$discrim_bound,
                    discrim_miss_upb = s$discrim_bound,
                    discrim_miss_lb = -s$discrim_bound)
  sd <- sim@simul_data
  theta <- list(x     = as.numeric(sd$true_person[, 1]),
                gamma = as.numeric(sd$true_reg_discrim),
                beta  = as.numeric(sd$reg_diff),
                nu    = as.numeric(sd$true_abs_discrim),
                omega = as.numeric(sd$absence_diff))
  list(sim = sim, theta = theta)
}

cell_grid <- function(theta) {
  expand_grid(item_id = seq_along(theta$gamma), person_id = seq_along(theta$x))
}

linear_predictors <- function(theta, person_id, item_id) {
  list(miss = theta$x[person_id] * theta$nu[item_id] - theta$omega[item_id],
       vote = theta$x[person_id] * theta$gamma[item_id] - theta$beta[item_id])
}

cell_probs <- function(theta) {
  grid <- cell_grid(theta)
  lp <- linear_predictors(theta, grid$person_id, grid$item_id)
  p_abs <- plogis(lp$miss)
  p_yea <- plogis(lp$vote)
  cbind(nay = (1 - p_abs) * (1 - p_yea), yea = (1 - p_abs) * p_yea, abstain = p_abs)
}

codes_to_long <- function(codes, grid) {
  grid %>% mutate(y3 = outcome_labels[codes])
}

# the three DGPs ----------------------------------------------------------
# Each generator returns an n_draws x (n_items * n_persons) integer matrix in
# cell_grid() order, coded 1 = nay, 2 = yea, 3 = abstain.

# (A) idealstan: the package's own outcome generator for the binary inflated
# model (the type = "predict" branch of the function id_sim_gen() calls).
gen_idealstan <- function(theta, n_draws = 1) {
  grid <- cell_grid(theta)
  lp <- linear_predictors(theta, grid$person_id, grid$item_id)
  N <- nrow(grid)
  pr_abs  <- matrix(plogis(lp$miss), nrow = n_draws, ncol = N, byrow = TRUE)
  pr_vote <- matrix(plogis(lp$vote), nrow = n_draws, ncol = N, byrow = TRUE)
  out <- idealstan:::.binary(pr_absence = pr_abs, pr_vote = pr_vote, N = N,
                             inflate = TRUE, latent_space = FALSE,
                             type = "predict")
  matrix(as.integer(out), nrow = n_draws)
}

# The Part C draw for DGP A is id_sim_gen()'s own dataset.
dgp_idealstan_from_sim <- function(sim) {
  sim@score_matrix %>%
    transmute(person_id = as.integer(as.character(person_id)),
              item_id = as.integer(as.character(item_id)),
              y3 = unname(c("1" = "nay", "2" = "yea", "Missing" = "abstain")[
                as.character(outcome_disc)])) %>%
    arrange(item_id, person_id)
}

# (B) Goplerud stick-breaking, Eqs. 3-5, following the simulation loop in his
# mIRT_misc_models.R:
#   psi.ij <- exp(psi.ij)/(1+exp(psi.ij))
#   true.probs <- psi.ij * c(1, cumprod(1-psi.ij)[-length(psi.ij)])
#   true.probs <- c(true.probs, 1-sum(true.probs))
# He draws each cell with rmultinom(1, 1, true.probs). An inverse-CDF draw gives
# the same categorical distribution and is vectorized.
theta_to_sb <- function(theta) {
  list(x = theta$x,
       kappa = cbind(-theta$omega, -theta$beta),
       b = cbind(theta$nu, theta$gamma))
}

sb_to_theta <- function(sb) {
  list(x = sb$x, nu = sb$b[, 1], omega = -sb$kappa[, 1],
       gamma = sb$b[, 2], beta = -sb$kappa[, 2])
}

gen_goplerud_sb <- function(theta, n_draws = 1) {
  grid <- cell_grid(theta)
  sb <- theta_to_sb(theta)
  N <- nrow(grid)
  psi <- cbind(sb$kappa[grid$item_id, 1] + sb$b[grid$item_id, 1] * sb$x[grid$person_id],
               sb$kappa[grid$item_id, 2] + sb$b[grid$item_id, 2] * sb$x[grid$person_id])
  sigma <- plogis(psi)
  probs <- cbind(sigma[, 1], (1 - sigma[, 1]) * sigma[, 2])
  probs <- cbind(probs, 1 - rowSums(probs))  # abstain, yea, nay
  sb_cat <- t(replicate(n_draws, {
    u <- runif(N)
    1L + (u > probs[, 1]) + (u > probs[, 1] + probs[, 2])
  }))
  # SB order (1 abstain, 2 yea, 3 nay) -> common coding (1 nay, 2 yea, 3 abstain)
  matrix(c(3L, 2L, 1L)[sb_cat], nrow = n_draws)
}

# (C) Reviewer's doubled data: two independent binary 2PL draws per cell, with
# the vote observed only when the turnout draw is 1.
gen_doubled <- function(theta, n_draws = 1) {
  grid <- cell_grid(theta)
  N <- nrow(grid)
  p_turnout <- plogis(-theta$nu[grid$item_id] * theta$x[grid$person_id] +
                        theta$omega[grid$item_id])
  p_yea <- plogis(theta$gamma[grid$item_id] * theta$x[grid$person_id] -
                    theta$beta[grid$item_id])
  t(replicate(n_draws, {
    voted <- rbinom(N, 1, p_turnout)
    yea <- rbinom(N, 1, p_yea)
    ifelse(voted == 0, 3L, ifelse(yea == 1, 2L, 1L))
  }))
}

# likelihoods -------------------------------------------------------------

log_bern <- function(y, eta) {
  ifelse(y == 1, plogis(eta, log.p = TRUE),
         plogis(eta, lower.tail = FALSE, log.p = TRUE))
}

# idealstan eq-inflate2
ll_idealstan <- function(theta, d) {
  lp <- linear_predictors(theta, d$person_id, d$item_id)
  absent <- d$y3 == "abstain"
  sum(ifelse(absent,
             plogis(lp$miss, log.p = TRUE),
             plogis(lp$miss, lower.tail = FALSE, log.p = TRUE) +
               log_bern(as.integer(d$y3 == "yea"), lp$vote)))
}

# Goplerud Eq. 6: stick-break n contributes for n <= min(y, K - 1)
ll_stick_breaking <- function(sb, d, order = c("abstain", "yea", "nay")) {
  y <- match(d$y3, order)
  psi1 <- sb$kappa[d$item_id, 1] + sb$b[d$item_id, 1] * sb$x[d$person_id]
  psi2 <- sb$kappa[d$item_id, 2] + sb$b[d$item_id, 2] * sb$x[d$person_id]
  ll1 <- log_bern(as.integer(y == 1), psi1)
  ll2 <- ifelse(y >= 2, log_bern(as.integer(y == 2), psi2), 0)
  sum(ll1 + ll2)
}

make_doubled <- function(d) {
  bind_rows(
    d %>% transmute(person_id, item_id = paste0("turnout_", item_id),
                    outcome = as.integer(y3 != "abstain")),
    d %>% filter(y3 != "abstain") %>%
      transmute(person_id, item_id = paste0("vote_", item_id),
                outcome = as.integer(y3 == "yea"))
  )
}

theta_to_doubled <- function(theta) {
  J <- length(theta$gamma)
  nms <- c(paste0("turnout_", 1:J), paste0("vote_", 1:J))
  list(x = theta$x,
       a = setNames(c(-theta$nu, theta$gamma), nms),
       d = setNames(c(-theta$omega, theta$beta), nms))
}

ll_binary_2pl <- function(pars, dbl) {
  eta <- pars$a[dbl$item_id] * pars$x[dbl$person_id] - pars$d[dbl$item_id]
  sum(log_bern(dbl$outcome, eta))
}

# estimators --------------------------------------------------------------

# GenBeta(alpha, beta) shapes on (lb, ub) with mean y and concentration phi
genbeta_shapes <- function(y, phi, lb = -dgp_settings$discrim_bound,
                           ub = dgp_settings$discrim_bound) {
  x <- (y - lb) / (ub - lb)
  c(alpha = phi * x, beta = phi * (1 - x))
}

fit_idealstan <- function(df, model_type, pins, seed, item_prefix = "") {
  # df: person_id, item_id, outcome (0/1; NA = abstain when model_type = 2)
  # pins: list(high, low, gamma_high, gamma_low); item_prefix names the vote
  # items in doubled data ("vote_")
  idd <- id_make(score_data = df %>% transmute(person_id, item_id,
                                               outcome_disc = outcome))
  b <- dgp_settings$discrim_bound
  s <- idealstan_settings
  hi <- genbeta_shapes(pins$gamma_high, s$pin_phi)
  lo <- genbeta_shapes(pins$gamma_low, s$pin_phi)
  secs <- system.time(
    fit <- id_estimate(idd, model_type = model_type, use_method = fit_method,
                       nchains = s$nchains, niters = s$niters,
                       warmup = s$warmup, ncores = s$ncores,
                       restrict_ind_high = paste0(item_prefix, pins$high),
                       restrict_ind_low = paste0(item_prefix, pins$low),
                       # idealstan's item pins: the high item's vote
                       # discrimination ~ GenBeta(restrict_N_high,
                       # restrict_sd_high) and the low item's ~
                       # GenBeta(restrict_sd_low, restrict_N_low)
                       restrict_N_high = hi[["alpha"]],
                       restrict_sd_high = hi[["beta"]],
                       restrict_sd_low = lo[["alpha"]],
                       restrict_N_low = lo[["beta"]],
                       fixtype = "prefix", const_type = "items",
                       person_sd = s$person_sd,
                       discrim_reg_upb = b, discrim_reg_lb = -b,
                       discrim_miss_upb = b, discrim_miss_lb = -b,
                       diff_reg_sd = s$diff_sd, diff_miss_sd = s$diff_sd,
                       seed = seed)
  )["elapsed"]
  ip <- summary(fit, pars = "ideal_pts") %>%
    mutate(person_id = as.integer(as.character(Person))) %>%
    arrange(person_id)
  items <- summary(fit, pars = "items")
  list(x = ip$`Posterior Median`, items = items, seconds = secs)
}

nu_from_idealstan_hurdle <- function(items, J) {
  out <- items %>%
    filter(`Item Type` == "Inflated Discrimination") %>%
    mutate(item_id = as.integer(as.character(`Item Name`)))
  out$`Posterior Median`[match(1:J, out$item_id)]
}

nu_from_idealstan_doubled <- function(items, J) {
  out <- items %>%
    filter(`Item Type` == "Non-Inflated Discrimination",
           str_detect(`Item Name`, "^turnout_")) %>%
    mutate(item_id = as.integer(str_remove(`Item Name`, "^turnout_")))
  -out$`Posterior Median`[match(1:J, out$item_id)]  # a_j = -nu_j
}

fit_emirt <- function(df) {
  # df: person_id, item_id, outcome (0/1, NA = missing); emIRT codes 1/-1/0
  wide <- df %>%
    mutate(v = case_when(is.na(outcome) ~ 0, outcome == 1 ~ 1, TRUE ~ -1)) %>%
    select(person_id, item_id, v) %>%
    pivot_wider(names_from = item_id, values_from = v, values_fill = 0) %>%
    arrange(person_id)
  votes <- as.matrix(wide[, -1])
  N <- nrow(votes)
  J <- ncol(votes)
  secs <- system.time(
    invisible(capture.output(
      fit <- binIRT(.rc = list(votes = votes),
                    .starts = getStarts(.N = N, .J = J, .D = 1),
                    .priors = makePriors(.N = N, .J = J, .D = 1), .D = 1,
                    .control = list(threads = 1, verbose = FALSE, thresh = 1e-6))
    ))
  )["elapsed"]
  # binIRT: Pr(y = 1) = Phi(alpha_j + beta_j x_i); means$beta columns (alpha, beta)
  list(x = as.numeric(fit$means$x[, 1]),
       beta = setNames(as.numeric(fit$means$beta[, 2]), colnames(votes)),
       seconds = secs)
}

nu_from_emirt_doubled <- function(beta, J) {
  -beta[paste0("turnout_", 1:J)]  # Pr(voted) slope has the opposite sign of nu
}

fit_goplerud <- function(d, order, gop_env) {
  votes <- data.frame(id = paste0("p", d$person_id),
                      rcid = paste0("Q", d$item_id),
                      vote = match(d$y3, order),
                      stringsAsFactors = FALSE)
  secs <- system.time(
    invisible(capture.output(
      fit <- gop_env$multinomial.mIRT(votes.only = votes, ideal.dim = 1,
                                      std.method = "no.std",
                                      plot.progress = FALSE, maxit = 200,
                                      thresh.complete = 1e-6,
                                      person.id = "id", rc.id = "rcid",
                                      vote.id = "vote")
    ))
  )["elapsed"]
  P <- max(d$person_id)
  J <- max(d$item_id)
  x <- fit$ideal.points$ideal_d1[match(paste0("p", 1:P), fit$ideal.points$mc)]
  bm <- left_join(fit$bill.matrix, fit$cutpoints, by = c("bill", "n.level"))
  item <- as.integer(str_remove(bm$bill, "^Q"))
  kappa <- b <- matrix(NA_real_, J, 2)
  kappa[cbind(item, bm$n.level)] <- bm$cutpoint
  b[cbind(item, bm$n.level)] <- bm$bill_d1
  # A stick-break whose category never occurs for an item is not modeled by
  # Goplerud's code. That is equivalent to Pr = 0 (kappa = -Inf) for the first
  # break, and Pr(second category | remaining) = 1 or 0 for the second.
  no_first <- is.na(kappa[, 1])
  kappa[no_first, 1] <- -Inf
  b[no_first, 1] <- 0
  no_second <- is.na(kappa[, 2])
  has_second <- tapply(d$y3 == order[2], d$item_id, any)[as.character(1:J)]
  kappa[no_second, 2] <- ifelse(has_second[no_second], Inf, -Inf)
  b[no_second, 2] <- 0
  list(fit = fit, sb = list(x = x, kappa = kappa, b = b), seconds = secs)
}

# scoring -----------------------------------------------------------------

# align = FALSE for fits whose orientation is set by pinned items, so that a
# reflected local mode shows up as a negative correlation
score_estimates <- function(x, nu_hat, theta, ref, align = TRUE) {
  sgn <- if (align && x[ref$high] < x[ref$low]) -1 else 1
  x <- sgn * x
  tibble(
    cor_true = cor(x, theta$x),
    rmse_affine = sqrt(mean(residuals(lm(theta$x ~ x))^2)),
    cor_miss_discrim = if (is.null(nu_hat)) NA_real_ else
      cor(sgn * nu_hat, theta$nu, use = "complete.obs"),
    sign_flipped = sgn < 0
  )
}

# Part A: exact likelihood comparison --------------------------------------

set.seed(this_seed)
gop_env <- load_goplerud()

truth_a <- draw_truth(n_persons, n_items)
theta_a <- truth_a$theta
data_a  <- dgp_idealstan_from_sim(truth_a$sim)

loglik_at <- function(theta, d) {
  c(idealstan_hurdle = ll_idealstan(theta, d),
    goplerud_stick_breaking = ll_stick_breaking(theta_to_sb(theta), d),
    doubled_binary = ll_binary_2pl(theta_to_doubled(theta), make_doubled(d)))
}

ll_true <- loglik_at(theta_a, data_a)

gop_a <- fit_goplerud(data_a, c("abstain", "yea", "nay"), gop_env)
ll_em <- c(loglik_at(sb_to_theta(gop_a$sb), data_a),
           goplerud_reported_log_lik = gop_a$fit$log.lik)

part_a <- bind_rows(
  tibble(parameters = "true values", model = names(ll_true), log_lik = ll_true),
  tibble(parameters = "Goplerud mIRT EM estimates", model = names(ll_em),
         log_lik = ll_em)
) %>%
  group_by(parameters) %>%
  mutate(diff_from_idealstan = log_lik - log_lik[model == "idealstan_hurdle"]) %>%
  ungroup()

cat("\n==== Part A: log-likelihood of the same data under each model ====\n")
cat(sprintf("Abstention rate in the Part A data: %.1f%%\n",
            100 * mean(data_a$y3 == "abstain")))
print(part_a, n = Inf, width = Inf)

# Part B: are the three generative processes the same distribution? ---------

grid_a <- cell_grid(theta_a)
p_true <- cell_probs(theta_a)

draws_b <- list(idealstan_hurdle        = gen_idealstan(theta_a, n_mc_draws),
                goplerud_stick_breaking = gen_goplerud_sb(theta_a, n_mc_draws),
                doubled_binary          = gen_doubled(theta_a, n_mc_draws))

# per-cell calibration against the analytic probabilities
calib <- imap_dfr(draws_b, function(codes, dgp) {
  map_dfr(1:3, function(k) {
    freq <- colMeans(codes == k)
    p <- p_true[, k]
    keep <- p > 0.01 & p < 0.99
    z <- (freq[keep] - p[keep]) / sqrt(p[keep] * (1 - p[keep]) / n_mc_draws)
    tibble(dgp = dgp, outcome = outcome_labels[k],
           max_abs_error = max(abs(freq - p)),
           mean_z_sq = mean(z^2),            # ~1 if calibrated
           share_abs_z_gt_1.96 = mean(abs(z) > 1.96))  # ~0.05 if calibrated
  })
})

# item-level homogeneity across DGPs: 3 (DGP) x 3 (outcome) chi-square test of
# counts pooled over persons and draws (conservative, since pooled counts are
# under-dispersed relative to a multinomial)
homog_p <- map_dbl(seq_along(theta_a$gamma), function(j) {
  cols <- which(grid_a$item_id == j)
  tab <- t(sapply(draws_b, function(codes) tabulate(codes[, cols], nbins = 3)))
  tab <- tab[, colSums(tab) > 0, drop = FALSE]
  if (ncol(tab) < 2) return(NA_real_)
  suppressWarnings(chisq.test(tab)$p.value)
})

cat("\n==== Part B: cell frequencies vs. analytic probabilities ====\n")
cat(sprintf("%d draws from each DGP at the Part A parameters\n", n_mc_draws))
print(calib, n = Inf, width = Inf)
cat(sprintf(paste0("Item-level chi-square homogeneity across DGPs: ",
                   "%.1f%% of %d items with p < 0.05\n"),
            100 * mean(homog_p < 0.05, na.rm = TRUE), sum(!is.na(homog_p))))

# Part C: cross-fit simulation --------------------------------------------

# Goplerud's code and this script assume dplyr verbs mask plyr's. Parallel
# workers can attach packages in a different order, so dplyr is re-attached
# on top when needed.
put_dplyr_first <- function() {
  s <- search()
  pos_plyr  <- match("package:plyr", s, nomatch = Inf)
  pos_dplyr <- match("package:dplyr", s, nomatch = Inf)
  if (pos_plyr < pos_dplyr) {
    if (is.finite(pos_dplyr)) detach("package:dplyr", character.only = TRUE)
    suppressPackageStartupMessages(library(dplyr))
  }
}

run_one_sim <- function(sim_id) {
  put_dplyr_first()
  set.seed(this_seed + sim_id)
  gop_env <- load_goplerud()
  truth <- draw_truth(n_persons, n_items)
  theta <- truth$theta
  J <- length(theta$gamma)
  # persons used only to orient the EM fits, which are identified up to sign
  ref <- list(high = which.max(theta$x), low = which.min(theta$x))
  # items whose vote discriminations are pinned in the idealstan fits
  pins <- list(high = which.max(theta$gamma), low = which.min(theta$gamma))
  pins$gamma_high <- theta$gamma[pins$high]
  pins$gamma_low <- theta$gamma[pins$low]
  grid <- cell_grid(theta)

  datasets <- list(
    idealstan_hurdle        = dgp_idealstan_from_sim(truth$sim),
    goplerud_stick_breaking = codes_to_long(gen_goplerud_sb(theta)[1, ], grid),
    doubled_binary          = codes_to_long(gen_doubled(theta)[1, ], grid)
  )

  imap(datasets, function(d, dgp) {
    message(sprintf("sim %d, DGP %s", sim_id, dgp))
    seed <- this_seed + sim_id
    hurdle_df <- d %>%
      transmute(person_id, item_id,
                outcome = unname(c(yea = 1L, nay = 0L, abstain = NA_integer_)[y3]))
    doubled_df <- make_doubled(d)
    observed_df <- filter(hurdle_df, !is.na(outcome))

    # Each estimator is a function of the attempt number k, returning
    # list(x, nu, seconds, align). nu is the estimated abstention
    # discrimination on idealstan's scale (NULL where the model has no such
    # parameter); align is FALSE for the item-pinned idealstan fits.
    estimators <- list(
      idealstan_hurdle = function(k) {
        f <- fit_idealstan(hurdle_df, 2, pins, seed + 1000 * (k - 1))
        list(x = f$x, nu = nu_from_idealstan_hurdle(f$items, J),
             seconds = f$seconds, align = FALSE)
      },
      idealstan_doubled = function(k) {
        f <- fit_idealstan(doubled_df, 1, pins, seed + 1000 * (k - 1),
                           item_prefix = "vote_")
        list(x = f$x, nu = nu_from_idealstan_doubled(f$items, J),
             seconds = f$seconds, align = FALSE)
      },
      emirt_doubled = function(k) {
        f <- fit_emirt(doubled_df)
        list(x = f$x, nu = nu_from_emirt_doubled(f$beta, J), seconds = f$seconds)
      },
      mirt_sb_abstain_first = function(k) {
        f <- fit_goplerud(d, c("abstain", "yea", "nay"), gop_env)
        list(x = f$sb$x, nu = f$sb$b[, 1], seconds = f$seconds)
      },
      mirt_sb_abstain_middle = function(k) {
        f <- fit_goplerud(d, c("yea", "abstain", "nay"), gop_env)
        list(x = f$sb$x, nu = NULL, seconds = f$seconds)
      },
      idealstan_observed = function(k) {
        f <- fit_idealstan(observed_df, 1, pins, seed + 1000 * (k - 1))
        list(x = f$x, nu = NULL, seconds = f$seconds, align = FALSE)
      },
      emirt_observed = function(k) {
        f <- fit_emirt(hurdle_df)
        list(x = f$x, nu = NULL, seconds = f$seconds)
      }
    )

    # A fit can land in a reflected local mode (negative correlation with the
    # truth; for the idealstan fits, persons flipped relative to the pinned
    # items). Such fits are re-run with a new seed / new random starts, up to
    # max_tries, and the number of attempts is recorded for every estimator.
    fits <- imap(estimators, function(fit_fun, est) {
      for (k in seq_len(max_tries)) {
        f <- fit_fun(k)
        f$score <- score_estimates(f$x, f$nu, theta, ref,
                                   align = !isFALSE(f$align))
        if (isTRUE(f$score$cor_true > 0)) break
        message(sprintf("  %s: local mode on attempt %d", est, k))
      }
      f$tries <- k
      f
    })

    recovery <- imap_dfr(fits, function(f, est) {
      f$score %>%
        mutate(estimator = est, seconds = as.numeric(f$seconds), tries = f$tries)
    })

    # sign-aligned estimates for agreement
    x_mat <- sapply(fits, function(f) {
      if (f$x[ref$high] < f$x[ref$low]) -f$x else f$x
    })
    agreement <- as_tibble(cor(x_mat), rownames = "estimator_1") %>%
      pivot_longer(-estimator_1, names_to = "estimator_2",
                   values_to = "cor")

    # idealstan_hurdle and idealstan_doubled share pins, priors and scale, so
    # their posterior medians are directly comparable
    same_posterior_mad <- mean(abs(fits$idealstan_hurdle$x - fits$idealstan_doubled$x))

    list(
      recovery = recovery %>%
        mutate(sim = sim_id, dgp = dgp,
               abstention_rate = mean(d$y3 == "abstain"),
               idealstan_hurdle_vs_doubled_mad = same_posterior_mad),
      agreement = mutate(agreement, sim = sim_id, dgp = dgp),
      estimates = as_tibble(x_mat) %>%
        mutate(person_id = seq_along(theta$x), true_x = theta$x,
               sim = sim_id, dgp = dgp)
    )
  })
}

if (n_workers > 1) {
  plan(multisession, workers = n_workers)
  sim_out <- future_lapply(seq_len(n_sims), run_one_sim, future.seed = TRUE,
                           future.packages = c("matrixStats", "plyr", "reshape2",
                                               "tidyverse", "idealstan", "emIRT"))
  plan(sequential)
} else {
  sim_out <- lapply(seq_len(n_sims), run_one_sim)
}

sim_out <- flatten(sim_out)
recovery  <- map_dfr(sim_out, "recovery")
agreement <- map_dfr(sim_out, "agreement")
estimates <- map_dfr(sim_out, "estimates")

estimator_order <- c("idealstan_hurdle", "idealstan_doubled", "emirt_doubled",
                     "mirt_sb_abstain_first", "mirt_sb_abstain_middle",
                     "idealstan_observed", "emirt_observed")
dgp_order <- c("idealstan_hurdle", "goplerud_stick_breaking", "doubled_binary")

recovery_summary <- recovery %>%
  mutate(estimator = factor(estimator, estimator_order),
         dgp = factor(dgp, dgp_order)) %>%
  group_by(dgp, estimator) %>%
  summarise(n_sims = n(),
            share_refit = mean(tries > 1),
            still_local_mode = sum(cor_true < 0),
            cor_true = mean(cor_true),
            rmse_affine = mean(rmse_affine),
            cor_miss_discrim = mean(cor_miss_discrim),
            seconds = mean(seconds),
            .groups = "drop")

agreement_summary <- agreement %>%
  filter(estimator_1 == "idealstan_hurdle", estimator_2 != "idealstan_hurdle") %>%
  mutate(estimator = factor(estimator_2, estimator_order),
         dgp = factor(dgp, dgp_order)) %>%
  group_by(dgp, estimator) %>%
  summarise(mean_cor_with_idealstan_hurdle = mean(cor),
            min_cor_with_idealstan_hurdle = min(cor),
            .groups = "drop")

cat("\n==== Part C: ideal point recovery (means over simulations) ====\n")
cat(sprintf("%d sims, %d persons, %d items, idealstan method = %s\n",
            n_sims, n_persons, n_items, fit_method))
cat(sprintf("Mean abstention rate: %.1f%%\n",
            100 * mean(distinct(recovery, sim, dgp, abstention_rate)$abstention_rate)))
print(recovery_summary, n = Inf, width = Inf)

cat("\n==== Part C: correlation with idealstan_hurdle ideal points ====\n")
print(agreement_summary, n = Inf, width = Inf)

cat("\nMean absolute difference, idealstan_hurdle vs. idealstan_doubled posterior medians:\n")
print(recovery %>% distinct(sim, dgp, idealstan_hurdle_vs_doubled_mad) %>%
        group_by(dgp) %>%
        summarise(mad = mean(idealstan_hurdle_vs_doubled_mad)))

# save ----------------------------------------------------------------------

dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
saveRDS(list(settings = list(n_sims = n_sims, n_persons = n_persons,
                             n_items = n_items, fit_method = fit_method,
                             n_mc_draws = n_mc_draws,
                             seed = this_seed, dgp = dgp_settings,
                             idealstan = idealstan_settings),
             part_a = part_a, part_b = list(calibration = calib,
                                            homogeneity_p = homog_p),
             recovery = recovery, recovery_summary = recovery_summary,
             agreement = agreement, agreement_summary = agreement_summary,
             estimates = estimates),
        out_file)

# plots ---------------------------------------------------------------------

dir.create("plots", showWarnings = FALSE)

recovery %>%
  mutate(estimator = factor(estimator, rev(estimator_order)),
         dgp = factor(dgp, dgp_order,
                      labels = c("DGP: idealstan hurdle",
                                 "DGP: Goplerud stick-breaking",
                                 "DGP: doubled binary"))) %>%
  ggplot(aes(x = cor_true, y = estimator)) +
  geom_point(alpha = 0.35, size = 1.5, colour = "grey40") +
  stat_summary(fun = mean, geom = "point", size = 2.5, colour = "black") +
  facet_wrap(~dgp, ncol = 1) +
  labs(x = "Correlation of estimated with true ideal points", y = NULL,
       caption = str_wrap(paste0("Grey points are individual simulations; ",
                                 "black points are means. ",
                                 n_persons, " persons, ", n_items, " items."),
                          80)) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

ggsave("plots/reviewer_equivalence_recovery.png", width = 6, height = 7, dpi = 300)

estimates %>%
  filter(sim == 1) %>%
  group_by(dgp) %>%
  mutate(across(all_of(estimator_order), ~ as.numeric(scale(.x)))) %>%
  ungroup() %>%
  pivot_longer(all_of(setdiff(estimator_order, "idealstan_hurdle")),
               names_to = "estimator", values_to = "estimate") %>%
  mutate(estimator = factor(estimator, estimator_order),
         dgp = factor(dgp, dgp_order)) %>%
  ggplot(aes(x = idealstan_hurdle, y = estimate)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey70", linewidth = 0.4) +
  geom_point(size = 0.9, alpha = 0.6) +
  facet_grid(dgp ~ estimator) +
  labs(x = "idealstan hurdle ideal points (standardized)",
       y = "Alternative estimator (standardized)") +
  theme_minimal(base_size = 8) +
  theme(panel.grid.minor = element_blank())

ggsave("plots/reviewer_equivalence_scatter.png", width = 10, height = 5.5, dpi = 300)
