# Reviewer equivalence simulation: hurdle + three observed categories --------
#
# Extension of sim_reviewer_equivalence.R. A legislator first crosses a
# missingness hurdle; if present, one of three categories is observed:
# no, abstain or yes. Both stages depend on the same ideal point x_i and are
# conditionally independent given it.
#
#   Hurdle (all DGPs)  Pr(missing) = logit^-1(x_i * nu_j - omega_j)
#
#   Observed stage, three DGPs (given present):
#     grm       idealstan's graded response model (id_sim_gen's .ordinal_grm),
#               ordered no < abstain < yes:
#                 eta = gamma_j x_i - beta_j, cutpoints c_j1 < c_j2,
#                 Pr(no) = 1 - logit^-1(eta - c_j1)
#                 Pr(abstain) = logit^-1(eta - c_j1) - logit^-1(eta - c_j2)
#                 Pr(yes) = logit^-1(eta - c_j2)
#               cutpoints drawn as in id_sim_gen: qlogis(sort(runif(2)))
#     sb        stick-breaking (sequential logit), abstain first:
#                 Pr(abstain) = logit^-1(a_j x_i - d_j)
#                 Pr(yes | not abstain) = logit^-1(gamma_j x_i - beta_j)
#     softmax   multinomial logit, no = baseline:
#                 log Pr(abstain)/Pr(no) = a_j x_i - d_j
#                 log Pr(yes)/Pr(no)     = gamma_j x_i - beta_j
#
#   x, nu, omega, gamma and beta are shared across the DGPs (drawn with
#   id_sim_gen); a_j is shared by sb and softmax; the abstain intercepts d_j
#   are calibrated per DGP so that about 30% of present legislators abstain,
#   matching the GRM.
#
# What is exact:
#   - grm DGP:     idealstan inflated GRM (model_type 6).
#   - sb DGP:      Goplerud mIRT with order (missing, abstain, yes, no), and any
#                  binary IRT fit to "tripled" data (present_j for all cells,
#                  abstain_j for present cells, yes_j for voting cells).
#   - softmax DGP: none of the estimators.
#
# Part A  Exact log-likelihood identity: 4-category stick-breaking (Goplerud
#         Eq. 6) = binary 2PL on tripled data, at the true sb parameters and at
#         Goplerud's EM estimates (checked against his reported log.lik).
# Part C  Cross-fit: each replication draws one dataset from each DGP and fits:
#           idealstan_grm_hurdle    idealstan model_type 6 (no < abstain < yes)
#           idealstan_tripled       idealstan model_type 1 on tripled data
#           emirt_tripled           emIRT::binIRT (probit EM) on tripled data
#           mirt_sb                 Goplerud mIRT, order (missing, abstain, yes, no)
#           mirt_sb_ordinal         Goplerud mIRT, order (missing, no, abstain, yes)
#           idealstan_binary_hurdle idealstan model_type 2 with abstentions
#                                   merged into the missing category
#
# Identification: idealstan fits pin the yes-vs-no discrimination of the items
# with the highest and lowest true gamma at their true values (const_type =
# "items"; GenBeta priors as in sim_compare_irt_dyn.R) and are scored without
# sign alignment. EM fits are aligned on the persons with the highest and
# lowest true ideal points. Fits with a negative correlation with the truth
# (reflected local modes) are re-run with a new seed, up to max_tries.
#
# True discriminations are drawn on (-1, 1): idealstan declares its
# discrimination parameters on (-0.999, 0.999).
#
# Settings are read from environment variables (defaults in parentheses):
#   NSIMS (10), NPERSON (100), NITEM (100), METHOD ("mcmc"), NWORKERS (1),
#   SEED (20261103), OUTFILE ("data/reviewer_multinomial_sims.rds")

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
this_seed  <- env_or("SEED", 20261103)
out_file   <- env_or("OUTFILE", "data/reviewer_multinomial_sims.rds")

dgp_settings <- list(
  ideal_pts_sd      = 1,
  diff_sd           = 1,
  absence_diff_mean = 1,     # roughly 30% missing
  discrim_bound     = 1,     # GenBeta(2, 2) on (-1, 1) for every discrimination
  # abstain-stage intercept means, calibrated so that ~30% of present
  # legislators abstain (the GRM share with id_sim_gen's cutpoints)
  abstain_diff_mean_sb      = 1.05,
  abstain_diff_mean_softmax = 0.28
)

idealstan_settings <- list(
  nchains   = 2,
  niters    = 500,
  warmup    = 500,
  ncores    = 2,
  person_sd = 1,
  diff_sd   = 3,    # used for both diff_reg_sd and diff_miss_sd
  pin_phi   = 750   # GenBeta concentration of the item pins (prior SD ~0.02)
)

max_tries <- 3

outcome_labels <- c("no", "abstain", "yes", "missing")  # common coding 1-4
dgp_order <- c("grm", "sb", "softmax")
order_sb <- c("missing", "abstain", "yes", "no")
order_sb_ordinal <- c("missing", "no", "abstain", "yes")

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

genbeta_draw <- function(n, b = dgp_settings$discrim_bound) {
  idealstan:::.genbeta_sample(n = n, alpha = 2, beta = 2, lb = -b,
                              lb_offset = 2 * b)
}

draw_truth <- function(n_persons, n_items, s = dgp_settings) {
  # id_sim_gen supplies x, the hurdle parameters and the yes-vs-no parameters;
  # the binary inflated model draws them from the same priors as the ordinal
  # one, and its simulated outcomes are not used
  sim <- id_sim_gen(num_person = n_persons, num_items = n_items,
                    model_type = "binary", inflate = TRUE,
                    ideal_pts_sd = s$ideal_pts_sd, diff_sd = s$diff_sd,
                    absence_diff_mean = s$absence_diff_mean,
                    discrim_reg_upb = s$discrim_bound,
                    discrim_reg_lb = -s$discrim_bound,
                    discrim_miss_upb = s$discrim_bound,
                    discrim_miss_lb = -s$discrim_bound)
  sd <- sim@simul_data
  # GRM cutpoints as in idealstan's .ordinal_grm: qlogis(sort(runif(K - 1)))
  cuts <- t(sapply(seq_len(n_items), function(j) qlogis(sort(runif(2)))))
  list(x          = as.numeric(sd$true_person[, 1]),
       nu         = as.numeric(sd$true_abs_discrim),
       omega      = as.numeric(sd$absence_diff),
       gamma      = as.numeric(sd$true_reg_discrim),
       beta       = as.numeric(sd$reg_diff),
       cut        = cuts,
       a_abs      = genbeta_draw(n_items),
       d_sb       = rnorm(n_items, s$abstain_diff_mean_sb, s$diff_sd),
       d_softmax  = rnorm(n_items, s$abstain_diff_mean_softmax, s$diff_sd))
}

cell_grid <- function(theta) {
  expand_grid(item_id = seq_along(theta$gamma), person_id = seq_along(theta$x))
}

# N x 4 matrix of cell probabilities (no, abstain, yes, missing)
cell_probs <- function(theta, dgp, grid = cell_grid(theta)) {
  x <- theta$x[grid$person_id]
  j <- grid$item_id
  p_miss <- plogis(x * theta$nu[j] - theta$omega[j])
  eta <- theta$gamma[j] * x - theta$beta[j]
  obs <- switch(dgp,
    grm = {
      hi1 <- plogis(eta - theta$cut[j, 1])
      hi2 <- plogis(eta - theta$cut[j, 2])
      cbind(1 - hi1, hi1 - hi2, hi2)
    },
    sb = {
      s_abs <- plogis(theta$a_abs[j] * x - theta$d_sb[j])
      s_yes <- plogis(eta)
      cbind((1 - s_abs) * (1 - s_yes), s_abs, (1 - s_abs) * s_yes)
    },
    softmax = {
      e_abs <- exp(theta$a_abs[j] * x - theta$d_softmax[j])
      e_yes <- exp(eta)
      cbind(1, e_abs, e_yes) / (1 + e_abs + e_yes)
    })
  out <- cbind((1 - p_miss) * obs, p_miss)
  colnames(out) <- outcome_labels
  out
}

# n_draws x N matrix of codes 1-4 by inverse-CDF draws from cell_probs()
gen_outcomes <- function(theta, dgp, n_draws = 1) {
  p <- cell_probs(theta, dgp)
  cp <- t(apply(p, 1, cumsum))
  N <- nrow(p)
  t(replicate(n_draws, {
    u <- runif(N)
    1L + (u > cp[, 1]) + (u > cp[, 2]) + (u > cp[, 3])
  }))
}

codes_to_long <- function(codes, grid) {
  grid %>% mutate(y4 = outcome_labels[codes])
}

# likelihoods -------------------------------------------------------------

log_bern <- function(y, eta) {
  ifelse(y == 1, plogis(eta, log.p = TRUE),
         plogis(eta, lower.tail = FALSE, log.p = TRUE))
}

# Goplerud Eq. 6 for K categories in the given order: stick-break n
# contributes for n <= min(y, K - 1)
ll_stick_breaking <- function(sb, d, order) {
  y <- match(d$y4, order)
  K <- length(order)
  total <- 0
  for (n in seq_len(K - 1)) {
    psi <- sb$kappa[d$item_id, n] + sb$b[d$item_id, n] * sb$x[d$person_id]
    reached <- y >= n
    total <- total + sum(log_bern(as.integer(y[reached] == n), psi[reached]))
  }
  total
}

# true sb parameters in Goplerud's form, order (missing, abstain, yes, no)
theta_to_sb <- function(theta) {
  list(x = theta$x,
       kappa = cbind(-theta$omega, -theta$d_sb, -theta$beta),
       b = cbind(theta$nu, theta$a_abs, theta$gamma))
}

make_tripled <- function(d) {
  bind_rows(
    d %>% transmute(person_id, item_id = paste0("present_", item_id),
                    outcome = as.integer(y4 != "missing")),
    d %>% filter(y4 != "missing") %>%
      transmute(person_id, item_id = paste0("abstain_", item_id),
                outcome = as.integer(y4 == "abstain")),
    d %>% filter(y4 %in% c("yes", "no")) %>%
      transmute(person_id, item_id = paste0("yes_", item_id),
                outcome = as.integer(y4 == "yes"))
  )
}

# stick-breaking (order missing, abstain, yes, no) -> 2PL items of the tripled
# data, Pr(1) = logit^-1(a x - d)
sb_to_tripled <- function(sb) {
  J <- nrow(sb$b)
  nms <- c(paste0("present_", 1:J), paste0("abstain_", 1:J), paste0("yes_", 1:J))
  list(x = sb$x,
       a = setNames(c(-sb$b[, 1], sb$b[, 2], sb$b[, 3]), nms),
       d = setNames(c(sb$kappa[, 1], -sb$kappa[, 2], -sb$kappa[, 3]), nms))
}

ll_binary_2pl <- function(pars, dbl) {
  eta <- pars$a[dbl$item_id] * pars$x[dbl$person_id] - pars$d[dbl$item_id]
  sum(log_bern(dbl$outcome, eta))
}

# estimators --------------------------------------------------------------

genbeta_shapes <- function(y, phi, lb = -dgp_settings$discrim_bound,
                           ub = dgp_settings$discrim_bound) {
  x <- (y - lb) / (ub - lb)
  c(alpha = phi * x, beta = phi * (1 - x))
}

fit_idealstan <- function(df, model_type, pins, seed, item_prefix = "",
                          n_cats = NULL) {
  # df: person_id, item_id, outcome (NA = missing, the inflated category for
  # model_type 2 and 6); pins: list(high, low, gamma_high, gamma_low);
  # item_prefix names the pinned items in tripled data ("yes_"); n_cats is
  # the number of observed ordered categories (ordinal models only)
  score <- df %>% transmute(person_id, item_id, outcome_disc = outcome)
  if (!is.null(n_cats)) score$ordered_id <- n_cats
  idd <- id_make(score_data = score)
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
                       # high item's discrimination ~ GenBeta(restrict_N_high,
                       # restrict_sd_high); low item's ~ GenBeta(restrict_sd_low,
                       # restrict_N_low)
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

# posterior medians of one item parameter type, in item order 1..J. The item
# label is in `Item Name` for binary models and `Parameter` for ordinal ones.
item_param <- function(items, type, J, prefix = "") {
  name_col <- if ("Item Name" %in% names(items)) "Item Name" else "Parameter"
  out <- items %>%
    filter(`Item Type` == type) %>%
    mutate(nm = as.character(.data[[name_col]]))
  out$`Posterior Median`[match(paste0(prefix, 1:J), out$nm)]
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

fit_goplerud <- function(d, order, gop_env) {
  K <- length(order)
  votes <- data.frame(id = paste0("p", d$person_id),
                      rcid = paste0("Q", d$item_id),
                      vote = match(d$y4, order),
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
  kappa <- b <- matrix(NA_real_, J, K - 1)
  kappa[cbind(item, bm$n.level)] <- bm$cutpoint
  b[cbind(item, bm$n.level)] <- bm$bill_d1
  # Goplerud's code estimates a stick-break only for categories that occur
  # and are not the item's last observed category. A break for a category
  # that never occurs has probability 0; a break for the last observed
  # category (all later categories absent) has probability 1.
  for (k in seq_len(K - 1)) {
    unest <- is.na(kappa[, k])
    occurs <- tapply(votes$vote == k, d$item_id, any)[as.character(1:J)]
    kappa[unest, k] <- ifelse(occurs[unest], Inf, -Inf)
    b[unest, k] <- 0
  }
  list(fit = fit, sb = list(x = x, kappa = kappa, b = b), seconds = secs)
}

# scoring -----------------------------------------------------------------

# align = FALSE for fits whose orientation is set by pinned items
score_estimates <- function(x, nu_hat, gamma_hat, theta, ref, align = TRUE) {
  sgn <- if (align && x[ref$high] < x[ref$low]) -1 else 1
  x <- sgn * x
  cor_or_na <- function(est, truth) {
    if (is.null(est)) NA_real_ else cor(sgn * est, truth, use = "complete.obs")
  }
  tibble(
    cor_true = cor(x, theta$x),
    rmse_affine = sqrt(mean(residuals(lm(theta$x ~ x))^2)),
    cor_miss_discrim = cor_or_na(nu_hat, theta$nu),
    cor_vote_discrim = cor_or_na(gamma_hat, theta$gamma),
    sign_flipped = sgn < 0
  )
}

# Part A: exact likelihood identity ----------------------------------------

set.seed(this_seed)
gop_env <- load_goplerud()

theta_a <- draw_truth(n_persons, n_items)
grid_a <- cell_grid(theta_a)
data_a <- codes_to_long(gen_outcomes(theta_a, "sb")[1, ], grid_a)
tripled_a <- make_tripled(data_a)

sb_true <- theta_to_sb(theta_a)
gop_a <- fit_goplerud(data_a, order_sb, gop_env)

part_a <- bind_rows(
  tibble(parameters = "true values",
         model = c("stick_breaking", "tripled_binary"),
         log_lik = c(ll_stick_breaking(sb_true, data_a, order_sb),
                     ll_binary_2pl(sb_to_tripled(sb_true), tripled_a))),
  tibble(parameters = "Goplerud mIRT EM estimates",
         model = c("stick_breaking", "tripled_binary", "goplerud_reported_log_lik"),
         log_lik = c(ll_stick_breaking(gop_a$sb, data_a, order_sb),
                     ll_binary_2pl(sb_to_tripled(gop_a$sb), tripled_a),
                     gop_a$fit$log.lik))
) %>%
  group_by(parameters) %>%
  mutate(diff_from_stick_breaking = log_lik - log_lik[model == "stick_breaking"]) %>%
  ungroup()

cat("\n==== Part A: 4-category stick-breaking vs. tripled binary ====\n")
print(part_a, n = Inf, width = Inf)

# Part C: cross-fit simulation --------------------------------------------

# Goplerud's code and this script assume dplyr verbs mask plyr's. Parallel
# workers can attach packages in a different order, so dplyr is re-attached
# on top when needed.
put_dplyr_first <- function() {
  s <- search()
  position <- function(pkg) {
    i <- match(pkg, s)
    if (is.na(i)) Inf else i
  }
  pos_plyr  <- position("package:plyr")
  pos_dplyr <- position("package:dplyr")
  if (pos_plyr < pos_dplyr) {
    if (is.finite(pos_dplyr)) detach("package:dplyr", character.only = TRUE)
    suppressPackageStartupMessages(library(dplyr))
  }
}

run_one_sim <- function(sim_id) {
  put_dplyr_first()
  set.seed(this_seed + sim_id)
  gop_env <- load_goplerud()
  theta <- draw_truth(n_persons, n_items)
  J <- length(theta$gamma)
  # persons used only to orient the EM fits, which are identified up to sign
  ref <- list(high = which.max(theta$x), low = which.min(theta$x))
  # items whose yes-vs-no discriminations are pinned in the idealstan fits
  pins <- list(high = which.max(theta$gamma), low = which.min(theta$gamma))
  pins$gamma_high <- theta$gamma[pins$high]
  pins$gamma_low <- theta$gamma[pins$low]
  grid <- cell_grid(theta)

  datasets <- map(set_names(dgp_order),
                  ~ codes_to_long(gen_outcomes(theta, .x)[1, ], grid))

  imap(datasets, function(d, dgp) {
    message(sprintf("sim %d, DGP %s", sim_id, dgp))
    seed <- this_seed + sim_id
    grm_df <- d %>%
      transmute(person_id, item_id,
                outcome = match(y4, c("no", "abstain", "yes")))  # NA = missing
    tripled_df <- make_tripled(d)
    binary_hurdle_df <- d %>%
      transmute(person_id, item_id,
                outcome = unname(c(yes = 1L, no = 0L, abstain = NA_integer_,
                                   missing = NA_integer_)[y4]))

    # Each estimator is a function of the attempt number k, returning
    # list(x, nu, gamma, seconds, align). nu: missingness discrimination on
    # idealstan's scale; gamma: yes-vs-no discrimination (NULL where the
    # model has no such parameter).
    estimators <- list(
      idealstan_grm_hurdle = function(k) {
        f <- fit_idealstan(grm_df, 6, pins, seed + 1000 * (k - 1), n_cats = 3)
        list(x = f$x,
             nu = item_param(f$items, "Inflated Discrimination", J),
             gamma = item_param(f$items, "Non-Inflated Discrimination", J),
             seconds = f$seconds, align = FALSE)
      },
      idealstan_tripled = function(k) {
        f <- fit_idealstan(tripled_df, 1, pins, seed + 1000 * (k - 1),
                           item_prefix = "yes_")
        list(x = f$x,
             nu = -item_param(f$items, "Non-Inflated Discrimination", J, "present_"),
             gamma = item_param(f$items, "Non-Inflated Discrimination", J, "yes_"),
             seconds = f$seconds, align = FALSE)
      },
      emirt_tripled = function(k) {
        f <- fit_emirt(tripled_df)
        list(x = f$x, nu = -f$beta[paste0("present_", 1:J)],
             gamma = f$beta[paste0("yes_", 1:J)], seconds = f$seconds)
      },
      mirt_sb = function(k) {
        f <- fit_goplerud(d, order_sb, gop_env)
        list(x = f$sb$x, nu = f$sb$b[, 1], gamma = f$sb$b[, 3],
             seconds = f$seconds)
      },
      mirt_sb_ordinal = function(k) {
        f <- fit_goplerud(d, order_sb_ordinal, gop_env)
        list(x = f$sb$x, nu = f$sb$b[, 1], gamma = NULL, seconds = f$seconds)
      },
      idealstan_binary_hurdle = function(k) {
        f <- fit_idealstan(binary_hurdle_df, 2, pins, seed + 1000 * (k - 1))
        list(x = f$x,
             nu = item_param(f$items, "Inflated Discrimination", J),
             gamma = item_param(f$items, "Non-Inflated Discrimination", J),
             seconds = f$seconds, align = FALSE)
      }
    )

    fits <- imap(estimators, function(fit_fun, est) {
      for (k in seq_len(max_tries)) {
        f <- fit_fun(k)
        f$score <- score_estimates(f$x, f$nu, f$gamma, theta, ref,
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
      pivot_longer(-estimator_1, names_to = "estimator_2", values_to = "cor")

    shares <- d %>%
      count(y4) %>%
      mutate(share = n / sum(n)) %>%
      select(-n) %>%
      pivot_wider(names_from = y4, values_from = share, names_prefix = "share_")

    list(
      recovery = recovery %>% mutate(sim = sim_id, dgp = dgp) %>% bind_cols(shares),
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

estimator_order <- c("idealstan_grm_hurdle", "idealstan_tripled", "emirt_tripled",
                     "mirt_sb", "mirt_sb_ordinal", "idealstan_binary_hurdle")

# means exclude fits still in a reflected local mode after max_tries
recovery_summary <- recovery %>%
  mutate(estimator = factor(estimator, estimator_order),
         dgp = factor(dgp, dgp_order),
         ok = cor_true > 0) %>%
  group_by(dgp, estimator) %>%
  summarise(n_sims = n(),
            share_refit = mean(tries > 1),
            still_local_mode = sum(!ok),
            rmse_affine = mean(rmse_affine[ok]),
            cor_miss_discrim = mean(cor_miss_discrim[ok]),
            cor_vote_discrim = mean(cor_vote_discrim[ok]),
            cor_true = mean(cor_true[ok]),
            seconds = mean(seconds),
            .groups = "drop")

cat("\n==== Part C: ideal point recovery (means over simulations) ====\n")
cat(sprintf("%d sims, %d persons, %d items, idealstan method = %s\n",
            n_sims, n_persons, n_items, fit_method))
print(recovery %>% distinct(sim, dgp, .keep_all = TRUE) %>%
        group_by(dgp) %>%
        summarise(across(starts_with("share_"), mean)))
print(recovery_summary, n = Inf, width = Inf)

# save ----------------------------------------------------------------------

dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
saveRDS(list(settings = list(n_sims = n_sims, n_persons = n_persons,
                             n_items = n_items, fit_method = fit_method,
                             seed = this_seed, dgp = dgp_settings,
                             idealstan = idealstan_settings,
                             max_tries = max_tries),
             part_a = part_a,
             recovery = recovery, recovery_summary = recovery_summary,
             agreement = agreement, estimates = estimates),
        out_file)
