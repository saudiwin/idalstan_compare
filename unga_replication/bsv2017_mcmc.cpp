// [[Rcpp::plugins(cpp17)]]
#include <Rcpp.h>
#include <cmath>
#include <algorithm>

using namespace Rcpp;

namespace {

inline double log_add_exp(double a, double b) {
  if (a < b) std::swap(a, b);
  if (!std::isfinite(a)) return a;
  return a + std::log1p(std::exp(b - a));
}

// Numerically stable log(Phi(b) - Phi(a)) for a < b
inline double log_diff_pnorm(double a, double b) {
  if (b <= a) return R_NegInf;
  // Use upper tail when both a and b are positive to prevent cancellation
  if (a > 0.0) {
    double la = R::pnorm(a, 0.0, 1.0, 0, 1); // log(1 - Phi(a))
    double lb = R::pnorm(b, 0.0, 1.0, 0, 1); // log(1 - Phi(b))
    if (lb >= la) return -700.0;
    return la + std::log1p(-std::exp(lb - la));
  } else {
    double la = R::pnorm(a, 0.0, 1.0, 1, 1); // log(Phi(a))
    double lb = R::pnorm(b, 0.0, 1.0, 1, 1); // log(Phi(b))
    if (la >= lb) return -700.0;
    return lb + std::log1p(-std::exp(la - lb));
  }
}

// Log ordinal probit probability for y in {1=Yes, 2=Abstain, 3=No}
inline double log_ord_probit(int y, double eta, double g1, double g2) {
  if (y == 1) {
    return R::pnorm(g1 - eta, 0.0, 1.0, 1, 1);
  } else if (y == 2) {
    return log_diff_pnorm(g1 - eta, g2 - eta);
  } else {
    return R::pnorm(g2 - eta, 0.0, 1.0, 0, 1);
  }
}

// Tail-safe draw from standard normal truncated to (a, b)
// Uses inverse-CDF in central region and Robert (1995) exponential
// accept-reject in extreme tails to avoid float64 cancellation / Inf.
inline double rtruncnorm_std(double a, double b) {
  // One-sided upper tail: a > 4.5, b = +inf (or huge)
  if (a > 4.5 && b > a + 3.0) {
    double alpha = 0.5 * (a + std::sqrt(a * a + 4.0));
    for (int tries = 0; tries < 200; ++tries) {
      double z = a + R::rexp(1.0 / alpha);
      double rho = std::exp(-0.5 * (z - alpha) * (z - alpha));
      if (R::runif(0.0, 1.0) <= rho && z < b) return z;
    }
    return std::min(a + 0.05, b);
  }
  // One-sided lower tail: b < -4.5, a = -inf (or huge negative)
  if (b < -4.5 && a < b - 3.0) {
    return -rtruncnorm_std(-b, -a);
  }
  // Two-sided extreme tail (both > 4.5 or both < -4.5)
  if (a > 4.5 && b > 4.5) {
    // Rejection with uniform or exponential on (a, b)
    for (int tries = 0; tries < 200; ++tries) {
      double z = R::runif(a, b);
      if (std::log(R::runif(0.0, 1.0)) <= -0.5 * (z * z - a * a)) return z;
    }
    return 0.5 * (a + b);
  }
  if (a < -4.5 && b < -4.5) {
    return -rtruncnorm_std(-b, -a);
  }

  // Standard inverse-CDF using upper tail if a > 0 for precision
  double u = R::runif(0.0, 1.0);
  double z;
  if (a > 0.0) {
    double pa = R::pnorm(a, 0.0, 1.0, 0, 0);
    double pb = R::pnorm(b, 0.0, 1.0, 0, 0);
    double p  = pb + u * (pa - pb);
    if (p <= 0.0 || p >= 1.0 || pa <= pb) {
      z = 0.5 * (a + b);
    } else {
      z = R::qnorm(p, 0.0, 1.0, 0, 0);
    }
  } else {
    double pa = R::pnorm(a, 0.0, 1.0, 1, 0);
    double pb = R::pnorm(b, 0.0, 1.0, 1, 0);
    double p  = pa + u * (pb - pa);
    if (p <= 0.0 || p >= 1.0 || pb <= pa) {
      z = 0.5 * (a + b);
    } else {
      z = R::qnorm(p, 0.0, 1.0, 1, 0);
    }
  }
  if (!std::isfinite(z)) z = 0.5 * (a + b);
  return std::min(std::max(z, a), b);
}

} // namespace

// Exact Bailey, Strezhnev, & Voeten (2017, JCR) dynamic ordinal probit
// Gibbs / Metropolis-Hastings sampler (Johnson & Albert 1999).
//
// Indexing conventions (all 0-based integers from R):
//   - Observations are sorted by bridged item j = 0..(TT-1), so item j's
//     observations occupy contiguous indices [item_start[j], item_end[j]).
//   - Country-session ii = 0..(NN-1) owns observations cs_obs_idx[k] for
//     k in [cs_start[ii], cs_end[ii]).
//   - y_obs[n] in {1 = Yes, 2 = Abstain, 3 = No} (Voeten coding).
//   - lag_idx[ii] in {-1, 0..(NN-1)}: index of lagged (or lead for first
//     session) country-session for random-walk prior mean; -1 if singleton.
// [[Rcpp::export]]
List run_bsv2017_chain_cpp(
    const IntegerVector& y_obs,
    const IntegerVector& obs_cs,
    const IntegerVector& obs_item,
    const IntegerVector& item_start,
    const IntegerVector& item_end,
    const IntegerVector& cs_obs_idx,
    const IntegerVector& cs_start,
    const IntegerVector& cs_end,
    const IntegerVector& lag_idx,
    const NumericVector& smooth_vec,
    NumericVector theta_mean_init,
    NumericVector beta_init,
    NumericVector gamma1_init,
    NumericVector gamma2_init,
    int n_burn,
    int n_samp,
    int thin,
    double smooth_param = 0.5,
    double sigma_mh = 0.2 / 3.0,
    double s2_beta_prior = 1.0,
    double gamma_bound = 7.0,
    double theta_clip = 5.0,
    int print_every = 1000,
    int chain_id = 1
) {
  const int ObsN = y_obs.size();
  const int NN   = cs_start.size();
  const int TT   = item_start.size();
  const int n_keep = n_samp / thin;
  const int total_iter = n_burn + n_samp;

  std::vector<double> theta_mean(theta_mean_init.begin(), theta_mean_init.end());
  std::vector<double> theta(NN, 0.0);
  std::vector<double> beta(beta_init.begin(), beta_init.end());
  std::vector<double> g1(gamma1_init.begin(), gamma1_init.end());
  std::vector<double> g2(gamma2_init.begin(), gamma2_init.end());
  std::vector<double> z(ObsN, 0.0);
  std::vector<double> lag_prior(NN, 0.0);

  // Initialize Z given initial gamma1, gamma2 and eta = 0 (matches UN_Ideal_Rcpp.R)
  for (int n = 0; n < ObsN; ++n) {
    int j = obs_item[n];
    int y = y_obs[n];
    double lo = (y == 1) ? -999.0 : (y == 2 ? g1[j] : g2[j]);
    double hi = (y == 1) ? g1[j]  : (y == 2 ? g2[j] : 999.0);
    double zn = rtruncnorm_std(lo, hi);
    z[n] = std::min(std::max(zn, -9.0), 9.0);
  }

  // Output storage (n_keep x NN / TT)
  NumericMatrix theta_store(n_keep, NN);
  NumericMatrix beta_store(n_keep, TT);
  NumericMatrix g1_store(n_keep, TT);
  NumericMatrix g2_store(n_keep, TT);

  long long mh_accept_total = 0;
  long long mh_trials_total = 0;
  int store_row = 0;

  const double inv_s2_beta = 1.0 / s2_beta_prior;

  for (int iter = 1; iter <= total_iter; ++iter) {
    if (iter % 200 == 0) Rcpp::checkUserInterrupt();

    // ------------------------------------------------------------------
    // STEP 1: Sample Theta (dynamic random-walk prior on ThetaMean lag)
    // ------------------------------------------------------------------
    for (int ii = 0; ii < NN; ++ii) {
      int li = lag_idx[ii];
      lag_prior[ii] = (li >= 0) ? theta_mean[li] : 0.0;
    }

    double sum_th = 0.0;
    double sum_th2 = 0.0;
    for (int ii = 0; ii < NN; ++ii) {
      double prec_prior = 1.0 / (smooth_vec[ii] * smooth_param);
      double sum_b2 = 0.0;
      double sum_bz = 0.0;
      const int k0 = cs_start[ii];
      const int k1 = cs_end[ii];
      for (int k = k0; k < k1; ++k) {
        const int n = cs_obs_idx[k];
        const double bj = beta[obs_item[n]];
        sum_b2 += bj * bj;
        sum_bz += bj * z[n];
      }
      const double var_th  = 1.0 / (sum_b2 + prec_prior);
      const double mean_th = var_th * (sum_bz + prec_prior * lag_prior[ii]);
      theta_mean[ii] = mean_th;

      double th = mean_th + std::sqrt(var_th) * R::rnorm(0.0, 1.0);
      if (th >  theta_clip) th =  theta_clip;
      if (th < -theta_clip) th = -theta_clip;
      theta[ii] = th;
      sum_th  += th;
      sum_th2 += th * th;
    }

    // Scale identification at every iteration: mean 0, SD 1 (exact BSV 2017)
    const double th_bar = sum_th / static_cast<double>(NN);
    double th_var = (sum_th2 - static_cast<double>(NN) * th_bar * th_bar) /
                    static_cast<double>(NN - 1);
    const double th_sd = (th_var > 1e-12) ? std::sqrt(th_var) : 1.0;
    for (int ii = 0; ii < NN; ++ii) {
      theta[ii] = (theta[ii] - th_bar) / th_sd;
    }

    // ------------------------------------------------------------------
    // STEP 2: Metropolis-Hastings update for item cutpoints (Gamma1, Gamma2)
    // ------------------------------------------------------------------
    for (int j = 0; j < TT; ++j) {
      const double cur_g1 = g1[j];
      const double cur_g2 = g2[j];

      // Propose cand_g1 ~ TN(cur_g1, sigma_mh^2; -gamma_bound, cur_g2)
      const double a1 = (-gamma_bound - cur_g1) / sigma_mh;
      const double b1 = (cur_g2 - cur_g1) / sigma_mh;
      const double cand_g1 = cur_g1 + sigma_mh * rtruncnorm_std(a1, b1);

      // Propose cand_g2 ~ TN(cur_g2, sigma_mh^2; cand_g1, gamma_bound)
      const double a2 = (cand_g1 - cur_g2) / sigma_mh;
      const double b2 = (gamma_bound - cur_g2) / sigma_mh;
      const double cand_g2 = cur_g2 + sigma_mh * rtruncnorm_std(a2, b2);

      if (cand_g1 >= cand_g2 || cand_g1 <= -gamma_bound || cand_g2 >= gamma_bound) {
        mh_trials_total++;
        continue;
      }

      // Log likelihood ratio over item j's contiguous observations
      const double bj = beta[j];
      const int n0 = item_start[j];
      const int n1 = item_end[j];
      double log_lr = 0.0;
      for (int n = n0; n < n1; ++n) {
        const double eta = bj * theta[obs_cs[n]];
        const int y = y_obs[n];
        log_lr += log_ord_probit(y, eta, cand_g1, cand_g2) -
                  log_ord_probit(y, eta, cur_g1,  cur_g2);
      }

      // Exact truncated-normal Hastings proposal ratio log(q(cur|cand) / q(cand|cur))
      const double log_fwd_1 = log_diff_pnorm((-gamma_bound - cur_g1) / sigma_mh,
                                              (cur_g2 - cur_g1) / sigma_mh);
      const double log_fwd_2 = log_diff_pnorm((cand_g1 - cur_g2) / sigma_mh,
                                              (gamma_bound - cur_g2) / sigma_mh);
      const double log_rev_1 = log_diff_pnorm((-gamma_bound - cand_g1) / sigma_mh,
                                              (cand_g2 - cand_g1) / sigma_mh);
      const double log_rev_2 = log_diff_pnorm((cur_g1 - cand_g2) / sigma_mh,
                                              (gamma_bound - cand_g2) / sigma_mh);
      const double log_ratio = log_lr + (log_fwd_1 + log_fwd_2) - (log_rev_1 + log_rev_2);

      mh_trials_total++;
      if (std::isfinite(log_ratio) && std::log(R::runif(0.0, 1.0)) < log_ratio) {
        g1[j] = cand_g1;
        g2[j] = cand_g2;
        mh_accept_total++;
      }
    }

    // ------------------------------------------------------------------
    // STEP 3: Sample latent probit variables Z_n | Theta, Beta, Gamma
    // ------------------------------------------------------------------
    for (int j = 0; j < TT; ++j) {
      const double bj = beta[j];
      const double g1j = g1[j];
      const double g2j = g2[j];
      const int n0 = item_start[j];
      const int n1 = item_end[j];
      for (int n = n0; n < n1; ++n) {
        const double eta = bj * theta[obs_cs[n]];
        const int y = y_obs[n];
        double a, b;
        if (y == 1) {
          a = -99.0;
          b = g1j - eta;
        } else if (y == 2) {
          a = g1j - eta;
          b = g2j - eta;
        } else {
          a = g2j - eta;
          b = 99.0;
        }
        double zn = eta + rtruncnorm_std(a, b);
        if (zn >  9.0) zn =  9.0;
        if (zn < -9.0) zn = -9.0;
        z[n] = zn;
      }
    }

    // ------------------------------------------------------------------
    // STEP 4: Sample item discriminations Beta_j ~ N(BetaMean, VarBeta)
    // ------------------------------------------------------------------
    for (int j = 0; j < TT; ++j) {
      const int n0 = item_start[j];
      const int n1 = item_end[j];
      double sum_t2 = 0.0;
      double sum_tz = 0.0;
      for (int n = n0; n < n1; ++n) {
        const double ti = theta[obs_cs[n]];
        sum_t2 += ti * ti;
        sum_tz += ti * z[n];
      }
      const double var_b  = 1.0 / (sum_t2 + inv_s2_beta);
      const double mean_b = var_b * sum_tz;
      beta[j] = mean_b + std::sqrt(var_b) * R::rnorm(0.0, 1.0);
    }

    // ------------------------------------------------------------------
    // STEP 5: Store thinned post-burn-in draw
    // ------------------------------------------------------------------
    if (iter > n_burn && ((iter - n_burn) % thin == 0) && store_row < n_keep) {
      for (int ii = 0; ii < NN; ++ii) theta_store(store_row, ii) = theta[ii];
      for (int j  = 0; j  < TT; ++j) {
        beta_store(store_row, j) = beta[j];
        g1_store(store_row, j)   = g1[j];
        g2_store(store_row, j)   = g2[j];
      }
      store_row++;
    }

    if (print_every > 0 && iter % print_every == 0) {
      double acc = (mh_trials_total > 0)
        ? 100.0 * static_cast<double>(mh_accept_total) / static_cast<double>(mh_trials_total)
        : 0.0;
      Rprintf("[Chain %d] iter %d / %d (stored %d / %d | MH accept = %.1f%%)\n",
              chain_id, iter, total_iter, store_row, n_keep, acc);
    }
  }

  return List::create(
    Named("theta_draws") = theta_store,
    Named("beta_draws")  = beta_store,
    Named("g1_draws")    = g1_store,
    Named("g2_draws")    = g2_store,
    Named("mh_accept")   = static_cast<double>(mh_accept_total) /
                           std::max<long long>(1LL, mh_trials_total)
  );
}
