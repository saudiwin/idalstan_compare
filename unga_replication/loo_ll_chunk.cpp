// [[Rcpp::plugins(cpp17)]]
#include <Rcpp.h>
#include <cmath>
#include <algorithm>

using namespace Rcpp;

namespace {

// Numerically stable log(1 + exp(x))
inline double log1p_exp(double x) {
  if (x > 0.0) return x + std::log1p(std::exp(-x));
  return std::log1p(std::exp(x));
}

// Numerically stable log(inv_logit(x)) = -log1p_exp(-x)
inline double log_inv_logit(double x) {
  return -log1p_exp(-x);
}

// Numerically stable log(1 - inv_logit(x)) = -log1p_exp(x)
inline double log1m_inv_logit(double x) {
  return -log1p_exp(x);
}

// Numerically stable log(inv_logit(a) - inv_logit(b)) for a > b
// Matches Stan's log_inv_logit_diff(a, b) = ordered_logistic_lpmf middle category.
inline double log_inv_logit_diff(double a, double b) {
  if (a <= b) return -700.0;
  // inv_logit(a) - inv_logit(b) = (1 - exp(b - a)) / ((1 + exp(-a)) * (1 + exp(b)))
  // Actually: log(1/(1+e^-a) - 1/(1+e^-b)) = -log1p_exp(-a) - log1p_exp(b) + log(1 - exp(b - a)) + b?
  // Exact identity:
  //   1/(1+e^-a) - 1/(1+e^-b) = (e^-b - e^-a) / ((1+e^-a)(1+e^-b))
  //                           = e^-b * (1 - e^(b-a)) / ((1+e^-a)(1+e^-b))
  //                           = (1 / (1 + e^b)) * (1 / (1 + e^-a)) * (1 - e^(b-a)) * e^0? No:
  //   e^-b / (1 + e^-b) = 1 / (1 + e^b) = 1 - inv_logit(b).
  //   So inv_logit(a) - inv_logit(b) = inv_logit(a) * (1 - inv_logit(b)) * (1 - exp(b - a))!
  //   Wait: check: [e^a/(1+e^a)] * [1/(1+e^b)] * (1 - e^(b-a)) = (e^a - e^b)/((1+e^a)(1+e^b))
  //   = (e^a(1+e^b) - e^b(1+e^a))/((1+e^a)(1+e^b)) = e^a/(1+e^a) - e^b/(1+e^b). EXACT!
  double diff = b - a; // strictly < 0
  return log_inv_logit(a) + log1m_inv_logit(b) + std::log(-std::expm1(diff));
}

// Numerically stable log(Phi(b) - Phi(a)) for b > a
inline double log_diff_pnorm(double a, double b) {
  if (b <= a) return -700.0;
  if (a > 0.0) {
    double la = R::pnorm(a, 0.0, 1.0, 0, 1);
    double lb = R::pnorm(b, 0.0, 1.0, 0, 1);
    if (lb >= la) return -700.0;
    return la + std::log1p(-std::exp(lb - la));
  } else {
    double la = R::pnorm(a, 0.0, 1.0, 1, 1);
    double lb = R::pnorm(b, 0.0, 1.0, 1, 1);
    if (la >= lb) return -700.0;
    return lb + std::log1p(-std::exp(la - lb));
  }
}

} // namespace

// Exact pointwise log-likelihood matrix [S x M] for a chunk of M MAR votes
// under idealstan grm_mixed (mm == 1: Binary 2PL; mm == 5: 3-cat GRM).
//
// Parameters (column-major matrices of S rows):
//   lt_mat:    S x (T * num_legis), column idx = (p0 * T + t0)
//   sigma_mat: S x num_bills
//   b_int_mat: S x num_bills
//   c1_mat:    S x num_bills (steps_votes_grm3[, j, 1])
//   c2_mat:    S x num_bills (steps_votes_grm3[, j, 2])
// Chunk observation vectors (length M, 0-based indices):
//   cs_col:    p0 * T + t0 (0-based column into lt_mat)
//   item0:     0-based item index
//   mm_chunk:  1 (2PL) or 5 (3-cat GRM)
//   y_chunk:   0/1 for mm==1, 1/2/3 for mm==5
// [[Rcpp::export]]
NumericMatrix idealstan_mar_ll_chunk_cpp(
    const NumericMatrix& lt_mat,
    const NumericMatrix& sigma_mat,
    const NumericMatrix& b_int_mat,
    const NumericMatrix& c1_mat,
    const NumericMatrix& c2_mat,
    const IntegerVector& cs_col,
    const IntegerVector& item0,
    const IntegerVector& mm_chunk,
    const IntegerVector& y_chunk
) {
  const int S = lt_mat.nrow();
  const int M = cs_col.size();
  NumericMatrix out(S, M);

  const double* lt_ptr = lt_mat.begin();
  const double* sg_ptr = sigma_mat.begin();
  const double* bi_ptr = b_int_mat.begin();
  const double* c1_ptr = c1_mat.begin();
  const double* c2_ptr = c2_mat.begin();
  double* out_ptr = out.begin();

  for (int m = 0; m < M; ++m) {
    const double* lt_col = lt_ptr + static_cast<size_t>(cs_col[m]) * S;
    const size_t j_off   = static_cast<size_t>(item0[m]) * S;
    const double* sg_col = sg_ptr + j_off;
    const double* bi_col = bi_ptr + j_off;
    double* dst = out_ptr + static_cast<size_t>(m) * S;
    const int mm = mm_chunk[m];
    const int y  = y_chunk[m];

    if (mm == 1) {
      if (y == 1) {
        for (int s = 0; s < S; ++s) {
          dst[s] = log_inv_logit(sg_col[s] * lt_col[s] - bi_col[s]);
        }
      } else {
        for (int s = 0; s < S; ++s) {
          dst[s] = log1m_inv_logit(sg_col[s] * lt_col[s] - bi_col[s]);
        }
      }
    } else {
      const double* c1_col = c1_ptr + j_off;
      const double* c2_col = c2_ptr + j_off;
      if (y == 1) {
        for (int s = 0; s < S; ++s) {
          const double eta = sg_col[s] * lt_col[s] - bi_col[s];
          dst[s] = log1m_inv_logit(eta - c1_col[s]);
        }
      } else if (y == 2) {
        for (int s = 0; s < S; ++s) {
          const double eta = sg_col[s] * lt_col[s] - bi_col[s];
          dst[s] = log_inv_logit_diff(eta - c1_col[s], eta - c2_col[s]);
        }
      } else {
        for (int s = 0; s < S; ++s) {
          const double eta = sg_col[s] * lt_col[s] - bi_col[s];
          dst[s] = log_inv_logit(eta - c2_col[s]);
        }
      }
    }
  }
  return out;
}

// Exact pointwise log-likelihood matrix [S x M] for a chunk of M MAR votes
// under Bailey, Strezhnev, & Voeten (2017) ordinal probit model.
//   y_voeten in {1 = Yes, 2 = Abstain, 3 = No}.
// [[Rcpp::export]]
NumericMatrix bsv2017_mar_ll_chunk_cpp(
    const NumericMatrix& theta_mat,
    const NumericMatrix& beta_mat,
    const NumericMatrix& g1_mat,
    const NumericMatrix& g2_mat,
    const IntegerVector& cs0,
    const IntegerVector& item0,
    const IntegerVector& y_voeten
) {
  const int S = theta_mat.nrow();
  const int M = cs0.size();
  NumericMatrix out(S, M);

  const double* th_ptr = theta_mat.begin();
  const double* bt_ptr = beta_mat.begin();
  const double* g1_ptr = g1_mat.begin();
  const double* g2_ptr = g2_mat.begin();
  double* out_ptr = out.begin();

  for (int m = 0; m < M; ++m) {
    const double* th_col = th_ptr + static_cast<size_t>(cs0[m]) * S;
    const size_t j_off   = static_cast<size_t>(item0[m]) * S;
    const double* bt_col = bt_ptr + j_off;
    const double* g1_col = g1_ptr + j_off;
    const double* g2_col = g2_ptr + j_off;
    double* dst = out_ptr + static_cast<size_t>(m) * S;
    const int y = y_voeten[m];

    if (y == 1) {
      for (int s = 0; s < S; ++s) {
        dst[s] = R::pnorm(g1_col[s] - bt_col[s] * th_col[s], 0.0, 1.0, 1, 1);
      }
    } else if (y == 2) {
      for (int s = 0; s < S; ++s) {
        const double eta = bt_col[s] * th_col[s];
        dst[s] = log_diff_pnorm(g1_col[s] - eta, g2_col[s] - eta);
      }
    } else {
      for (int s = 0; s < S; ++s) {
        dst[s] = R::pnorm(g2_col[s] - bt_col[s] * th_col[s], 0.0, 1.0, 0, 1);
      }
    }
  }
  return out;
}

// All-3-category probability matrices (p1, p2, p3) and observed log-likelihood
// matrix [S x M] for 3-category GRM votes (mm == 5) in idealstan.
// [[Rcpp::export]]
List idealstan_mar_cat3_chunk_cpp(
    const NumericMatrix& lt_mat,
    const NumericMatrix& sigma_mat,
    const NumericMatrix& b_int_mat,
    const NumericMatrix& c1_mat,
    const NumericMatrix& c2_mat,
    const IntegerVector& cs_col,
    const IntegerVector& item0,
    const IntegerVector& y_chunk
) {
  const int S = lt_mat.nrow();
  const int M = cs_col.size();
  NumericMatrix ll_obs(S, M);
  NumericMatrix p1(S, M), p2(S, M), p3(S, M);

  const double* lt_ptr = lt_mat.begin();
  const double* sg_ptr = sigma_mat.begin();
  const double* bi_ptr = b_int_mat.begin();
  const double* c1_ptr = c1_mat.begin();
  const double* c2_ptr = c2_mat.begin();

  double* ll_ptr = ll_obs.begin();
  double* p1_ptr = p1.begin();
  double* p2_ptr = p2.begin();
  double* p3_ptr = p3.begin();

  for (int m = 0; m < M; ++m) {
    const double* lt_col = lt_ptr + static_cast<size_t>(cs_col[m]) * S;
    const size_t j_off   = static_cast<size_t>(item0[m]) * S;
    const double* sg_col = sg_ptr + j_off;
    const double* bi_col = bi_ptr + j_off;
    const double* c1_col = c1_ptr + j_off;
    const double* c2_col = c2_ptr + j_off;
    const size_t m_off   = static_cast<size_t>(m) * S;
    const int y          = y_chunk[m];

    for (int s = 0; s < S; ++s) {
      const double eta = sg_col[s] * lt_col[s] - bi_col[s];
      const double l1  = log1m_inv_logit(eta - c1_col[s]);
      const double l2  = log_inv_logit_diff(eta - c1_col[s], eta - c2_col[s]);
      const double l3  = log_inv_logit(eta - c2_col[s]);
      p1_ptr[m_off + s] = std::exp(l1);
      p2_ptr[m_off + s] = std::exp(l2);
      p3_ptr[m_off + s] = std::exp(l3);
      ll_ptr[m_off + s] = (y == 1) ? l1 : ((y == 2) ? l2 : l3);
    }
  }
  return List::create(
    Named("ll_obs") = ll_obs,
    Named("p1")     = p1,
    Named("p2")     = p2,
    Named("p3")     = p3
  );
}

// All-3-category probability matrices (p1, p2, p3) and observed log-likelihood
// matrix [S x M] for 3-category votes under BSV (2017) ordinal probit model.
// [[Rcpp::export]]
List bsv2017_mar_cat3_chunk_cpp(
    const NumericMatrix& theta_mat,
    const NumericMatrix& beta_mat,
    const NumericMatrix& g1_mat,
    const NumericMatrix& g2_mat,
    const IntegerVector& cs0,
    const IntegerVector& item0,
    const IntegerVector& y_voeten
) {
  const int S = theta_mat.nrow();
  const int M = cs0.size();
  NumericMatrix ll_obs(S, M);
  NumericMatrix p1(S, M), p2(S, M), p3(S, M);

  const double* th_ptr = theta_mat.begin();
  const double* bt_ptr = beta_mat.begin();
  const double* g1_ptr = g1_mat.begin();
  const double* g2_ptr = g2_mat.begin();

  double* ll_ptr = ll_obs.begin();
  double* p1_ptr = p1.begin();
  double* p2_ptr = p2.begin();
  double* p3_ptr = p3.begin();

  for (int m = 0; m < M; ++m) {
    const double* th_col = th_ptr + static_cast<size_t>(cs0[m]) * S;
    const size_t j_off   = static_cast<size_t>(item0[m]) * S;
    const double* bt_col = bt_ptr + j_off;
    const double* g1_col = g1_ptr + j_off;
    const double* g2_col = g2_ptr + j_off;
    const size_t m_off   = static_cast<size_t>(m) * S;
    const int y          = y_voeten[m];

    for (int s = 0; s < S; ++s) {
      const double eta = bt_col[s] * th_col[s];
      const double l1  = R::pnorm(g1_col[s] - eta, 0.0, 1.0, 1, 1);
      const double l2  = log_diff_pnorm(g1_col[s] - eta, g2_col[s] - eta);
      const double l3  = R::pnorm(g2_col[s] - eta, 0.0, 1.0, 0, 1);
      p1_ptr[m_off + s] = std::exp(l1);
      p2_ptr[m_off + s] = std::exp(l2);
      p3_ptr[m_off + s] = std::exp(l3);
      ll_ptr[m_off + s] = (y == 1) ? l1 : ((y == 2) ? l2 : l3);
    }
  }
  return List::create(
    Named("ll_obs") = ll_obs,
    Named("p1")     = p1,
    Named("p2")     = p2,
    Named("p3")     = p3
  );
}
