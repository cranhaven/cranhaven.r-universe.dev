#include "CommonFunction.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]

// compute sum of product nu by AI
// [[Rcpp::export]]
NumericVector nuikt_cpp(NumericVector nu, int nnu, int i, int period, NumericMatrix A, int k){

  NumericVector nuikt(period, 0.0);
  
  for (int s = 0; s < period; ++s){
    double a_val = A(i, s);
    double a_pow = 1.0;  
    double sum_nu = 0.0;

    for (int po = 0; po < nnu; ++po){
      sum_nu += nu[po] * a_pow;
      a_pow *= a_val; 
    }
    
    nuikt[s] = sum_nu;
  }
  
  return nuikt;
}
// ----------------------------------------------------------------------------
// gk ZIP
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double gkZIP_cpp(List beta, List nu, int i, int k, IntegerVector nbeta, IntegerVector nnu,
                 NumericMatrix A, NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                 Nullable<List> delta, int nw){
  
  int period = A.ncol();

  NumericVector nu_vec = nuikt_cpp(nu[k], nnu[k], i, period, A, k);
  NumericVector mu_vec = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double res = 1.0;

  for (int t = 0; t < period; ++t){
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)){
      
      double nu_val = nu_vec[t];
      double mu_val = mu_vec[t];

      double rho = 1.0 / (1.0 + std::exp(-nu_val));
      double lambda = std::exp(mu_val);
      
      if (y_val == 0.0){
        res *= rho + (1.0 - rho) * std::exp(-lambda);
      } else {
        double pois_pmf = std::exp(y_val * mu_val - lambda - std::lgamma(y_val + 1.0));
        res *= (1.0 - rho) * pois_pmf;
      }
    }
  }
  
  return res;
}
// ----------------------------------------------------------------------------
// dif likelihood theta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLthetakZIP_cpp(NumericVector theta, List beta, List nu, Nullable<List> delta,
                                int k, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                                int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                                Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector thetas(nx, 0.0); 
  
  std::vector<double> pi_vec(ng);
  std::vector<double> gk(ng);

  for (int i = 0; i < n; ++i){
    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind){
        tmp += theta[offset + ind] * X(i, ind); 
      }
      pi_vec[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] = std::exp(pi_vec[s] - max_tmp);
      sum_pi += pi_vec[s];
    }

    double den = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] /= sum_pi; 
      gk[s] = gkZIP_cpp(beta, nu, i, s, nbeta, nnu, A, Y, TCOV, delta, nw);
      den += pi_vec[s] * gk[s];
    }

    double term = 0.0;
    if (den > 0.0) {
      double tau_ik = (pi_vec[k] * gk[k]) / den;
      term = tau_ik - pi_vec[k];
    }

    if (term != 0.0) {
      for (int l = 0; l < nx; ++l){
        thetas[l] += term * X(i, l);
      }
    }
  }
  
  return thetas;
}

// ----------------------------------------------------------------------------
// dif likelihood betak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLbetakZIP_cpp(NumericVector theta, List beta, List nu, Nullable<List> delta,
                               int k, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                               int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                               Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  int nb = nbeta[k];
  NumericVector betas(nb, 0.0); 
  
  std::vector<double> pi_vec(ng);
  std::vector<double> gk(ng);

  for (int i = 0; i < n; i++){

    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
        tmp += theta[offset + ind] * X(i, ind); 
      }
      pi_vec[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] = std::exp(pi_vec[s] - max_tmp);
      sum_pi += pi_vec[s];
    }

    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] /= sum_pi;
      gk[s] = gkZIP_cpp(beta, nu, i, s, nbeta, nnu, A, Y, TCOV, delta, nw);
      so += pi_vec[s] * gk[s];
    }

    if (so == 0.0) continue;
    double tau_ik = (pi_vec[k] * gk[k]) / so;
    
    if (tau_ik < 1e-12) continue; 

    NumericVector nu_vec = nuikt_cpp(nu[k], nnu[k], i, period, A, k);
    NumericVector mu_vec = muikt_cpp(beta[k], nb, i, period, A, TCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double rho = 1.0 / (1.0 + std::exp(-nu_vec[t]));
      double lambda = std::exp(mu_vec[t]);

      double grad_mu = 0.0;
      
      if (y_val == 0.0) {
        double p_pois_0 = std::exp(-lambda);
        double p_total_0 = rho + (1.0 - rho) * p_pois_0;

        if (p_total_0 > 0.0) {
          grad_mu = - ((1.0 - rho) * lambda * p_pois_0) / p_total_0;
        }
      } else {
        grad_mu = y_val - lambda;
      }
      
      double term = tau_ik * grad_mu;
      if (term == 0.0) continue;

      double a_pow = 1.0;
      double a_val = A(i, t);
      
      for (int l = 0; l < nb; ++l){
        betas[l] += term * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas; 
}
// ----------------------------------------------------------------------------
// dif likelihood nuk
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLnukZIP_cpp(NumericVector theta, List beta, List nu, Nullable<List> delta,
                             int k, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                             int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                             Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  int n_nu = nnu[k];
  NumericVector nus(n_nu, 0.0); 
  
  std::vector<double> pi_vec(ng);
  std::vector<double> gk(ng);

  for (int i = 0; i < n; i++){

    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
        tmp += theta[offset + ind] * X(i, ind); 
      }
      pi_vec[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] = std::exp(pi_vec[s] - max_tmp);
      sum_pi += pi_vec[s];
    }

    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] /= sum_pi; 
      gk[s] = gkZIP_cpp(beta, nu, i, s, nbeta, nnu, A, Y, TCOV, delta, nw);
      so += pi_vec[s] * gk[s];
    }

    if (so == 0.0) continue;
    double tau_ik = (pi_vec[k] * gk[k]) / so;
    
    if (tau_ik < 1e-12) continue;

    NumericVector nu_vec = nuikt_cpp(nu[k], n_nu, i, period, A, k);
    NumericVector mu_vec = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double rho = 1.0 / (1.0 + std::exp(-nu_vec[t]));
      double lambda = std::exp(mu_vec[t]);

      double grad_nu = 0.0;
      
      if (y_val == 0.0) {
        double p_pois_0 = std::exp(-lambda);
        double p_total_0 = rho + (1.0 - rho) * p_pois_0;
        
        if (p_total_0 > 0.0) {
          grad_nu = (rho * (1.0 - rho) * (1.0 - p_pois_0)) / p_total_0;
        }
      } else {
        grad_nu = -rho;
      }
      
      double term = tau_ik * grad_nu;
      if (term == 0.0) continue;

      double a_pow = 1.0;
      double a_val = A(i, t);
      
      for (int l = 0; l < n_nu; ++l){
        nus[l] += term * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return nus; 
}
// ----------------------------------------------------------------------------
// dif likelihood deltak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLdeltakZIP_cpp(NumericVector theta, List beta, List nu, Nullable<List> delta,
                                int k, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                                int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                                Nullable<NumericMatrix> TCOVinit, int nw){
  
  NumericVector deltas(nw, 0.0); 
  if (nw == 0 || TCOVinit.isNull()) return deltas;
  
  NumericMatrix TCOV(TCOVinit);
  int period = A.ncol();
  int nb = nbeta[k];
  
  std::vector<double> pi_vec(ng);
  std::vector<double> gk(ng);

  for (int i = 0; i < n; i++){
    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
        tmp += theta[offset + ind] * X(i, ind); 
      }
      pi_vec[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] = std::exp(pi_vec[s] - max_tmp);
      sum_pi += pi_vec[s];
    }

    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      pi_vec[s] /= sum_pi; 
      gk[s] = gkZIP_cpp(beta, nu, i, s, nbeta, nnu, A, Y, TCOVinit, delta, nw);
      so += pi_vec[s] * gk[s];
    }
  
    if (so == 0.0) continue;
    double tau_ik = (pi_vec[k] * gk[k]) / so;
    
    if (tau_ik < 1e-12) continue; 
    NumericVector nu_vec = nuikt_cpp(nu[k], nnu[k], i, period, A, k);
    NumericVector mu_vec = muikt_cpp(beta[k], nb, i, period, A, TCOVinit, delta, nw, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double rho = 1.0 / (1.0 + std::exp(-nu_vec[t]));
      double lambda = std::exp(mu_vec[t]);
      double grad_mu = 0.0;
      
      if (y_val == 0.0) {
        double p_pois_0 = std::exp(-lambda);
        double p_total_0 = rho + (1.0 - rho) * p_pois_0;
        
        if (p_total_0 > 0.0) {
          grad_mu = - ((1.0 - rho) * lambda * p_pois_0) / p_total_0;
        }
      } else {
        grad_mu = y_val - lambda;
      }
      
      double term = tau_ik * grad_mu;
      if (term == 0.0) continue;

      for (int l = 0; l < nw; ++l){
        deltas[l] += term * TCOV(i, t + l * period);
      }
    }
  }
  
  return deltas; 
}
// ----------------------------------------------------------------------------
// dif likelihood for ZIP
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLZIP_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                          int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                          Nullable<NumericMatrix> TCOV, int nw){

  NumericVector theta(ng * nx); 
  for (int i = 0; i < (ng - 1) * nx; ++i){
    theta[nx + i] = param[i];
  }
  
  int param_idx = (ng - 1) * nx;
  
  // BETA
  List betaL(ng);
  for (int i = 0; i < ng; ++i){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; ++j){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
  }

  List nuL(ng);
  for (int i = 0; i < ng; ++i){
    int nn = nnu[i];
    NumericVector tmp(nn);
    for (int j = 0; j < nn; ++j){
      tmp[j] = param[param_idx++];
    }
    nuL[i] = tmp;
  }

  List deltaL(ng);
  if (nw > 0 && param.length() >= param_idx + (ng * nw)){
    for (int i = 0; i < ng; ++i){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; ++j){
        tmp[j] = param[param_idx++];
      }
      deltaL[i] = tmp;
    } 
  } 

  int out_size = ((ng - 1) * nx) + sum(nbeta) + sum(nnu) + (nw > 0 ? ng * nw : 0);
  NumericVector out(out_size);
  int out_idx = 0;

  for (int k = 1; k < ng; ++k){
    NumericVector tmp = difLthetakZIP_cpp(theta, betaL, nuL, deltaL, k, ng, nx, nbeta, nnu, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLbetakZIP_cpp(theta, betaL, nuL, deltaL, k, ng, nx, nbeta, nnu, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLnukZIP_cpp(theta, betaL, nuL, deltaL, k, ng, nx, nbeta, nnu, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }
 
  if (nw > 0){
    for (int k = 0; k < ng; ++k){
      NumericVector tmp = difLdeltakZIP_cpp(theta, betaL, nuL, deltaL, k, ng, nx, nbeta, nnu, n, A, Y, X, TCOV, nw);
      for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Likelihood 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodZIP_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, IntegerVector nnu,
                         int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                         Nullable<NumericMatrix> TCOV, int nw){

  NumericVector theta(ng * nx); 
  for (int i = 0; i < (ng - 1) * nx; ++i){
    theta[nx + i] = param[i];
  }
  
  int param_idx = (ng - 1) * nx;

  List betaL(ng);
  for (int i = 0; i < ng; ++i){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; ++j) tmp[j] = param[param_idx++];
    betaL[i] = tmp;
  }

  List nuL(ng);
  for (int i = 0; i < ng; ++i){
    int nn = nnu[i];
    NumericVector tmp(nn);
    for (int j = 0; j < nn; ++j) tmp[j] = param[param_idx++];
    nuL[i] = tmp;
  }

  List deltaL(ng);
  if (nw > 0 && param.length() >= param_idx + (ng * nw)){
    for (int i = 0; i < ng; ++i){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; ++j) tmp[j] = param[param_idx++];
      deltaL[i] = tmp;
    } 
  }

  double out = 0.0;
  std::vector<double> vtmp(ng); 
  
  for (int i = 0; i < n; ++i){

    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind){
        tmp += theta[offset + ind] * X(i, ind);
      }
      vtmp[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int s = 0; s < ng; ++s){
      vtmp[s] = std::exp(vtmp[s] - max_tmp);
      sum_pi += vtmp[s];
    }

    double a = 0.0;
    for (int s = 0; s < ng; ++s){
      double pi_is = vtmp[s] / sum_pi;

      if (pi_is > 0.0) {
        a += pi_is * gkZIP_cpp(betaL, nuL, i, s, nbeta, nnu, A, Y, TCOV, deltaL, nw);
      }
    }

    if (a > 0.0) {
      out += std::log(a);
    } else {
      out += -1e10; 
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// 
// Algorithm EM
//
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodEMZIP_cpp(int n, int ng, IntegerVector nbeta, IntegerVector nnu, 
                           NumericVector beta, NumericVector nu, NumericVector pi, 
                           NumericMatrix A, NumericMatrix Y, Nullable<NumericMatrix> TCOV, 
                           Nullable<NumericVector> delta, int nw){

  List betaL(ng);
  int ind_beta = 0;
  for (int i = 0; i < ng; i++){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; j++){
      tmp[j] = beta[ind_beta++];
    }
    betaL[i] = tmp;
  }

  List nuL(ng);
  int ind_nu = 0;
  for (int i = 0; i < ng; i++){
    int nn = nnu[i];
    NumericVector tmp(nn);
    for (int j = 0; j < nn; j++){
      tmp[j] = nu[ind_nu++];
    }
    nuL[i] = tmp;
  }

  List deltaL(ng);
  if (nw > 0 && delta.isNotNull()){
    NumericVector deltatmp(delta.get());
    int ind_delta = 0;
    for (int i = 0; i < ng; i++){
      NumericVector tmp1(nw);
      for (int j = 0; j < nw; j++){
        tmp1[j] = deltatmp[ind_delta++];
      }
      deltaL[i] = tmp1;
    }
  }

  double out = 0.0;
  
  for (int i = 0; i < n; ++i){
    double a = 0.0;
    
    for (int s = 0; s < ng; ++s){
      if (pi[s] > 0.0) {
        a += pi[s] * gkZIP_cpp(betaL, nuL, i, s, nbeta, nnu, A, Y, TCOV, deltaL, nw);
      }
    }

    if (a > 0.0) {
      out += std::log(a);
    } else {
      out += -1e10;
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Function rate
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericMatrix ftauxZIP_cpp(NumericVector pi, NumericVector beta, NumericVector nu,
                           int ng, IntegerVector nbeta, IntegerVector nnu, int n,
                           NumericMatrix A, NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                           Nullable<NumericVector> delta, int nw, int nx, NumericMatrix X){

  List betaL(ng);
  int ind_beta = 0;
  for (int i = 0; i < ng; i++){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; j++) tmp[j] = beta[ind_beta++];
    betaL[i] = tmp;
  }
  
  List nuL(ng);
  int ind_nu = 0;
  for (int i = 0; i < ng; i++){
    int nn = nnu[i];
    NumericVector tmp(nn);
    for (int j = 0; j < nn; j++) tmp[j] = nu[ind_nu++];
    nuL[i] = tmp;
  }
  
  List deltaL(ng);
  if (nw > 0 && delta.isNotNull()) {
    NumericVector deltatmp(delta.get());
    int ind_delta = 0;
    for (int i = 0; i < ng; i++){
      NumericVector tmp1(nw);
      for (int j = 0; j < nw; j++) tmp1[j] = deltatmp[ind_delta++];
      deltaL[i] = tmp1;
    }
  }

  NumericMatrix mtmp(n, ng);
  std::vector<double> prior(ng);
  
  for (int i = 0; i < n; ++i){
    if (nx == 1){
      for (int k = 0; k < ng; ++k) prior[k] = pi[k];
    } else {
      double max_tmp = -INFINITY;
      for (int k = 0; k < ng; ++k){
        double tmp = 0.0;
        int offset = k * nx;
        for (int ind = 0; ind < nx; ++ind){
          tmp += pi[offset + ind] * X(i, ind);
        }
        prior[k] = tmp;
        if (tmp > max_tmp) max_tmp = tmp;
      }
      double sum_prior = 0.0;
      for (int k = 0; k < ng; ++k){
        prior[k] = std::exp(prior[k] - max_tmp);
        sum_prior += prior[k];
      }
      for (int k = 0; k < ng; ++k){
        prior[k] /= sum_prior; 
      }
    }

    double s = 0.0;
    for (int k = 0; k < ng; ++k){
      if (prior[k] > 0.0) {
        double val = prior[k] * gkZIP_cpp(betaL, nuL, i, k, nbeta, nnu, A, Y, TCOV, deltaL, nw);
        mtmp(i, k) = val;
        s += val;
      } else {
        mtmp(i, k) = 0.0;
      }
    } 

    if (s > 0.0) {
      for (int k = 0; k < ng; ++k) mtmp(i, k) /= s;
    } else {
      for (int k = 0; k < ng; ++k) mtmp(i, k) = 1.0 / ng;
    }
  }
  
  return mtmp;
}
// ----------------------------------------------------------------------------
// Function rate
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double fzkSikt_cpp(NumericVector pi, NumericVector beta, NumericVector nu,
                   NumericMatrix zk, int k, int i, int t, int ng,
                   IntegerVector nbeta, IntegerVector nnu, int n,
                   NumericMatrix A, NumericMatrix Y,
                   Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta,
                   int nw, Nullable<IntegerVector> ndeltacum,
                   int period, IntegerVector nbetacum, IntegerVector nnucum) {
  
  double y_val = Y(i, t);

  if (R_IsNA(y_val)) return NA_REAL; 
  if (y_val > 0.0) {
    return 0.0;
  }

  double a_val = A(i, t);
  double a_pow = 1.0;
  double nuikt = 0.0;
  int nu_start = nnucum[k];
  int nb_nu = nnu[k];
  for (int po = 0; po < nb_nu; ++po) {
    nuikt += nu[nu_start + po] * a_pow;
    a_pow *= a_val;
  }
  double muikt = 0.0;
  a_pow = 1.0; 
  int beta_start = nbetacum[k];
  int nb_beta = nbeta[k];
  for (int po = 0; po < nb_beta; ++po) {
    muikt += beta[beta_start + po] * a_pow;
    a_pow *= a_val;
  }
  if (nw > 0 && delta.isNotNull() && TCOV.isNotNull() && ndeltacum.isNotNull()) {
    NumericVector vdelta(delta.get());
    IntegerVector ndelta(ndeltacum.get());
    NumericMatrix mTCOV(TCOV.get());
    
    int delta_start = ndelta[k];
    for (int w = 0; w < nw; ++w) {
      muikt += vdelta[delta_start + w] * mTCOV(i, t + w * period);
    }
  }
  double lambdaikt = std::exp(muikt);

  return zk(i, k) / (1.0 + std::exp(-nuikt - lambdaikt));
}
// ----------------------------------------------------------------------------
// Function rate
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double fSikt_cpp(NumericVector pi, NumericVector beta, NumericVector nu,
                 int k, int i, int t, IntegerVector nbeta, IntegerVector nnu,
                 int n, NumericMatrix A, NumericMatrix Y,
                 Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta,
                 int nw, Nullable<IntegerVector> ndeltacum,
                 int period, IntegerVector nbetacum, IntegerVector nnucum) {
  
  double y_val = Y(i, t);

  if (R_IsNA(y_val)) return NA_REAL; 
  if (y_val > 0.0) {
    return 0.0;
  }

  double a_val = A(i, t);
  double a_pow = 1.0;
  double nuikt = 0.0;
  int nu_start = nnucum[k];
  int nb_nu = nnu[k];
  for (int po = 0; po < nb_nu; ++po) {
    nuikt += nu[nu_start + po] * a_pow;
    a_pow *= a_val;
  }
  
  double muikt = 0.0;
  a_pow = 1.0; 
  int beta_start = nbetacum[k];
  int nb_beta = nbeta[k];
  for (int po = 0; po < nb_beta; ++po) {
    muikt += beta[beta_start + po] * a_pow;
    a_pow *= a_val;
  }

  if (nw > 0 && delta.isNotNull() && TCOV.isNotNull() && ndeltacum.isNotNull()) {
    NumericVector vdelta(delta.get());
    IntegerVector ndelta(ndeltacum.get());
    NumericMatrix mTCOV(TCOV.get());
    
    int delta_start = ndelta[k];
    for (int w = 0; w < nw; ++w) {
      muikt += vdelta[delta_start + w] * mTCOV(i, t + w * period);
    }
  }
  
  double lambdaikt = std::exp(muikt);

  return 1.0 / (1.0 + std::exp(-nuikt - lambdaikt));
}
// ----------------------------------------------------------------------------
//  Q function for betak, nuk and deltak given a value k.  The goal is to sum all Qbetaknuk after
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double QbetakZIP_cpp(NumericVector beta, NumericMatrix zk, NumericMatrix Sikt,
                     int k, int nbeta, int nnu, int n, NumericMatrix A,
                     NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                     Nullable<NumericVector> delta, int nw,
                     Nullable<IntegerVector> ndeltacum){
  
  int period = A.ncol();
  double a = 0.0;

  NumericVector deltak;
  NumericMatrix mTCOV;
  if (nw > 0 && delta.isNotNull() && TCOV.isNotNull() && ndeltacum.isNotNull()) {
    NumericVector vdelta(delta.get());
    IntegerVector ndelta(ndeltacum.get());
    deltak = vdelta[Range(ndelta[k], ndelta[k+1]-1)];
    mTCOV = as<NumericMatrix>(TCOV);
  }

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);
    
    if (zik < 1e-12) continue; 
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue; 
      
      double sikt = Sikt(i, t);

      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;

      for (int po = 0; po < nbeta; ++po){
        mu += beta[po] * a_pow;
        a_pow *= a_val;
      }

      if (nw > 0) {
        for (int w = 0; w < nw; ++w){
          mu += deltak[w] * mTCOV(i, t + w * period);
        }
      }

      a += zik * (1.0 - sikt) * (y_val * mu - std::exp(mu));
    }
  }
  
  return a;
}

// [[Rcpp::export]]
double QnukZIP_cpp(NumericVector nu, NumericMatrix zk, NumericMatrix Sikt,
                   int k, int nbeta, int nnu, int n, NumericMatrix A,
                   NumericMatrix Y){
  
  int period = A.ncol();
  double a = 0.0;

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);
    
    if (zik < 1e-12) continue;
    
    double b = 0.0; 
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue;
      
      double sikt = Sikt(i, t);

      double nu_val = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int po = 0; po < nnu; ++po){
        nu_val += nu[po] * a_pow;
        a_pow *= a_val;
      }

      if (nu_val < -100.0) nu_val = -100.0;
      
      double log_term;
      if (nu_val > 0.0) {
        log_term = nu_val + std::log(1.0 + std::exp(-nu_val));
      } else {
        log_term = std::log(1.0 + std::exp(nu_val));
      }

      b += sikt * nu_val - log_term;
    }
    
    a += zik * b;
  }
  
  return a;
}
// [[Rcpp::export]]
double QdeltakZIP_cpp(NumericVector delta, NumericMatrix zk, NumericMatrix Sikt,
                      int k, int nbeta, int nnu, int n, NumericMatrix A,
                      NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                      NumericVector beta, int nw){
  
  if (nw == 0 || TCOV.isNull()) return 0.0;
  
  int period = A.ncol();
  double a = 0.0;
  NumericMatrix mTCOV = as<NumericMatrix>(TCOV);

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);

    if (zik < 1e-12) continue; 
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue; 
      
      double sikt = Sikt(i, t);

      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;

      for (int po = 0; po < nbeta; ++po){
        mu += beta[po] * a_pow;
        a_pow *= a_val;
      }

      for (int w = 0; w < nw; ++w){
        mu += delta[w] * mTCOV(i, t + w * period);
      }
 
      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      a += zik * (1.0 - sikt) * (y_val * mu - std::exp(mu));
    }
  }
  
  return a;
}
// [[Rcpp::export]]
double QbetadeltakZIP_cpp(NumericVector betadelta, NumericMatrix zk, NumericMatrix Sikt,
                          int k, int nbeta, int nnu, int n, NumericMatrix A,
                          NumericMatrix Y, NumericMatrix TCOV, int nw){
  
  int period = A.ncol();
  double a = 0.0;

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);

    if (zik < 1e-12) continue; 
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue; 
      
      double sikt = Sikt(i, t);
      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;

      for (int po = 0; po < nbeta; ++po){
        mu += betadelta[po] * a_pow;
        a_pow *= a_val;
      }

      if (nw > 0) {
        int offset = nbeta;
        for (int w = 0; w < nw; ++w){
          mu += betadelta[offset + w] * TCOV(i, t + w * period);
        }
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      a += zik * (1.0 - sikt) * (y_val * mu - std::exp(mu));
    }
  }
  
  return a;
}
// ----------------------------------------------------------------------------
//  Differential of betak, nuk and deltak Q function
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difQbetakZIP_cpp(NumericVector beta, NumericMatrix zk, NumericMatrix Sikt,
                               int k, int nbeta, int nnu, int n, NumericMatrix A,
                               NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                               Nullable<NumericVector> delta, int nw,
                               Nullable<IntegerVector> ndeltacum){
  
  NumericVector betas(nbeta, 0.0); 
  int period = A.ncol();

  NumericVector deltak;
  NumericMatrix mTCOV;
  if (nw > 0 && delta.isNotNull() && TCOV.isNotNull() && ndeltacum.isNotNull()) {
    NumericVector vdelta(delta.get());
    IntegerVector ndelta(ndeltacum.get());
    deltak = vdelta[Range(ndelta[k], ndelta[k+1]-1)];
    mTCOV = as<NumericMatrix>(TCOV);
  }

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);

    if (zik < 1e-12) continue;
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue;
      
      double sikt = Sikt(i, t);

      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int po = 0; po < nbeta; ++po){
        mu += beta[po] * a_pow;
        a_pow *= a_val;
      }
      
      if (nw > 0) {
        for (int w = 0; w < nw; ++w){
          mu += deltak[w] * mTCOV(i, t + w * period);
        }
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      double base_grad = zik * (1.0 - sikt) * (y_val - std::exp(mu));
      
      if (base_grad == 0.0) continue;
      
      a_pow = 1.0;
      for (int l = 0; l < nbeta; ++l){
        betas[l] += base_grad * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas;
}
// [[Rcpp::export]]
NumericVector difQnukZIP_cpp(NumericVector nu, NumericMatrix zk, NumericMatrix Sikt,
                             int k, int nbeta, int nnu, int n, NumericMatrix A,
                             NumericMatrix Y){
  
  NumericVector nus(nnu, 0.0); 
  int period = A.ncol();

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);

    if (zik < 1e-12) continue;
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue;
      
      double sikt = Sikt(i, t);

      double nu_val = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int po = 0; po < nnu; ++po){
        nu_val += nu[po] * a_pow;
        a_pow *= a_val;
      }

      double rho = 1.0 / (1.0 + std::exp(-nu_val));

      double base_grad = zik * (sikt - rho);
      
      if (base_grad == 0.0) continue;

      a_pow = 1.0;
      for (int l = 0; l < nnu; ++l){
        nus[l] += base_grad * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return nus;
}
// [[Rcpp::export]]
NumericVector difQdeltakZIP_cpp(NumericVector delta, NumericMatrix zk, NumericMatrix Sikt,
                                int k, int nbeta, int nnu, int n, NumericMatrix A,
                                NumericMatrix Y, NumericMatrix TCOV,
                                NumericVector beta, int nw){
  
  NumericVector deltas(nw, 0.0);
  if (nw == 0) return deltas;
  
  int period = A.ncol();

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);
    
    if (zik < 1e-12) continue;
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue;
      
      double sikt = Sikt(i, t);

      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;

      for (int po = 0; po < nbeta; ++po){
        mu += beta[po] * a_pow;
        a_pow *= a_val;
      }

      for (int w = 0; w < nw; ++w){
        mu += delta[w] * TCOV(i, t + w * period);
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      double base_grad = zik * (1.0 - sikt) * (y_val - std::exp(mu));
      
      if (base_grad == 0.0) continue;

      for (int l = 0; l < nw; ++l){
        deltas[l] += base_grad * TCOV(i, t + l * period);
      }
    }
  }
  
  return deltas;
}
// [[Rcpp::export]]
NumericVector difQbetadeltakZIP_cpp(NumericVector betadelta, NumericMatrix zk, NumericMatrix Sikt,
                                    int k, int nbeta, int nnu, int n, NumericMatrix A,
                                    NumericMatrix Y, NumericMatrix TCOV, int nw){

  NumericVector betadeltas(nbeta + nw, 0.0); 
  int period = A.ncol();

  for (int i = 0; i < n; ++i){
    double zik = zk(i, k);
    if (zik < 1e-12) continue;
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);

      if (R_IsNA(y_val)) continue;
      
      double sikt = Sikt(i, t);
      double mu = 0.0;
      double a_val = A(i, t);
      double a_pow = 1.0;

      for (int po = 0; po < nbeta; ++po){
        mu += betadelta[po] * a_pow;
        a_pow *= a_val;
      }

      if (nw > 0) {
        int offset = nbeta;
        for (int w = 0; w < nw; ++w){
          mu += betadelta[offset + w] * TCOV(i, t + w * period);
        }
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      double base_grad = zik * (1.0 - sikt) * (y_val - std::exp(mu));
      
      if (base_grad == 0.0) continue;

      a_pow = 1.0;
      for (int l = 0; l < nbeta; ++l){
        betadeltas[l] += base_grad * a_pow;
        a_pow *= a_val;
      }

      if (nw > 0) {
        int offset = nbeta;
        for (int l = 0; l < nw; ++l){
          betadeltas[offset + l] += base_grad * TCOV(i, t + l * period);
        }
      }
    }
  }
  
  return betadeltas;
}
// ----------------------------------------------------------------------------
//  EM 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMZIP_cpp(NumericVector param, int ng, int nx, int n,
                        IntegerVector nbeta, IntegerVector nnu,
                        NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                        Nullable<NumericMatrix> TCOV, int nw,
                        int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001; 

  IntegerVector nbetacum(nbeta.size() + 1, 0);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);
  
  IntegerVector nnucum(nnu.size() + 1, 0);
  std::partial_sum(nnu.begin(), nnu.end(), nnucum.begin() + 1);
  
  IntegerVector ndeltacum;
  NumericVector pi, beta, nu, delta;

  if (nx == 1){
    pi = param[Range(0,ng-2)];
    beta = param[Range(ng-1,ng+sum(nbeta)-2)];
    nu = param[Range(ng+sum(nbeta)-1, ng+sum(nbeta)+sum(nnu)-2)];
    if (param.length() > ng*nx+sum(nbeta)+sum(nnu)-1){
      delta = param[Range(ng+sum(nbeta)+sum(nnu)-1, param.length()-1)];
      NumericVector deltatmp(ng);
      deltatmp.fill(nw);
      IntegerVector ndeltacumtmp(nw*ng + 1, 0);
      std::partial_sum(deltatmp.begin(), deltatmp.end(), ndeltacumtmp.begin() + 1);
      ndeltacum = ndeltacumtmp;
    }
    pi.push_back(1 - sum(pi));
  }else{
    pi = param[Range(0,ng*nx-1)];
    beta = param[Range(ng*nx,ng*nx+sum(nbeta)-1)];
    nu = param[Range(ng*nx+sum(nbeta), ng*nx+sum(nbeta)+sum(nnu)-1)];
    if (param.length() > ng*nx+sum(nbeta)+sum(nnu)){
      delta = param[Range(ng*nx+sum(nbeta)+sum(nnu), param.length()-1)];
      NumericVector deltatmp(ng);
      deltatmp.fill(nw);
      IntegerVector ndeltacumtmp(nw*ng + 1, 0);
      std::partial_sum(deltatmp.begin(), deltatmp.end(), ndeltacumtmp.begin() + 1);
      ndeltacum = ndeltacumtmp;
    }
  }
  
  vec vparam = join_cols(as<vec>(pi), as<vec>(beta), as<vec>(nu));
  if (nw > 0) vparam = join_cols(vparam, as<vec>(delta));
  
  int tour = 1;
  Rcpp::Environment stats("package:stats");
  Rcpp::Function optim = stats["optim"];

  while (tour < itermax){

    NumericMatrix zk = ftauxZIP_cpp(pi, beta, nu, ng, nbeta, nnu, n, A, Y, TCOV, delta, nw, nx, X);
    
    vec vtmp, vtmpdel, vtmpnu; 

    if (nw == 0){
      for (int k = 0; k < ng; ++k){
        NumericVector betak = beta[Range(nbetacum[k], nbetacum[k+1]-1)];
        NumericVector nuk = nu[Range(nnucum[k], nnucum[k+1]-1)];
        
        NumericMatrix Sikt(n, period);
        for (int i = 0; i < n; ++i){
          for (int t = 0; t < period; ++t){
            Sikt(i, t) = fSikt_cpp(pi, beta, nu, k, i, t, nbeta, nnu, n, A, Y, TCOV, delta, nw, ndeltacum, period, nbetacum, nnucum);
          }
        } 
        
        List tmp = optim(Named("par") = betak, Named("fn") = InternalFunction(&QbetakZIP_cpp),
                         Named("gr") = InternalFunction(&difQbetakZIP_cpp), Named("method") = "BFGS",
                         Named("zk") = zk, Named("Sikt") = Sikt, Named("k") = k,
                         Named("nbeta") = nbeta[k], Named("nnu") = nnu[k], Named("n") = n,
                         Named("A") = A, Named("Y") = Y, Named("TCOV") = TCOV,
                         Named("delta") = delta, Named("nw") = nw, Named("ndeltacum") = ndeltacum,
                         Named("hessian") = 0, Named("control") = List::create(Named("fnscale")=-1));
                         
        List tmpnu = optim(Named("par") = nuk, Named("fn") = InternalFunction(&QnukZIP_cpp),
                           Named("gr") = InternalFunction(&difQnukZIP_cpp), Named("method") = "BFGS",
                           Named("zk") = zk, Named("Sikt") = Sikt, Named("k") = k,
                           Named("nbeta") = nbeta[k], Named("nnu") = nnu[k], Named("n") = n,
                           Named("A") = A, Named("Y") = Y, Named("hessian") = 0,
                           Named("control") = List::create(Named("fnscale")=-1));
                           
        vtmp = join_cols(vtmp, as<vec>(tmp[0]));
        vtmpnu = join_cols(vtmpnu, as<vec>(tmpnu[0]));
      }
    } else {
      for (int k = 0; k < ng; ++k){
        NumericVector betak = beta[Range(nbetacum[k], nbetacum[k+1]-1)];
        NumericVector nuk = nu[Range(nnucum[k], nnucum[k+1]-1)];
        NumericVector deltak = delta[Range(ndeltacum[k], ndeltacum[k+1]-1)];
        
        NumericMatrix Sikt(n, period);
        for (int i = 0; i < n; ++i){
          for (int t = 0; t < period; ++t){
            Sikt(i, t) = fSikt_cpp(pi, beta, nu, k, i, t, nbeta, nnu, n, A, Y, TCOV, delta, nw, ndeltacum, period, nbetacum, nnucum);
          }
        } 
        
        List tmpnu = optim(Named("par") = nuk, Named("fn") = InternalFunction(&QnukZIP_cpp),
                           Named("gr") = InternalFunction(&difQnukZIP_cpp), Named("method") = "BFGS",
                           Named("zk") = zk, Named("Sikt") = Sikt, Named("k") = k,
                           Named("nbeta") = nbeta[k], Named("nnu") = nnu[k], Named("n") = n,
                           Named("A") = A, Named("Y") = Y, Named("hessian") = 0,
                           Named("control") = List::create(Named("fnscale")=-1));

        List tmp = optim(Named("par") = betak, Named("fn") = InternalFunction(&QbetakZIP_cpp),
                         Named("gr") = InternalFunction(&difQbetakZIP_cpp), Named("method") = "BFGS",
                         Named("zk") = zk, Named("Sikt") = Sikt, Named("k") = k,
                         Named("nbeta") = nbeta[k], Named("nnu") = nnu[k], Named("n") = n,
                         Named("A") = A, Named("Y") = Y, Named("TCOV") = TCOV,
                         Named("delta") = delta, Named("nw") = nw, Named("ndeltacum") = ndeltacum,
                         Named("hessian") = 0, Named("control") = List::create(Named("fnscale")=-1));

        List tmpdel = optim(Named("par") = deltak, Named("fn") = InternalFunction(&QdeltakZIP_cpp),
                            Named("gr") = InternalFunction(&difQdeltakZIP_cpp), Named("method") = "BFGS",
                            Named("zk") = zk, Named("Sikt") = Sikt, Named("k") = k,
                            Named("nbeta") = nbeta[k], Named("nnu") = nnu[k], Named("n") = n,
                            Named("A") = A, Named("Y") = Y, Named("TCOV") = TCOV,
                            Named("beta") = betak, Named("nw") = nw, Named("hessian") = 0,
                            Named("control") = List::create(Named("fnscale")=-1));
                            
        vtmpnu = join_cols(vtmpnu, as<vec>(tmpnu[0]));
        vtmp = join_cols(vtmp, as<vec>(tmp[0]));
        vtmpdel = join_cols(vtmpdel, as<vec>(tmpdel[0]));
      }
    }
    
    beta = wrap(vtmp);
    nu = wrap(vtmpnu);
    if (nw > 0) delta = wrap(vtmpdel);
 
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i){
        tmp[i] = sum(zk(_, i));
      }
      pi = tmp / n;
    } else {
      pi = findtheta_cpp(pi, zk, X, n, ng, nx, period, EMIRLS, refgr);
    }

    vec newparam = join_cols(as<vec>(pi), as<vec>(beta), as<vec>(nu));
    if (nw > 0) newparam = join_cols(newparam, as<vec>(delta));
    
    if (max(abs(newparam - vparam)) < prec){
      tour = itermax + 2; 
    }
    ++tour;
    vparam = newparam;
  }
  
  return wrap(vparam);
}

// ----------------------------------------------------------------------------
//  EM IRLS
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMZIPIRLS_cpp(NumericVector param, int ng, int nx, int n,
                            IntegerVector nbeta, IntegerVector nnu,
                            NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                            Nullable<NumericMatrix> TCOVinit, int nw,
                            int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  NumericMatrix TCOV;
  if (TCOVinit.isNotNull()) TCOV = as<NumericMatrix>(TCOVinit);

  IntegerVector nbetacum(nbeta.size() + 1, 0);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);
  IntegerVector nnucum(nnu.size() + 1, 0);
  std::partial_sum(nnu.begin(), nnu.end(), nnucum.begin() + 1);
  
  IntegerVector ndeltacum;
  NumericVector pi, beta, nu, delta;

  if (nx == 1){
    pi = param[Range(0,ng-2)];
    beta = param[Range(ng-1,ng+sum(nbeta)-2)];
    nu = param[Range(ng+sum(nbeta)-1, ng+sum(nbeta)+sum(nnu)-2)];
    if (param.length() > ng*nx+sum(nbeta)+sum(nnu)-1){
      delta = param[Range(ng+sum(nbeta)+sum(nnu)-1, param.length()-1)];
      NumericVector deltatmp(ng);
      deltatmp.fill(nw);
      IntegerVector ndeltacumtmp(nw*ng + 1, 0);
      std::partial_sum(deltatmp.begin(), deltatmp.end(), ndeltacumtmp.begin() + 1);
      ndeltacum = ndeltacumtmp;
    }
    pi.push_back(1-sum(pi));
  }else{
    pi = param[Range(0,ng*nx-1)];
    beta = param[Range(ng*nx,ng*nx+sum(nbeta)-1)];
    nu = param[Range(ng*nx+sum(nbeta), ng*nx+sum(nbeta)+sum(nnu)-1)];
    if (param.length() > ng*nx+sum(nbeta)+sum(nnu)){
      delta = param[Range(ng*nx+sum(nbeta)+sum(nnu), param.length()-1)];
      NumericVector deltatmp(ng);
      deltatmp.fill(nw);
      IntegerVector ndeltacumtmp(nw*ng + 1, 0);
      std::partial_sum(deltatmp.begin(), deltatmp.end(), ndeltacumtmp.begin() + 1);
      ndeltacum = ndeltacumtmp;
    }
  }
  
  vec vparam = join_cols(as<vec>(pi), as<vec>(beta), as<vec>(nu));
  if (nw > 0) vparam = join_cols(vparam, as<vec>(delta));
  
  int tour = 1;

  while (tour < itermax){

    NumericMatrix zk = ftauxZIP_cpp(pi, beta, nu, ng, nbeta, nnu, n, A, Y, TCOVinit, delta, nw, nx, X);
    
    vec newbeta, newnu, newdelta;
 
    for (int k = 0; k < ng; ++k){
      
      NumericVector sub_beta = beta[Range(nbetacum[k], nbetacum[k+1]-1)];
      vec betaIRLS = as<vec>(sub_beta);
      
      NumericVector sub_nu = nu[Range(nnucum[k], nnucum[k+1]-1)];
      vec nuIRLS = as<vec>(sub_nu);
      
      vec deltaIRLS;
      if (nw > 0) {
        NumericVector sub_delta = delta[Range(ndeltacum[k], ndeltacum[k+1]-1)];
        deltaIRLS = as<vec>(sub_delta);
      }

      int N_obs = n * period;
      mat X_nu(N_obs, nnu[k], arma::fill::zeros);
      mat X_beta(N_obs, nbeta[k], arma::fill::zeros);
      mat X_delta; if(nw > 0) X_delta.zeros(N_obs, nw);
      
      vec S_vec(N_obs);
      vec Z_vec(N_obs);
      vec Y_vec(N_obs);
      
      for (int i = 0; i < n; ++i){
 
        NumericVector pi_i(ng);
        if (nx == 1) {
          pi_i = pi;
        } else {
          double sum_exp = 0.0;
          for (int g = 0; g < ng; ++g) {
            double logit_val = 0.0;
            for (int x = 0; x < nx; ++x) {
              logit_val += X(i, x) * pi[g * nx + x]; 
            }
            pi_i[g] = std::exp(logit_val);
            sum_exp += pi_i[g];
          }
          for (int g = 0; g < ng; ++g) {
            pi_i[g] /= sum_exp;
          }
        }
        
        for (int t = 0; t < period; ++t){
          int idx = i * period + t;
          Z_vec[idx] = zk(i, k);
          Y_vec[idx] = Y(i, t);
          
          S_vec[idx] = fSikt_cpp(pi_i, beta, nu, k, i, t, nbeta, nnu, n, A, Y, TCOVinit, delta, nw, ndeltacum, period, nbetacum, nnucum);
          
          double a_val = A(i, t);
          double a_pow = 1.0;
          for (int po = 0; po < nnu[k]; ++po){ X_nu(idx, po) = a_pow; a_pow *= a_val; }
          
          a_pow = 1.0;
          for (int po = 0; po < nbeta[k]; ++po){ X_beta(idx, po) = a_pow; a_pow *= a_val; }
          
          if (nw > 0){
            for (int w = 0; w < nw; ++w) X_delta(idx, w) = TCOV(i, t + w * period);
          }
        }
      }

      mat M_mat;
      vec paramIRLS;
      if (nw > 0) {
        M_mat = arma::join_rows(X_beta, X_delta);
        paramIRLS = arma::join_cols(betaIRLS, deltaIRLS);
      } else {
        M_mat = X_beta;
        paramIRLS = betaIRLS;
      }
      
      double err = 1.0;
      int stop = 0;

      while(err > 1e-6 && stop < 300){
        stop++;
        
        vec pred_nu = X_nu * nuIRLS;
        vec pred_M = M_mat * paramIRLS;
        
        vec W_nu_final(N_obs, arma::fill::zeros);
        vec Z_nu_adj(N_obs, arma::fill::zeros);
        vec W_M_final(N_obs, arma::fill::zeros);
        vec Z_M_adj(N_obs, arma::fill::zeros);
        
        for (int idx = 0; idx < N_obs; ++idx){
          double zik = Z_vec[idx];
          if (zik < 1e-12) continue;
          
          double sikt = S_vec[idx];
          if (std::isnan(sikt)) sikt = 0.0;

          double eta_nu = pred_nu[idx];

          if (eta_nu > 20.0) eta_nu = 20.0; 
          if (eta_nu < -20.0) eta_nu = -20.0;
          
          double rhoikt = 1.0 / (1.0 + std::exp(-eta_nu)); 
          double var_nu = rhoikt * (1.0 - rhoikt);

          if (var_nu < 1e-4) var_nu = 1e-4; 
          
          W_nu_final[idx] = zik * var_nu;

          double gradient_part = (sikt - rhoikt) / var_nu;
          if (gradient_part > 10.0) gradient_part = 10.0;
          if (gradient_part < -10.0) gradient_part = -10.0;
          
          Z_nu_adj[idx] = eta_nu + gradient_part;

          double mu = pred_M[idx];
          if (mu > 50.0) mu = 50.0;
          if (mu < -50.0) mu = -50.0;
          
          double lambdaikt = std::exp(mu);
          double p_poisson = 1.0 - sikt;
          if (p_poisson < 0.0) p_poisson = 0.0;
          
          W_M_final[idx] = p_poisson * zik * lambdaikt;
          
          double z_m_grad = Y_vec[idx]/lambdaikt - 1.0;
          if (z_m_grad > 50.0) z_m_grad = 50.0;
          if (z_m_grad < -50.0) z_m_grad = -50.0;
          Z_M_adj[idx] = mu + z_m_grad;
        }

        vec sqrt_W_nu = arma::sqrt(W_nu_final);
        mat X_nu_w = X_nu; X_nu_w.each_col() %= sqrt_W_nu;
        vec Y_nu_w = Z_nu_adj % sqrt_W_nu;
        
        mat H_nu = X_nu_w.t() * X_nu_w;
        vec g_nu = X_nu_w.t() * Y_nu_w;

        H_nu.diag() += 1e-4; 
        
        vec newnuIRLS;
        if (!arma::solve(newnuIRLS, H_nu, g_nu)) {
          newnuIRLS = arma::pinv(H_nu) * g_nu;
        }

        vec sqrt_W_M = arma::sqrt(W_M_final);
        mat M_w = M_mat; M_w.each_col() %= sqrt_W_M;
        vec Y_M_w = Z_M_adj % sqrt_W_M;
        
        mat H_M = M_w.t() * M_w;
        vec g_M = M_w.t() * Y_M_w;
        H_M.diag() += 1e-6; 
        
        vec newparamIRLS;
        if (!arma::solve(newparamIRLS, H_M, g_M)) {
          newparamIRLS = arma::pinv(H_M) * g_M;
        }
        
        err = arma::max(arma::abs(nuIRLS - newnuIRLS));
        err = std::max(err, arma::max(arma::abs(paramIRLS - newparamIRLS)));
        
        nuIRLS = newnuIRLS;
        paramIRLS = newparamIRLS;
      }
      
      for (int po = 0; po < nbeta[k]; ++po) betaIRLS[po] = paramIRLS[po];
      if (nw > 0) {
        for (int w = 0; w < nw; ++w) deltaIRLS[w] = paramIRLS[nbeta[k] + w];
      }
      
      newbeta = join_cols(newbeta, betaIRLS);
      newnu = join_cols(newnu, nuIRLS);
      if(nw > 0) newdelta = join_cols(newdelta, deltaIRLS);
    }

    vec newpi;
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i) tmp[i] = sum(zk(_, i));
      newpi = as<vec>(tmp) / n;
    }else{
      newpi = as<vec>(findtheta_cpp(pi, zk, X, n, ng, nx, period, EMIRLS, refgr));
    }
    
    vec newparam = join_cols(newpi, newbeta, newnu);
    if(nw > 0) newparam = join_cols(newparam, newdelta);
    
    if (max(abs(newparam - vparam)) < prec){
      tour = itermax + 2;
    }
    ++tour;
    vparam = newparam;
    
    pi = wrap(newpi);
    beta = wrap(newbeta);
    nu = wrap(newnu);
    if(nw > 0) delta = wrap(newdelta);
  }
  
  return wrap(vparam);
}
