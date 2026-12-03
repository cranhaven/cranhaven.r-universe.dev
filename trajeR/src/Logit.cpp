#include "CommonFunction.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]

// ----------------------------------------------------------------------------
// gk Logit
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double gkLOGIT_cpp(List beta, int i, int k, IntegerVector nbeta,
                   NumericMatrix A, NumericMatrix Y,
                   Nullable<NumericMatrix> TCOV, Nullable<List> delta, int nw){
  
  int period = A.ncol();
  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double res = 1.0;
  
  for (int t = 0; t < period; ++t){
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)){
      double mu = muikt[t];

      if (y_val == 1.0) {
        res *= 1.0 / (1.0 + std::exp(-mu));
      } 
      else if (y_val == 0.0) {
        res *= 1.0 / (1.0 + std::exp(mu));
      } 
      else {
        double p0 = 1.0 / (1.0 + std::exp(mu));
        double p1 = 1.0 - p0;
        res *= std::pow(p1, y_val) * std::pow(p0, 1.0 - y_val);
      }
    }
  }
  
  return res;
}
// ----------------------------------------------------------------------------
// dif likelihood theta
// ----------------------------------------------------------------------------
double gkLOGIT_cpp(List beta, int i, int k, IntegerVector nbeta, NumericMatrix A, 
                   NumericMatrix Y, Nullable<NumericMatrix> TCOV, Nullable<List> delta, int nw);

// [[Rcpp::export]]
NumericVector difLthetakLOGIT_cpp(NumericVector theta, List beta, Nullable<List> delta,
                                  int k, int ng, int nx, int n, IntegerVector nbeta,
                                  NumericMatrix A, NumericMatrix Y, NumericMatrix X,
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
      gk[s] = gkLOGIT_cpp(beta, i, s, nbeta, A, Y, TCOV, delta, nw);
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
NumericVector difLbetakLOGIT_cpp(NumericVector theta, List beta, Nullable<List> delta,
                                 int k, int ng, int nx, int n, IntegerVector nbeta,
                                 NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                                 Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  NumericVector betas(nbeta[k], 0.0); 
  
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
      gk[s] = gkLOGIT_cpp(beta, i, s, nbeta, A, Y, TCOV, delta, nw);
      so += pi_vec[s] * gk[s];
    }

    if (so == 0.0) continue;
    double tau_ik = (pi_vec[k] * gk[k]) / so;
    
    if (tau_ik == 0.0) continue; 
    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double mu = muikt[t];
      double p_it = 1.0 / (1.0 + std::exp(-mu));

      double grad_mu = y_val - p_it;
      double term = tau_ik * grad_mu;
      
      if (term == 0.0) continue;

      double a_pow = 1.0;
      double a_val = A(i, t);
      
      for (int l = 0; l < nbeta[k]; ++l){
        betas[l] += term * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas; 
}
// ----------------------------------------------------------------------------
// dif likelihood deltak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLdeltakLOGIT_cpp(NumericVector theta, List beta, Nullable<List> delta,
                                  int k, int ng, int nx, int n, IntegerVector nbeta,
                                  NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                                  Nullable<NumericMatrix> initTCOV, int nw){
  
  NumericVector deltas(nw, 0.0);
  
  if (nw == 0 || initTCOV.isNull()) return deltas;
  
  NumericMatrix TCOV(initTCOV);
  int period = A.ncol();
  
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
      gk[s] = gkLOGIT_cpp(beta, i, s, nbeta, A, Y, initTCOV, delta, nw);
      so += pi_vec[s] * gk[s];
    }
    
    if (so == 0.0) continue;
    double tau_ik = (pi_vec[k] * gk[k]) / so;
    
    if (tau_ik == 0.0) continue; 

    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, initTCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double mu = muikt[t];
      double p_it = 1.0 / (1.0 + std::exp(-mu));

      double grad_mu = y_val - p_it;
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
// dif likelihood 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLLOGIT_cpp(NumericVector param, int ng, int nx, int n, IntegerVector nbeta,
                            NumericMatrix A, NumericMatrix Y, NumericMatrix X,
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
    for (int j = 0; j < nb; ++j){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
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

  int out_size = ((ng - 1) * nx) + sum(nbeta) + (nw > 0 ? ng * nw : 0);
  NumericVector out(out_size);
  int out_idx = 0;

  for (int k = 1; k < ng; ++k){
    NumericVector tmp = difLthetakLOGIT_cpp(theta, betaL, deltaL, k, ng, nx, n, nbeta, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i){
      out[out_idx++] = tmp[i];
    }
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp =  difLbetakLOGIT_cpp(theta, betaL, deltaL, k, ng, nx, n, nbeta, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i){
      out[out_idx++] = tmp[i];
    }
  }

  if (nw > 0){
    for (int k = 0; k < ng; ++k){
      NumericVector tmp =  difLdeltakLOGIT_cpp(theta, betaL, deltaL, k, ng, nx, n, nbeta, A, Y, X, TCOV, nw);
      for (int i = 0; i < tmp.length(); ++i){
        out[out_idx++] = tmp[i];
      }
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Likelihood 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodLOGIT_cpp(NumericVector param, int ng, int nx, int n, IntegerVector nbeta,
                           NumericMatrix A, NumericMatrix Y, NumericMatrix X,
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
    for (int j = 0; j < nb; ++j){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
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
        a += pi_is * gkLOGIT_cpp(betaL, i, s, nbeta, A, Y, TCOV, deltaL, nw);
      }
    }

    out += std::log(a);
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Function rate
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericMatrix ftauxLOGIT_cpp(NumericVector pi, NumericVector beta, int ng, IntegerVector nbeta, int n,
                             NumericMatrix A, NumericMatrix Y, Nullable<NumericMatrix> TCOV,
                             Nullable<NumericVector> delta, int nw, int nx, NumericMatrix X){
  

  List betaL(ng);
  int ind_beta = 0;
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++){
      tmp[j] = beta[ind_beta++];
    }
    betaL[i] = tmp;
  }
  
  List deltaL(ng);
  if (delta.isNotNull() && nw > 0){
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
  
  NumericMatrix mtmp(n, ng);
  std::vector<double> pi_vec(ng);
  std::vector<double> vtmp(ng);
  

  if (nx == 1) {
    for (int k = 0; k < ng; ++k) pi_vec[k] = pi[k];
  }
  
  for (int i = 0; i < n; ++i){

    if (nx > 1) {
      double max_tmp = -INFINITY;
      for (int k = 0; k < ng; ++k){
        double tmp = 0.0;
        int offset = k * nx;
        for (int ind = 0; ind < nx; ++ind){

          tmp += pi[offset + ind] * X(i, ind); 
        }
        vtmp[k] = tmp;
        if (tmp > max_tmp) max_tmp = tmp;
      }
      
      double sum_pi = 0.0;
      for (int k = 0; k < ng; ++k){
        vtmp[k] = std::exp(vtmp[k] - max_tmp);
        sum_pi += vtmp[k];
      }
      
      for (int k = 0; k < ng; ++k){
        pi_vec[k] = vtmp[k] / sum_pi;
      }
    }

    double s = 0.0;
    for (int k = 0; k < ng; ++k){
      if (pi_vec[k] > 0.0) {
        mtmp(i, k) = pi_vec[k] * gkLOGIT_cpp(betaL, i, k, nbeta, A, Y, TCOV, deltaL, nw);
        s += mtmp(i, k);
      } else {
        mtmp(i, k) = 0.0;
      }
    } 

    if (s > 0.0) {
      for (int k = 0; k < ng; ++k) {
        mtmp(i, k) /= s; 
      }
    } else {

      double unif = 1.0 / ng;
      for (int k = 0; k < ng; ++k) {
        mtmp(i, k) = unif;
      }
    }
  }
  
  return mtmp;
}
// ----------------------------------------------------------------------------
// Q function for betak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double QbetakLOGIT_cpp(NumericVector betak, NumericMatrix taux, int k, int n, int ng,
                       IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                       Nullable<NumericMatrix> TCOV, Nullable<NumericVector> deltainit, int nw){
  
  int period = A.ncol();
  double a = 0.0;
  
  NumericVector deltak;
  NumericMatrix mTCOV;
  if (nw > 0 && deltainit.isNotNull()){
    NumericVector delta(deltainit.get());
    deltak = delta[Range(k * nw, (k + 1) * nw - 1)];
    mTCOV = as<NumericMatrix>(TCOV);
  }
  
  int nb = nbeta[k];
  
  for (int i = 0; i < n; ++i){
    double tau_ik = taux(i, k);
    if (tau_ik < 1e-12) continue; 
    
    double b = 0.0;
    for (int s = 0; s < period; ++s){
      double y_val = Y(i, s);
      if (R_IsNA(y_val)) continue; 
      
      double mu = 0.0;
      double a_val = A(i, s);
      double a_pow = 1.0;
      
      for (int po = 0; po < nb; ++po){
        mu += betak[po] * a_pow;
        a_pow *= a_val;
      }
      
      if (nw > 0){
        for (int w = 0; w < nw; ++w){
          mu += deltak[w] * mTCOV(i, s + w * period);
        }
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;

      double log_term;
      if (mu > 0.0) {
        log_term = mu + std::log(1.0 + std::exp(-mu));
      } else {
        log_term = std::log(1.0 + std::exp(mu));
      }
      
      b += y_val * mu - log_term;
    }
    a += tau_ik * b;
  }
  return a;
}
// ----------------------------------------------------------------------------
// Q function for deltak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double QdeltakLOGIT_cpp(NumericVector deltak, NumericMatrix taux, int k, int n, int ng,
                        IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                        Nullable<NumericMatrix> TCOV, NumericVector beta, int nw){
  
  int period = A.ncol();
  double a = 0.0;
  
  int offset = 0;
  for (int g = 0; g < k; ++g) offset += nbeta[g];
  int nb = nbeta[k];
  NumericVector betak(nb);
  for (int j = 0; j < nb; ++j) betak[j] = beta[offset + j];
  
  NumericMatrix mTCOV;
  if (nw > 0 && TCOV.isNotNull()) mTCOV = as<NumericMatrix>(TCOV);
  
  for (int i = 0; i < n; ++i){
    double tau_ik = taux(i, k);
    if (tau_ik < 1e-12) continue;
    
    double b = 0.0;
    for (int s = 0; s < period; ++s){
      double y_val = Y(i, s);
      if (R_IsNA(y_val)) continue;
      
      double mu = 0.0;
      double a_val = A(i, s);
      double a_pow = 1.0;
      
      for (int po = 0; po < nb; ++po){
        mu += betak[po] * a_pow;
        a_pow *= a_val;
      }
      
      if (nw > 0){
        for (int w = 0; w < nw; ++w){
          mu += deltak[w] * mTCOV(i, s + w * period);
        }
      }

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;
      
      double log_term;
      if (mu > 0.0) {
        log_term = mu + std::log(1.0 + std::exp(-mu));
      } else {
        log_term = std::log(1.0 + std::exp(mu));
      }
      
      b += y_val * mu - log_term;
    }
    a += tau_ik * b;
  }
  return a;
}
// ----------------------------------------------------------------------------
// Differential of betak Q function
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difQbetakLOGIT_cpp(NumericVector betak, NumericMatrix taux, int k, int n, int ng,
                                 IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                                 Nullable<NumericMatrix> TCOV, Nullable<NumericVector> deltainit, int nw){
  
  int period = A.ncol();
  int nb = nbeta[k];
  NumericVector betas(nb, 0.0);
  NumericVector deltak;
  NumericMatrix mTCOV;
  if (nw > 0 && deltainit.isNotNull()){
    NumericVector delta(deltainit.get());
    deltak = delta[Range(k * nw, (k + 1) * nw - 1)]; 
    mTCOV = as<NumericMatrix>(TCOV);
  }

  for (int i = 0; i < n; ++i){
    double tau_ik = taux(i, k);

    if (tau_ik < 1e-12) continue; 
    
    for (int s = 0; s < period; ++s){
      double y_val = Y(i, s);

      if (R_IsNA(y_val)) continue; 

      double mu = 0.0;
      double a_val = A(i, s);
      double a_pow = 1.0;
      
      for (int po = 0; po < nb; ++po){
        mu += betak[po] * a_pow;
        a_pow *= a_val;
      }
      
      if (nw > 0){
        for (int w = 0; w < nw; ++w){
          mu += deltak[w] * mTCOV(i, s + w * period);
        }
      }

      double p_is = 1.0 / (1.0 + std::exp(-mu)); 
      double term = tau_ik * (y_val - p_is);
      
      if (term == 0.0) continue;

      a_pow = 1.0;
      for (int l = 0; l < nb; ++l){
        betas[l] += term * a_pow;
        a_pow *= a_val;
      }
    }
  } 
  
  return betas;
}
// ----------------------------------------------------------------------------
// Differential of deltak Q function
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difQdeltakLOGIT_cpp(NumericVector deltak, NumericMatrix taux, int k, int n, int ng,
                                  IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                                  NumericMatrix TCOV, NumericVector beta, int nw){
  
  NumericVector deltas(nw, 0.0); 
  
  if (nw == 0) return deltas;
  
  int period = A.ncol();

  int offset = 0;
  for (int g = 0; g < k; ++g) offset += nbeta[g];
  int nb = nbeta[k];
  NumericVector betak(nb);
  for (int po = 0; po < nb; ++po) betak[po] = beta[offset + po];

  for (int i = 0; i < n; ++i){
    double tau_ik = taux(i, k);

    if (tau_ik < 1e-12) continue; 
    
    for (int s = 0; s < period; ++s){
      double y_val = Y(i, s);

      if (R_IsNA(y_val)) continue; 

      double mu = 0.0;
      double a_val = A(i, s);
      double a_pow = 1.0;
      
      for (int po = 0; po < nb; ++po){
        mu += betak[po] * a_pow;
        a_pow *= a_val;
      }
 
      for (int w = 0; w < nw; ++w){
        mu += deltak[w] * TCOV(i, s + w * period);
      }

      double p_is = 1.0 / (1.0 + std::exp(-mu)); 
      double term = tau_ik * (y_val - p_is);
      
      if (term == 0.0) continue;

      for (int l = 0; l < nw; ++l){
        deltas[l] += term * TCOV(i, s + l * period);
      }
    }
  } 
  
  return deltas;
}
// ----------------------------------------------------------------------------
// Q function for beta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double QbetaLOGIT_cpp(NumericVector beta, NumericMatrix taux, int n, int ng,
                      IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                      Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta, int nw){
  
  double a = 0.0;
  int offset = 0; 
  
  for (int k = 0; k < ng; ++k){
    int nb = nbeta[k];

    NumericVector betak(nb);
    for(int j = 0; j < nb; ++j){
      betak[j] = beta[offset + j];
    }
    offset += nb; 

    a += QbetakLOGIT_cpp(betak, taux, k, n, ng, nbeta, A, Y, TCOV, delta, nw);
  }
  
  return a;
}
// ----------------------------------------------------------------------------
// differential of Q beta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difQbetaLOGIT_cpp(NumericVector beta, NumericMatrix taux, int n, int ng,
                                IntegerVector nbeta, NumericMatrix A, NumericMatrix Y,
                                Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta, int nw){

  int total_beta = 0;
  for (int k = 0; k < ng; ++k) total_beta += nbeta[k];
  
  NumericVector res(total_beta); 
  int offset = 0;

  for (int k = 0; k < ng; ++k){
    int nb = nbeta[k];

    NumericVector betak(nb);
    for(int j = 0; j < nb; ++j){
      betak[j] = beta[offset + j];
    }

    NumericVector tmp = difQbetakLOGIT_cpp(betak, taux, k, n, ng, nbeta, A, Y, TCOV, delta, nw);

    for(int j = 0; j < nb; ++j){
      res[offset + j] = tmp[j];
    }
    
    offset += nb;
  }
  
  return res;
}

// ----------------------------------------------------------------------------
// 
// Algorithm EM
//
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodEMLOGIT_cpp(int n, int ng, IntegerVector nbeta, NumericVector beta,
                             NumericVector pi, NumericMatrix A, NumericMatrix Y,
                             Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta, int nw){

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
        a += pi[s] * gkLOGIT_cpp(betaL, i, s, nbeta, A, Y, TCOV, deltaL, nw);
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
// EM
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMLOGIT_cpp(NumericVector param, int ng, int nx, int n, IntegerVector nbeta,
                          NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                          Nullable<NumericMatrix> TCOV, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  int sum_nbeta = sum(nbeta);

  NumericVector pi(ng * nx);
  NumericVector beta(sum_nbeta);
  NumericVector delta;
  if (nw > 0) delta = NumericVector(ng * nw);
  
  int param_idx = 0;
  if (nx == 1) {
    for (int i = 0; i < ng - 1; ++i) pi[i] = param[param_idx++];
    double sum_pi = 0.0;
    for (int i = 0; i < ng - 1; ++i) sum_pi += pi[i];
    pi[ng - 1] = 1.0 - sum_pi;
  } else {
    param_idx = (ng - 1) * nx;
    for (int i = 0; i < (ng - 1) * nx; ++i) pi[nx + i] = param[i];
  }
  
  for (int i = 0; i < sum_nbeta; ++i) beta[i] = param[param_idx++];
  if (nw > 0) {
    for (int i = 0; i < ng * nw; ++i) delta[i] = param[param_idx++];
  }

  Rcpp::Environment stats("package:stats");
  Rcpp::Function optim = stats["optim"];
  List optim_control = List::create(Named("fnscale") = -1);

  int tour = 1;
  while (tour < itermax){

    NumericMatrix taux = ftauxLOGIT_cpp(pi, beta, ng, nbeta, n, A, Y, TCOV, delta, nw, nx, X);
 
    NumericVector newbeta(sum_nbeta);
    int offset_beta = 0;
    
    for (int k = 0; k < ng; ++k){
      int nb = nbeta[k];
      NumericVector betak(nb);
      for (int j = 0; j < nb; ++j) betak[j] = beta[offset_beta + j];
      
      List tmp = optim(Rcpp::_["par"] = betak,
                       Rcpp::_["fn"] = Rcpp::InternalFunction(&QbetakLOGIT_cpp),
                       Rcpp::_["gr"] = Rcpp::InternalFunction(&difQbetakLOGIT_cpp),
                       Rcpp::_["method"] = "BFGS",
                       Rcpp::_["taux"] = taux, Rcpp::_["k"] = k, Rcpp::_["n"] = n,
                       Rcpp::_["ng"] = ng, Rcpp::_["nbeta"] = nbeta, Rcpp::_["A"] = A,
                       Rcpp::_["Y"] = Y, Rcpp::_["TCOV"] = TCOV, 
                       Rcpp::_["deltainit"] = delta,
                       Rcpp::_["nw"] = nw, Rcpp::_["hessian"] = 0,
                       Rcpp::_["control"] = optim_control);
      
      NumericVector opt_betak = tmp[0];
      for (int j = 0; j < nb; ++j) newbeta[offset_beta + j] = opt_betak[j];
      offset_beta += nb;
    }

    NumericVector newdelta;
    if (nw > 0){
      newdelta = NumericVector(ng * nw);
      for (int k = 0; k < ng; ++k){
        NumericVector deltak(nw);
        for (int j = 0; j < nw; ++j) deltak[j] = delta[k * nw + j]; 
        
        List tmp = optim(Rcpp::_["par"] = deltak,
                         Rcpp::_["fn"] = Rcpp::InternalFunction(&QdeltakLOGIT_cpp),
                         Rcpp::_["gr"] = Rcpp::InternalFunction(&difQdeltakLOGIT_cpp),
                         Rcpp::_["method"] = "BFGS",
                         Rcpp::_["taux"] = taux, Rcpp::_["k"] = k, Rcpp::_["n"] = n,
                         Rcpp::_["ng"] = ng, Rcpp::_["nbeta"] = nbeta, Rcpp::_["A"] = A,
                         Rcpp::_["Y"] = Y, Rcpp::_["TCOV"] = TCOV, 
                         Rcpp::_["beta"] = beta,
                         Rcpp::_["nw"] = nw, Rcpp::_["hessian"] = 0,
                         Rcpp::_["control"] = optim_control);
        
        NumericVector opt_deltak = tmp[0];
        for (int j = 0; j < nw; ++j) newdelta[k * nw + j] = opt_deltak[j];
      }
    }
 
    NumericVector newpi;
    if (nx == 1){
      newpi = NumericVector(ng);
      for (int i = 0; i < ng; ++i){
        double sum_tau = 0.0;
        for(int r = 0; r < n; ++r) sum_tau += taux(r, i);
        newpi[i] = sum_tau / n;
      }
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    bool converged = true;
    for(int i = 0; i < newpi.length(); ++i) if(std::abs(newpi[i] - pi[i]) >= prec) converged = false;
    for(int i = 0; i < newbeta.length(); ++i) if(std::abs(newbeta[i] - beta[i]) >= prec) converged = false;
    if (nw > 0) {
      for(int i = 0; i < newdelta.length(); ++i) if(std::abs(newdelta[i] - delta[i]) >= prec) converged = false;
    }
    
    if (converged) tour = itermax + 2; 
    
    ++tour;
    beta = newbeta;
    if (nw > 0) delta = newdelta;
    pi = newpi;
  }

  int final_size = (nx == 1 ? ng : ng * nx) + sum_nbeta + (nw > 0 ? ng * nw : 0);
  NumericVector final_param(final_size);
  int idx = 0;

  for(int i = 0; i < pi.length(); ++i) final_param[idx++] = pi[i];
  
  for(int i = 0; i < sum_nbeta; ++i) final_param[idx++] = beta[i];
  
  if (nw > 0) {
    for(int i = 0; i < ng * nw; ++i) final_param[idx++] = delta[i];
  }
  
  return final_param;
}
// ----------------------------------------------------------------------------
// EM  IRLS
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMLOGITIRLS_cpp(NumericVector param, int ng, int nx, int n, IntegerVector nbeta,
                              NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                              Nullable<NumericMatrix> TCOVinit, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 1e-6;
  int sum_nbeta = sum(nbeta);
  int n_obs = n * period; 
  
  NumericVector pi(ng * nx);
  NumericVector beta(sum_nbeta);
  NumericVector delta;
  if (nw > 0) delta = NumericVector(ng * nw);
  NumericMatrix TCOV;
  if (nw > 0 && TCOVinit.isNotNull()) TCOV = as<NumericMatrix>(TCOVinit);

  int param_idx = 0;
  if (nx == 1) {
    for (int i = 0; i < ng - 1; ++i) pi[i] = param[param_idx++];
    double sum_pi = 0.0;
    for (int i = 0; i < ng - 1; ++i) sum_pi += pi[i];
    pi[ng - 1] = 1.0 - sum_pi;
  } else {
    param_idx = (ng - 1) * nx;
    for (int i = 0; i < (ng - 1) * nx; ++i) pi[nx + i] = param[i];
  }
  for (int i = 0; i < sum_nbeta; ++i) beta[i] = param[param_idx++];
  if (nw > 0) {
    for (int i = 0; i < ng * nw; ++i) delta[i] = param[param_idx++];
  }
  
  int tour = 1;
  while (tour < itermax){

    NumericMatrix taux = ftauxLOGIT_cpp(pi, beta, ng, nbeta, n, A, Y, TCOVinit, delta, nw, nx, X);

    NumericVector newbeta(sum_nbeta);
    NumericVector newdelta;
    if (nw > 0) newdelta = NumericVector(ng * nw);
    
    int offset_beta = 0;
    
    for (int k = 0; k < ng; ++k){
      int nb = nbeta[k];

      vec betaIRLS(nb);
      for(int j = 0; j < nb; ++j) betaIRLS[j] = beta[offset_beta + j];
      
      vec deltaIRLS;
      if (nw > 0) {
        deltaIRLS = vec(nw);
        for(int j = 0; j < nw; ++j) deltaIRLS[j] = delta[k * nw + j];
      }

      mat X_mat(n_obs, nb, arma::fill::zeros);
      mat W_mat;
      if (nw > 0) W_mat = mat(n_obs, nw, arma::fill::zeros);
      
      for (int i = 0; i < n; ++i){
        for (int t = 0; t < period; ++t){
          int row_idx = i * period + t;
          double a_val = A(i, t);
          double a_pow = 1.0;
          for (int kk = 0; kk < nb; ++kk){
            X_mat(row_idx, kk) = a_pow;
            a_pow *= a_val;
          }
          if (nw > 0){
            for (int kk = 0; kk < nw; ++kk){
              W_mat(row_idx, kk) = TCOV(i, t + kk * period); 
            }
          }
        }
      }

      mat M_mat;
      vec paramIRLS;
      if (nw > 0) {
        M_mat = arma::join_rows(X_mat, W_mat);
        paramIRLS = arma::join_cols(betaIRLS, deltaIRLS);
      } else {
        M_mat = X_mat;
        paramIRLS = betaIRLS;
      }

      double err = 1.0;
      int stop = 0;
      
      while(err > prec && stop < 300){
        stop++;
        
        vec W_weights(n_obs, arma::fill::zeros); 
        vec Z(n_obs, arma::fill::zeros);       
        
        for (int i = 0; i < n; ++i){
          double tau_ik = taux(i, k);
          if (tau_ik < 1e-12) continue; 
          
          for (int t = 0; t < period; ++t){
            double y_val = Y(i, t);
            if (R_IsNA(y_val)) continue; 
            
            int row_idx = i * period + t;

            double mu = arma::dot(M_mat.row(row_idx), paramIRLS);
            //if (nw > 0) mu += dot(W_mat.row(row_idx), deltaIRLS);
            if (mu > 100.0) mu = 100.0;
            if (mu < -100.0) mu = -100.0;
            
            double rho = 1.0 / (1.0 + std::exp(-mu));
            double var = rho * (1.0 - rho);
            
            if (var < 1e-6) var = 1e-6; 
            
            W_weights[row_idx] = tau_ik * var;
            Z[row_idx] = mu + (y_val - rho) / var;
          }
        }

        vec sqrt_W = arma::sqrt(W_weights);
        mat M_w = M_mat;
        M_w.each_col() %= sqrt_W; 
        
        vec Z_w = Z % sqrt_W;
        
        mat H = M_w.t() * M_w;       
        vec g = M_w.t() * Z_w;       
        H.diag() += 1e-8; 
        
        vec new_paramIRLS;
        if (!arma::solve(new_paramIRLS, H, g)) {
          new_paramIRLS = arma::pinv(H) * g; 
        }
        
        err = arma::max(arma::abs(new_paramIRLS - paramIRLS));
        paramIRLS = new_paramIRLS;
      }

      for (int j = 0; j < nb; ++j) newbeta[offset_beta + j] = paramIRLS[j];
      offset_beta += nb;
      
      if (nw > 0){
        for (int j = 0; j < nw; ++j) newdelta[k * nw + j] = paramIRLS[nb + j];
      }
    }

    NumericVector newpi;
    if (nx == 1){
      newpi = NumericVector(ng);
      for (int i = 0; i < ng; ++i){
        double sum_tau = 0.0;
        for(int r = 0; r < n; ++r) sum_tau += taux(r, i);
        newpi[i] = sum_tau / n;
      }
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    bool converged = true;
    for(int i = 0; i < newpi.length(); ++i) if(std::abs(newpi[i] - pi[i]) >= prec) converged = false;
    for(int i = 0; i < newbeta.length(); ++i) if(std::abs(newbeta[i] - beta[i]) >= prec) converged = false;
    if (nw > 0) {
      for(int i = 0; i < newdelta.length(); ++i) if(std::abs(newdelta[i] - delta[i]) >= prec) converged = false;
    }
    
    if (converged) tour = itermax + 2; 
    
    ++tour;
    beta = newbeta;
    if (nw > 0) delta = newdelta;
    pi = newpi;
  }

  int final_size = (nx == 1 ? ng : ng * nx) + sum_nbeta + (nw > 0 ? ng * nw : 0);
  NumericVector final_param(final_size);
  int idx = 0;
  
  for(int i = 0; i < pi.length(); ++i) final_param[idx++] = pi[i];
  for(int i = 0; i < sum_nbeta; ++i) final_param[idx++] = beta[i];
  
  if (nw > 0) {
    for(int i = 0; i < ng * nw; ++i) final_param[idx++] = delta[i];
  }
  
  return final_param;
}
