#include "CommonFunction.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]

// ----------------------------------------------------------------------------
// gk Beta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double gkBETA_cpp(List beta,
                  List phi,
                  int i,
                  int k,
                  IntegerVector nbeta,
                  IntegerVector nphi,
                  NumericMatrix A,
                  NumericMatrix Y,
                  Nullable<NumericMatrix> TCOV,
                  Nullable<List> delta,
                  int nw){
  List deltaNULL;
  double epsilon = std::numeric_limits<double>::epsilon();
  int period = A.ncol();

  NumericVector tmpbeta = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  NumericVector tmpphi = muikt_cpp(phi[k], nphi[k], i, period, A, TCOV, deltaNULL, 0, k);
  NumericVector muikt = pmax(pmin(1/(1+exp(-tmpbeta)), 1 - epsilon), epsilon);
  NumericVector phikt = exp(tmpphi);
  
  double res = 1;
  for (int t = 0; t < period; ++t){
    if (R_IsNA(Y(i, t)) == FALSE){
     res *= R::dbeta(Y(i, t), muikt[t]*phikt[t], (1-muikt[t])*phikt[t], false);
    }
  }
  return(res);
}
// ----------------------------------------------------------------------------
// dif likelihood theta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLthetakBETA_cpp(NumericVector theta, List beta, List phi, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta, IntegerVector nphi,
                                 int n, NumericMatrix A, NumericMatrix Y,
                                 NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector thetas(nx, 0.0);
  
  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);

  for (int i = 0 ; i < n; ++i){
    double sum_vtmp = 0.0;
    double tmp2 = 0.0;
    
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      for (int ind = 0; ind < nx; ++ind){
        tmp += theta[s * nx + ind] * X(i, ind); 
      }
      
      if (tmp > 100.0) tmp = 100.0;
      if (tmp < -100.0) tmp = -100.0;
      
      vtmp[s] = std::exp(tmp);
      sum_vtmp += vtmp[s];
      
      gk[s] = gkBETA_cpp(beta, phi, i, s, nbeta, nphi, A, Y, TCOV, delta, nw);
      tmp2 += vtmp[s] * gk[s];
    }
        
    if (sum_vtmp == 0.0 || tmp2 == 0.0) continue;
    
    double tmp1 = 0.0;
    for (int s = 0; s < ng; ++s){      
      tmp1 += vtmp[s] * (gk[k] - gk[s]);
    }
    tmp1 *= vtmp[k];
    
    double base_grad = tmp1 / (sum_vtmp * tmp2);
    
    if (base_grad == 0.0) continue;
        
    for (int l = 0; l < nx; ++l){
      thetas[l] += X(i, l) * base_grad;
    }
  }
  
  return thetas;
}
// ----------------------------------------------------------------------------
// dif likelihood beta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLbetakBETA_cpp(NumericVector theta, List beta, List phi, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta, IntegerVector nphi,
                                 int n, NumericMatrix A, NumericMatrix Y,
                                 NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector betas(nbeta[k], 0.0);
  int period = A.ncol();
  double epsilon = std::numeric_limits<double>::epsilon();

  for (int i = 0; i < n; i++){
    
    double so = 0.0;
    std::vector<double> pi_s(ng);
    std::vector<double> gk_s(ng);
    
    for (int s = 0; s < ng; ++s){
      pi_s[s] = piikIntern_cpp(theta, i, s, ng, X);
      gk_s[s] = gkBETA_cpp(beta, phi, i, s, nbeta, nphi, A, Y, TCOV, delta, nw);
      so += pi_s[s] * gk_s[s];
    }
    
    if (so == 0.0 || pi_s[k] == 0.0 || gk_s[k] == 0.0) continue;
    
    double base_weight = (pi_s[k] * gk_s[k]) / so;
    
    NumericVector tmpbeta = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    NumericVector tmpphi = muikt_cpp(phi[k], nphi[k], i, period, A, TCOV, R_NilValue, 0, k);
    
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      if (!R_IsNA(y_val)){
        double eta_mu = tmpbeta[t];
        if (eta_mu > 100.0) eta_mu = 100.0;
        if (eta_mu < -100.0) eta_mu = -100.0;
        double mu = 1.0 / (1.0 + std::exp(-eta_mu));
        if (mu < epsilon) mu = epsilon;
        if (mu > 1.0 - epsilon) mu = 1.0 - epsilon;
        double eta_phi = tmpphi[t];
        if (eta_phi > 100.0) eta_phi = 100.0;
        double phi_val = std::exp(eta_phi);
        double mu_1_mu = mu * (1.0 - mu); 
        double term1 = std::log(y_val / (1.0 - y_val));
        double term2 = R::digamma(mu * phi_val);
        double term3 = R::digamma((1.0 - mu) * phi_val);
        double grad_t = mu_1_mu * phi_val * (term1 - term2 + term3);
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int l = 0; l < nbeta[k]; ++l){
          betas[l] += base_weight * grad_t * a_pow;
          a_pow *= a_val;
        }
      }
    }
  }
  
  return betas; 
}
// ----------------------------------------------------------------------------
// dif likelihood delta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLdeltakBETA_cpp(NumericVector theta, List beta, List phi, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta, IntegerVector nphi,
                                 int n, NumericMatrix A, NumericMatrix Y,
                                 NumericMatrix X, Nullable<NumericMatrix> initTCOV, int nw){
  
  NumericVector deltas(nw, 0.0);
  
  if (nw == 0 || initTCOV.isNull()) return deltas;
  
  NumericMatrix TCOV(initTCOV.get());
  int period = A.ncol();
  double epsilon = std::numeric_limits<double>::epsilon();
  
  for (int i = 0; i < n; i++){
    
    double so = 0.0;
    std::vector<double> pi_s(ng);
    std::vector<double> gk_s(ng);
        for (int s = 0; s < ng; ++s){
      pi_s[s] = piikIntern_cpp(theta, i, s, ng, X);
      gk_s[s] = gkBETA_cpp(beta, phi, i, s, nbeta, nphi, A, Y, initTCOV, delta, nw);
      so += pi_s[s] * gk_s[s];
    }
    if (so == 0.0 || pi_s[k] == 0.0 || gk_s[k] == 0.0) continue;
    double base_weight = (pi_s[k] * gk_s[k]) / so;
    NumericVector tmpbeta = muikt_cpp(beta[k], nbeta[k], i, period, A, initTCOV, delta, nw, k);
    NumericVector tmpphi = muikt_cpp(phi[k], nphi[k], i, period, A, initTCOV, R_NilValue, 0, k);
    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      if (!R_IsNA(y_val)){
        double eta_mu = tmpbeta[t];
        if (eta_mu > 100.0) eta_mu = 100.0;
        if (eta_mu < -100.0) eta_mu = -100.0;
        double mu = 1.0 / (1.0 + std::exp(-eta_mu));
        if (mu < epsilon) mu = epsilon;
        if (mu > 1.0 - epsilon) mu = 1.0 - epsilon;
        double eta_phi = tmpphi[t];
        if (eta_phi > 100.0) eta_phi = 100.0;
        double phi_val = std::exp(eta_phi);
        double mu_1_mu = mu * (1.0 - mu); 
        double term1 = std::log(y_val / (1.0 - y_val));
        double term2 = R::digamma(mu * phi_val);
        double term3 = R::digamma((1.0 - mu) * phi_val);
        double grad_t = mu_1_mu * phi_val * (term1 - term2 + term3);
        for (int l = 0; l < nw; ++l){
          double tcov_val = TCOV(i, t + l * period);
          if (!R_IsNA(tcov_val)){
            deltas[l] += base_weight * grad_t * tcov_val;
          }
        }
      }
    }
  }
  
  return deltas; 
}
// ----------------------------------------------------------------------------
// dif likelihood phi
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLphikBETA_cpp(NumericVector theta, List beta, List phi, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta, IntegerVector nphi,
                                 int n, NumericMatrix A, NumericMatrix Y,
                                 NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector phis(nphi[k], 0.0);
  int period = A.ncol();
  double epsilon = std::numeric_limits<double>::epsilon();

  for (int i = 0; i < n; i++){
    
    double so = 0.0;
    std::vector<double> pi_s(ng);
    std::vector<double> gk_s(ng);

    for (int s = 0; s < ng; ++s){
      pi_s[s] = piikIntern_cpp(theta, i, s, ng, X);
      gk_s[s] = gkBETA_cpp(beta, phi, i, s, nbeta, nphi, A, Y, TCOV, delta, nw);
      so += pi_s[s] * gk_s[s];
    }
  
    if (so == 0.0 || pi_s[k] == 0.0 || gk_s[k] == 0.0) continue;
    double base_weight = (pi_s[k] * gk_s[k]) / so;
    NumericVector tmpbeta = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    NumericVector tmpphi = muikt_cpp(phi[k], nphi[k], i, period, A, TCOV, R_NilValue, 0, k);

    for (int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if (!R_IsNA(y_val)){
        if (y_val < epsilon) y_val = epsilon;
        if (y_val > 1.0 - epsilon) y_val = 1.0 - epsilon;
        double eta_mu = tmpbeta[t];
        if (eta_mu > 100.0) eta_mu = 100.0;
        if (eta_mu < -100.0) eta_mu = -100.0;
        double mu = 1.0 / (1.0 + std::exp(-eta_mu));
        if (mu < epsilon) mu = epsilon;
        if (mu > 1.0 - epsilon) mu = 1.0 - epsilon;
        double eta_phi = tmpphi[t];
        if (eta_phi > 100.0) eta_phi = 100.0;
        double phi_val = std::exp(eta_phi);
        double term1 = mu * (std::log(y_val / (1.0 - y_val)) - R::digamma(mu * phi_val) + R::digamma((1.0 - mu) * phi_val));
        double term2 = std::log(1.0 - y_val) - R::digamma((1.0 - mu) * phi_val) + R::digamma(phi_val);
        double grad_t = phi_val * (term1 + term2);
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int l = 0; l < nphi[k]; ++l){
          phis[l] += base_weight * grad_t * a_pow;
          a_pow *= a_val;
        }
      }
    }
  }
  
  return phis; 
}
// ----------------------------------------------------------------------------
// dif likelihood BETA
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLBETA_cpp(NumericVector param, int ng, int nx,
                           IntegerVector nbeta, IntegerVector nphi,
                           int n, NumericMatrix A, NumericMatrix Y,
                           NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){

  int out_size = (ng - 1) * nx + sum(nbeta) + sum(nphi);
  if (nw > 0) out_size += ng * nw;
  
  NumericVector out(out_size);
  int out_idx = 0;
  int param_idx = 0;

  NumericVector theta(ng * nx, 0.0);
  for (int i = 0; i < (ng - 1) * nx; i++){
    theta[nx + i] = param[param_idx++]; 
  }

  List betaL(ng);
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
  }
  
  List phiL(ng);
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nphi[i]);
    for (int j = 0; j < nphi[i]; j++){
      tmp[j] = param[param_idx++];
    }
    phiL[i] = tmp;
  }
  
  Nullable<List> delta_arg = R_NilValue;
  
  if (nw > 0 && param.length() >= param_idx + ng * nw){
    List deltaL(ng);
    for (int i = 0; i < ng; i++){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; j++){
        tmp[j] = param[param_idx++];
      }
      deltaL[i] = tmp;
    }
    delta_arg = static_cast<SEXP>(deltaL); 
  } 
  
  for (int k = 1; k < ng; ++k){
    NumericVector tmp = difLthetakBETA_cpp(theta, betaL, phiL, delta_arg, k, ng, nx, nbeta, nphi, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }
  
  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLbetakBETA_cpp(theta, betaL, phiL, delta_arg, k, ng, nx, nbeta, nphi, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLphikBETA_cpp(theta, betaL, phiL, delta_arg, k, ng, nx, nbeta, nphi, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
  }

  if (nw > 0){
    for (int k = 0; k < ng; ++k){
      NumericVector tmp = difLdeltakBETA_cpp(theta, betaL, phiL, delta_arg, k, ng, nx, nbeta, nphi, n, A, Y, X, TCOV, nw);
      for (int i = 0; i < tmp.length(); ++i) out[out_idx++] = tmp[i];
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Likelihood sigmawith same sigma and exponential reparmetrization
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double LikelihoodBETA_cpp(NumericVector param, int ng, int nx,
                          IntegerVector nbeta, IntegerVector nphi,
                          int n, NumericMatrix A, NumericMatrix Y,
                          NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){
  
  int param_idx = 0;
  
  NumericVector theta(ng * nx, 0.0);
  for (int i = 0; i < (ng - 1) * nx; i++){
    theta[nx + i] = param[param_idx++];
  }

  List betaL(ng);
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
  }

  List phiL(ng);
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nphi[i]);
    for (int j = 0; j < nphi[i]; j++){
      tmp[j] = param[param_idx++];
    }
    phiL[i] = tmp;
  }

  Nullable<List> delta_arg = R_NilValue;
  
  if (nw > 0 && param.length() >= param_idx + ng * nw){
    List deltaL(ng);
    for (int i = 0; i < ng; i++){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; j++){
        tmp[j] = param[param_idx++];
      }
      deltaL[i] = tmp;
    }
    delta_arg = static_cast<SEXP>(deltaL); 
  } 

  double out = 0.0;
  
  for (int i = 0; i < n; ++i){
    double a = 0.0;
    
    for (int s = 0; s < ng; ++s){
      a += piikIntern_cpp(theta, i, s, ng, X) * gkBETA_cpp(betaL, phiL, i, s, nbeta, nphi, A, Y, TCOV, delta_arg, nw);
    }

    if (a < 1e-300) {
      out += -700.0; 
    } else {
      out += std::log(a);
    }
  }
  
  return out;
}
