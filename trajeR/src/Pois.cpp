#include "CommonFunction.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
#include "ZIP.h"
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]


// ----------------------------------------------------------------------------
// gk ZIP
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double gkPois_cpp(List beta, int i, int k, IntegerVector nbeta,
                  NumericMatrix A, NumericMatrix Y,
                  Nullable<NumericMatrix> TCOV, Nullable<List> delta, int nw){
  
  int period = A.ncol();
  
  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double log_res = 0.0;
  
  for (int t = 0; t < period; ++t){
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)){
      double mu = muikt[t];

      if (mu > 100.0) mu = 100.0;
      if (mu < -100.0) mu = -100.0;
      
      double lambda = std::exp(mu);

      log_res += R::dpois(y_val, lambda, 1); 
    }
  }

  return std::exp(log_res);
}

// ----------------------------------------------------------------------------
// dif likelihood theta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLthetakPois_cpp(NumericVector theta, List beta, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta,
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

      gk[s] = gkPois_cpp(beta, i, s, nbeta, A, Y, TCOV, delta, nw);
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
// dif likelihood betak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLbetakPois_cpp(NumericVector theta, List beta, Nullable<List> delta,
                                int k, int ng, int nx, IntegerVector nbeta,
                                int n, NumericMatrix A, NumericMatrix Y,
                                NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector betas(nbeta[k], 0.0);
  int period = A.ncol();

  for (int i = 0; i < n; i++){
    
    double so = 0.0;
    std::vector<double> pi_s(ng);
    std::vector<double> gk_s(ng);

    for (int s = 0; s < ng; ++s){
      pi_s[s] = piikIntern_cpp(theta, i, s, ng, X);
      gk_s[s] = gkPois_cpp(beta, i, s, nbeta, A, Y, TCOV, delta, nw);
      so += pi_s[s] * gk_s[s];
    }

    if (so == 0.0 || pi_s[k] == 0.0 || gk_s[k] == 0.0) continue;
    
    double base_weight = (pi_s[k] * gk_s[k]) / so;

    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);

    for (int t = 0; t < period; t++){
      
      double y_val = Y(i, t);
      if (!R_IsNA(y_val)){
        
        double mu = muikt[t];
        if (mu > 100.0) mu = 100.0;
        if (mu < -100.0) mu = -100.0;
        
        double lambda = std::exp(mu);

        double grad_t = y_val - lambda; 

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
// dif likelihood for POIS
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLPois_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta,
                           int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                           Nullable<NumericMatrix> TCOV, int nw){

  int out_size = (ng - 1) * nx + sum(nbeta);
  NumericVector out(out_size);
  int out_idx = 0;

  NumericVector theta(ng * nx, 0.0);
  for (int i = 0; i < (ng - 1) * nx; i++){
    theta[nx + i] = param[i];
  }

  List betaL(ng);
  int param_idx = (ng - 1) * nx;
  
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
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
    NumericVector tmp = difLthetakPois_cpp(theta, betaL, delta_arg, k, ng, nx, nbeta, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i){
      out[out_idx++] = tmp[i];
    }
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLbetakPois_cpp(theta, betaL, delta_arg, k, ng, nx, nbeta, n, A, Y, X, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i){
      out[out_idx++] = tmp[i];
    }
  }
  
  return out;
}

// ----------------------------------------------------------------------------
// Likelihood 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodPois_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta,
                           int n, NumericMatrix A, NumericMatrix Y, NumericMatrix X,
                           Nullable<NumericMatrix> TCOV, int nw){

  NumericVector theta(ng * nx, 0.0);
  for (int i = 0; i < (ng - 1) * nx; i++){
    theta[nx + i] = param[i];
  }

  List betaL(ng);
  int param_idx = (ng - 1) * nx;
  
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++){
      tmp[j] = param[param_idx++];
    }
    betaL[i] = tmp;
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
      a += piikIntern_cpp(theta, i, s, ng, X) * gkPois_cpp(betaL, i, s, nbeta, A, Y, TCOV, delta_arg, nw);
    }
    
    if (a < 1e-300) {
      out += -700.0; 
    } else {
      out += std::log(a);
    }
  }
  
  return out;
}
