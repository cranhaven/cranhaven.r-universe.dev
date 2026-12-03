#include "CommonFunction.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]

// [[Rcpp::export]]
double gkCNORM_cpp(List beta, NumericVector sigma, int i, int k, IntegerVector nbeta,
                   NumericMatrix A, NumericMatrix Y, double ymin, double ymax, 
                   Nullable<NumericMatrix> TCOV, Nullable<List> delta, int nw){
  
  int period = A.ncol();
  k = k - 1; 
  i = i - 1;
  
  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double res = 1.0;
  double sig = sigma[k];
  double inv_sig = 1.0 / sig; 
  
  for (int ind = 0; ind < period; ++ind) {
    double y_val = Y(i, ind);

    if (!R_IsNA(y_val)) {
     double z = (y_val - muikt[ind]) * inv_sig;
      
      if (y_val <= ymin) {
        res *= R::pnorm(z, 0.0, 1.0, 1, 0);
      } else if (y_val >= ymax) {
        res *= R::pnorm(-z, 0.0, 1.0, 1, 0);
      } else {
        res *= R::dnorm(z, 0.0, 1.0, 0) * inv_sig;
      }
      if (res == 0.0) break;
    }
  }
  
  return res;
}

// ----------------------------------------------------------------------------
// gk with exponential parametrization
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double gkalpha_cpp(List beta, NumericVector alpha, int i, int k, IntegerVector nbeta,
                   NumericMatrix A, NumericMatrix Y, double ymin, double ymax, 
                   Nullable<NumericMatrix> TCOV, Nullable<List> delta, int nw){
  int period = A.ncol();
  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double sigmak = std::exp(alpha[k]);
  double inv_sig = 1.0 / sigmak; 
  
  double res = 1.0;
  
  for (int t = 0; t < period; ++t){

    double y_val = Y(i, t);
    
    if (!R_IsNA(y_val)){
      
      double z = (y_val - muikt[t]) * inv_sig;
      
      if (y_val <= ymin){
        res *= R::pnorm(z, 0.0, 1.0, 1, 0);
      } else if (y_val >= ymax){
        res *= R::pnorm(-z, 0.0, 1.0, 1, 0);
      } else {
        res *= R::dnorm(z, 0.0, 1.0, 0) * inv_sig;
      }
      
      if (res == 0.0) break;
    }
  }
  
  return res;
}

// ----------------------------------------------------------------------------
// dif likelihood theta
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLthetakalpha_cpp(NumericVector theta, List beta, NumericVector alpha, Nullable<List> delta,
                                  int k, int ng, int nx, IntegerVector nbeta, int n, NumericMatrix A, 
                                  NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                  Nullable<NumericMatrix> TCOV, int nw){
  
  NumericVector thetas(nx); 
  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);
  
  for (int i = 0 ; i < n; ++i){
    
    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
        tmp += theta[offset + ind] * X(i, ind); 
      }
      vtmp[s] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_vtmp = 0.0;
    for (int s = 0; s < ng; ++s){
      vtmp[s] = std::exp(vtmp[s] - max_tmp);
      sum_vtmp += vtmp[s];
    }
    
    double tmp2 = 0.0;
    for (int s = 0; s < ng; ++s){
      gk[s] = gkalpha_cpp(beta, alpha, i, s, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
      tmp2 += vtmp[s] * gk[s];
    }

    double weight = (vtmp[k] / sum_vtmp) * ( (gk[k] * sum_vtmp) / tmp2 - 1.0 );

    if (weight != 0.0) {
      for (int l = 0; l < nx; ++l){
        thetas[l] += X(i, l) * weight;
      }
    }
  }
  
  return thetas;
}
// ----------------------------------------------------------------------------
// dif likelihood betak
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLbetakalpha_cpp(NumericVector theta, List beta, NumericVector alpha, Nullable<List> delta,
                                 int k, int ng, int nx, IntegerVector nbeta, int n, NumericMatrix A, 
                                 NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                 Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  NumericVector betas(nbeta[k]); 
  
  double inv_sig = std::exp(-alpha[k]);
  
  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);
  std::vector<double> base_grad(period);
  
  for (int i = 0; i < n; i++){
  
    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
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

    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      gk[s] = gkalpha_cpp(beta, alpha, i, s, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
      so += (vtmp[s] / sum_pi) * gk[s];
    }

    double eff_weight = ((vtmp[k] / sum_pi) / so) * gk[k];
    
    if (eff_weight == 0.0) continue; 

    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t) {
      base_grad[t] = 0.0;
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double z = (y_val - muikt[t]) * inv_sig;
      
      if (y_val <= ymin) {
        double cur_prob = R::pnorm(z, 0.0, 1.0, 1, 0);
        if (cur_prob > 1e-12) {
          base_grad[t] = -inv_sig * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
        }
      } else if (y_val >= ymax) {
        double cur_prob = R::pnorm(-z, 0.0, 1.0, 1, 0);
        if (cur_prob > 1e-12) {
          base_grad[t] = inv_sig * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
        }
      } else {
        base_grad[t] = z * inv_sig; 
      }
    }
    

    for (int t = 0; t < period; ++t) {
      if (base_grad[t] == 0.0) continue;
      
      double term = eff_weight * base_grad[t];
      
      double a_pow = 1.0; 
      double a_val = A(i, t);
      
      for (int l = 0; l < nbeta[k]; ++l) {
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
NumericVector difLdeltakalpha_cpp(NumericVector theta, List beta, NumericVector alpha, Nullable<List> delta,
                                  int k, int ng, int nx, IntegerVector nbeta, int n, NumericMatrix A, 
                                  NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                  Nullable<NumericMatrix> initTCOV, int nw){
  
  NumericVector deltas(nw);
  if (nw == 0) return deltas; 
  
  int period = A.ncol();
  NumericMatrix TCOV(initTCOV.get()); 
  
  double inv_sig = std::exp(-alpha[k]);
  
  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);
  std::vector<double> base_grad(period);
  
  for (int i = 0; i < n; i++){
    
    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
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
    
    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      gk[s] = gkalpha_cpp(beta, alpha, i, s, nbeta, A, Y, ymin, ymax, initTCOV, delta, nw);
      so += (vtmp[s] / sum_pi) * gk[s];
    }

    double eff_weight = ((vtmp[k] / sum_pi) / so) * gk[k];
    
    if (eff_weight == 0.0) continue; 

    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, initTCOV, delta, nw, k);
    
    for (int t = 0; t < period; ++t) {
      base_grad[t] = 0.0;
      double y_val = Y(i, t);
      
      if (R_IsNA(y_val)) continue;
      
      double z = (y_val - muikt[t]) * inv_sig;
      
      if (y_val <= ymin) {
        double cur_prob = R::pnorm(z, 0.0, 1.0, 1, 0);
        if (cur_prob > 1e-12) {
          base_grad[t] = -inv_sig * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
        }
      } else if (y_val >= ymax) {
        double cur_prob = R::pnorm(-z, 0.0, 1.0, 1, 0);
        if (cur_prob > 1e-12) {
          base_grad[t] = inv_sig * R::dnorm(z, 0.0, 1.0, 0) / cur_prob; 
        }
      } else {
        base_grad[t] = z * inv_sig; 
      }
    }

    for (int t = 0; t < period; ++t) {
      if (base_grad[t] == 0.0) continue;
      
      double term = eff_weight * base_grad[t];
      
      for (int l = 0; l < nw; ++l) {
        deltas[l] += term * TCOV(i, t + l * period);
      }
    }
  }
  
  return deltas; 
}
// ----------------------------------------------------------------------------
// dif likelihood sigma with reparametrization alpha
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double difLsigmakalpha_cpp(NumericVector theta, List beta, NumericVector alpha, Nullable<List> delta,
                           int k, int ng, int nx, IntegerVector nbeta, int n, NumericMatrix A, 
                           NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                           Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  double alphas = 0.0;
  
  double inv_sig = std::exp(-alpha[k]);
  
  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);

  for (int i = 0; i < n; i++){

    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind = 0; ind < nx; ++ind) {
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

    double so = 0.0;
    for (int s = 0; s < ng; ++s){
      gk[s] = gkalpha_cpp(beta, alpha, i, s, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
      so += (vtmp[s] / sum_pi) * gk[s];
    }

    double eff_weight = ((vtmp[k] / sum_pi) / so) * gk[k];
    
    if (eff_weight == 0.0) continue; 

    NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
    double term_alpha = 0.0;
    
    for(int t = 0; t < period; ++t){
      double y_val = Y(i, t);
      
      if(R_IsNA(y_val)) continue;
      
      double z = (y_val - muikt[t]) * inv_sig;
      
      if(y_val <= ymin){
        double cur_prob = R::pnorm(z, 0.0, 1.0, 1, 0);
        if(cur_prob > 1e-12){
          term_alpha -= z * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
        }
      } else if(y_val >= ymax){
        double cur_prob = R::pnorm(-z, 0.0, 1.0, 1, 0);
        if(cur_prob > 1e-12){
          term_alpha += z * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
        }
      } else {
        term_alpha += (z * z - 1.0);
      }
    }
    
    alphas += eff_weight * term_alpha;
  }
  
  return alphas; 
}

// ----------------------------------------------------------------------------
// dif likelihood sigma with the same value for each element
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double difLsigmaalphaunique_cpp(NumericVector theta, List beta, NumericVector alpha, Nullable<List> delta,
                                int ng, int nx, IntegerVector nbeta, int n, NumericMatrix A, 
                                NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                Nullable<NumericMatrix> TCOV, int nw){
  
  int period = A.ncol();
  double a = 0.0;

  double alpha_val = alpha[0];
  double inv_sig = std::exp(-alpha_val);
  
  NumericVector alpha_safe(ng, alpha_val);

  std::vector<double> vtmp(ng);
  std::vector<double> gk(ng);
  
  for (int i = 0; i < n; i++){
    
    double max_tmp = -INFINITY;
    for (int k = 0; k < ng; ++k){
      double tmp = 0.0;
      int offset = k * nx;
      for (int ind = 0; ind < nx; ++ind) {
        tmp += theta[offset + ind] * X(i, ind); 
      }
      vtmp[k] = tmp;
      if (tmp > max_tmp) max_tmp = tmp;
    }
    
    double sum_pi = 0.0;
    for (int k = 0; k < ng; ++k){
      vtmp[k] = std::exp(vtmp[k] - max_tmp);
      sum_pi += vtmp[k];
    }
    
    double s1 = 0.0;
    double s2 = 0.0;
    
    for (int k = 0; k < ng; ++k){
      gk[k] = gkalpha_cpp(beta, alpha_safe, i, k, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
      
      double weight_ik = (vtmp[k] / sum_pi) * gk[k];
      s1 += weight_ik;
      
      if (weight_ik == 0.0) continue; 
      
      NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
      double term_alpha = 0.0;
      
      for(int t = 0; t < period; ++t){
        double y_val = Y(i, t);
        
        if(R_IsNA(y_val)) continue;
        
        double z = (y_val - muikt[t]) * inv_sig;
        
        if(y_val <= ymin){
          double cur_prob = R::pnorm(z, 0.0, 1.0, 1, 0);
          if(cur_prob > 1e-12){
            term_alpha -= z * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
          }
        } else if(y_val >= ymax){
          double cur_prob = R::pnorm(-z, 0.0, 1.0, 1, 0);
          if(cur_prob > 1e-12){
            term_alpha += z * R::dnorm(z, 0.0, 1.0, 0) / cur_prob;
          }
        } else {
          term_alpha += (z * z - 1.0);
        }
      }
      
      s2 += weight_ik * term_alpha;
    }
    
    if (s1 > 0.0) {
      a += s2 / s1;
    }
  }
  
  return a; 
}
// ----------------------------------------------------------------------------
// dif likelihood with exponential reparmetrization
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLalpha_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                            NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                            Nullable<NumericMatrix> TCOV, int nw, bool ssigma){
  
  int sum_nb = sum(nbeta);

  NumericVector theta(ng * nx); 
  for(int i = 0; i < (ng - 1) * nx; ++i){
    theta[nx + i] = param[i];
  }
  
  List betaL(ng);
  int ind = (ng - 1) * nx;
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++) {
      tmp[j] = param[ind + j];
    }
    ind += nbeta[i];
    betaL[i] = tmp;
  }

  int num_alpha = ssigma ? 1 : ng;
  NumericVector alpha_full(ng);
  
  if (ssigma) {
    double unique_alpha = param[ind];
    for(int i = 0; i < ng; ++i) {
      alpha_full[i] = unique_alpha;
    }
  } else {
    for(int i = 0; i < ng; ++i){
       alpha_full[i] = param[ind + i];
    }
  }
  ind += num_alpha;

  List deltaL(ng);
  if (nw > 0) {
    for (int i = 0; i < ng; i++){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; j++) {
        tmp[j] = param[ind + j];
      }
      ind += nw;
      deltaL[i] = tmp;
    }
  }

  int out_size = ((ng - 1) * nx) + sum_nb + num_alpha + (nw > 0 ? ng * nw : 0);
  NumericVector out(out_size);
  int out_idx = 0; 

  for (int k = 1; k < ng; ++k){
    NumericVector tmp = difLthetakalpha_cpp(theta, betaL, alpha_full, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) {
        out[out_idx++] = tmp[i];
    }
  }

  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLbetakalpha_cpp(theta, betaL, alpha_full, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) {
        out[out_idx++] = tmp[i];
    }
  }

  if (ssigma) {
    out[out_idx++] = difLsigmaalphaunique_cpp(theta, betaL, alpha_full, deltaL, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
  } else {
    for (int k = 0; k < ng; ++k){
      out[out_idx++] = difLsigmakalpha_cpp(theta, betaL, alpha_full, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
    }
  }

  if (nw != 0){
    for (int k = 0; k < ng; ++k){
      NumericVector tmp = difLdeltakalpha_cpp(theta, betaL, alpha_full, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
      for (int i = 0; i < tmp.length(); ++i) {
          out[out_idx++] = tmp[i];
      }
    }
  }
  
  return out;
}

// ----------------------------------------------------------------------------
// dif likelihood with same sigma and exponential reparmetrization
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLalphaunique_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                                  NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                  Nullable<NumericMatrix> TCOV, int nw, bool ssigma){

  NumericVector theta(ng * nx); 
  for (int i = 0; i < (ng - 1) * nx; ++i){
    theta[nx + i] = param[i];
  }

  List betaL(ng);
  int ind = (ng - 1) * nx;
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++) {
      tmp[j] = param[ind + j];
    }
    ind += nbeta[i];
    betaL[i] = tmp;
  }

  double alpha_val = param[ind];
  NumericVector alpharep(ng, alpha_val); 
  ind += 1;

  List deltaL(ng);
  if (nw > 0) {
    for (int i = 0; i < ng; i++){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; j++) {
        tmp[j] = param[ind + j];
      }
      ind += nw;
      deltaL[i] = tmp;
    }
  }

  int out_size = ((ng - 1) * nx) + sum(nbeta) + 1 + (nw > 0 ? ng * nw : 0);
  NumericVector out(out_size);
  int out_idx = 0;
  
  for (int k = 1; k < ng; ++k){
    NumericVector tmp = difLthetakalpha_cpp(theta, betaL, alpharep, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) {
      out[out_idx++] = tmp[i];
    }
  }
  
  for (int k = 0; k < ng; ++k){
    NumericVector tmp = difLbetakalpha_cpp(theta, betaL, alpharep, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
    for (int i = 0; i < tmp.length(); ++i) {
      out[out_idx++] = tmp[i];
    }
  }

  out[out_idx++] = difLsigmaalphaunique_cpp(theta, betaL, alpharep, deltaL, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);

  if (nw != 0){
    for (int k = 0; k < ng; ++k){
      NumericVector tmp = difLdeltakalpha_cpp(theta, betaL, alpharep, deltaL, k, ng, nx, nbeta, n, A, Y, X, ymin, ymax, TCOV, nw);
      for (int i = 0; i < tmp.length(); ++i) {
        out[out_idx++] = tmp[i];
      }
    }
  }
  
  return out;
}
// ----------------------------------------------------------------------------
// Likelihood alpha
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double Likelihoodalpha_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                           NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                           Nullable<NumericMatrix> TCOV, int nw, bool ssigma){

  NumericVector theta(ng * nx); 
  for(int i = 0; i < (ng - 1) * nx; ++i){
    theta[nx + i] = param[i];
  }

  List betaL(ng);
  int ind = (ng - 1) * nx;
  for (int i = 0; i < ng; i++){
    NumericVector tmp(nbeta[i]);
    for (int j = 0; j < nbeta[i]; j++) tmp[j] = param[ind + j];
    ind += nbeta[i];
    betaL[i] = tmp;
  }

  NumericVector alpharep(ng);
  if (ssigma) {
    double unique_alpha = param[ind];
    for(int i = 0; i < ng; ++i) alpharep[i] = unique_alpha;
    ind += 1;
  } else {
    for(int i = 0; i < ng; ++i) alpharep[i] = param[ind + i];
    ind += ng;
  }

  List deltaL(ng);
  if (nw > 0) {
    for (int i = 0; i < ng; i++){
      NumericVector tmp(nw);
      for (int j = 0; j < nw; j++) tmp[j] = param[ind + j];
      ind += nw;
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
      for (int ind_x = 0; ind_x < nx; ++ind_x) {
        tmp += theta[offset + ind_x] * X(i, ind_x); 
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
        a += pi_is * gkalpha_cpp(betaL, alpharep, i, s, nbeta, A, Y, ymin, ymax, TCOV, deltaL, nw);
      }
    }
   
    if (a < 1e-300) a = 1e-300; 
    
    out += std::log(a);
  }
  
  return out;
}

// ----------------------------------------------------------------------------
// Likelihood CNORM
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodCNORM_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                           NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                           Nullable<NumericMatrix> TCOV, int nw){

  int param_idx = 0;

  NumericVector theta(ng * nx);
  for(int j = 0; j < ng * nx; ++j) {
    theta[j] = param[param_idx++];
  }

  List betaL(ng);
  for(int k = 0; k < ng; ++k) {
    int nb = nbeta[k];
    NumericVector tmp(nb);
    for(int j = 0; j < nb; ++j) {
      tmp[j] = param[param_idx++];
    }
    betaL[k] = tmp;
  }

  NumericVector sigma(ng);
  for(int k = 0; k < ng; ++k) {
    sigma[k] = param[param_idx++];
  }

  List deltaL(ng);
  if(nw > 0 && param.length() >= param_idx + (ng * nw)) {
    for(int k = 0; k < ng; ++k) {
      NumericVector tmp(nw);
      for(int j = 0; j < nw; ++j) {
        tmp[j] = param[param_idx++];
      }
      deltaL[k] = tmp;
    }
  }
  
  double out = 0.0;
  std::vector<double> vtmp(ng); 
  
  for(int i = 0; i < n; ++i) {

    double max_tmp = -INFINITY;
    for (int s = 0; s < ng; ++s){
      double tmp = 0.0;
      int offset = s * nx;
      for (int ind_x = 0; ind_x < nx; ++ind_x) {
        tmp += theta[offset + ind_x] * X(i, ind_x); 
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

        a += pi_is * gkCNORM_cpp(betaL, sigma, i + 1, s + 1, nbeta, A, Y, ymin, ymax, TCOV, deltaL, nw);
      }
    }

    out += std::log(a);
  }
  
  return out;
}

// ----------------------------------------------------------------------------
// Algorithm EM
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodEM_cpp(int n, int ng, IntegerVector nbeta, NumericVector beta, NumericVector sigma,
                        NumericVector pi, NumericMatrix A, NumericMatrix Y, double ymin, double ymax, 
                        Nullable<NumericMatrix> TCOV, Nullable<NumericVector> delta, int nw){

  List betaL(ng);
  int ind_beta = 0;
  for (int i = 0; i < ng; i++){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; j++) {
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
      for (int j = 0; j < nw; j++) {
        tmp1[j] = deltatmp[ind_delta++];
      }
      deltaL[i] = tmp1;
    }
  }

  std::vector<double> pi_vec(ng);
  for(int s = 0; s < ng; ++s) {
    pi_vec[s] = pi[s];
  }

  double out = 0.0;
  
  for (int i = 0; i < n; ++i){
    double a = 0.0;
    
    for (int s = 0; s < ng; ++s){

      if (pi_vec[s] > 0.0) {
        a += pi_vec[s] * gkCNORM_cpp(betaL, sigma, i + 1, s + 1, nbeta, A, Y, ymin, ymax, TCOV, deltaL, nw);
      }
    }

    out += std::log(a);
  }
  
  return out;
}

// ----------------------------------------------------------------------------
// Function rate (Taux)
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericMatrix ftauxCNORM_cpp(NumericVector pi, NumericVector beta, NumericVector sigma, int ng,
                             IntegerVector nbeta, int n, NumericMatrix A, NumericMatrix Y,
                             double ymin, double ymax, Nullable<NumericMatrix> TCOV, 
                             Nullable<NumericVector> delta, int nw, int nx, NumericMatrix X){
  

  List betaL(ng);
  int ind_beta = 0;
  for (int i = 0; i < ng; i++){
    int nb = nbeta[i];
    NumericVector tmp(nb);
    for (int j = 0; j < nb; j++) {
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
      for (int j = 0; j < nw; j++) {
        tmp1[j] = deltatmp[ind_delta++];
      }
      deltaL[i] = tmp1;
    }  
  }
  
  NumericMatrix mtmp(n, ng);

  std::vector<double> pi_vec(ng); 
  std::vector<double> vtmp(ng);  

  if (nx == 1) {
    for(int k = 0; k < ng; ++k) {
      pi_vec[k] = pi[k];
    }
  }
  
  for (int i = 0; i < n; ++i){
    if (nx > 1) {
      double max_tmp = -INFINITY;
      for (int k = 0; k < ng; ++k){
        double tmp = 0.0;
        int offset = k * nx;
        for (int ind_x = 0; ind_x < nx; ++ind_x) {
          tmp += pi[offset + ind_x] * X(i, ind_x); 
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
        mtmp(i, k) = pi_vec[k] * gkCNORM_cpp(betaL, sigma, i + 1, k + 1, nbeta, A, Y, ymin, ymax, TCOV, deltaL, nw);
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
// EM not censored
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EM_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                     NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                     Nullable<NumericMatrix> TCOV, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  NumericVector pi(ng), beta, sigma, delta;
  
  IntegerVector nbetacum(nbeta.size() + 1);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);
  
  if (nx == 1){
    pi = param[Range(0, ng - 2)];
    beta = param[Range(ng - 1, ng + sum(nbeta) - 2)];
    sigma = param[Range(ng + sum(nbeta) - 1, ng + sum(nbeta) + ng - 2)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng + sum(nbeta) + ng - 1, param.length() - 1)];
    }
    pi.push_back(1.0 - sum(pi));  
  } else {
    pi = param[Range(0, ng * nx - 1)];
    beta = param[Range(ng * nx, ng * nx + sum(nbeta) - 1)];
    sigma = param[Range(ng * nx + sum(nbeta), ng * nx + sum(nbeta) + ng - 1)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng * nx + sum(nbeta) + ng, param.length() - 1)];
    }
  }
  
  rowvec vparam = join_rows(as<rowvec>(pi), as<rowvec>(beta), as<rowvec>(sigma), as<rowvec>(delta));

  mat Y_arma = as<mat>(Y); 

  std::vector<std::vector<mat>> Ai_all(ng, std::vector<mat>(n));
  for (int k = 0; k < ng; ++k) {
    for (int i = 0; i < n; ++i) {
      mat Ai(nbeta[k], period);
      for (int t = 0; t < period; ++t) {
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int kk = 0; kk < nbeta[k]; ++kk) {
          Ai(kk, t) = a_pow;
          a_pow *= a_val;
        }
      }
      Ai_all[k][i] = Ai;
    }
  }

  std::vector<mat> Wi_all(n);
  if (nw > 0) {
    mat mTCOV = as<mat>(TCOV);
    for (int i = 0; i < n; ++i) {
      mat Wi(nw, period);
      for (int t = 0; t < period; ++t) {
        for (int kk = 0; kk < nw; ++kk) {
          Wi(kk, t) = mTCOV(i, t + kk * period);
        }
      }
      Wi_all[i] = Wi;
    }
  }

  int tour = 1;
  while (tour < itermax){

    NumericMatrix taux = ftauxCNORM_cpp(pi, beta, sigma, ng, nbeta, n, A, Y, ymin, ymax, TCOV, delta, nw, nx, X);
    mat taux_arma = as<mat>(taux);
    rowvec newbeta, newdelta, newsigma(ng);
    rowvec beta_arma = as<rowvec>(beta);
    rowvec delta_arma;
    if (nw > 0) delta_arma = as<rowvec>(delta);

    for (int k = 0; k < ng; ++k){
      
      rowvec beta_k = beta_arma.subvec(nbetacum[k], nbetacum[k+1] - 1);
      rowvec delta_k;
      if (nw > 0) delta_k = delta_arma.subvec(k * nw, (k + 1) * nw - 1); 
      
      rowvec a(nbeta[k], fill::zeros);
      rowvec c(nw, fill::zeros);
      mat Sw(nw, nw, fill::zeros);
      mat M(nbeta[k], nbeta[k], fill::zeros);
      double b = 0.0;
      double denom_sigma = 0.0;
      
      for (int i = 0; i < n; ++i){
        double tau_ik = taux_arma(i, k);
        if (tau_ik < 1e-12) continue; 
        
        rowvec Y_i = Y_arma.row(i);
        mat Ai_eff = Ai_all[k][i]; 
        mat Wi_eff;
        if (nw > 0) Wi_eff = Wi_all[i];
        
        rowvec Y_eff = Y_i;
        int valid_obs = 0;

        for (int t = 0; t < period; ++t){
          if (!std::isfinite(Y_i[t])) {
            Y_eff[t] = 0.0;
            Ai_eff.col(t).zeros();
            if (nw > 0) Wi_eff.col(t).zeros();
          } else {
            valid_obs++;
          }
        }

        denom_sigma += tau_ik * valid_obs;
        
        if (nw == 0){
          a += tau_ik * Y_eff * trans(Ai_eff);
          M += tau_ik * Ai_eff * trans(Ai_eff);
          rowvec mtmp = Y_eff - beta_k * Ai_eff;
          b += tau_ik * as_scalar(mtmp * trans(mtmp));
        } else {
          a += tau_ik * (Y_eff * trans(Ai_eff) - delta_k * Wi_eff * trans(Ai_eff));
          c += tau_ik * (Y_eff * trans(Wi_eff) - beta_k * Ai_eff * trans(Wi_eff));
          M += tau_ik * Ai_eff * trans(Ai_eff);
          Sw += tau_ik * Wi_eff * trans(Wi_eff);
          rowvec mtmp = Y_eff - beta_k * Ai_eff - delta_k * Wi_eff;
          b += tau_ik * as_scalar(mtmp * trans(mtmp));
        }
      }
      
      rowvec newbeta_k = a * arma::solve(M, arma::eye(nbeta[k], nbeta[k]));
      newbeta = join_rows(newbeta, newbeta_k);
      
      if (nw > 0) {
        rowvec newdelta_k = c * arma::solve(Sw, arma::eye(nw, nw));
        newdelta = join_rows(newdelta, newdelta_k); 
      }
      
      newsigma[k] = std::sqrt(b / denom_sigma);
    }
    
    NumericVector newpi;
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i) tmp[i] = sum(taux_arma.col(i));
      newpi = tmp / n;
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    rowvec newparam = join_rows(as<rowvec>(newpi), newbeta, newsigma, newdelta);
    rowvec diff_param = abs(newparam - vparam);
    if (all(diff_param < prec)) tour = itermax + 2;
    
    ++tour;
    vparam = newparam;
    beta = NumericVector(newbeta.begin(), newbeta.end());
    sigma = NumericVector(newsigma.begin(), newsigma.end());
    if (nw > 0) delta = NumericVector(newdelta.begin(), newdelta.end());
    pi = newpi;
  }
  
  return NumericVector(vparam.begin(), vparam.end());
}


// ----------------------------------------------------------------------------
// EM not censored sigma unique
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMSigmaunique_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                                NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                Nullable<NumericMatrix> TCOV, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  NumericVector pi(ng), beta, sigma, delta;
  
  IntegerVector nbetacum(nbeta.size() + 1);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);

  if (nx == 1){
    pi = param[Range(0, ng - 2)];
    beta = param[Range(ng - 1, ng + sum(nbeta) - 2)];
    sigma = param[Range(ng + sum(nbeta) - 1, ng + sum(nbeta) + ng - 2)]; 
    if (param.length() > ng + sum(nbeta) + ng - 1) {
      delta = param[Range(ng + sum(nbeta) + ng - 1, param.length() - 1)];
    }
    pi.push_back(1.0 - sum(pi));  
  } else {
    pi = param[Range(0, ng * nx - 1)];
    beta = param[Range(ng * nx, ng * nx + sum(nbeta) - 1)];
    sigma = param[Range(ng * nx + sum(nbeta), ng * nx + sum(nbeta) + ng - 1)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng * nx + sum(nbeta) + ng, param.length() - 1)];
    }
  }
  
  rowvec vparam = join_rows(as<rowvec>(pi), as<rowvec>(beta), as<rowvec>(sigma), as<rowvec>(delta));

  mat Y_arma = as<mat>(Y); 
  
  std::vector<std::vector<mat>> Ai_all(ng, std::vector<mat>(n));
  for (int k = 0; k < ng; ++k) {
    for (int i = 0; i < n; ++i) {
      mat Ai(nbeta[k], period);
      for (int t = 0; t < period; ++t) {
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int kk = 0; kk < nbeta[k]; ++kk) {
          Ai(kk, t) = a_pow;
          a_pow *= a_val;
        }
      }
      Ai_all[k][i] = Ai;
    }
  }

  std::vector<mat> Wi_all(n);
  if (nw > 0) {
    mat mTCOV = as<mat>(TCOV);
    for (int i = 0; i < n; ++i) {
      mat Wi(nw, period);
      for (int t = 0; t < period; ++t) {
        for (int kk = 0; kk < nw; ++kk) {
          Wi(kk, t) = mTCOV(i, t + kk * period);
        }
      }
      Wi_all[i] = Wi;
    }
  }

  int tour = 1;
  while (tour < itermax){

    NumericVector sigma_vec(ng, sigma[0]);
    NumericMatrix taux = ftauxCNORM_cpp(pi, beta, sigma_vec, ng, nbeta, n, A, Y, ymin, ymax, TCOV, delta, nw, nx, X);
    mat taux_arma = as<mat>(taux);
    
    rowvec newbeta, newdelta;
    double b_total = 0.0; 
    double denom_sigma_total = 0.0;
    
    rowvec beta_arma = as<rowvec>(beta);
    rowvec delta_arma;
    if (nw > 0) delta_arma = as<rowvec>(delta);

    for (int k = 0; k < ng; ++k){
      
      rowvec beta_k = beta_arma.subvec(nbetacum[k], nbetacum[k+1] - 1);
      rowvec delta_k;
      if (nw > 0) delta_k = delta_arma.subvec(k * nw, (k + 1) * nw - 1); 
      
      rowvec a(nbeta[k], fill::zeros), c(nw, fill::zeros);
      mat Sw(nw, nw, fill::zeros);
      mat M(nbeta[k], nbeta[k], fill::zeros); 
      
      for (int i = 0; i < n; ++i){
        double tau_ik = taux_arma(i, k);
        if (tau_ik < 1e-12) continue;
        
        rowvec Y_i = Y_arma.row(i);
        mat Ai_eff = Ai_all[k][i]; 
        mat Wi_eff;
        if (nw > 0) Wi_eff = Wi_all[i];
        
        rowvec Y_eff = Y_i;
        int valid_obs = 0;

        for (int t = 0; t < period; ++t){
          if (!std::isfinite(Y_i[t])) {
            Y_eff[t] = 0.0;
            Ai_eff.col(t).zeros();
            if (nw > 0) Wi_eff.col(t).zeros();
          } else {
            valid_obs++;
          }
        }

        denom_sigma_total += tau_ik * valid_obs;

        if (nw == 0){
          a += tau_ik * Y_eff * trans(Ai_eff);
          M += tau_ik * Ai_eff * trans(Ai_eff);
          rowvec mtmp = Y_eff - beta_k * Ai_eff;
          b_total += tau_ik * as_scalar(mtmp * trans(mtmp));
        } else {
          a += tau_ik * (Y_eff * trans(Ai_eff) - delta_k * Wi_eff * trans(Ai_eff));
          c += tau_ik * (Y_eff * trans(Wi_eff) - beta_k * Ai_eff * trans(Wi_eff));
          M += tau_ik * Ai_eff * trans(Ai_eff);
          Sw += tau_ik * Wi_eff * trans(Wi_eff);
          rowvec mtmp = Y_eff - beta_k * Ai_eff - delta_k * Wi_eff;
          b_total += tau_ik * as_scalar(mtmp * trans(mtmp)); 
        }
      }
      
      rowvec newbeta_k = a * arma::solve(M, arma::eye(nbeta[k], nbeta[k]));
      newbeta = join_rows(newbeta, newbeta_k);
      
      if (nw > 0) {
        rowvec newdelta_k = c * arma::solve(Sw, arma::eye(nw, nw));
        newdelta = join_rows(newdelta, newdelta_k); 
      }
    }

    rowvec newsigma(ng);
    newsigma.fill(std::sqrt(b_total / denom_sigma_total));

    NumericVector newpi;
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i) tmp[i] = sum(taux_arma.col(i));
      newpi = tmp / n;
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    rowvec newparam = join_rows(as<rowvec>(newpi), newbeta, newsigma, newdelta);
    rowvec diff_param = abs(newparam - vparam);
    if (all(diff_param < prec)) tour = itermax + 2; 
    
    ++tour;
    vparam = newparam;
    beta = NumericVector(newbeta.begin(), newbeta.end());
    sigma = NumericVector(newsigma.begin(), newsigma.end());
    if (nw > 0) delta = NumericVector(newdelta.begin(), newdelta.end());
    pi = newpi;
  }
  
  return NumericVector(vparam.begin(), vparam.end());
}

// ----------------------------------------------------------------------------
// EM censored
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMCensored_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                             NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                             Nullable<NumericMatrix> TCOV, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  NumericVector pi(ng), beta, sigma, delta;
  
  IntegerVector nbetacum(nbeta.size() + 1);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);

  if (nx == 1){
    pi = param[Range(0, ng - 2)];
    beta = param[Range(ng - 1, ng + sum(nbeta) - 2)];
    sigma = param[Range(ng + sum(nbeta) - 1, ng + sum(nbeta) + ng - 2)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng + sum(nbeta) + ng - 1, param.length() - 1)];
    }
    pi.push_back(1.0 - sum(pi));  
  } else {
    pi = param[Range(0, ng * nx - 1)];
    beta = param[Range(ng * nx, ng * nx + sum(nbeta) - 1)];
    sigma = param[Range(ng * nx + sum(nbeta), ng * nx + sum(nbeta) + ng - 1)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng * nx + sum(nbeta) + ng, param.length() - 1)];
    }
  }
  
  rowvec vparam = join_rows(as<rowvec>(pi), as<rowvec>(beta), as<rowvec>(sigma), as<rowvec>(delta));

  mat Y_arma = as<mat>(Y); 
  
  std::vector<std::vector<mat>> Ai_all(ng, std::vector<mat>(n));
  for (int k = 0; k < ng; ++k) {
    for (int i = 0; i < n; ++i) {
      mat Ai(nbeta[k], period);
      for (int t = 0; t < period; ++t) {
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int kk = 0; kk < nbeta[k]; ++kk) {
          Ai(kk, t) = a_pow;
          a_pow *= a_val;
        }
      }
      Ai_all[k][i] = Ai;
    }
  }

  std::vector<mat> Wi_all(n);
  if (nw > 0) {
    mat mTCOV = as<mat>(TCOV);
    for (int i = 0; i < n; ++i) {
      mat Wi(nw, period);
      for (int t = 0; t < period; ++t) {
        for (int kk = 0; kk < nw; ++kk) {
          Wi(kk, t) = mTCOV(i, t + kk * period);
        }
      }
      Wi_all[i] = Wi;
    }
  }

  int tour = 1;
  while (tour < itermax){

    NumericMatrix taux = ftauxCNORM_cpp(pi, beta, sigma, ng, nbeta, n, A, Y, ymin, ymax, TCOV, delta, nw, nx, X);
    mat taux_arma = as<mat>(taux);
    
    rowvec newbeta, newdelta, newsigma(ng);
    
    rowvec beta_arma = as<rowvec>(beta);
    rowvec delta_arma;
    if (nw > 0) delta_arma = as<rowvec>(delta);
    
    for (int k = 0; k < ng; ++k){
      
      rowvec beta_k = beta_arma.subvec(nbetacum[k], nbetacum[k+1] - 1);
      rowvec delta_k;
      if (nw > 0) delta_k = delta_arma.subvec(k * nw, (k + 1) * nw - 1); 
      
      rowvec a(nbeta[k], fill::zeros), c(nw, fill::zeros);
      mat Sw(nw, nw, fill::zeros);
      mat M(nbeta[k], nbeta[k], fill::zeros); 
      
      double b = 0.0;
      double denom_sigma = 0.0;
      double sig_k = sigma[k];
      double sig_k2 = sig_k * sig_k;
      
      for (int i = 0; i < n; ++i){
        double tau_ik = taux_arma(i, k);
        if (tau_ik < 1e-12) continue; 
        
        rowvec Y_i = Y_arma.row(i);
        mat Ai_eff = Ai_all[k][i]; 
        mat Wi_eff;
        if (nw > 0) Wi_eff = Wi_all[i];
        
        rowvec mu_i = beta_k * Ai_eff;
        if (nw > 0) {
          mu_i += delta_k * Wi_eff;
        }

        rowvec alphamax = (ymax - mu_i) / sig_k;
        rowvec alphamin = (ymin - mu_i) / sig_k; 
        rowvec qmax = arma::normpdf(alphamax) / arma::normcdf(-alphamax);
        rowvec qmin = arma::normpdf(alphamin) / arma::normcdf(alphamin);
        
        rowvec Ytilde_i = Y_i; 
        rowvec Ytilde2_i = square(Y_i); 
        int valid_obs = 0;

        for (int t = 0; t < period; ++t){
          if (!std::isfinite(Y_i[t])) {
            Ytilde_i[t] = 0.0;
            Ytilde2_i[t] = 0.0;
            mu_i[t] = 0.0;
            Ai_eff.col(t).zeros();
            if (nw > 0) Wi_eff.col(t).zeros();
          } else {
            valid_obs++;
            if (Y_i[t] <= ymin){
              Ytilde_i[t] = mu_i[t] - sig_k * qmin[t];
              Ytilde2_i[t] = sig_k2 * (1.0 - alphamin[t] * qmin[t]) + mu_i[t] * mu_i[t] - 2.0 * mu_i[t] * sig_k * qmin[t];
            } else if (Y_i[t] >= ymax){
              Ytilde_i[t] = mu_i[t] + sig_k * qmax[t];
              Ytilde2_i[t] = sig_k2 * (1.0 + alphamax[t] * qmax[t]) + mu_i[t] * mu_i[t] + 2.0 * mu_i[t] * sig_k * qmax[t];
            }
          }
        }
        
        denom_sigma += tau_ik * valid_obs;
        
        if (nw == 0){
          a += tau_ik * Ytilde_i * trans(Ai_eff);
          M += tau_ik * Ai_eff * trans(Ai_eff);
          b += tau_ik * (sum(Ytilde2_i) - 2.0 * dot(Ytilde_i, mu_i) + dot(mu_i, mu_i));
        } else {
          a += tau_ik * (Ytilde_i * trans(Ai_eff) - delta_k * Wi_eff * trans(Ai_eff));
          c += tau_ik * (Ytilde_i * trans(Wi_eff) - beta_k * Ai_eff * trans(Wi_eff));
          M += tau_ik * Ai_eff * trans(Ai_eff);
          Sw += tau_ik * Wi_eff * trans(Wi_eff);
          b += tau_ik * (sum(Ytilde2_i) - 2.0 * dot(Ytilde_i, mu_i) + dot(mu_i, mu_i));
        }
      }
      
      rowvec newbeta_k = a * arma::solve(M, arma::eye(nbeta[k], nbeta[k]));
      newbeta = join_rows(newbeta, newbeta_k);
      
      if (nw > 0) {
        rowvec newdelta_k = c * arma::solve(Sw, arma::eye(nw, nw));
        newdelta = join_rows(newdelta, newdelta_k); 
      }
      
      newsigma[k] = std::sqrt(b / denom_sigma);
    }

    NumericVector newpi;
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i) tmp[i] = sum(taux_arma.col(i));
      newpi = tmp / n;
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    rowvec newparam = join_rows(as<rowvec>(newpi), newbeta, newsigma, newdelta);
    rowvec diff_param = abs(newparam - vparam);
    if (all(diff_param < prec)) tour = itermax + 2; 
    
    ++tour;
    vparam = newparam;
    beta = NumericVector(newbeta.begin(), newbeta.end());
    sigma = NumericVector(newsigma.begin(), newsigma.end());
    if (nw > 0) delta = NumericVector(newdelta.begin(), newdelta.end());
    pi = newpi;
  }
  
  return NumericVector(vparam.begin(), vparam.end());
}

// ----------------------------------------------------------------------------
// EM censored same sigma
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector EMCensoredSigmaunique_cpp(NumericVector param, int ng, int nx, IntegerVector nbeta, int n,
                                        NumericMatrix A, NumericMatrix Y, NumericMatrix X, double ymin, double ymax, 
                                        Nullable<NumericMatrix> TCOV, int nw, int itermax, bool EMIRLS, int refgr){
  
  int period = A.ncol();
  double prec = 0.000001;
  NumericVector pi(ng), beta, sigma, delta;
  
  IntegerVector nbetacum(nbeta.size() + 1);
  std::partial_sum(nbeta.begin(), nbeta.end(), nbetacum.begin() + 1);

  if (nx == 1){
    pi = param[Range(0, ng - 2)];
    beta = param[Range(ng - 1, ng + sum(nbeta) - 2)];
    sigma = param[Range(ng + sum(nbeta) - 1, ng + sum(nbeta) + ng - 2)]; 
    if (param.length() > ng + sum(nbeta) + ng - 1) {
      delta = param[Range(ng + sum(nbeta) + ng - 1, param.length() - 1)];
    }
    pi.push_back(1.0 - sum(pi));  
  } else {
    pi = param[Range(0, ng * nx - 1)];
    beta = param[Range(ng * nx, ng * nx + sum(nbeta) - 1)];
    sigma = param[Range(ng * nx + sum(nbeta), ng * nx + sum(nbeta) + ng - 1)]; 
    if (param.length() > ng * nx + sum(nbeta) + ng) {
      delta = param[Range(ng * nx + sum(nbeta) + ng, param.length() - 1)];
    }
  }
  
  rowvec vparam = join_rows(as<rowvec>(pi), as<rowvec>(beta), as<rowvec>(sigma), as<rowvec>(delta));

  mat Y_arma = as<mat>(Y); 
  
  std::vector<std::vector<mat>> Ai_all(ng, std::vector<mat>(n));
  for (int k = 0; k < ng; ++k) {
    for (int i = 0; i < n; ++i) {
      mat Ai(nbeta[k], period);
      for (int t = 0; t < period; ++t) {
        double a_val = A(i, t);
        double a_pow = 1.0;
        for (int kk = 0; kk < nbeta[k]; ++kk) {
          Ai(kk, t) = a_pow;
          a_pow *= a_val;
        }
      }
      Ai_all[k][i] = Ai;
    }
  }

  std::vector<mat> Wi_all(n);
  if (nw > 0) {
    mat mTCOV = as<mat>(TCOV);
    for (int i = 0; i < n; ++i) {
      mat Wi(nw, period);
      for (int t = 0; t < period; ++t) {
        for (int kk = 0; kk < nw; ++kk) {
          Wi(kk, t) = mTCOV(i, t + kk * period);
        }
      }
      Wi_all[i] = Wi;
    }
  }

  int tour = 1;
  while (tour < itermax){

    NumericMatrix taux = ftauxCNORM_cpp(pi, beta, sigma, ng, nbeta, n, A, Y, ymin, ymax, TCOV, delta, nw, nx, X);
    mat taux_arma = as<mat>(taux);
    
    rowvec newbeta, newdelta;
    double b_total = 0.0; 
    double denom_sigma_total = 0.0;
    
    rowvec beta_arma = as<rowvec>(beta);
    rowvec delta_arma;
    if (nw > 0) delta_arma = as<rowvec>(delta);

    for (int k = 0; k < ng; ++k){
      
      rowvec beta_k = beta_arma.subvec(nbetacum[k], nbetacum[k+1] - 1);
      rowvec delta_k;
      if (nw > 0) delta_k = delta_arma.subvec(k * nw, (k + 1) * nw - 1); 
      
      rowvec a(nbeta[k], fill::zeros), c(nw, fill::zeros);
      mat Sw(nw, nw, fill::zeros);
      mat M(nbeta[k], nbeta[k], fill::zeros); 
      
      double sig_k = sigma[0]; 
      double sig_k2 = sig_k * sig_k;
      
      for (int i = 0; i < n; ++i){
        double tau_ik = taux_arma(i, k);
        if (tau_ik < 1e-12) continue;
        
        rowvec Y_i = Y_arma.row(i);
        mat Ai_eff = Ai_all[k][i]; 
        mat Wi_eff;
        if (nw > 0) Wi_eff = Wi_all[i];
        
        rowvec mu_i = beta_k * Ai_eff;
        if (nw > 0) mu_i += delta_k * Wi_eff;

        rowvec alphamax = (ymax - mu_i) / sig_k;
        rowvec alphamin = (ymin - mu_i) / sig_k; 
        rowvec qmax = arma::normpdf(alphamax) / arma::normcdf(-alphamax);
        rowvec qmin = arma::normpdf(alphamin) / arma::normcdf(alphamin);
        
        rowvec Ytilde_i = Y_i; 
        rowvec Ytilde2_i = square(Y_i); 
        int valid_obs = 0;

        for (int t = 0; t < period; ++t){
          if (!std::isfinite(Y_i[t])) {
            Ytilde_i[t] = 0.0;
            Ytilde2_i[t] = 0.0;
            mu_i[t] = 0.0;
            Ai_eff.col(t).zeros();
            if (nw > 0) Wi_eff.col(t).zeros();
          } else {
            valid_obs++;
            if (Y_i[t] <= ymin){
              Ytilde_i[t] = mu_i[t] - sig_k * qmin[t];
              Ytilde2_i[t] = sig_k2 * (1.0 - alphamin[t] * qmin[t]) + mu_i[t] * mu_i[t] - 2.0 * mu_i[t] * sig_k * qmin[t];
            } else if (Y_i[t] >= ymax){
              Ytilde_i[t] = mu_i[t] + sig_k * qmax[t];
              Ytilde2_i[t] = sig_k2 * (1.0 + alphamax[t] * qmax[t]) + mu_i[t] * mu_i[t] + 2.0 * mu_i[t] * sig_k * qmax[t];
            }
          }
        }

        denom_sigma_total += tau_ik * valid_obs;

        if (nw == 0){
          a += tau_ik * Ytilde_i * trans(Ai_eff);
          M += tau_ik * Ai_eff * trans(Ai_eff);
          b_total += tau_ik * (sum(Ytilde2_i) - 2.0 * dot(Ytilde_i, mu_i) + dot(mu_i, mu_i)); 
        } else {
          a += tau_ik * (Ytilde_i * trans(Ai_eff) - delta_k * Wi_eff * trans(Ai_eff));
          c += tau_ik * (Ytilde_i * trans(Wi_eff) - beta_k * Ai_eff * trans(Wi_eff));
          M += tau_ik * Ai_eff * trans(Ai_eff);
          Sw += tau_ik * Wi_eff * trans(Wi_eff);
          b_total += tau_ik * (sum(Ytilde2_i) - 2.0 * dot(Ytilde_i, mu_i) + dot(mu_i, mu_i)); 
        }
      }
      
      rowvec newbeta_k = a * arma::solve(M, arma::eye(nbeta[k], nbeta[k]));
      newbeta = join_rows(newbeta, newbeta_k);
      
      if (nw > 0) {
        rowvec newdelta_k = c * arma::solve(Sw, arma::eye(nw, nw));
        newdelta = join_rows(newdelta, newdelta_k); 
      }
    }

    rowvec newsigma(ng);
    newsigma.fill(std::sqrt(b_total / denom_sigma_total));

    NumericVector newpi;
    if (nx == 1){
      NumericVector tmp(ng);
      for (int i = 0; i < ng; ++i) tmp[i] = sum(taux_arma.col(i));
      newpi = tmp / n;
    } else {
      newpi = findtheta_cpp(pi, taux, X, n, ng, nx, period, EMIRLS, refgr);
    }

    rowvec newparam = join_rows(as<rowvec>(newpi), newbeta, newsigma, newdelta);
    rowvec diff_param = abs(newparam - vparam);
    if (all(diff_param < prec)) tour = itermax + 2; 
    
    ++tour;
    vparam = newparam;
    beta = NumericVector(newbeta.begin(), newbeta.end());
    sigma = NumericVector(newsigma.begin(), newsigma.end());
    if (nw > 0) delta = NumericVector(newdelta.begin(), newdelta.end());
    pi = newpi;
  }
  
  return NumericVector(vparam.begin(), vparam.end());
}
