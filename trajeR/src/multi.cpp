#include "CommonFunction.h"
#include "CensoredNormal.h"
#include "Logit.h"
#include "ZIP.h"
#include "Pois.h"
#include <RcppArmadillo.h>
// [[Rcpp::depends(RcppArmadillo)]]
#include <Rcpp.h>
using namespace Rcpp;
using namespace arma;
// [[Rcpp::interfaces(r, cpp)]]


// ----------------------------------------------------------------------------
// convtolist
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
List convtolist_cpp(const arma::vec& v, const arma::vec& nelt) {
  
  int num_chunks = nelt.n_elem;
  
  List ltmp(num_chunks);
  
  int offset = 0;
  
  for (int i = 0; i < num_chunks; ++i) {
    int chunk_size = nelt[i];

    if (chunk_size > 0) {
      ltmp[i] = v.subvec(offset, offset + chunk_size - 1);
      offset += chunk_size;
    } else {
      ltmp[i] = NumericVector(0);
    }
  }
  
  return ltmp;
}

// ----------------------------------------------------------------------------
// contruct the matrix in the proof of the number of psy's parameters 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::mat mPsi_cpp(arma::vec psi, List lng) {
  
  int n_blocks = lng.size();
  if (n_blocks <= 1) return arma::mat(); 

  std::vector<int> L(n_blocks);
  for(int i = 0; i < n_blocks; ++i){
    L[i] = as<int>(lng[i]);
  }

  std::vector<int> offsets(n_blocks + 1, 0);
  for (int i = 0; i < n_blocks; ++i) {
    offsets[i+1] = offsets[i] + L[i];
  }
  
  int total_rows = offsets[n_blocks - 1]; 
  int total_cols = offsets[n_blocks];
  
  arma::mat mres(total_rows, total_cols, arma::fill::zeros);
  
  int cpt = 0;
  for (int i = 0; i < n_blocks - 1; ++i) {
    for (int j = i + 1; j < n_blocks; ++j) {
      
      int r_size = L[i] - 1;
      int c_size = L[j] - 1;
      
      if (r_size > 0 && c_size > 0) {
        int r_start = offsets[i] + 1;
        int c_start = offsets[j] + 1;
        int n_elem = r_size * c_size;

        if ((unsigned int)(cpt + n_elem) > psi.n_elem){
          stop("Le vecteur psi est trop court par rapport aux dimensions fournies par lng.");
        }

        mres.submat(r_start, c_start, r_start + r_size - 1, c_start + c_size - 1) = 
          arma::reshape(psi.subvec(cpt, cpt + n_elem - 1), r_size, c_size);
        
        cpt += n_elem;
      }
    }
  }
  
  return mres;
}

// ----------------------------------------------------------------------------
// extract a submatrix of spi
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::mat extmat_cpp(const arma::mat& m, int i, int j, const List& lng){
  
  int si = 0;
  int sj = 0;

  int max_idx = std::max(i, j);

  for (int ind = 0; ind < max_idx; ++ind){
    int val = as<int>(lng[ind]);
    if (ind < i) si += val;
    if (ind < j) sj += val;
  }
  
  int itmp = as<int>(lng[i]);
  int jtmp = as<int>(lng[j]);

  return m.submat(si, sj, si + itmp - 1, sj + jtmp - 1);
}

// ----------------------------------------------------------------------------
//  compute the value muk for a given vector (k1, ..., kJ)
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double mukMult_cpp(const List& ltheta, const arma::mat& mPsi,
                   int i, const arma::vec& vk,
                   const List& lng, const List& lX){
  
  double muk = 0.0;
  int n_lists = ltheta.size();

  std::vector<int> offsets(n_lists + 1, 0);
  for(int k = 0; k < n_lists; ++k){
    offsets[k+1] = offsets[k] + as<int>(lng[k]);
  }

  for(int j = 0; j < n_lists; ++j){

    double spsi = 0.0;
    if (j != 0){
      int col_offset = offsets[j];
      int vj = vk[j];
      
      for (int h = 0; h < j; ++h){
        spsi += mPsi(offsets[h] + vk[h], col_offset + vj);
      } 
    }

    NumericVector vtheta = ltheta[j];
    NumericMatrix mtmp = lX[j]; 
    int ntheta = mtmp.ncol();

    double dot_prod = 0.0;
    int theta_start = vk[j] * ntheta; 
    
    for(int c = 0; c < ntheta; ++c){
      dot_prod += vtheta[theta_start + c] * mtmp(i, c);
    }

    muk += dot_prod + spsi;
  }
  
  return muk;
}
// ----------------------------------------------------------------------------
//  compute the joint probability 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double piikMult_cpp(const List& ltheta,
                    const arma::mat& mPsi,
                    int i,
                    const arma::vec& vk,
                    const List& lng,
                    const List& lX,
                    const arma::mat& mk){

  double target_muk = mukMult_cpp(ltheta, mPsi, i, vk, lng, lX);
  
  double sum_exp_diff = 0.0;
  int itmp = mk.n_rows;

  for (int l = 0; l < itmp; ++l){

    arma::vec current_vk = mk.row(l).t();
    
    double current_muk = mukMult_cpp(ltheta, mPsi, i, current_vk, lng, lX);

    double diff = current_muk - target_muk;

    if (diff > 100.0) diff = 100.0;
    if (diff < -100.0) diff = -100.0;
    
    sum_exp_diff += std::exp(diff);
  }

  return 1.0 / sum_exp_diff;
}
// ----------------------------------------------------------------------------
//  choice of the density in the calculus of the probability
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double densityChoice_cpp(const List& beta,
                         Nullable<NumericVector> alphainit,
                         int i,
                         int k,
                         const IntegerVector& nbeta,
                         const NumericMatrix& A,
                         const NumericMatrix& Y,
                         double ymin,
                         double ymax, 
                         Nullable<NumericMatrix> TCOV,
                         Nullable<List> delta,
                         int nw,
                         Nullable<List> nuinit,
                         Nullable<IntegerVector> nnuinit,
                         const std::string& model){
  
  if (model == "LOGIT"){
    return gkLOGIT_cpp(beta, i, k, nbeta, A, Y, TCOV, delta, nw);
    
  } else if (model == "POIS"){

    return gkPois_cpp(beta, i, k, nbeta, A, Y, TCOV, delta, nw);
    
  } else if (model == "CNORM"){
    NumericVector alpha;
    if (alphainit.isNotNull()) alpha = as<NumericVector>(alphainit);
    
    return gkalpha_cpp(beta, alpha, i, k, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
    
  } else if (model == "ZIP"){
    List nu;
    if (nuinit.isNotNull()) nu = as<List>(nuinit);
    
    IntegerVector nnu;
    if (nnuinit.isNotNull()) nnu = as<IntegerVector>(nnuinit);
    
    return gkZIP_cpp(beta, nu, i, k, nbeta, nnu, A, Y, TCOV, delta, nw);
    
  } else {

    stop("Erreur : Modele inconnu ou non supporté dans densityChoice_cpp (" + model + ")");
    return 0.0;
  }
}
// ----------------------------------------------------------------------------
// Likelihood multiple
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodMult_cpp(arma::vec vparam, List lng, List lnx, List lnbeta, List ln, 
                          List lA, List lY, List lX, List lymin, List lymax, 
                          Nullable<List> lTCOVinit, List lnw, arma::vec vp, arma::mat mk, 
                          List lnnu, std::vector<std::string> model, LogicalVector ssigma) {
  
  if (vp.n_elem < 2) stop("Erreur: Le vecteur vp est trop court.");
  
  arma::vec vpcum = arma::cumsum(vp);
  
  int n_models = lng.size(); 
  
  List ltheta(n_models);
  for (int nl = 0; nl < n_models; ++nl) {
    int start_idx = vpcum[nl];
    int end_idx = vpcum[nl + 1] - 1;
    arma::vec vtmp = (start_idx <= end_idx) ? vparam.subvec(start_idx, end_idx) : arma::vec();
    
    int ilng = as<int>(lng[nl]);
    int ilnx = as<int>(lnx[nl]);
    int theta_len = (ilng - 1) * ilnx;

    arma::vec theta_vec(ilng * ilnx, arma::fill::zeros);
    if (theta_len > 0) {
      theta_vec.subvec(ilnx, ilng * ilnx - 1) = vtmp.subvec(0, theta_len - 1);
    }
    ltheta[nl] = theta_vec;
  }
  
  arma::mat mpsi;
  if (vpcum.n_elem > static_cast<arma::uword>(n_models + 1)) {
    arma::uword psi_start = vpcum[n_models];
    arma::uword psi_end = vpcum[n_models + 1] - 1;
    if (psi_start <= psi_end && psi_end < vparam.n_elem) {
      arma::vec vpsis = vparam.subvec(psi_start, psi_end);
      mpsi = mPsi_cpp(vpsis, lng); 
    } else {
      mpsi = arma::mat(1, 1, arma::fill::zeros);
    }
  } else {
    mpsi = arma::mat(1, 1, arma::fill::zeros);
  }

  List lTCOV;
  bool has_tcov = lTCOVinit.isNotNull();
  if (has_tcov) lTCOV = lTCOVinit.get();
  
  List pre_A(n_models), pre_Y(n_models), pre_X(n_models), pre_TCOV(n_models);
  List pre_nbeta(n_models), pre_nnu(n_models);
  List pre_betaList(n_models), pre_nuList(n_models), pre_alpha(n_models);
  
  for (int m = 0; m < n_models; ++m) {
    pre_A[m] = lA[m]; 
    pre_Y[m] = lY[m]; 
    pre_X[m] = lX[m];
    if (has_tcov && lTCOV.size() > m) pre_TCOV[m] = lTCOV[m];
    
    pre_nbeta[m] = lnbeta[m];
    int start_idx = vpcum[m];
    int end_idx = vpcum[m + 1] - 1;
    arma::vec vtmp = (start_idx <= end_idx) ? vparam.subvec(start_idx, end_idx) : arma::vec();
    int theta_len = (as<int>(lng[m]) - 1) * as<int>(lnx[m]);
    int nbeta_sum = sum(as<IntegerVector>(lnbeta[m]));
    
    if (nbeta_sum > 0) {
      pre_betaList[m] = convtolist_cpp(vtmp.subvec(theta_len, theta_len + nbeta_sum - 1), as<arma::vec>(pre_nbeta[m]));
    }
    
    int offset = theta_len + nbeta_sum;
    if (model[m] == "ZIP") {
      pre_nnu[m] = lnnu[m];
      int nnu_sum = sum(as<IntegerVector>(lnnu[m]));
      if (nnu_sum > 0) {
        pre_nuList[m] = convtolist_cpp(vtmp.subvec(offset, offset + nnu_sum - 1), as<arma::vec>(pre_nnu[m]));
      }
    }

    if (model[m] == "CNORM") {
      bool ssigma_m = ssigma[m];
      int alpha_len = ssigma_m ? 1 : as<int>(lng[m]);
      arma::vec alpha_m = vtmp.subvec(offset, offset + alpha_len - 1);
      
      if (ssigma_m) {
        arma::vec expanded_alpha(as<int>(lng[m]));
        expanded_alpha.fill(alpha_m[0]);
        pre_alpha[m] = expanded_alpha;
      } else {
        pre_alpha[m] = alpha_m;
      }
    }
  }
  
  int n = as<int>(ln[0]);
  int L = mk.n_rows;
  arma::mat mk_t = mk.t(); 
  double ll = 0.0;

  for (int i = 0; i < n; ++i) {
    std::vector<std::vector<double>> dens(n_models);
    for (int m = 0; m < n_models; ++m) {
      int K_m = as<int>(lng[m]);
      dens[m].resize(K_m);
      for (int k = 0; k < K_m; ++k) {
        SEXP arg_alpha = (model[m] == "CNORM" && !Rf_isNull(pre_alpha[m])) ? pre_alpha[m] : R_NilValue;
        SEXP arg_tcov = (has_tcov && lTCOV.size() > m && !Rf_isNull(pre_TCOV[m])) ? pre_TCOV[m] : R_NilValue;
        SEXP arg_nu = (model[m] == "ZIP" && !Rf_isNull(pre_nuList[m])) ? pre_nuList[m] : R_NilValue;
        SEXP arg_nnu = (model[m] == "ZIP") ? pre_nnu[m] : R_NilValue;
        
        dens[m][k] = densityChoice_cpp(as<List>(pre_betaList[m]), arg_alpha, i, k, 
                                       as<IntegerVector>(pre_nbeta[m]), as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), 
                                       as<double>(lymin[m]), as<double>(lymax[m]), arg_tcov, R_NilValue, as<int>(lnw[m]), arg_nu, arg_nnu, model[m]);
      }
    }

    double deno = 0.0;
    for (int l = 0; l < L; ++l) {
      double prodprob = 1.0;
      for (int m = 0; m < n_models; ++m) {
        prodprob *= dens[m][mk(l, m)];
      }
      double piik = piikMult_cpp(ltheta, mpsi, i, mk_t.col(l), lng, lX, mk);
      deno += piik * prodprob;
    }
    
    if (deno < 1e-300) deno = 1e-300; 
    ll += std::log(deno);
  }
  
  return ll;
}

// ----------------------------------------------------------------------------
// LOGIT dif likelihood betak for k and i 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
NumericVector difLbetavkiLOGIT_cpp(List beta, Nullable<List> delta,
                                   int k, int i, int ng, int nx, int n,
                                   IntegerVector nbeta, NumericMatrix A,
                                   NumericMatrix Y, NumericMatrix X,
                                   Nullable<NumericMatrix> TCOV, int nw) {
                                     
  int period = A.ncol();
  NumericVector betas(nbeta[k], 0.0);

  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double L_i = 1.0;
  std::vector<double> grad_t(period, 0.0);

  for (int t = 0; t < period; ++t) {
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)) {

      double eta = muikt[t];
      if (eta > 100.0) eta = 100.0;
      if (eta < -100.0) eta = -100.0;
      
      double pi_it = 1.0 / (1.0 + std::exp(-eta));

      double P_t = (y_val == 1.0) ? pi_it : (1.0 - pi_it);
      L_i *= P_t;

      grad_t[t] = y_val - pi_it;
    }
  }

  if (L_i == 0.0) return betas;

  for (int t = 0; t < period; ++t) {
    if (!R_IsNA(Y(i, t))) {
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int l = 0; l < nbeta[k]; ++l) {

        betas[l] += L_i * grad_t[t] * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas; 
}

// ----------------------------------------------------------------------------
// ZIP dif likelihood betak for k and i
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::vec difLbetavkiZIP_cpp(List beta, List nu, Nullable<List> delta,
                             int k, int i, int ng, int nx,
                             IntegerVector nbeta, IntegerVector nnu,
                             int n, NumericMatrix A, NumericMatrix Y,
                             NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw) {
                               
  int period = A.ncol();
  arma::vec betas(nbeta[k], arma::fill::zeros);

  NumericVector mu_raw = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  NumericVector lambdaikt(period);
  for(int t = 0; t < period; ++t) {
    double eta = mu_raw[t];
    if (eta > 100.0) eta = 100.0;
    if (eta < -100.0) eta = -100.0;
    lambdaikt[t] = std::exp(eta);
  }

  NumericVector nu_vals = nuikt_cpp(nu[k], nnu[k], i, period, A, k);
  NumericVector rhoikt(period);
  
  for(int t = 0; t < period; ++t) {
    rhoikt[t] = 1.0 / (1.0 + std::exp(-nu_vals[t]));
  }
  
  double L_i = 1.0;
  std::vector<double> grad_t(period, 0.0);

  for (int t = 0; t < period; ++t) {
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)) {
      double lam = lambdaikt[t];
      double rho = rhoikt[t];
      double P_t = 0.0;
      double log_deriv_t = 0.0;
      
      if (y_val == 0.0) {

        double p_pois = std::exp(-lam); 
        P_t = rho + (1.0 - rho) * p_pois;
        
        if (P_t > 0.0) {

          log_deriv_t = -((1.0 - rho) * p_pois * lam) / P_t;
        }
      } else {

        double p_pois = R::dpois(y_val, lam, 0); 
        P_t = (1.0 - rho) * p_pois;

        log_deriv_t = y_val - lam;
      }
      
      L_i *= P_t;
      grad_t[t] = log_deriv_t;
    }
  }
  
  if (L_i <= 0.0) return betas;

  for (int t = 0; t < period; ++t) {
    if (!R_IsNA(Y(i, t))) {
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int l = 0; l < nbeta[k]; ++l) {

        betas[l] += L_i * grad_t[t] * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas; 
}
// ----------------------------------------------------------------------------
// ZIP dif likelihood nuk for k and i
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::vec difLnuvkiZIP_cpp(List beta, List nu, Nullable<List> delta,
                           int k, int i, int ng, int nx,
                           IntegerVector nbeta, IntegerVector nnu,
                           int n, NumericMatrix A, NumericMatrix Y,
                           NumericMatrix X, Nullable<NumericMatrix> TCOV, int nw) {
                             
  int period = A.ncol();
  arma::vec nus(nnu[k], arma::fill::zeros);

  NumericVector mu_raw = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  NumericVector lambdaikt(period);
  for(int t = 0; t < period; ++t) {
    double eta = mu_raw[t];
    if (eta > 100.0) eta = 100.0;
    if (eta < -100.0) eta = -100.0;
    lambdaikt[t] = std::exp(eta);
  }
  
  NumericVector nu_vals = nuikt_cpp(nu[k], nnu[k], i, period, A, k);
  
  NumericVector rhoikt(period);
  for(int t = 0; t < period; ++t) {

    double nu_t = nu_vals[t];
    if (nu_t > 100.0) nu_t = 100.0;
    if (nu_t < -100.0) nu_t = -100.0;
    
    rhoikt[t] = 1.0 / (1.0 + std::exp(-nu_t));
  }
  
  double L_i = 1.0;
  std::vector<double> grad_t(period, 0.0);

  for (int t = 0; t < period; ++t) {
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)) {
      double lam = lambdaikt[t];
      double rho = rhoikt[t];
      double P_t = 0.0;
      double log_deriv_t = 0.0;
      
      if (y_val == 0.0) {

        double p_pois = std::exp(-lam); 
        P_t = rho + (1.0 - rho) * p_pois;
        
        if (P_t > 0.0) {

          log_deriv_t = ((1.0 - p_pois) * rho * (1.0 - rho)) / P_t;
        }
      } else {

        double p_pois = R::dpois(y_val, lam, 0); 
        P_t = (1.0 - rho) * p_pois;
        

        log_deriv_t = -rho;
      }
      
      L_i *= P_t;
      grad_t[t] = log_deriv_t;
    }
  }

  if (L_i <= 0.0) return nus;

  for (int t = 0; t < period; ++t) {
    if (!R_IsNA(Y(i, t))) {
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int l = 0; l < nnu[k]; ++l) {

        nus[l] += L_i * grad_t[t] * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return nus; 
}

// ----------------------------------------------------------------------------
// differential betak for k and i
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::vec difbetavkialpha_cpp(List beta, NumericVector alpha, Nullable<List> delta,
                              int k, int i, int ng, int nx,
                              IntegerVector nbeta, int n,
                              NumericMatrix A, NumericMatrix Y,
                              NumericMatrix X, double ymin, double ymax, 
                              Nullable<NumericMatrix> TCOV, int nw) {
  
  int period = A.ncol();
  arma::vec betas(nbeta[k], arma::fill::zeros);

  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double sigma = std::exp(alpha[k]);
  double sigma_sq = sigma * sigma;
  
  double L_i = 1.0;
  std::vector<double> grad_t(period, 0.0);

  for (int t = 0; t < period; ++t) {
    double y_val = Y(i, t);
    
    if (!R_IsNA(y_val)) {
      double mu_t = muikt[t];
      double P_t = 0.0;
      double log_deriv_t = 0.0;
      
      if (y_val <= ymin) {

        double z_min = (ymin - mu_t) / sigma;
        P_t = R::pnorm(z_min, 0.0, 1.0, 1, 0); 
        
        if (P_t > 0.0) {
          log_deriv_t = -(1.0 / sigma) * (R::dnorm(z_min, 0.0, 1.0, 0) / P_t);
        }
      } 
      else if (y_val >= ymax) {

        double z_max = (ymax - mu_t) / sigma;
        P_t = R::pnorm(z_max, 0.0, 1.0, 0, 0);
        
        if (P_t > 0.0) {
          log_deriv_t = (1.0 / sigma) * (R::dnorm(z_max, 0.0, 1.0, 0) / P_t);
        }
      } 
      else {

        double z_t = (y_val - mu_t) / sigma;
        P_t = (1.0 / sigma) * R::dnorm(z_t, 0.0, 1.0, 0);
        
        log_deriv_t = (y_val - mu_t) / sigma_sq;
      }
      
      L_i *= P_t;
      grad_t[t] = log_deriv_t;
    }
  }

  if (L_i <= 0.0) return betas;

  for (int t = 0; t < period; ++t) {
    if (!R_IsNA(Y(i, t))) {
      double a_val = A(i, t);
      double a_pow = 1.0;
      
      for (int l = 0; l < nbeta[k]; ++l) {

        betas[l] += L_i * grad_t[t] * a_pow;
        a_pow *= a_val;
      }
    }
  }
  
  return betas; 
}

// ----------------------------------------------------------------------------
// differential alphak for k and i
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double difalphavki_cpp(List beta, NumericVector alpha, Nullable<List> delta,
                       int k, int i, int ng, int nx,
                       IntegerVector nbeta, int n,
                       NumericMatrix A, NumericMatrix Y,
                       NumericMatrix X, double ymin, double ymax, 
                       Nullable<NumericMatrix> TCOV, int nw) {
  
  int period = A.ncol();

  NumericVector muikt = muikt_cpp(beta[k], nbeta[k], i, period, A, TCOV, delta, nw, k);
  
  double sigma = std::exp(alpha[k]);
  
  double L_i = 1.0;
  double sum_log_deriv = 0.0;

  for (int t = 0; t < period; ++t) {
    double y_val = Y(i, t);

    if (!R_IsNA(y_val)) {
      double mu_t = muikt[t];
      double P_t = 0.0;
      double log_deriv_t = 0.0;
      
      if (y_val <= ymin) {

        double z_min = (ymin - mu_t) / sigma;
        P_t = R::pnorm(z_min, 0.0, 1.0, 1, 0); 
        
        if (P_t > 0.0) {
          log_deriv_t = -z_min * (R::dnorm(z_min, 0.0, 1.0, 0) / P_t);
        }
      } 
      else if (y_val >= ymax) {

        double z_max = (ymax - mu_t) / sigma;
        P_t = R::pnorm(z_max, 0.0, 1.0, 0, 0); 
        
        if (P_t > 0.0) {
          log_deriv_t = z_max * (R::dnorm(z_max, 0.0, 1.0, 0) / P_t);
        }
      } 
      else {

        double z_t = (y_val - mu_t) / sigma;
        P_t = (1.0 / sigma) * R::dnorm(z_t, 0.0, 1.0, 0);
        
        log_deriv_t = z_t * z_t - 1.0;
      }
      
      L_i *= P_t;
      sum_log_deriv += log_deriv_t;
    }
  }

  if (L_i <= 0.0) return 0.0;
  
  return L_i * sum_log_deriv; 
}
// ----------------------------------------------------------------------------
// dif likelihood thetapsi
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::rowvec difLalphaMult_cpp(arma::vec vparam, List lng, List lnx, List lnbeta, List ln, List lA, List lY, List lX, List lymin, List lymax, Nullable<List> lTCOVinit, List lnw, arma::vec vp, arma::mat mk, List lnnu, std::vector<std::string> model, LogicalVector ssigma) {
  
  if (vp.n_elem < 2) stop("Erreur: Le vecteur vp est trop court.");
  
  arma::vec vpcum = arma::cumsum(vp);
  int n_models = vp.n_elem - 2; 
  
  List ltheta(n_models);
  std::vector<arma::vec> lthetas(n_models);
  std::vector<arma::vec> lbetas(n_models);
  std::vector<arma::vec> lalphas(n_models);
  std::vector<arma::vec> lnus(n_models);

  for (int nl = 0; nl < n_models; ++nl) {
    int start_idx = vpcum[nl];
    int end_idx = vpcum[nl + 1] - 1;
    arma::vec vtmp = (start_idx <= end_idx) ? vparam.subvec(start_idx, end_idx) : arma::vec();
    
    int ilng = as<int>(lng[nl]);
    int ilnx = as<int>(lnx[nl]);
    int theta_len = (ilng - 1) * ilnx;

    arma::vec theta_vec(ilng * ilnx, arma::fill::zeros);
    if (theta_len > 0) theta_vec.subvec(ilnx, ilng * ilnx - 1) = vtmp.subvec(0, theta_len - 1);
    ltheta[nl] = theta_vec;
    lthetas[nl] = arma::vec(theta_len, arma::fill::zeros);
    
    int nbeta_sum = sum(as<IntegerVector>(lnbeta[nl]));
    lbetas[nl] = arma::vec(nbeta_sum, arma::fill::zeros);
    
    if (model[nl] == "CNORM") {
      bool ssigma_nl = ssigma[nl];
      lalphas[nl] = arma::vec(ssigma_nl ? 1 : ilng, arma::fill::zeros);
    }
    if (model[nl] == "ZIP") {
      int nnu_sum = sum(as<IntegerVector>(lnnu[nl]));
      lnus[nl] = arma::vec(nnu_sum, arma::fill::zeros);
    }
  }
  
  arma::uword psi_start = vpcum[n_models];
  arma::uword psi_end = vpcum[n_models + 1] - 1;
  arma::mat mpsi;
  arma::vec vpsis;
  if (psi_start <= psi_end && psi_end < vparam.n_elem) {
    vpsis = vparam.subvec(psi_start, psi_end);
    mpsi = mPsi_cpp(vpsis, lng);
    vpsis.zeros(); 
  } else {
    mpsi = arma::mat(1, 1, arma::fill::zeros);
    vpsis = arma::vec();
  }

  List lTCOV;
  bool has_tcov = lTCOVinit.isNotNull();
  if (has_tcov) lTCOV = lTCOVinit.get();
  
  List pre_A(n_models), pre_Y(n_models), pre_X(n_models), pre_TCOV(n_models);
  List pre_nbeta(n_models), pre_nnu(n_models);
  List pre_betaList(n_models), pre_nuList(n_models), pre_alpha(n_models);
  
  for (int m = 0; m < n_models; ++m) {
    pre_A[m] = lA[m]; pre_Y[m] = lY[m]; pre_X[m] = lX[m];
    if (has_tcov && lTCOV.size() > m) pre_TCOV[m] = lTCOV[m];
    
    pre_nbeta[m] = lnbeta[m];
    int start_idx = vpcum[m], end_idx = vpcum[m + 1] - 1;
    arma::vec vtmp = (start_idx <= end_idx) ? vparam.subvec(start_idx, end_idx) : arma::vec();
    int theta_len = (as<int>(lng[m]) - 1) * as<int>(lnx[m]);
    int nbeta_sum = sum(as<IntegerVector>(lnbeta[m]));
    
    if (nbeta_sum > 0) pre_betaList[m] = convtolist_cpp(vtmp.subvec(theta_len, theta_len + nbeta_sum - 1), as<arma::vec>(pre_nbeta[m]));
    
    int offset = theta_len + nbeta_sum;
    if (model[m] == "ZIP") {
      pre_nnu[m] = lnnu[m];
      int nnu_sum = sum(as<IntegerVector>(lnnu[m]));
      if (nnu_sum > 0) pre_nuList[m] = convtolist_cpp(vtmp.subvec(offset, offset + nnu_sum - 1), as<arma::vec>(pre_nnu[m]));
    }

    if (model[m] == "CNORM") {
      bool ssigma_m = ssigma[m];
      int alpha_len = ssigma_m ? 1 : as<int>(lng[m]);
      arma::vec alpha_m = vtmp.subvec(offset, offset + alpha_len - 1);
      
      if (ssigma_m) {
        arma::vec expanded_alpha(as<int>(lng[m]));
        expanded_alpha.fill(alpha_m[0]);
        pre_alpha[m] = expanded_alpha;
      } else {
        pre_alpha[m] = alpha_m;
      }
    }
  }
  
  int n = as<int>(ln[0]);
  int L = mk.n_rows;
  arma::mat mk_t = mk.t(); 

  for (int i = 0; i < n; ++i) {

    std::vector<std::vector<double>> dens(n_models);
    for (int m = 0; m < n_models; ++m) {
      int K_m = as<int>(lng[m]);
      dens[m].resize(K_m);
      for (int k = 0; k < K_m; ++k) {
        SEXP arg_alpha = (model[m] == "CNORM" && !Rf_isNull(pre_alpha[m])) ? pre_alpha[m] : R_NilValue;
        SEXP arg_tcov = (has_tcov && lTCOV.size() > m && !Rf_isNull(pre_TCOV[m])) ? pre_TCOV[m] : R_NilValue;
        SEXP arg_nu = (model[m] == "ZIP" && !Rf_isNull(pre_nuList[m])) ? pre_nuList[m] : R_NilValue;
        SEXP arg_nnu = (model[m] == "ZIP") ? pre_nnu[m] : R_NilValue;
        
        dens[m][k] = densityChoice_cpp(as<List>(pre_betaList[m]), arg_alpha, i, k, 
                                       as<IntegerVector>(pre_nbeta[m]), as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), 
                                       as<double>(lymin[m]), as<double>(lymax[m]), arg_tcov, R_NilValue, as<int>(lnw[m]), arg_nu, arg_nnu, model[m]);
      }
    }

    std::vector<double> vprodprob(L, 1.0);
    std::vector<double> piik(L, 0.0);
    double deno = 0.0;
    
    for (int l = 0; l < L; ++l) {
      for (int m = 0; m < n_models; ++m) vprodprob[l] *= dens[m][mk(l, m)];
      piik[l] = piikMult_cpp(ltheta, mpsi, i, mk_t.col(l), lng, lX, mk);
      deno += piik[l] * vprodprob[l];
    }
    if (deno < 1e-300) deno = 1e-300; 

    for (int j = 0; j < n_models; ++j) {
      int nx_j = as<int>(lnx[j]);
      int indv = 0;
      NumericMatrix X_mat = as<NumericMatrix>(pre_X[j]);
      
      for (int k = 1; k < as<int>(lng[j]); ++k) {
        double spiiikkjin = 0.0, spiikgkjin = 0.0;
        for (int l = 0; l < L; ++l) {
          if (mk(l, j) == k) {
            spiiikkjin += piik[l];
            spiikgkjin += piik[l] * vprodprob[l];
          }
        }
        for (int x = 0; x < nx_j; ++x) {
          lthetas[j][indv] += X_mat(i, x) * (spiikgkjin / deno - spiiikkjin);
          indv++;
        }
      }
    }

    int indv = 0;
    for (int j = 0; j < n_models - 1; ++j) {
      for (int h = j + 1; h < n_models; ++h) {
        int indc = as<int>(lng[h]) - 1;
        int indr = as<int>(lng[j]) - 1;
        for (int l_col = 0; l_col < indc; ++l_col) {
          for (int k_row = 0; k_row < indr; ++k_row) {
            double spiiikkjin = 0.0, spiikgkjin = 0.0;
            for (int comb = 0; comb < L; ++comb) {
              if (mk(comb, j) == k_row + 1 && mk(comb, h) == l_col + 1) {
                spiiikkjin += piik[comb];
                spiikgkjin += piik[comb] * vprodprob[comb];
              }
            }
            vpsis[indv] += (spiikgkjin / deno - spiiikkjin);
            indv++;
          }
        }
      }
    }

    for (int m = 0; m < n_models; ++m) {
      IntegerVector nbetam = as<IntegerVector>(pre_nbeta[m]);

      double total_alpha_grad = 0.0;
      std::vector<double> specific_alpha_grad;
      if (model[m] == "CNORM") specific_alpha_grad.resize(as<int>(lng[m]), 0.0);
      
      for (int k = 0; k < as<int>(lng[m]); ++k) {
        double marginal_prob = 0.0;
        for (int comb = 0; comb < L; ++comb) {
          if (mk(comb, m) == k) {
            double prodtmp = 1.0;
            for (int jtmp = 0; jtmp < n_models; ++jtmp) {
              if (jtmp != m) prodtmp *= dens[jtmp][mk(comb, jtmp)];
            }
            marginal_prob += piik[comb] * prodtmp;
          }
        }
        marginal_prob /= deno;
        
        SEXP arg_alpha = (model[m] == "CNORM" && !Rf_isNull(pre_alpha[m])) ? pre_alpha[m] : R_NilValue;
        SEXP arg_tcov = (has_tcov && lTCOV.size() > m && !Rf_isNull(pre_TCOV[m])) ? pre_TCOV[m] : R_NilValue;
        SEXP arg_nu = (model[m] == "ZIP" && !Rf_isNull(pre_nuList[m])) ? pre_nuList[m] : R_NilValue;
        SEXP arg_nnu = (model[m] == "ZIP") ? pre_nnu[m] : R_NilValue;
        
        if (nbetam[k] > 0) {
          arma::vec difgk_beta;
          if (model[m] == "CNORM") {
            difgk_beta = difbetavkialpha_cpp(as<List>(pre_betaList[m]), arg_alpha, R_NilValue, k, i, as<int>(lng[m]), as<int>(lnx[m]), nbetam, n, as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), as<NumericMatrix>(pre_X[m]), as<double>(lymin[m]), as<double>(lymax[m]), arg_tcov, as<int>(lnw[m]));
          } else if (model[m] == "LOGIT") {
            difgk_beta = difLbetavkiLOGIT_cpp(as<List>(pre_betaList[m]), R_NilValue, k, i, as<int>(lng[m]), as<int>(lnx[m]), n, nbetam, as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), as<NumericMatrix>(pre_X[m]), arg_tcov, as<int>(lnw[m]));
          } else if (model[m] == "ZIP") {
            difgk_beta = difLbetavkiZIP_cpp(as<List>(pre_betaList[m]), arg_nu, R_NilValue, k, i, as<int>(lng[m]), as<int>(lnx[m]), nbetam, arg_nnu, n, as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), as<NumericMatrix>(pre_X[m]), arg_tcov, as<int>(lnw[m]));
          }
          
          if (difgk_beta.n_elem > 0) {
            int offset = 0;
            for (int prev = 0; prev < k; ++prev) offset += nbetam[prev];
            for (int b = 0; b < nbetam[k]; ++b) lbetas[m][offset + b] += difgk_beta[b] * marginal_prob;
          }
        }

        if (model[m] == "CNORM") {
          double difgk_alpha = difalphavki_cpp(as<List>(pre_betaList[m]), arg_alpha, R_NilValue, k, i, as<int>(lng[m]), as<int>(lnx[m]), nbetam, n, as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), as<NumericMatrix>(pre_X[m]), as<double>(lymin[m]), as<double>(lymax[m]), arg_tcov, as<int>(lnw[m]));
          
          specific_alpha_grad[k] = difgk_alpha * marginal_prob;
          total_alpha_grad += specific_alpha_grad[k];
        }

        if (model[m] == "ZIP") {
          IntegerVector nnum = as<IntegerVector>(pre_nnu[m]);
          if (nnum[k] > 0) {
            arma::vec difgk_nu = difLnuvkiZIP_cpp(as<List>(pre_betaList[m]), arg_nu, R_NilValue, k, i, as<int>(lng[m]), as<int>(lnx[m]), nbetam, nnum, n, as<NumericMatrix>(pre_A[m]), as<NumericMatrix>(pre_Y[m]), as<NumericMatrix>(pre_X[m]), arg_tcov, as<int>(lnw[m]));
            int offset = 0;
            for (int prev = 0; prev < k; ++prev) offset += nnum[prev];
            for (int b = 0; b < nnum[k]; ++b) lnus[m][offset + b] += difgk_nu[b] * marginal_prob;
          }
        }
      } 
      if (model[m] == "CNORM") {
        bool ssigma_m = ssigma[m];
        if (ssigma_m) {
          lalphas[m](0) += total_alpha_grad; 
        } else {
          for (int k = 0; k < as<int>(lng[m]); ++k) {
            lalphas[m](k) += specific_alpha_grad[k]; 
          }
        }
      }
      
    }
  }
  
  arma::vec vparams;
  
  for (int j = 0; j < n_models; ++j) {
    if (lthetas[j].n_elem > 0) vparams = arma::join_cols(vparams, lthetas[j]);
    
    if (lbetas[j].n_elem > 0) vparams = arma::join_cols(vparams, lbetas[j]);
    
    if (model[j] == "CNORM" && lalphas[j].n_elem > 0) {
      if (ssigma[j] == true && lalphas[j].n_elem == 1) {
        int lngj = as<int>(lng[j]);
        arma::vec alpha_expanded(lngj, arma::fill::value(lalphas[j](0)));
        vparams = arma::join_cols(vparams, alpha_expanded);
      } else {
        vparams = arma::join_cols(vparams, lalphas[j]);
      }
    }

    if (model[j] == "ZIP" && lnus[j].n_elem > 0) {
      vparams = arma::join_cols(vparams, lnus[j]);
    }
  }
  
  if (vpsis.n_elem > 0) {
    vparams = arma::join_cols(vparams, vpsis);
  }

  return conv_to<arma::rowvec>::from(vparams);
}

// ----------------------------------------------------------------------------
// function piik with vector entry
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double piikMultV_cpp(arma::vec vthetapsi, int i, arma::vec vk, List lng, List lX, arma::mat mk) {
  
  int n_models = lng.size();
  List ltheta(n_models);
  
  uword indmin = 0;

  for (int nl = 0; nl < n_models; ++nl) {
    arma::mat X_mat = as<arma::mat>(lX[nl]);
    int nx = X_mat.n_cols;
    int ng = as<int>(lng[nl]);

    int theta_len = (ng - 1) * nx; 

    arma::vec theta_vec(ng * nx, arma::fill::zeros); 
    
    if (theta_len > 0) {
      theta_vec.subvec(nx, ng * nx - 1) = vthetapsi.subvec(indmin, indmin + theta_len - 1);
    }
    
    ltheta[nl] = theta_vec;
    indmin += theta_len;
  }

  arma::mat mPsi;
  if (indmin < vthetapsi.n_elem) {
    mPsi = mPsi_cpp(vthetapsi.subvec(indmin, vthetapsi.n_elem - 1), lng);
  } else {
    mPsi = arma::mat(1, 1, arma::fill::zeros);
  }

  int n_comb = mk.n_rows;
  std::vector<double> muk_vals(n_comb);
  double max_muk = -1e300;

  for (int l = 0; l < n_comb; ++l) {
    arma::vec mk_row = arma::conv_to<arma::vec>::from(mk.row(l));
    muk_vals[l] = mukMult_cpp(ltheta, mPsi, i, mk_row, lng, lX);
    if (muk_vals[l] > max_muk) max_muk = muk_vals[l];
  }

  double muk_vk = mukMult_cpp(ltheta, mPsi, i, vk, lng, lX);
 
  double sum_exp = 0.0;
  for (int l = 0; l < n_comb; ++l) {
    sum_exp += std::exp(muk_vals[l] - max_muk);
  }

  double log_s = max_muk + std::log(sum_exp);
  
  return std::exp(muk_vk - log_s);
}
// ----------------------------------------------------------------------------
//  Function to find root for theta and psi
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double ThetaPsiPiikMult_cpp(arma::vec vthetapsi, List lng, List lnx, List lnbeta, List ln, List lA, List lY, List lX, List lymin, List lymax, Nullable<List> lTCOVinit, List lnw, arma::mat taux, arma::mat mk) {
  
  int n_models = lng.size();
  List ltheta(n_models);
  uword indmin = 0;

  for (int nl = 0; nl < n_models; ++nl) {
    arma::mat X_mat = as<arma::mat>(lX[nl]);
    int nx = X_mat.n_cols;
    int ng = as<int>(lng[nl]);
    
    int theta_len = nx * (ng - 1);
    arma::vec theta_vec(nx * ng, arma::fill::zeros);
    
    if (theta_len > 0) {
      theta_vec.subvec(nx, nx * ng - 1) = vthetapsi.subvec(indmin, indmin + theta_len - 1);
    }
    
    ltheta[nl] = theta_vec;
    indmin += theta_len;
  }
  
  arma::mat mPsi;
  if (indmin < vthetapsi.n_elem) {
    mPsi = mPsi_cpp(vthetapsi.subvec(indmin, vthetapsi.n_elem - 1), lng);
  } else {
    mPsi = arma::mat(1, 1, arma::fill::zeros);
  }
  
  double s = 0.0;

  int n = as<int>(ln[0]); 
  int n_comb = mk.n_rows;
  int offset_taux = lA.size(); 

  for (int i = 0; i < n; ++i) {
    
    std::vector<double> muk(n_comb);
    double max_muk = -1e300;

    for (int ind = 0; ind < n_comb; ++ind) {
      arma::vec mk_row = arma::conv_to<arma::vec>::from(mk.row(ind));
      muk[ind] = mukMult_cpp(ltheta, mPsi, i, mk_row, lng, lX);
      if (muk[ind] > max_muk) max_muk = muk[ind];
    }

    double sum_exp = 0.0;
    for (int ind = 0; ind < n_comb; ++ind) {
      sum_exp += std::exp(muk[ind] - max_muk);
    }
    double log_sum = max_muk + std::log(sum_exp);

    for (int ind = 0; ind < n_comb; ++ind) {
      s += taux(ind, i + offset_taux) * (muk[ind] - log_sum);
    }
  }
  
  return s;
}
// ----------------------------------------------------------------------------
//  diferential of piik by theta and psi
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
arma::vec difThetaPsiPiikMult_cpp(arma::vec vthetapsi, List lng, List lnx, List lnbeta, List ln, List lA, List lY, List lX, List lymin, List lymax, Nullable<List> lTCOVinit, List lnw, arma::mat taux, arma::mat mk) {
  
  int n_models = lng.size();
  int n_obs = as<int>(ln[0]);
  int L_comb = mk.n_rows;
  int offset_taux = lA.size();

  List ltheta(n_models);
  int cur_ptr = 0;
  for (int j = 0; j < n_models; ++j) {
    int ng_j = as<int>(lng[j]);
    int nx_j = as<int>(lnx[j]);
    int theta_len = (ng_j - 1) * nx_j;
    
    arma::vec theta_vec(ng_j * nx_j, arma::fill::zeros);
    theta_vec.subvec(nx_j, ng_j * nx_j - 1) = vthetapsi.subvec(cur_ptr, cur_ptr + theta_len - 1);
    ltheta[j] = theta_vec;
    cur_ptr += theta_len;
  }

  int n_psi_params = vthetapsi.size() - cur_ptr;
  arma::mat mPsi = mPsi_cpp(vthetapsi.subvec(cur_ptr, vthetapsi.size() - 1), lng);

  arma::mat P_mat(L_comb, n_obs);
  for (int i = 0; i < n_obs; ++i) {
    arma::vec muk(L_comb);
    double max_muk = -1e300;
    for (int l = 0; l < L_comb; ++l) {
      muk[l] = mukMult_cpp(ltheta, mPsi, i, mk.row(l).t(), lng, lX);
      if (muk[l] > max_muk) max_muk = muk[l];
    }
    double log_sum = max_muk + std::log(arma::sum(arma::exp(muk - max_muk)));
    P_mat.col(i) = arma::exp(muk - log_sum);
  }

  arma::vec grad_theta(cur_ptr, arma::fill::zeros);
  int grad_ptr = 0;
  for (int j = 0; j < n_models; ++j) {
    int ng_j = as<int>(lng[j]);
    int nx_j = as<int>(lnx[j]);
    arma::mat mlX = as<arma::mat>(lX[j]);
    for (int k = 1; k < ng_j; ++k) {
      uvec ids = find(mk.col(j) == k);
      for (int l = 0; l < nx_j; ++l) {
        double val = 0;
        for (int i = 0; i < n_obs; ++i) {
          double diff = 0;
          for (unsigned int c = 0; c < ids.n_elem; ++c) {
            diff += (taux(ids[c], i + offset_taux) - P_mat(ids[c], i));
          }
          val += mlX(i, l) * diff;
        }
        grad_theta(grad_ptr++) = val;
      }
    }
  }

  arma::vec grad_psi(n_psi_params, arma::fill::zeros);
  int psi_ptr = 0;
  for (int j = 0; j < n_models - 1; ++j) {
    int ng_j = as<int>(lng[j]);
    for (int h = j + 1; h < n_models; ++h) {
      int ng_h = as<int>(lng[h]);
      int indr = ng_j - 1;
      int indc = ng_h - 1;
      for (int l_col = 0; l_col < indc; ++l_col) {
        for (int k_row = 0; k_row < indr; ++k_row) {
          uvec ids = find((mk.col(j) == k_row + 1) && (mk.col(h) == l_col + 1));
          for (int i = 0; i < n_obs; ++i) {
            double diff = 0.0;
            for (unsigned int c = 0; c < ids.n_elem; ++c) {
              diff += (taux(ids[c], i + offset_taux) - P_mat(ids[c], i));
            }
            grad_psi(psi_ptr) += diff;
          }
          psi_ptr++;
        }
      }
    }
  }
  
  return arma::join_cols(grad_theta, grad_psi);
}

// ----------------------------------------------------------------------------
//  choice of the density in the calculus of the probability for the EM algorithm
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double EMdensityChoice_cpp(const List& beta,
                           Nullable<NumericVector> sigmainit,
                           int i,
                           int k,
                           const IntegerVector& nbeta,
                           const NumericMatrix& A,
                           const NumericMatrix& Y,
                           double ymin,
                           double ymax, 
                           Nullable<NumericMatrix> TCOV,
                           Nullable<List> delta,
                           int nw,
                           Nullable<List> nuinit,
                           Nullable<IntegerVector> nnuinit,
                           const std::string& model) {
                             
  if (model == "LOGIT") {
    return gkLOGIT_cpp(beta, i, k, nbeta, A, Y, TCOV, delta, nw);
    
  } else if (model == "CNORM") {
    NumericVector sigma;
    if (sigmainit.isNotNull()) sigma = as<NumericVector>(sigmainit);

    return gkCNORM_cpp(beta, sigma, i + 1, k + 1, nbeta, A, Y, ymin, ymax, TCOV, delta, nw);
    
  } else if (model == "ZIP") {
    List nu;
    if (nuinit.isNotNull()) nu = as<List>(nuinit);
    
    IntegerVector nnu;
    if (nnuinit.isNotNull()) nnu = as<IntegerVector>(nnuinit);
    
    return gkZIP_cpp(beta, nu, i, k, nbeta, nnu, A, Y, TCOV, delta, nw);
    
  } else if (model == "POIS") {

    return gkPois_cpp(beta, i, k, nbeta, A, Y, TCOV, delta, nw);
    
  } else {

    stop("Erreur : Modèle inconnu ou non supporté dans EMdensityChoice_cpp (" + model + ")");
    return 0.0;
  }
}

// ----------------------------------------------------------------------------
//  Function rate multiple
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
List ftauxPiikMult_cpp(List lthetainit, arma::mat mPsi, List lbeta, Nullable<List> lsigmainit, List lng, List lnbeta, List ln, List lA, List lY, List lymin, List lymax, Nullable<List> lTCOVinit, List ldelta, List lnw, List lnx, List lX, arma::mat mk, arma::vec vp, Nullable<List> nuinit, Nullable<List> nnuinit, std::vector<std::string> model) {
  
  int n_models = lng.size();
  
  List ltheta(n_models);
  for (int nl = 0; nl < n_models; ++nl) {
    arma::mat mX = as<arma::mat>(lX[nl]);
    int nx = mX.n_cols;
    arma::vec z(nx, arma::fill::zeros);
    arma::vec vtmp = as<arma::vec>(lthetainit[nl]);
    ltheta[nl] = arma::join_cols(z, vtmp);
  }

  List lTCOV, lsigma, lnu, lnnu;
  bool has_tcov = lTCOVinit.isNotNull(); if (has_tcov) lTCOV = lTCOVinit.get();
  bool has_sigma = lsigmainit.isNotNull(); if (has_sigma) lsigma = lsigmainit.get();
  bool has_nu = nuinit.isNotNull(); if (has_nu) lnu = nuinit.get();
  bool has_nnu = nnuinit.isNotNull(); if (has_nnu) lnnu = nnuinit.get();
  
  List pre_betaList(n_models), pre_nuList(n_models);
  std::vector<NumericMatrix> pre_A(n_models), pre_Y(n_models);
  std::vector<IntegerVector> pre_nbeta(n_models), pre_nnu(n_models);
  std::vector<NumericVector> pre_sigma(n_models);
  std::vector<SEXP> pre_tcov(n_models, R_NilValue); 
  
  for (int m = 0; m < n_models; ++m) {
    pre_A[m] = as<NumericMatrix>(lA[m]);
    pre_Y[m] = as<NumericMatrix>(lY[m]);
    pre_nbeta[m] = as<IntegerVector>(lnbeta[m]);
    pre_betaList[m] = convtolist_cpp(as<arma::vec>(lbeta[m]), as<arma::vec>(pre_nbeta[m]));
    
    if (has_tcov && lTCOV.size() > m) pre_tcov[m] = lTCOV[m];
    if (has_sigma && model[m] == "CNORM" && lsigma.size() > m) pre_sigma[m] = as<NumericVector>(lsigma[m]);
    
    if (model[m] == "ZIP") {
      pre_nnu[m] = as<IntegerVector>(lnnu[m]);
      pre_nuList[m] = convtolist_cpp(as<arma::vec>(lnu[m]), as<arma::vec>(pre_nnu[m]));
    }
  }
  
  int n = as<int>(ln[0]);
  int L_comb = mk.n_rows;
  
  arma::mat P_taux(L_comb, n, arma::fill::zeros);
  arma::mat P_piik(L_comb, n, arma::fill::zeros);

  for (int i = 0; i < n; ++i) {
    
    std::vector<std::vector<double>> dens(n_models);
    for (int m = 0; m < n_models; ++m) {
      int K_m = as<int>(lng[m]);
      dens[m].resize(K_m);
      for (int k = 0; k < K_m; ++k) {
        SEXP arg_sigma = (model[m] == "CNORM" && has_sigma) ? static_cast<SEXP>(pre_sigma[m]) : R_NilValue;
        SEXP arg_nu = (model[m] == "ZIP" && has_nu) ? static_cast<SEXP>(pre_nuList[m]) : R_NilValue;
        SEXP arg_nnu = (model[m] == "ZIP" && has_nnu) ? static_cast<SEXP>(pre_nnu[m]) : R_NilValue;
        
        dens[m][k] = EMdensityChoice_cpp(as<List>(pre_betaList[m]), arg_sigma, i, k, pre_nbeta[m], pre_A[m], pre_Y[m], 
                                         as<double>(lymin[m]), as<double>(lymax[m]), pre_tcov[m], ldelta, as<int>(lnw[m]), arg_nu, arg_nnu, model[m]);
      }
    }
    
    std::vector<double> muk(L_comb);
    double max_muk = -1e300;
    for (int l = 0; l < L_comb; ++l) {
      arma::vec vk = arma::conv_to<arma::vec>::from(mk.row(l));
      muk[l] = mukMult_cpp(ltheta, mPsi, i, vk, lng, lX);
      if (muk[l] > max_muk) max_muk = muk[l];
    }
    
    double sum_exp = 0.0;
    for (int l = 0; l < L_comb; ++l) sum_exp += std::exp(muk[l] - max_muk);
    double log_sum = max_muk + std::log(sum_exp);
    
    double deno = 0.0;
    std::vector<double> prob_comb(L_comb);
    std::vector<double> piik(L_comb);
    
    for (int l = 0; l < L_comb; ++l) {
      piik[l] = std::exp(muk[l] - log_sum);
      double prod = 1.0;
      for (int m = 0; m < n_models; ++m) {

        int k_idx = std::round(mk(l, m)); 
        prod *= dens[m][k_idx];
      }
      prob_comb[l] = piik[l] * prod;
      deno += prob_comb[l];
    }
    
    if (deno < 1e-300) deno = 1e-300;
    
    for (int l = 0; l < L_comb; ++l) {
      P_taux(l, i) = prob_comb[l] / deno;
      P_piik(l, i) = piik[l];
    }
  }
  
  arma::mat sol = arma::join_rows(mk, P_taux);
  arma::mat sol2 = arma::join_rows(mk, P_piik);
  
  return List::create(sol, sol2);
}

// ----------------------------------------------------------------------------
//  Likelihood EM
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
double likelihoodMultEM_cpp(List lthetainit, arma::mat mPsi, List lbeta, Nullable<List> lsigmainit, List lng, List lnx, List lnbeta, List ln, List lA, List lY, List lX, List lymin, List lymax, Nullable<List> lTCOVinit, List ldelta, List lnw, arma::mat mk, arma::mat mprob, arma::vec vp, Nullable<List> nuinit, Nullable<List> nnuinit, std::vector<std::string> model) {
  
  int n_models = lng.size();

  List lTCOV, lsigma, lnu, lnnu;
  bool has_tcov = lTCOVinit.isNotNull(); if (has_tcov) lTCOV = lTCOVinit.get();
  bool has_sigma = lsigmainit.isNotNull(); if (has_sigma) lsigma = lsigmainit.get();
  bool has_nu = nuinit.isNotNull(); if (has_nu) lnu = nuinit.get();
  bool has_nnu = nnuinit.isNotNull(); if (has_nnu) lnnu = nnuinit.get();
  
  std::vector<List> pre_betaList(n_models);
  std::vector<List> pre_nuList(n_models);
  std::vector<NumericMatrix> pre_A(n_models), pre_Y(n_models);
  std::vector<IntegerVector> pre_nbeta(n_models), pre_nnu(n_models);
  std::vector<NumericVector> pre_sigma(n_models);
  std::vector<SEXP> pre_tcov(n_models, R_NilValue);
  
  for (int m = 0; m < n_models; ++m) {
    pre_A[m] = as<NumericMatrix>(lA[m]);
    pre_Y[m] = as<NumericMatrix>(lY[m]);
    pre_nbeta[m] = as<IntegerVector>(lnbeta[m]);
    pre_betaList[m] = convtolist_cpp(as<arma::vec>(lbeta[m]), as<arma::vec>(pre_nbeta[m]));
    
    if (has_tcov && lTCOV.size() > m) pre_tcov[m] = lTCOV[m];
    if (has_sigma && model[m] == "CNORM" && lsigma.size() > m) pre_sigma[m] = as<NumericVector>(lsigma[m]);
    
    if (model[m] == "ZIP") {
      pre_nnu[m] = as<IntegerVector>(lnnu[m]);
      pre_nuList[m] = convtolist_cpp(as<arma::vec>(lnu[m]), as<arma::vec>(pre_nnu[m]));
    }
  }
  
  int n = as<int>(ln[0]);
  int L_comb = mk.n_rows;
  int offset = lA.size();
  
  double log_lik = 0.0;

  for (int i = 0; i < n; ++i) {

    std::vector<std::vector<double>> dens(n_models);
    for (int m = 0; m < n_models; ++m) {
      int K_m = as<int>(lng[m]);
      dens[m].resize(K_m);
      for (int k = 0; k < K_m; ++k) {
        SEXP arg_sigma = (model[m] == "CNORM" && has_sigma) ? static_cast<SEXP>(pre_sigma[m]) : R_NilValue;
        SEXP arg_nu = (model[m] == "ZIP" && has_nu) ? static_cast<SEXP>(pre_nuList[m]) : R_NilValue;
        SEXP arg_nnu = (model[m] == "ZIP" && has_nnu) ? static_cast<SEXP>(pre_nnu[m]) : R_NilValue;
        
        dens[m][k] = EMdensityChoice_cpp(pre_betaList[m], arg_sigma, i, k, pre_nbeta[m], pre_A[m], pre_Y[m], 
                                         as<double>(lymin[m]), as<double>(lymax[m]), pre_tcov[m], ldelta, as<int>(lnw[m]), arg_nu, arg_nnu, model[m]);
      }
    }

    double s = 0.0;
    for (int l = 0; l < L_comb; ++l) {
      double prodprob = 1.0;
      for (int m = 0; m < n_models; ++m) {
        int k_idx = std::round(mk(l, m));
        prodprob *= dens[m][k_idx];
      }
      s += mprob(l, i + offset) * prodprob;
    }

    if (s < 1e-300) s = 1e-300;
    
    log_lik += std::log(s);
  }
  
  return log_lik;
}

// ----------------------------------------------------------------------------
//  find parameters for the CNORM model
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
List EMCNORMparam(arma::vec beta, int nw, int ng, int n, int period, int j,
                  arma::vec nbeta, arma::mat Y, List lA, arma::mat taux,
                  arma::vec nbetacum, Nullable<List> lTCOV, Nullable<List> ldelta) {
  
  arma::vec newbeta;
  arma::mat A_mat = as<arma::mat>(lA[j]);
  int offset_taux = lA.size();

  arma::vec group_col = taux.col(j);
  
  double total_weighted_rss = 0.0;
  double total_n_period = 0.0;

  for (int k = 0; k < ng; ++k) {
    int deg = nbeta[k];
    arma::mat XtX(deg, deg, fill::zeros);
    arma::vec XtY(deg, fill::zeros);
  
    uvec ind_k = find(group_col == k);
    
    if (ind_k.is_empty()) {
        newbeta = join_cols(newbeta, zeros<vec>(deg));
        continue;
    }

    for (int i = 0; i < n; ++i) {
      vec weights_i = taux.col(i + offset_taux);
      double sigtaux = sum(weights_i(ind_k));
      
      if (sigtaux < 1e-12) continue;

      for (int t = 0; t < period; ++t) {
        if (!std::isfinite(Y(i, t))) continue; // IGNORER LES NA

        double val = A_mat(i, t);
        arma::colvec Xi_t(deg);
        double p_val = 1.0;
        for (int p = 0; p < deg; ++p) {
          Xi_t(p) = p_val;
          p_val *= val; 
        }
        
        XtX += sigtaux * (Xi_t * Xi_t.t());
        XtY += sigtaux * (Xi_t * Y(i, t));
      }
    }

    arma::vec sol_beta = solve(XtX, XtY);
    newbeta = join_cols(newbeta, sol_beta);

    for (int i = 0; i < n; ++i) {
      vec weights_i = taux.col(i + offset_taux);
      double sigtaux = sum(weights_i(ind_k));
      if (sigtaux < 1e-12) continue;
      
      for (int t = 0; t < period; ++t) {
        if (!std::isfinite(Y(i, t))) continue; // IGNORER LES NA

        double val = A_mat(i, t);
        arma::colvec Xi_t(deg);
        double p_val = 1.0;
        for (int p = 0; p < deg; ++p) {
          Xi_t(p) = p_val;
          p_val *= val;
        }
        
        double resid = Y(i, t) - as_scalar(Xi_t.t() * sol_beta);
        total_weighted_rss += sigtaux * (resid * resid);
        total_n_period += sigtaux; 
      }
    }
  }
  
  double sigma_val = std::sqrt(total_weighted_rss / total_n_period);
  arma::vec newsigma(ng);
  newsigma.fill(sigma_val);
  
  return List::create(Named("beta") = newbeta, Named("sigma") = newsigma);
}

// ----------------------------------------------------------------------------
//  find parameters for the LOGIT model
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
List EMLOGITparam(arma::vec beta, 
                  int nw, 
                  int ng,
                  int n,
                  int period,
                  int j,
                  arma::vec nbeta,
                  arma::mat Y,
                  List lA,
                  arma::mat taux,
                  arma::vec nbetacum,
                  Nullable<List> lTCOV,
                  Nullable<List> ldelta) {
  
  arma::vec newbeta_all;
  arma::mat A_mat = as<arma::mat>(lA[j]);
  int offset_taux = lA.size();
  arma::vec group_col = taux.col(j);

  for (int k = 0; k < ng; ++k) {
    int deg = nbeta[k];
    arma::vec betaIRLS = beta.subvec(nbetacum[k], nbetacum[k+1]-1);
    arma::vec diff_beta(deg);
    diff_beta.fill(1.0);
    int iter = 0;
    
    uvec ind_k = find(group_col == k);
    
    while(any(abs(diff_beta) > 1e-6) && iter < 100) {
      iter++;

      arma::mat XtWX(deg, deg, fill::zeros);
      arma::vec XtWz(deg, fill::zeros);

      for (int i = 0; i < n; ++i) {

        vec weights_i = taux.col(i + offset_taux);
        double sigtaux = sum(weights_i(ind_k));
        
        if (sigtaux < 1e-12) continue;

        for (int t = 0; t < period; ++t) {

          arma::vec Xi_t(deg);
          double val = A_mat(i, t);
          double p_val = 1.0;
          for (int p = 0; p < deg; ++p) {
            Xi_t(p) = p_val;
            p_val *= val;
          }

          double eta = as_scalar(betaIRLS.t() * Xi_t);

          double rho = 1.0 / (1.0 + std::exp(-std::clamp(eta, -20.0, 20.0)));
          double weight_glm = rho * (1.0 - rho);

          double total_w = sigtaux * weight_glm;
          if (total_w < 1e-14) total_w = 1e-14;

          double z_t = eta + (Y(i, t) - rho) / weight_glm;

          XtWX += total_w * (Xi_t * Xi_t.t());
          XtWz += total_w * Xi_t * z_t;
        }
      }

      arma::vec next_beta = solve(XtWX, XtWz, solve_opts::fast);
      diff_beta = next_beta - betaIRLS;
      betaIRLS = next_beta;
    }
    newbeta_all = join_cols(newbeta_all, betaIRLS);
  }
  
  return List::create(Named("beta") = newbeta_all);
}


// [[Rcpp::export]]
List EMZIPparam(arma::vec beta, 
                arma::vec nu,
                int nw, 
                int ng,
                int n,
                int period,
                int j,
                arma::vec nbeta,
                arma::vec nnu,
                arma::mat Y,
                List lA,
                arma::mat taux,
                arma::vec nbetacum,
                arma::vec nnucum,
                Nullable<IntegerVector> ndeltacum,
                Nullable<List> lTCOVinit,
                Nullable<List> ldeltainit) {
  
  arma::vec newbeta_all(sum(nbeta), fill::zeros);
  arma::vec newnu_all(sum(nnu), fill::zeros);
  
  arma::mat A_mat = as<arma::mat>(lA[j]);
  int offset_taux = lA.size();
  arma::vec group_col = taux.col(j);

  for (int k = 0; k < ng; ++k) {
    int deg_b = nbeta[k];
    int deg_n = nnu[k];
    
    arma::vec betaIRLS = beta.subvec(nbetacum[k], nbetacum[k+1]-1);
    arma::vec nuIRLS = nu.subvec(nnucum[k], nnucum[k+1]-1);
    arma::vec diff(deg_b + deg_n, fill::ones);
    int iter = 0;
    
    uvec ind_k = find(group_col == k);
    if (ind_k.is_empty()) continue;

    while(any(abs(diff) > 1e-6) && iter < 100) {
      iter++;

      arma::mat XtWX_n(deg_n, deg_n, fill::zeros);
      arma::vec XtWz_n(deg_n, fill::zeros);

      arma::mat XtWX_b(deg_b, deg_b, fill::zeros);
      arma::vec XtWz_b(deg_b, fill::zeros);

      for (int i = 0; i < n; ++i) {
        vec weights_i = taux.col(i + offset_taux);
        double sigtaux = sum(weights_i(ind_k));
        if (sigtaux < 1e-12) continue;

        for (int t = 0; t < period; ++t) {

          arma::vec Xi_b(deg_b);
          double val = A_mat(i, t);
          double p_val = 1.0;
          for (int p = 0; p < deg_b; ++p) { Xi_b(p) = p_val; p_val *= val; }
          
          arma::vec Xi_n(deg_n);
          p_val = 1.0;
          for (int p = 0; p < deg_n; ++p) { Xi_n(p) = p_val; p_val *= val; }

          double eta_n = as_scalar(nuIRLS.t() * Xi_n);
          double rho = 1.0 / (1.0 + std::exp(-std::clamp(eta_n, -20.0, 20.0)));
          
          double eta_b = as_scalar(betaIRLS.t() * Xi_b);
          double lambda = std::exp(std::clamp(eta_b, -20.0, 20.0));

          double sikt = 0.0;
          if (Y(i, t) == 0) {
            double p_zero_poisson = std::exp(-lambda);
            sikt = rho / (rho + (1.0 - rho) * p_zero_poisson);
          }

          double w_n = std::max(rho * (1.0 - rho), 1e-10);
          double z_n = eta_n + (sikt - rho) / w_n;
          XtWX_n += (sigtaux * w_n) * (Xi_n * Xi_n.t());
          XtWz_n += (sigtaux * w_n) * Xi_n * z_n;

          double w_b = (1.0 - sikt) * lambda;
          if (w_b > 1e-12) {
            double z_b = eta_b + (Y(i, t) / lambda - 1.0);
            XtWX_b += sigtaux * w_b * (Xi_b * Xi_b.t());
            XtWz_b += sigtaux * w_b * Xi_b * z_b;
          }
        }
      }

      arma::vec next_nu, next_beta;
      bool s1 = solve(next_nu, XtWX_n, XtWz_n);
      bool s2 = solve(next_beta, XtWX_b, XtWz_b);

      if (!s1 || !s2) break;

      diff = join_cols(next_beta - betaIRLS, next_nu - nuIRLS);
      betaIRLS = next_beta;
      nuIRLS = next_nu;
    }

    for(int p=0; p<deg_b; ++p) newbeta_all(nbetacum[k] + p) = betaIRLS(p);
    for(int p=0; p<deg_n; ++p) newnu_all(nnucum[k] + p) = nuIRLS(p);
  }

  return List::create(Named("beta") = newbeta_all, Named("nu") = newnu_all);
}

// ----------------------------------------------------------------------------
//  EM 
// ----------------------------------------------------------------------------
// [[Rcpp::export]]
List EMMult_cpp(List lparam, List lng, List lnx, List lnbeta, List lnnu, List ln, List lA, List lY, List lX, List lymin, List lymax, Nullable<List> lTCOVinit, List lnw, arma::mat mk, arma::vec vp, std::vector<std::string> model, int itermax, bool EMIRLS) {
  
  double prec = 1e-6;
  int n_models = lng.size();
  int n_obs = as<int>(ln[0]);
  
  List ltheta(n_models), lbeta(n_models), lsigma(n_models), lnu(n_models);
  vec vthetapsi;

  for (int nl = 0; nl < n_models; ++nl) {
    vec vtmp = as<vec>(lparam[nl]);
    int nx = as<int>(lnx[nl]);
    int ng = as<int>(lng[nl]);
    int theta_len = (ng - 1) * nx;
    
    ltheta[nl] = vtmp.subvec(0, theta_len - 1);
    vthetapsi = join_cols(vthetapsi, as<vec>(ltheta[nl])); 
    
    int beta_len = sum(as<vec>(lnbeta[nl]));
    lbeta[nl] = vtmp.subvec(theta_len, theta_len + beta_len - 1);
    
    int offset = theta_len + beta_len;
    if (model[nl] == "CNORM") {
      arma::vec alpha_in = vtmp.subvec(offset, offset + ng - 1);
      lsigma[nl] = arma::exp(alpha_in);
    } else if (model[nl] == "ZIP") {
      int nu_len = sum(as<vec>(lnnu[nl]));
      lnu[nl] = vtmp.subvec(offset, offset + nu_len - 1);
    }
  }

  vec vpsi = as<vec>(lparam[n_models]);
  int nbtheta = vthetapsi.n_elem;
  vthetapsi = join_cols(vthetapsi, vpsi);
  mat mpsi = mPsi_cpp(vpsi, lng);

  int tour = 1;
  Environment stats("package:stats");
  Function optim = stats["optim"];
  
  while (tour <= itermax) {

    List etmp = ftauxPiikMult_cpp(ltheta, mpsi, lbeta, lsigma, lng, lnbeta, ln, lA, lY, lymin, lymax, lTCOVinit, List::create(), lnw, lnx, lX, mk, vp, lnu, lnnu, model);
    mat taux = etmp[0];
    mat mprob = etmp[1];
    
    double like = likelihoodMultEM_cpp(ltheta, mpsi, lbeta, lsigma, lng, lnx, lnbeta, ln, lA, lY, lX, lymin, lymax, lTCOVinit, List::create(), lnw, mk, mprob, vp, lnu, lnnu, model);
    Rprintf("iter %3d LogLik: %.6f\n", tour, like);

    List lnewbeta(n_models), lnewsigma(n_models), lnewnu(n_models);
    for (int j = 0; j < n_models; ++j) {
      vec nbetaj = as<vec>(lnbeta[j]);
      vec nbetacumj = join_cols(zeros<vec>(1), cumsum(nbetaj));
      
      if (model[j] == "CNORM") {
        List mtmp = EMCNORMparam(lbeta[j], lnw[j], lng[j], n_obs, as<mat>(lA[j]).n_cols, j, nbetaj, lY[j], lA, taux, nbetacumj, lTCOVinit, List::create());
        lnewbeta[j] = mtmp[0]; lnewsigma[j] = mtmp[1];
      } else if (model[j] == "LOGIT") {
        List mtmp = EMLOGITparam(lbeta[j], lnw[j], lng[j], n_obs, as<mat>(lA[j]).n_cols, j, nbetaj, lY[j], lA, taux, nbetacumj, lTCOVinit, List::create());
        lnewbeta[j] = mtmp[0];
      } else if (model[j] == "ZIP") {
        vec nnuj = as<vec>(lnnu[j]);
        vec nnucumj = join_cols(zeros<vec>(1), cumsum(nnuj));
        List mtmp = EMZIPparam(lbeta[j], lnu[j], lnw[j], lng[j], n_obs, as<mat>(lA[j]).n_cols, j, nbetaj, nnuj, lY[j], lA, taux, nbetacumj, nnucumj, R_NilValue, lTCOVinit, List::create());
        lnewbeta[j] = mtmp[0]; lnewnu[j] = mtmp[1];
      }
    }

    List opt_res = optim(Named("par") = vthetapsi,
                         Named("fn") = InternalFunction(&ThetaPsiPiikMult_cpp),
                         Named("gr") = InternalFunction(&difThetaPsiPiikMult_cpp),
                         Named("lng") = lng, Named("lnx") = lnx, Named("lnbeta") = lnbeta,
                         Named("ln") = ln, Named("lA") = lA, Named("lY") = lY, Named("lX") = lX,
                         Named("lymin") = lymin, Named("lymax") = lymax, Named("lTCOVinit") = lTCOVinit,
                         Named("lnw") = lnw, Named("taux") = taux, Named("mk") = mk,
                         Named("method") = "BFGS", Named("control") = List::create(Named("fnscale") = -1));
    
    vec newvthetapsi = as<vec>(opt_res["par"]);

    bool conv = true;
    if (norm(newvthetapsi - vthetapsi) > prec) conv = false;

    vthetapsi = newvthetapsi;
    lbeta = lnewbeta; lsigma = lnewsigma; lnu = lnewnu;
    
    int cur_ptr = 0;
    for(int i=0; i<n_models; ++i) {
      int t_len = (as<int>(lng[i]) - 1) * as<int>(lnx[i]);
      ltheta[i] = vthetapsi.subvec(cur_ptr, cur_ptr + t_len - 1);
      cur_ptr += t_len;
    }
    mpsi = mPsi_cpp(vthetapsi.subvec(nbtheta, vthetapsi.size() - 1), lng);

    if (conv || tour >= itermax) break;
    tour++;
  }

  List sparam(n_models + 1);
  int cur_ptr = 0;
  for (int i = 0; i < n_models; ++i) {
    int t_len = (as<int>(lng[i]) - 1) * as<int>(lnx[i]);
    vec res_i = join_cols(vthetapsi.subvec(cur_ptr, cur_ptr + t_len - 1), as<vec>(lbeta[i]));
    if (model[i] == "CNORM") {
      arma::vec log_sigma = arma::log(as<arma::vec>(lsigma[i])); 
      res_i = join_cols(res_i, log_sigma);
    }
    if (model[i] == "ZIP") res_i = join_cols(res_i, as<vec>(lnu[i]));
    sparam[i] = res_i;
    cur_ptr += t_len;
  }
  sparam[n_models] = vthetapsi.subvec(cur_ptr, vthetapsi.size() - 1);
  
  return sparam;
}
