#ifndef POIS_H
#define POIS_H

#include <Rcpp.h>

// -------------------------------------------------------------------------
// DÉCLARATION DES FONCTIONS DU MODÈLE POISSON (Pois.cpp)
// -------------------------------------------------------------------------

// Probabilité de la trajectoire pour le modèle Poisson
double gkPois_cpp(Rcpp::List beta, 
                  int i, 
                  int k, 
                  Rcpp::IntegerVector nbeta, 
                  Rcpp::NumericMatrix A, 
                  Rcpp::NumericMatrix Y, 
                  Rcpp::Nullable<Rcpp::NumericMatrix> TCOV, 
                  Rcpp::Nullable<Rcpp::List> delta, 
                  int nw);

// Gradient par rapport à Theta (Probabilités d'appartenance)
Rcpp::NumericVector difLthetakPois_cpp(Rcpp::NumericVector theta, 
                                       Rcpp::List beta, 
                                       Rcpp::Nullable<Rcpp::List> delta, 
                                       int k, int ng, int nx, 
                                       Rcpp::IntegerVector nbeta, 
                                       int n, 
                                       Rcpp::NumericMatrix A, 
                                       Rcpp::NumericMatrix Y, 
                                       Rcpp::NumericMatrix X, 
                                       Rcpp::Nullable<Rcpp::NumericMatrix> TCOV, 
                                       int nw);

// Gradient par rapport à Beta (Coefficients polynomiaux du temps)
Rcpp::NumericVector difLbetakPois_cpp(Rcpp::NumericVector theta, 
                                      Rcpp::List beta, 
                                      Rcpp::Nullable<Rcpp::List> delta, 
                                      int k, int ng, int nx, 
                                      Rcpp::IntegerVector nbeta, 
                                      int n, 
                                      Rcpp::NumericMatrix A, 
                                      Rcpp::NumericMatrix Y, 
                                      Rcpp::NumericMatrix X, 
                                      Rcpp::Nullable<Rcpp::NumericMatrix> TCOV, 
                                      int nw);

// Gradient par rapport à Delta (Covariables temporelles)
Rcpp::NumericVector difLdeltakPois_cpp(Rcpp::NumericVector theta, 
                                       Rcpp::List beta, 
                                       Rcpp::Nullable<Rcpp::List> delta, 
                                       int k, int ng, int nx, 
                                       Rcpp::IntegerVector nbeta, 
                                       int n, 
                                       Rcpp::NumericMatrix A, 
                                       Rcpp::NumericMatrix Y, 
                                       Rcpp::NumericMatrix X, 
                                       Rcpp::Nullable<Rcpp::NumericMatrix> initTCOV, 
                                       int nw);

// Vecteur de Gradient Global (Assemble tous les gradients)
Rcpp::NumericVector difLPois_cpp(Rcpp::NumericVector param, 
                                 int ng, int nx, 
                                 Rcpp::IntegerVector nbeta, 
                                 int n, 
                                 Rcpp::NumericMatrix A, 
                                 Rcpp::NumericMatrix Y, 
                                 Rcpp::NumericMatrix X, 
                                 Rcpp::Nullable<Rcpp::NumericMatrix> TCOV, 
                                 int nw);

// Log-Vraisemblance Globale du modèle Poisson
double likelihoodPois_cpp(Rcpp::NumericVector param, 
                          int ng, int nx, 
                          Rcpp::IntegerVector nbeta, 
                          int n, 
                          Rcpp::NumericMatrix A, 
                          Rcpp::NumericMatrix Y, 
                          Rcpp::NumericMatrix X, 
                          Rcpp::Nullable<Rcpp::NumericMatrix> TCOV, 
                          int nw);

#endif // POIS_H
