#################################################################################
# find parameters for a given method
#################################################################################
#' @title Fitting longitudinal mixture models
#'
#' @param Y Matrix, Formula, or a list of Formulas. A matrix containing the response variables, a single formula (e.g., \code{Y ~ A + I(A^2)}), or a list of formulas for models with different degrees.
#' @param A Matrix. A matrix containing the time variable data. Can be omitted if specified in the RHS of the \code{Y} formula.
#' @param Risk Matrix or Formula. An optional matrix (or one-sided formula like \code{~ X1 + X2}) of covariates that modify the probability of belonging to a group.
#' @param TCOV Matrix or Formula. An optional matrix (or one-sided formula) containing time-dependent covariates that influence the trajectories.
#' @param data data.frame. An optional data frame containing the variables named in the formulas.
#' @param ng Integer. The number of groups. Required if using a single formula or if `degre` is not provided.
#' @param degre Vector of integers. The degree of each polynomial function. The code adds 1 to these values internally.
#' @param degre.nu Vector of integers. The degree of the polynomial for the zero-inflation part of a ZIP model.
#' @param degre.phi Vector of integers. The degree of the polynomial for the precision parameter (phi) of a BETA model. The code adds 1 to these values internally.
#' @param Model String. The model to be used. One of "LOGIT", "CNORM", "ZIP", "BETA", "POIS", or a non-linear model.
#' @param Method String. The estimation method. "L" for Likelihood, "EM" for Expectation-Maximization.
#' @param ssigma Logical. For the CNORM model, if TRUE, a single shared standard deviation (sigma) is estimated for all groups. Default is FALSE.
#' @param ymax Real. For the CNORM model, the maximum value for censoring. Defaults to max(Y) + 1.
#' @param ymin Real. For the CNORM model, the minimum value for censoring. Defaults to min(Y) - 1.
#' @param hessian Logical. If TRUE, the Hessian matrix is computed. Default is TRUE.
#' @param itermax Integer. The maximum number of iterations for the optimization algorithm (like `optim` or the EM loop). Default is 100.
#' @param paraminit Vector. The vector of initial parameters.
#' @param ProbIRLS Logical. Indicates the method to use for searching predictor probabilities. Default is TRUE.
#' @param refgr Integer. The reference group number. Default is 1.
#' @param fct  Function. The definition of the function  f in the definition in nonlinear model.
#' @param diffct Function. The differential of the function f in the nonlinear model.
#' @param nbvar Integer. The number of variable in the nonlinear model.
#' @param ng.nl Integer. The number of group for a non linear model.
#' @param nls.lmiter Integer. In the case of non linear model, the maximum number of iterations allowed.
#' @param control A list of control parameters for the `ucminf` optimization algorithm.
#' \itemize{
#'   \item `trace`: If positive, detailed tracing information is printed for each iteration.
#'   \item `grtol`: The algorithm stops when the largest absolute value of the gradient is less than `grtol`. Default is 1e-6.
#'   \item `xtol`: The algorithm stops when the last relative step length is sufficiently small. Default is 1e-12.
#'   \item `stepmax`: Initial maximal allowed step length (radius of trust-region). The value is updated during the optimization. Default is 1.
#'   \item `maxeval`: The maximum number of function evaluations (objective and gradient). Default is 500.
#'   \item `grad`: Method for finite difference approximation of the gradient if not provided. Can be 'forward' (default) or 'central'.
#'   \item `gradstep`: Vector of length 2 for the step length in finite difference approximation. Default is c(1e-6, 1e-8).
#' }
#' @return Returns an object of a class corresponding to the chosen model (e.g., `Trajectory.CNORM`, `Trajectory.LOGIT`).
#' @return Returns an object of a class corresponding to the chosen model (e.g., `Trajectory.CNORM`, `Trajectory.LOGIT`). This object, referred to as a `Trajectory` object, contains the following elements:
#' \itemize{
#'   \item `beta`: Vector of the final beta parameters for the trajectory shapes.
#'   \item `sigma`: Vector of the final sigma parameters (standard deviations), for CNORM and NL models.
#'   \item `nu`: Vector of final nu parameters for the zero-inflation part of a ZIP model.
#'   \item `phi`: Vector of final phi parameters (precision) for a BETA model.
#'   \item `delta`: Vector of the final delta parameters for time-dependent covariates (if any).
#'   \item `theta`: Vector of the final theta parameters for group membership probabilities.
#'   \item `sd`: Vector of the standard deviations of the estimated parameters.
#'   \item `tab`: A data frame with parameter estimates, standard errors, T-values, and p-values.
#'   \item `Model`: A string indicating the fitted model (e.g., "CNORM", "LOGIT").
#'   \item `groups`: The number of groups.
#'   \item `Names`: The names of the parameters.
#'   \item `Method`: The estimation method used ("L" for Likelihood or "EM" for Expectation-Maximization).
#'   \item `Size`: The number of individuals (observations).
#'   \item `Likelihood`: The final log-likelihood value.
#'   \item `Time`: The time points for the first individual, or min/max time for ZIP model.
#'   \item `degre`: A vector with the polynomial degrees for each group's trajectory.
#'   \item `degre.nu`: For ZIP models, a vector with the polynomial degrees for the zero-inflation part.
#'   \item `degre.phi`: For BETA models, a vector with the polynomial degrees for the precision part.
#'   \item `min`, `max`: For CNORM models, the censoring limits used.
#'   \item `fct`: For NL models, the non-linear function provided.
#'   \item `varcov`: The variance-covariance matrix of the parameters.
#'   \item `convergence`: An integer code indicating the convergence status of the optimization algorithm. The meaning depends on the method used.
#'   \itemize{
#'     \item For `Method = "L"` (using `ucminf`):
#'       \item `1`: Stopped by small gradient (`grtol`). The current iterate is probably a solution.
#'       \item `2`: Stopped by small step (`xtol`). Successive iterates are within tolerance.
#'       \item `3`: Stopped by function evaluation limit (`maxeval`).
#'       \item `4`: Stopped by zero step from line search. May be a solution.
#'       \item `-2`: Computation did not start: length of parameters is 0.
#'       \item `-4`: Computation did not start: `stepmax` is too small.
#'       \item `-5`: Computation did not start: `grtol` or `xtol` is not positive.
#'       \item `-6`: Computation did not start: `maxeval` is not positive.
#'       \item `-7`: Computation did not start: The provided Hessian was not positive definite.
#'     \item For `Method = "EM"`:
#'       \item `1`: Indicates that the EM algorithm has completed its run (convergence is assessed by the user by checking the stability of parameters across iterations).
#'   }
#' }
#' @export
trajeR <- function(
  Y,
  A = NULL,
  Risk = NULL,
  TCOV = NULL,
  data = NULL,
  ng = NULL,
  degre = NULL,
  degre.nu = 0,
  degre.phi = 0,
  Model,
  Method = "L",
  ssigma = FALSE,
  ymax = NULL,
  ymin = NULL,
  hessian = TRUE,
  itermax = 100,
  paraminit = NULL,
  ProbIRLS = TRUE,
  refgr = 1,
  fct = NULL,
  diffct = NULL,
  nbvar = NULL,
  ng.nl = NULL,
  nls.lmiter = 50,
  control = list()
) {
  if (
    inherits(Y, "formula") ||
      (is.list(Y) && all(sapply(Y, inherits, "formula")))
  ) {
    is_single_formula <- !is.list(Y)
    formulas <- if (is_single_formula) list(Y) else Y

    f_terms_1 <- terms(formulas[[1]])
    if (attr(f_terms_1, "response") == 1) {
      Y_expr <- f_terms_1[[2]]
      Y_mat <- eval(Y_expr, envir = data, enclos = environment(formulas[[1]]))
    } else {
      stop(
        "The formula must contain a response on the left side (e.g., Y ~ A + I(A^2))."
      )
    }

    if (!is_single_formula) {
      if (is.null(ng)) {
        ng <- length(formulas)
      } else if (ng != length(formulas)) {
        stop(
          "Error: The number of formulas provided in the Y list does not match the 'ng' argument."
        )
      }
    }

    inferred_degre <- numeric(length(formulas))
    A_mat <- A

    for (i in seq_along(formulas)) {
      term_labels <- attr(terms(formulas[[i]]), "term.labels")
      inferred_degre[i] <- length(term_labels)

      if (is.null(A_mat) && inferred_degre[i] > 0) {
        A_mat <- eval(
          parse(text = term_labels[1]),
          envir = data,
          enclos = environment(formulas[[i]])
        )
      }
    }

    if (is_single_formula) {
      if (is.null(ng)) {
        ng_temp <- ifelse(is.null(ng.nl), 0, ng.nl)
        if (ng_temp == 0) {
          stop(
            "Error: When using a single formula without specifying 'degre', you must specify the number of groups with 'ng' (e.g., ng = 2)."
          )
        }
        ng <- ng_temp
      }
      degre <- rep(inferred_degre[1], ng)
    } else {
      degre <- inferred_degre
    }

    Y <- Y_mat
    A <- A_mat
  }

  if (is.null(ng)) {
    ng <- ifelse(is.null(ng.nl), length(degre), ng.nl)
  }

  if (inherits(Risk, "formula")) {
    mf_risk <- stats::model.frame(Risk, data = data, na.action = stats::na.pass)
    Risk_mat <- stats::model.matrix(Risk, mf_risk)
    if (colnames(Risk_mat)[1] == "(Intercept)") {
      Risk_mat <- Risk_mat[, -1, drop = FALSE]
    }
    if (ncol(Risk_mat) == 0) {
      Risk_mat <- NULL
    }
    Risk <- Risk_mat
  }

  if (inherits(TCOV, "formula")) {
    mf_tcov <- stats::model.frame(TCOV, data = data, na.action = stats::na.pass)
    TCOV_mat <- stats::model.matrix(TCOV, mf_tcov)
    if (colnames(TCOV_mat)[1] == "(Intercept)") {
      TCOV_mat <- TCOV_mat[, -1, drop = FALSE]
    }
    if (ncol(TCOV_mat) == 0) {
      TCOV_mat <- NULL
    }
    TCOV <- TCOV_mat
  }

  if (is.null(ymax)) {
    ymax <- max(Y, na.rm = TRUE) + 1
  }
  if (is.null(ymin)) {
    ymin <- min(Y, na.rm = TRUE) - 1
  }
  Y <- data.matrix(Y)

  if (is.null(A)) {
    stop(
      "The time matrix 'A' is missing. Specify it via the A argument or on the right side of the Y formula."
    )
  }
  A <- data.matrix(A)

  EMIRLS <- ProbIRLS
  X <- Risk

  if (is.null(degre)) {
    degre <- rep(nbvar, ng)
  } else {
    degre <- degre + 1
  }
  degre.phi <- degre.phi + 1
  n <- nrow(Y)
  period <- ncol(A)

  if (is.null(X)) {
    X <- cbind(rep(1, n))
    nx <- ncol(X)
    colnames(X) <- c("Intercept")
  } else {
    X <- cbind(matrix(rep(1, n), ncol = 1), X)
    nx <- ncol(X)
    if (is.null(colnames(X))) {
      colnames(X) <- c("Intercept", paste0("X", 2:nx))
    }
  }

  if (is.null(TCOV)) {
    nw <- 0
    delta <- NULL
  } else {
    TCOV <- data.matrix(TCOV)
    nw <- ncol(TCOV) / period
    delta <- lapply(1:ng, function(s) {
      rep(0, nw)
    })
  }

  ntheta <- nx
  nu <- NULL
  mY <- mean(Y, na.rm = TRUE)
  sdY <- stats::sd(as.vector(Y), na.rm = TRUE)
  vY <- sdY^2

  if (Model == "CNORM") {
    beta <- lapply(1:ng, function(s) {
      c(
        stats::qnorm((2 * (s - 1) + 1) / (2 * ng), mY, sdY),
        rep(0, degre[s] - 1)
      )
    })
    sigma <- rep(sdY, ng)
  } else if (Model == "LOGIT") {
    beta <- lapply(1:ng, function(s) {
      q_val <- stats::qnorm((2 * (s - 1) + 1) / (2 * ng), mY, sdY)
      q_val <- max(min(q_val, 0.9999), exp(-5))
      c(log(q_val / (1 - q_val)), rep(0, degre[s] - 1))
    })
  } else if (Model == "ZIP" || Model == "POIS") {
    denom <- vY - mY
    if (is.na(denom) || denom <= 1e-4) {
      denom <- max(0.1 * mY, 1e-4)
    }
    gamma_rate <- (mY^2) / denom

    beta <- lapply(1:ng, function(s) {
      p_val <- (2 * (s - 1) + 1) / (2 * ng)
      qg <- stats::qgamma(p_val, shape = max(mY, 1e-4), rate = gamma_rate)
      c(log(max(qg, 1e-4)), rep(0, degre[s] - 1))
    })

    if (Model == "ZIP") {
      nu <- lapply(1:ng, function(s) {
        c(-3, rep(0, degre.nu[s]))
      })
    }
  } else if (Model == "BETA") {
    beta <- lapply(1:ng, function(s) {
      q_val <- stats::qnorm((2 * (s - 1) + 1) / (2 * ng), mY, sdY)
      q_val <- max(min(q_val, 0.9999), exp(-5))
      c(log(q_val / (1 - q_val)), rep(0, degre[s] - 1))
    })

    phi <- lapply(1:ng, function(s) {
      phi_val <- (mY * (1 - mY) / vY) - 1
      c(log(max(phi_val, 1e-4)), rep(0, degre.phi[s] - 1))
    })
  } else {
    beta <- lapply(1:ng, function(s) {
      c(
        stats::qnorm((2 * (s - 1) + 1) / (2 * ng), mY, sdY),
        rep(0, degre[s] - 1)
      )
    })
    sigma <- rep(sdY, ng)
  }

  nbeta <- degre
  theta <- rep(0, ng * ntheta)
  X <- as.matrix(X)

  pi <- sapply(1:ng, function(s) {
    piik(theta = theta, i = 1, k = s, ng = ng, X = X)
  })

  cli::cli_h1("Fitting the trajeR model")
  cli::cli_progress_step("In progress...")

  if (Model == "CNORM") {
    res <- trajeR.CNORM(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      nw,
      ntheta,
      period,
      degre,
      theta,
      beta,
      sigma,
      delta,
      pi,
      Method,
      ssigma,
      ymax,
      ymin,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      control
    )
  } else if (Model == "LOGIT") {
    res <- trajeR.LOGIT(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      nw,
      ntheta,
      period,
      degre,
      theta,
      beta,
      delta,
      pi,
      Method,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      control
    )
  } else if (Model == "ZIP") {
    res <- trajeR.ZIP(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      nw,
      ntheta,
      period,
      degre,
      degre.nu,
      theta,
      beta,
      nu,
      delta,
      pi,
      Method,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      control
    )
  } else if (Model == "BETA") {
    res <- trajeR.BETA(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      degre.phi,
      nw,
      ntheta,
      period,
      degre,
      theta,
      beta,
      phi,
      delta,
      pi,
      Method,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      control
    )
  } else if (Model == "POIS") {
    res <- trajeR.POIS(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      nw,
      ntheta,
      period,
      degre,
      theta,
      beta,
      delta,
      pi,
      Method,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      control
    )
  } else {
    if (is.null(diffct)) {
      diffct <- function(t, betak, TCOV) {
        return(numDeriv::jacobian(func = fct, x = betak, t = t, TCOV = TCOV))
      }
    }
    res <- trajeR.NL(
      Y,
      A,
      X,
      TCOV,
      ng,
      nx,
      n,
      nbeta,
      nw,
      ntheta,
      period,
      degre,
      theta,
      beta,
      sigma,
      pi,
      Method,
      ssigma,
      hessian,
      itermax,
      paraminit,
      EMIRLS,
      refgr,
      fct,
      diffct,
      nls.lmiter,
      control
    )
  }

  cli::cli_progress_done()
  cli::cli_h1("Result")
  return(res)
}
