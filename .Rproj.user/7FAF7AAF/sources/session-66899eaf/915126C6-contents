# KRR fit

#' Kernel Ridge Regression(KRR) Fitting
#'
#' @param X Input data (matrix).
#' @param y Observation (vector).
#' @param rho Parameter of Gaussian Kernel (numeric, default= 1).
#' @param lambda Ridge penalty (numeric, default= 0.0001).
#' @return A list of fitted model components.
#' @export
#'
krr <- function(X, y, rho = 1, lambda = 0.0001){
  n = nrow(X)
  K = matrix(0, ncol = n, nrow = n)
  for (i in 1:n)
    for (j in 1:n)
      K[i, j] = exp(-rho * sum((X[i, ] - X[j, ])^2))

  alpha_hat = solve(K + diag(lambda, n), y)

  rslt = list('coefficients' = alpha_hat,
              'fitted_values' = K%*%alpha_hat,
              'rho' = rho,
              'X' = X,
              'y' = y)
  class(rslt) <- 'krr'
  return(rslt)
}
