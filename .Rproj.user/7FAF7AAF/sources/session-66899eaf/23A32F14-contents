# KRR predict

#' Predict Kernel Ridge Regression(KRR)
#'
#' @param model Value that return 'krr' function.
#' @param X_new New input data (matrix).
#' @param ... Additional variables.
#' @return Predicted values of new data (vector).
#' @method predict krr
#' @export
#'
predict.krr <- function(model, X_new, ...){
  X = model$X
  n = nrow(X)

  n_new = nrow(X_new)
  K_new = matrix(0, ncol = n, nrow = n_new)
  for (i in 1:n_new)
    for (j in 1:n)
      K_new[i, j] = exp(-model$rho * sum((X_new[i, ] - X[j, ])^2))

  pred_values = K_new%*%model$coefficients
  return(pred_values)
}
