#' myknot
#'
#' This is a helper function for the application of Piecewise Regression using only one change point. The purpose of this function is to return the \eqn{R^2} value of the Piecewise Regression model when supplied the \eqn{x_k} change point. It is also meant to be used in conjunction with \code{optimise()} in order to find maxima on a set interval.
#'
#' @param x_k The specific value of the change point
#' @param x The independent variable to be used.
#' @param y The dependent variable to be used.
#'
#' @returns This function returns the \eqn{R^2} value of the Piecewise Regression model.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # On its own
#' myknot(x_k = 10, x = spruce$BHDiameter, y = spruce$Height)
#'
#' # Get optimal x_k
#' optimise(myknot, interval = c(10,20), x = spruce$BHDiameter, y = spruce$Height, maximum = TRUE)
#'
#' }
myknot <- function(x_k, x, y){

  # Get the adjustment term
  a <- (x - x_k)*(x>x_k)

  # Get the model
  mod <- stats::lm(y ~ x + a)

  # Get r2
  out <- base::summary(mod)$r.squared

  # Return value
  return(out)

}
