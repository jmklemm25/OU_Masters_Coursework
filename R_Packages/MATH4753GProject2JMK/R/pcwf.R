#' pcwf
#'
#' This is a helper function for the application of Piecewise Regression using only one change point. It serves as a way to define the regression line and draw on a plot using the \code{curve()} function.
#'
#' @param x A single value of the independent variable.
#' @param coeff Coefficients determined through the use of the \code{lm()} function under the assumption of using a change point term.
#' @param xk The specific value of the change point used to obtain coeff.
#'
#' @returns This function if ran as is will return the value of \eqn{\hat{y}} on the Piecewise Regression line.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # Fit piecewise model
#' pcw <- lm(y ~ x + I((x-x_k)*(x>x_k)), data = data)
#'
#' # Get coefficients
#' coeffs <- coef(pcw)
#'
#' # Define the piecewise regression line for curve()
#' pcwf <- function(x, coeff, xk){
#' coeff[[1]] + coeff[[2]]*(x) + coeff[[3]]*(x-xk)*(x-xk>0)
#'
#' }
#'
#' }
pcwf <- function(x, coeff, xk){

  # Regression line for piecewise model
  coeff[[1]] + coeff[[2]]*(x) + coeff[[3]]*(x-xk)*(x-xk>0)

}
