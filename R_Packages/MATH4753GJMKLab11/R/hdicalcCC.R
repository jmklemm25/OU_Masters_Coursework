#' hdicalcCC
#'
#' This function is a modification of \code{hdicalc()} and performs the same calculations and returns the same outputs. The difference here is that it is purely built on C++ and is built for speed! The root finding process also operates at a tighter tolerance and returns a more precise root estimate than its R counterpart.
#'
#' @param stem The stem name that represents the distribution to use.
#' @param args A list of the argument parameters for the given stem function.
#' @param alpha The desired significance level to construct the intervals from.
#'
#' @returns This function returns a list of the following:
#' \describe{
#' \item{alpha}{The supplied and desired significance level for the intervals.}
#' \item{alpha1}{The lower-tail probability used for the construction of the HDI.}
#' \item{alpha2}{The upper-tail probability used for the construction of the HDI.}
#' \item{HDI}{The High Density Interval constructed using the calculated \eqn{\alpha_1} and \eqn{\alpha_2} values at the desired \eqn{\alpha} significance level.}
#' \item{RHDI}{The length of the HDI from the \eqn{\alpha_1} quantile to the \eqn{\alpha_2} quantile.}
#' \item{ETI}{The Equal Tail Interval constructed using \eqn{\alpha/2} and \eqn{1-\alpha/2}values for the lower and upper tails respectively at the desired \eqn{\alpha} significance level.}
#' \item{RETI}{The length of the ETI from the \eqn{\alpha/2} quantile to the \eqn{1-\alpha_2} quantile.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' hdicalcCC(stem = "beta", args = list(shape1 = 3, shape2 = 10), alpha = 0.05)
#'
#' }
hdicalcCC <- function(stem = "norm", args = base::list(mean = 10,sd = 5), alpha = 0.05){
  hdicalc_cpp(stem, args, alpha) # call C++ function
}
