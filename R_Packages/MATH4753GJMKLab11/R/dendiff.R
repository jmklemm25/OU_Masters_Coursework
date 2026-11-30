#' dendiff
#'
#' This is a specific helper function used in \code{hdicalc()} that is for Normal type random variables. The purpose of the function is to calculate the difference in density for non-symmetric intervals constructed from \eqn{\alpha_1} and \eqn{\alpha_2} that sum to a total \eqn{\alpha}. This function can be paired with \code{stats::uniroot()} to find the root value in which the difference in density is equal to 0 and thereby giving you the value for \eqn{\alpha_1} and subsequently \eqn{\alpha_2}.
#'
#' @param a1 The desired \eqn{\alpha_1} value used to calculate \eqn{\alpha_2}.
#' @param mu The mean of the normally distributed data.
#' @param std The standard deviation of the normally distributed data.
#' @param alpha The desired \eqn{\alpha} value used to calculate \eqn{\alpha_2}.
#'
#' @returns This function returns a single value representing the difference in density at the \eqn{\alpha_1} and \eqn{\alpha_2} quantiles.
#' @export
#'
#' @examples
#' \dontrun{
#' # Normal use
#' dendiff(0.025, mu = 10, std = 5, alpha = 0.05)
#'
#' # Root finding
#' stats::uniroot(dendiff, interval = c(0,0.05))
#' }
dendiff <- function(a1, mu = 10, std = 5, alpha = 0.05){
  a2 <- alpha - a1 # non ETI
  qa1 <- stats::qnorm(a1, mean = mu, sd = std) # quantile 1
  qa2 <- stats::qnorm(1-a2, mean = mu, sd = std) # quantile 2

  stats::dnorm(qa1, mean = mu, sd = std) - stats::dnorm(qa2, mean = mu, sd = std) # diff in densities
}
