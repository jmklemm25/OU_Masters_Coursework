#' dendiff_beta
#'
#'This is a specific helper function used in \code{hdicalc()} that is for Beta type random variables. The purpose of the function is to calculate the difference in density for non-symmetric intervals constructed from \eqn{\alpha_1} and \eqn{\alpha_2} that sum to a total \eqn{\alpha}. This function can be paired with \code{stats::uniroot()} to find the root value in which the difference in density is equal to 0 and thereby giving you the value for \eqn{\alpha_1} and subsequently \eqn{\alpha_2}.
#'
#' @param a1 The desired \eqn{\alpha_1} value used to calculate \eqn{\alpha_2}.
#' @param a The value for the Beta distribution \eqn{\alpha} parameter.
#' @param b The value for the Beta distribution \eqn{\beta} parameter.
#' @param alpha The desired \eqn{\alpha} value used to calculate \eqn{\alpha_2}.
#'
#' @returns This function returns a single value representing the difference in density at the \eqn{\alpha_1} and \eqn{\alpha_2} quantiles.
#' @export
#'
#' @examples
#' \dontrun{
#' # Normal use
#' dendiff_beta(0.008, a = 3, b = 10, alpha = 0.05)
#'
#' # Root finding
#' stats::uniroot(dendiff_beta, interval = c(0,0.05))
#' }
dendiff_beta <- function(a1, a = 3, b = 10, alpha = 0.05){
  a2 <- alpha - a1 # non ETI
  qa1 <- stats::qbeta(a1, shape1 = a, shape2 = b) # quantile 1
  qa2 <- stats::qbeta(1-a2, shape1 = a, shape2 = b) # quantile 2

  stats::dbeta(qa1, shape1 = a, shape2 = b) - stats::dbeta(qa2, shape1 = a, shape2 = b) # diff in densities
}
