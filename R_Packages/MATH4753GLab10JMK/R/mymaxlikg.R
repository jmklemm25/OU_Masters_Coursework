#' mymaxlikg
#'
#' This supplied function is a generalized version of \code{mymaxlik()} and allows for the computation of point estimates using the method of Maximum Likelihood through Grid Approximation.
#'
#' @param lfun The log-likelihood function defined by the user.
#' @param theta Parameter supplied as grid to be estimated by function.
#'
#' @returns This function returns the Maximum Likelihood Estimate and a plot to visualize how this value was determined.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' results <- mymaxlikg(lfun = function(theta){
#'                             base::log(stats::dbinom(4,prob=theta,size=10)) +
#'                             base::log(stats::dbinom(12,prob=theta,size=20)) +
#'                             base::log(stats::dbinom(7,prob=theta,size=30))
#'                             },
#'                      theta = base::seq(0, 1, by = 0.0001))
#'
#' results
#' }
mymaxlikg = function(lfun, theta) {
  # default log lik is a combination bin
  nth <- base::length(theta)  # number of values used in theta
  thmat <- base::matrix(theta,
                  nr = nth,
                  nc = 1,
                  byrow = TRUE) # Matrix of theta
  z <- base::apply(thmat, 1, lfun) # z holds the log lik values
  zmax <- base::max(base::which(z == base::max(z)))  # finding the INDEX of the max lik

  # Make plot of lik
  base::plot(
    theta,
    base::exp(z),
    type = "l",
    ylab = base::expression(L(p)),
    xlab = base::expression(p)
  )
  graphics::abline(v = theta[zmax], col = "Blue", lwd = 2)   #  verical line through max
  graphics::axis(3, theta[zmax], base::round(theta[zmax], 4))  # one tick on the third axis
  out <- theta[zmax]   # theta corresponding to max lik

  # Return estimate
  return(out)
}
